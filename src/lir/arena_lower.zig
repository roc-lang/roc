//! Post-ARC scoped-arena lowering, callee specialization, RC elision, and certification.
//!
//! Runs after `Arc.insert`, `ArcCertify`, `FrameCallables`, `TailDrive`, `ReachableProcs`,
//! `ImmortalLocals`, and `PureGvnLicm` over ARC-complete LIR:
//!
//! 1. Exact post-ARC interprocedural escape and storage-class analysis:
//!    - `.box_unbox_borrowed` and `.list_get_unsafe` are pure memory loads with zero
//!      runtime RC in every backend even when `target_is_ptr` is true (still adding the
//!      undirected value-flow edge `arg_0 <-> dst` to enforce storage-class separation S4).
//!    - Explicit `.incref` / `.decref` / `.decref_if_initialized` / `.free` statements
//!      taint callee parameters (`param_heap_tainted`) so unspecialized callees that touch
//!      refcounts never accept arena pointers, while read-only borrowed callees (e.g.
//!      `check_tree`) with zero RC on their parameters accept both heap and arena pointers.
//!    - Inside a procedure's own pure-promoted undirected component (zero heap sources,
//!      zero parameters, zero incompatible ops, zero tainted callee arguments, zero
//!      external escapes), explicit RC statements do not taint the component and are
//!      elided during lowering (Theorem S3/S4).
//! 2. Callee-arena specialization (`make_tree` -> `make_tree__arena`):
//!    - Pure caller-arena callees demanded by at least one promoted `CallerArenaCall`
//!      (transitively) are cloned via `BodyClone` into fresh `LirProcSpec`s with
//!      `ProcArenaInfo.takes_caller_arena = true`.
//!    - Promoted call sites are rewritten to target the arena clone with
//!      `CallExtra.pass_arena = true`.
//! 3. Explicit LIFO `arena_enter` / `arena_exit` placement:
//!    - Arena-owning procedures enter depth 0 (`mark_slot = 0, depth = 0`) on entry and
//!      emit `.deinit` before every terminal (`ret`, `crash`, `expect_err`,
//!      `runtime_error`, `comptime_exhaustiveness_failed`).
//!    - Active `loop_iter_arena` natural loops push a mark on entry edges, emit
//!      `.reset_retaining_first_slab` on backedges (keeping peak memory O(1) in trip
//!      count), and pop `.reset` innermost-to-outermost on exit edges and terminals.
//! 4. Storage stamping and RC elision:
//!    - Stamps `.stack_frame` on fixed-size non-escaping `box_box` / `box_alloc_zeroed`
//!      sites and `.scoped_arena` on promoted container / caller-arena sites.
//!    - Drops every `.incref` / `.decref` / `.decref_if_initialized` / `.free` whose
//!      operand local belongs to a proven pure-promoted component.
//! 5. Independent structural certifier (`verifyLowered`):
//!    - Re-derives CFG, LIFO mark stacks (`hTop`), backward liveness, undirected
//!      components, and interprocedural summaries directly from the lowered `LirStore`
//!      without sharing any analysis helper with `run`.

const std = @import("std");
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");
const BodyClone = @import("body_clone.zig");

const Allocator = std.mem.Allocator;
const LIR = core.LIR;
const LirStore = core.LirStore;
const CFStmtId = LIR.CFStmtId;
const JoinPointId = LIR.JoinPointId;
const LocalId = LIR.LocalId;
const LirProcSpecId = LIR.LirProcSpecId;
const GuardedList = LirStore.GuardedList;

/// Maximum number of parameters tracked individually per procedure in `ProcSummary`.
pub const max_tracked_params: usize = 64;

/// Summary counters produced by `run`.
pub const RunStats = struct {
    /// Fixed-size box allocations stamped with `AllocStorage.stack_frame`.
    stack_promoted_allocs: u32 = 0,
    /// Procedure-scope allocations stamped with `AllocStorage.scoped_arena`.
    proc_arena_allocs: u32 = 0,
    /// Loop-iteration allocations stamped with `AllocStorage.scoped_arena`.
    loop_arena_allocs: u32 = 0,
    /// Specialized callee clones created (caller-arena and read-only RC-elided variants).
    callee_arena_clones: u32 = 0,
    /// Direct calls rewritten to arena clones with `CallExtra.pass_arena = true`.
    pass_arena_calls: u32 = 0,
    /// Explicit RC statements (`incref`, `decref`, `decref_if_initialized`, `free`) elided.
    elided_rc_stmts: u32 = 0,
    /// Explicit `arena_enter` statements inserted.
    arena_enter_stmts: u32 = 0,
    /// Explicit `arena_exit` statements inserted.
    arena_exit_stmts: u32 = 0,
};

/// Structural and soundness verification failures reported by `verifyLowered`.
pub const VerifyError = Allocator.Error || error{
    InvalidArenaMetadata,
    UnbalancedArenaStack,
    MergeArenaStackMismatch,
    UnclosedArenaAtTerminal,
    InvalidArenaDepth,
    InvalidDeinitInCallerArenaProc,
    InvalidResetAtDepthZero,
    DuplicateActiveMarkSlot,
    MarkSlotOutOfBounds,
    ScopedArenaAllocWithoutActiveArena,
    InvalidStackFrameAlloc,
    PassArenaAbiMismatch,
    CallerArenaProcEscapedAsValue,
    PromotedComponentHasRemainingRc,
    PromotedComponentHeapTainted,
    PromotedComponentEscapes,
    PromotedValueLiveAcrossArenaReset,
    NonAnalyzableProcMutated,
};

const EscapeState = packed struct(u2) {
    may_return: bool = false,
    escapes_extern: bool = false,

    const none: EscapeState = .{};
    const returns_only: EscapeState = .{ .may_return = true };
    const external: EscapeState = .{ .escapes_extern = true };
    const top: EscapeState = .{ .may_return = true, .escapes_extern = true };

    fn join(a: EscapeState, b: EscapeState) EscapeState {
        return .{
            .may_return = a.may_return or b.may_return,
            .escapes_extern = a.escapes_extern or b.escapes_extern,
        };
    }

    fn eql(a: EscapeState, b: EscapeState) bool {
        return a.may_return == b.may_return and a.escapes_extern == b.escapes_extern;
    }
};

const ProcSummary = struct {
    is_analyzable: bool = false,
    param_escape: [max_tracked_params]EscapeState = @splat(EscapeState.top),
    param_heap_tainted: u64 = std.math.maxInt(u64),
    /// Non-escaping, non-returning, non-hard-tainted pointer parameters whose
    /// component has explicit RC statements (or forwards to another callee's
    /// `param_rc_only_tainted` parameter). Safe to specialize into an RC-elided
    /// read-only clone when called with proven arena/stack arguments.
    param_rc_only_tainted: u64 = 0,
    return_alloc_escape: EscapeState = EscapeState.none,
    return_may_carry_non_param_heap: bool = true,
    return_may_carry_param: bool = true,
    has_local_allocs: bool = false,
    has_return_arena_alloc: bool = false,
    /// True iff this caller-arena callee performs asymptotically unbounded arena allocation
    /// (via a CFG cycle, recursive SCC, or transitive call to an unbounded caller-arena callee).
    /// Non-cyclic callers only materialize a `ScopedArena` when calling an unbounded callee,
    /// avoiding slab allocation overhead for O(1) single-shot allocations.
    return_arena_unbounded: bool = false,
    param_count: u32 = 0,

    fn paramEscape(self: *const ProcSummary, idx: usize) EscapeState {
        if (!self.is_analyzable or idx >= max_tracked_params or idx >= self.param_count) {
            return EscapeState.top;
        }
        return self.param_escape[idx];
    }

    fn paramHeapTainted(self: *const ProcSummary, idx: usize) bool {
        if (!self.is_analyzable or idx >= max_tracked_params or idx >= self.param_count) {
            return true;
        }
        return (self.param_heap_tainted & (@as(u64, 1) << @intCast(idx))) != 0;
    }

    fn paramRcOnlyTainted(self: *const ProcSummary, idx: usize) bool {
        if (!self.is_analyzable or idx >= max_tracked_params or idx >= self.param_count) {
            return false;
        }
        return (self.param_rc_only_tainted & (@as(u64, 1) << @intCast(idx))) != 0;
    }

    fn isCallerArenaCallee(self: *const ProcSummary) bool {
        return self.is_analyzable and
            self.has_return_arena_alloc and
            !self.return_may_carry_non_param_heap and
            !self.return_may_carry_param and
            self.return_alloc_escape.may_return and
            !self.return_alloc_escape.escapes_extern;
    }

    fn eql(a: ProcSummary, b: ProcSummary) bool {
        if (a.is_analyzable != b.is_analyzable or
            a.param_heap_tainted != b.param_heap_tainted or
            a.param_rc_only_tainted != b.param_rc_only_tainted or
            !a.return_alloc_escape.eql(b.return_alloc_escape) or
            a.return_may_carry_non_param_heap != b.return_may_carry_non_param_heap or
            a.return_may_carry_param != b.return_may_carry_param or
            a.has_local_allocs != b.has_local_allocs or
            a.has_return_arena_alloc != b.has_return_arena_alloc or
            a.return_arena_unbounded != b.return_arena_unbounded or
            a.param_count != b.param_count)
        {
            return false;
        }
        const limit = @min(@as(usize, a.param_count), max_tracked_params);
        for (0..limit) |i| {
            if (!a.param_escape[i].eql(b.param_escape[i])) return false;
        }
        return true;
    }
};

const StorageClass = enum(u3) {
    heap = 0,
    stack_promote = 1,
    proc_scoped_arena = 2,
    loop_iter_arena = 3,
    callee_return_arena_candidate = 4,
};

const CallArenaScope = enum(u2) {
    none = 0,
    proc_scope = 1,
    loop_iter = 2,
    caller_arena = 3,
};

const PtrLayoutCache = struct {
    entries: []u8,

    fn init(allocator: Allocator, layouts: *const layout_mod.Store) Allocator.Error!PtrLayoutCache {
        const count: usize = @intCast(layouts.layouts.len());
        const entries = try allocator.alloc(u8, count);
        @memset(entries, 0);
        return .{ .entries = entries };
    }

    fn deinit(self: *PtrLayoutCache, allocator: Allocator) void {
        allocator.free(self.entries);
        self.entries = &.{};
    }

    fn layoutMayCarryPointer(self: *PtrLayoutCache, layouts: *const layout_mod.Store, idx: layout_mod.Idx) bool {
        if (idx == .opaque_ptr) return true;
        const raw: usize = @backingInt(idx);
        std.debug.assert(raw < self.entries.len);
        const cached = self.entries[raw];
        if (cached == 1) return false;
        if (cached == 2) return true;
        if (cached == 3) return true;

        self.entries[raw] = 3;
        const lv = layouts.getLayout(idx);
        const result: bool = switch (lv.tag) {
            .scalar => switch (lv.getScalar().tag) {
                .str, .opaque_ptr => true,
                .int, .frac, .vector => false,
            },
            .box, .box_of_zst, .list, .list_of_zst, .ptr, .erased_callable, .dynamic => true,
            .struct_ => blk: {
                const info = layouts.getStructInfo(lv);
                if (info.contains_refcounted) break :blk true;
                for (0..info.fields.len) |fi| {
                    const fld = info.fields.get(@intCast(fi));
                    if (fld.is_padding) continue;
                    if (self.layoutMayCarryPointer(layouts, fld.layout)) break :blk true;
                }
                break :blk false;
            },
            .tag_union => blk: {
                const info = layouts.getTagUnionInfo(lv);
                if (info.contains_refcounted) break :blk true;
                for (0..info.variants.len) |vi| {
                    const variant = info.variants.get(@intCast(vi));
                    if (self.layoutMayCarryPointer(layouts, variant.payload_layout)) break :blk true;
                }
                break :blk false;
            },
            .closure => self.layoutMayCarryPointer(layouts, lv.getClosure().captures_layout_idx),
            .zst, .hole => false,
        };
        self.entries[raw] = if (result) 2 else 1;
        return result;
    }

    fn localMayCarryPointer(self: *PtrLayoutCache, store: *const LirStore, layouts: *const layout_mod.Store, local: LocalId) bool {
        return self.layoutMayCarryPointer(layouts, store.localLayout(local));
    }
};

fn boxPayloadByteSize(store: *const LirStore, layouts: *const layout_mod.Store, local: LocalId) usize {
    const idx = store.localLayout(local);
    std.debug.assert(@backingInt(idx) < layouts.layouts.len());
    const lv = layouts.getLayout(idx);
    if (lv.tag != .box) return 0;
    const payload_idx: layout_mod.Idx = @fromBackingInt(lv.data);
    std.debug.assert(@backingInt(payload_idx) < layouts.layouts.len());
    const payload_lv = layouts.getLayout(payload_idx);
    return layouts.layoutSizeAlign(payload_lv).size;
}

fn isNonZstBoxLayout(store: *const LirStore, layouts: *const layout_mod.Store, local: LocalId) bool {
    return boxPayloadByteSize(store, layouts, local) > 0;
}

fn isNonZstListLayout(store: *const LirStore, layouts: *const layout_mod.Store, local: LocalId) bool {
    const idx = store.localLayout(local);
    std.debug.assert(@backingInt(idx) < layouts.layouts.len());
    const lv = layouts.getLayout(idx);
    if (lv.tag != .list) return false;
    const elem_idx: layout_mod.Idx = @fromBackingInt(lv.data);
    std.debug.assert(@backingInt(elem_idx) < layouts.layouts.len());
    const elem_lv = layouts.getLayout(elem_idx);
    return layouts.layoutSizeAlign(elem_lv).size > 0;
}

fn isStrLayout(store: *const LirStore, layouts: *const layout_mod.Store, local: LocalId) bool {
    const idx = store.localLayout(local);
    std.debug.assert(@backingInt(idx) < layouts.layouts.len());
    const lv = layouts.getLayout(idx);
    return lv.tag == .scalar and lv.getScalar().tag == .str;
}

const AllocKind = enum {
    none,
    fixed_box,
    dynamic_container,
};

fn classifyAllocStmt(
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    stmt: LIR.CFStmt,
) AllocKind {
    if (stmt == .assign_list) {
        const s = stmt.assign_list;
        const elems = store.getLocalSpan(s.elems);
        if (elems.len == 0) return .none;
        if (!isNonZstListLayout(store, layouts, s.target)) return .none;
        return .dynamic_container;
    }
    if (stmt == .assign_low_level) {
        const s = stmt.assign_low_level;
        if (store.stmtRowOrDefault(s.extra).dyn_elem_desc) return .none;
        if (s.op == .box_box or s.op == .box_alloc_zeroed) {
            return if (isNonZstBoxLayout(store, layouts, s.target)) .fixed_box else .none;
        }
        if (s.op == .list_with_capacity or s.op == .list_reserve or s.op == .list_reserve_for_append or s.op == .list_concat) {
            return if (isNonZstListLayout(store, layouts, s.target)) .dynamic_container else .none;
        }
        if (s.op == .str_with_capacity or s.op == .str_concat or s.op == .str_append or s.op == .str_reserve) {
            return if (isStrLayout(store, layouts, s.target)) .dynamic_container else .none;
        }
    }
    return .none;
}

/// True iff `op` is safe on stack- or scoped-arena-promoted values in ARC-complete LIR.
///
/// Unlike pre-ARC analysis, `.box_unbox_borrowed` and `.list_get_unsafe` are 100% pure
/// memory loads with zero runtime RC in every backend even when `target_is_ptr` is true;
/// any required retains/releases were already emitted as explicit RC statements by ARC.
fn isPostArcArenaCompatibleLowLevel(op: LIR.LowLevel, rc: LIR.LowLevel.RcEffect) bool {
    if (op == .box_box or
        op == .box_alloc_zeroed or
        op == .list_with_capacity or
        op == .list_reserve or
        op == .list_reserve_for_append or
        op == .list_append_unsafe or
        op == .list_concat or
        op == .str_with_capacity or
        op == .str_concat or
        op == .str_append or
        op == .str_reserve or
        op == .box_unbox_borrowed or
        op == .list_get_unsafe or
        op == .ptr_alloca or
        op == .ptr_cast or
        op == .ptr_store or
        op == .ptr_load)
    {
        return true;
    }
    if (op == .crash) {
        return false;
    }
    if (op.observesRefcount() or op.mutatesMemory()) return false;
    return !rc.may_allocate and
        !rc.may_retain_or_release and
        rc.may_runtime_uniqueness_check_args == 0 and
        rc.consume_args == 0 and
        rc.retain_args == 0 and
        rc.result_shares_args == 0 and
        !rc.retain_result;
}

fn isDirectCallOrdinary(store: *const LirStore, s: @FieldType(LIR.CFStmt, "assign_call")) bool {
    if (s.tail_call.isSite()) return false;
    if (s.extra != .none) {
        const extra = store.stmtRow(s.extra);
        if (extra.frame_call != .ordinary) return false;
        if (extra.drive != .none) return false;
        if (extra.pass_arena) return false;
    }
    return true;
}

fn procHasAnalyzableHeader(store: *const LirStore, proc_id: LirProcSpecId, spec: LIR.LirProcSpec) bool {
    return spec.body.get() != null and
        spec.hosted.get() == null and
        !spec.external and
        spec.abi == .roc and
        !spec.is_static_initializer and
        spec.erased_reuse_arg == .none and
        spec.erased_capture_arg == .none and
        spec.dyn_result == .none and
        !spec.may_leave_pending and
        !spec.uses_pending_cell and
        !spec.reads_caller_drives and
        !spec.tail_carry and
        spec.tail_group == .none and
        !store.procArenaInfo(proc_id).usesScopedArena();
}

const FlowEdgeDense = struct {
    src: u32,
    dst: u32,
};

const CsrGraph = struct {
    offsets: []u32 = &.{},
    targets: []u32 = &.{},

    fn deinit(self: *CsrGraph, allocator: Allocator) void {
        allocator.free(self.offsets);
        allocator.free(self.targets);
        self.offsets = &.{};
        self.targets = &.{};
    }

    fn neighbors(self: *const CsrGraph, v: u32) []const u32 {
        return self.targets[self.offsets[v]..self.offsets[v + 1]];
    }
};

fn buildCsr(allocator: Allocator, vertex_count: usize, edges: []const FlowEdgeDense) Allocator.Error!CsrGraph {
    const offsets = try allocator.alloc(u32, vertex_count + 1);
    errdefer allocator.free(offsets);
    @memset(offsets, 0);
    for (edges) |e| {
        offsets[e.src + 1] += 1;
    }
    var sum: u32 = 0;
    for (0..vertex_count) |v| {
        sum += offsets[v + 1];
        offsets[v + 1] = sum;
    }
    const targets = try allocator.alloc(u32, sum);
    errdefer allocator.free(targets);
    const cursor = try allocator.alloc(u32, vertex_count);
    defer allocator.free(cursor);
    @memcpy(cursor, offsets[0..vertex_count]);
    for (edges) |e| {
        targets[cursor[e.src]] = e.dst;
        cursor[e.src] += 1;
    }
    return .{ .offsets = offsets, .targets = targets };
}

const LoopInfo = struct {
    join_id: JoinPointId,
    header_node: u32,
    is_natural: bool,
    member_count: u32,
    parent_loop: ?u32 = null,
    live_at_boundary: []u64,
};

const RawAllocSite = struct {
    stmt: CFStmtId,
    target_local: LocalId,
    target_dense: u32,
    kind: AllocKind,
    in_cycle: bool,
    enclosing_loop: ?u32,
    escapes_enclosing_loop: bool = false,
};

const DirectCallRecord = struct {
    stmt: CFStmtId,
    target_local: LocalId,
    target_dense: u32,
    callee: LirProcSpecId,
    arg_start: u32,
    arg_len: u32,
    is_ordinary: bool,
    in_cycle: bool,
    enclosing_loop: ?u32,
    escapes_enclosing_loop: bool = false,
};

const RcStmtRecord = struct {
    stmt: CFStmtId,
    value_dense: u32,
};

const DenseLocalInterner = struct {
    map: collections.DenseMap(LocalId, u32),
    ids: std.ArrayList(LocalId) = .empty,
    is_ptr: std.ArrayList(bool) = .empty,

    fn init(allocator: Allocator) DenseLocalInterner {
        return .{ .map = collections.DenseMap(LocalId, u32).init(allocator) };
    }

    fn deinit(self: *DenseLocalInterner) void {
        const allocator = self.map.allocator;
        self.map.deinit();
        self.ids.deinit(allocator);
        self.is_ptr.deinit(allocator);
    }

    fn intern(
        self: *DenseLocalInterner,
        store: *const LirStore,
        layouts: *const layout_mod.Store,
        ptr_cache: *PtrLayoutCache,
        local: LocalId,
    ) Allocator.Error!u32 {
        const gop = try self.map.getOrPut(local);
        if (!gop.found_existing) {
            const idx: u32 = @intCast(self.ids.items.len);
            gop.value_ptr.* = idx;
            const allocator = self.map.allocator;
            try self.ids.append(allocator, local);
            try self.is_ptr.append(allocator, ptr_cache.localMayCarryPointer(store, layouts, local));
        }
        return gop.value_ptr.*;
    }

    fn get(self: *const DenseLocalInterner, local: LocalId) ?u32 {
        return self.map.get(local);
    }
};

const ProcGraph = struct {
    proc_id: LirProcSpecId,
    is_analyzable: bool = false,
    param_count: u32 = 0,
    param_dense: [max_tracked_params]?u32 = @splat(null),

    local_count: u32 = 0,
    local_ids: []LocalId = &.{},
    local_is_ptr: []bool = &.{},
    local_is_raw_ptr: []bool = &.{},
    ret_locals: []u32 = &.{},
    /// Destination dense locals written by TRMC `ptr_store(dest, val)`.
    ptr_store_dests: []u32 = &.{},

    base_escape: []EscapeState = &.{},
    /// Local heap/incompatible taint (excludes explicit RC statements and own params).
    base_taint_no_params: []bool = &.{},
    /// Explicit RC statement operand taint (propagated into `body_taint` / `param_heap_tainted`,
    /// but NOT into `local_taint` for a procedure's own pure-promoted components).
    base_rc_touched: []bool = &.{},
    base_non_param_heap_source: []bool = &.{},

    fwd_flow: CsrGraph = .{},
    rev_flow: CsrGraph = .{},
    undir_flow: CsrGraph = .{},

    loops: []LoopInfo = &.{},
    allocs: []RawAllocSite = &.{},
    calls: []DirectCallRecord = &.{},
    call_arg_dense: []u32 = &.{},
    rc_stmts: []RcStmtRecord = &.{},

    fn deinit(self: *ProcGraph, allocator: Allocator) void {
        allocator.free(self.local_ids);
        allocator.free(self.local_is_ptr);
        allocator.free(self.local_is_raw_ptr);
        allocator.free(self.ret_locals);
        allocator.free(self.ptr_store_dests);
        allocator.free(self.base_escape);
        allocator.free(self.base_taint_no_params);
        allocator.free(self.base_rc_touched);
        allocator.free(self.base_non_param_heap_source);
        self.fwd_flow.deinit(allocator);
        self.rev_flow.deinit(allocator);
        self.undir_flow.deinit(allocator);
        for (self.loops) |lp| allocator.free(lp.live_at_boundary);
        allocator.free(self.loops);
        allocator.free(self.allocs);
        allocator.free(self.calls);
        allocator.free(self.call_arg_dense);
        allocator.free(self.rc_stmts);
        self.* = .{ .proc_id = self.proc_id };
    }
};

fn computeTarjanSccs(
    allocator: Allocator,
    n: usize,
    fwd: *const CsrGraph,
    scc_id: []u32,
) Allocator.Error![]u32 {
    const disc = try allocator.alloc(u32, n);
    defer allocator.free(disc);
    const low = try allocator.alloc(u32, n);
    defer allocator.free(low);
    const on_stack = try allocator.alloc(bool, n);
    defer allocator.free(on_stack);
    @memset(disc, 0);
    @memset(low, 0);
    @memset(on_stack, false);
    @memset(scc_id, 0);

    var tarjan_stack = std.ArrayList(u32).empty;
    defer tarjan_stack.deinit(allocator);
    var scc_sizes = std.ArrayList(u32).empty;
    errdefer scc_sizes.deinit(allocator);

    const Frame = struct { v: u32, edge_idx: u32 };
    var call_stack = std.ArrayList(Frame).empty;
    defer call_stack.deinit(allocator);

    var timer: u32 = 0;
    for (0..n) |root| {
        if (disc[root] != 0) continue;
        timer += 1;
        disc[root] = timer;
        low[root] = timer;
        on_stack[root] = true;
        try tarjan_stack.append(allocator, @intCast(root));
        try call_stack.append(allocator, .{ .v = @intCast(root), .edge_idx = fwd.offsets[root] });

        while (call_stack.items.len > 0) {
            const top = &call_stack.items[call_stack.items.len - 1];
            const v = top.v;
            const end = fwd.offsets[v + 1];
            if (top.edge_idx < end) {
                const w = fwd.targets[top.edge_idx];
                top.edge_idx += 1;
                if (disc[w] == 0) {
                    timer += 1;
                    disc[w] = timer;
                    low[w] = timer;
                    on_stack[w] = true;
                    try tarjan_stack.append(allocator, w);
                    try call_stack.append(allocator, .{ .v = w, .edge_idx = fwd.offsets[w] });
                } else if (on_stack[w]) {
                    low[v] = @min(low[v], disc[w]);
                }
            } else {
                _ = call_stack.pop();
                if (call_stack.items.len > 0) {
                    const parent = call_stack.items[call_stack.items.len - 1].v;
                    low[parent] = @min(low[parent], low[v]);
                }
                if (low[v] == disc[v]) {
                    const sid: u32 = @intCast(scc_sizes.items.len);
                    var count: u32 = 0;
                    while (true) {
                        const w = tarjan_stack.pop().?;
                        on_stack[w] = false;
                        scc_id[w] = sid;
                        count += 1;
                        if (w == v) break;
                    }
                    try scc_sizes.append(allocator, count);
                }
            }
        }
    }

    return try scc_sizes.toOwnedSlice(allocator);
}

fn computeFlowLiveness(
    allocator: Allocator,
    store: *const LirStore,
    cfg_stmts: []const CFStmtId,
    cfg_fwd: *const CsrGraph,
    cfg_rev: *const CsrGraph,
    interner: *const DenseLocalInterner,
    words_per_set: usize,
) Allocator.Error![]u64 {
    const node_count = cfg_stmts.len;
    const total_words = node_count * words_per_set;

    const use_flat = try allocator.alloc(u64, total_words);
    defer allocator.free(use_flat);
    const def_flat = try allocator.alloc(u64, total_words);
    defer allocator.free(def_flat);
    const live_in = try allocator.alloc(u64, total_words);
    errdefer allocator.free(live_in);

    @memset(use_flat, 0);
    @memset(def_flat, 0);
    @memset(live_in, 0);

    const BitSetter = struct {
        interner: *const DenseLocalInterner,
        slice: []u64,
        fn mark(self: @This(), local: LocalId) void {
            if (self.interner.get(local)) |d| {
                self.slice[d / 64] |= (@as(u64, 1) << @intCast(d % 64));
            }
        }
    };

    for (cfg_stmts, 0..) |stmt_id, ni| {
        const stmt = store.getCFStmt(stmt_id);
        const base_off = ni * words_per_set;
        BodyClone.forEachStmtRead(store, stmt, BitSetter{ .interner = interner, .slice = use_flat[base_off .. base_off + words_per_set] }, BitSetter.mark);
        BodyClone.forEachStmtDef(store, stmt, BitSetter{ .interner = interner, .slice = def_flat[base_off .. base_off + words_per_set] }, BitSetter.mark);
    }

    const in_queue = try allocator.alloc(bool, node_count);
    defer allocator.free(in_queue);
    var work = std.ArrayList(u32).empty;
    defer work.deinit(allocator);
    try work.ensureTotalCapacity(allocator, node_count);

    var i: usize = node_count;
    while (i > 0) {
        i -= 1;
        in_queue[i] = true;
        work.appendAssumeCapacity(@intCast(i));
    }

    while (work.pop()) |n| {
        in_queue[n] = false;
        const base_off = @as(usize, n) * words_per_set;
        var changed = false;

        for (0..words_per_set) |w| {
            var out_w: u64 = 0;
            for (cfg_fwd.neighbors(n)) |succ| {
                out_w |= live_in[@as(usize, succ) * words_per_set + w];
            }
            const new_in = use_flat[base_off + w] | (out_w & ~def_flat[base_off + w]);
            if (new_in != live_in[base_off + w]) {
                live_in[base_off + w] = new_in;
                changed = true;
            }
        }

        if (changed) {
            for (cfg_rev.neighbors(n)) |pred| {
                if (!in_queue[pred]) {
                    in_queue[pred] = true;
                    try work.append(allocator, pred);
                }
            }
        }
    }

    return live_in;
}

fn buildProcGraph(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    ptr_cache: *PtrLayoutCache,
    proc_id: LirProcSpecId,
) Allocator.Error!ProcGraph {
    var graph: ProcGraph = .{ .proc_id = proc_id };
    errdefer graph.deinit(allocator);

    const spec = store.getProcSpec(proc_id);
    const proc_args = store.getLocalSpan(spec.args);
    graph.param_count = @intCast(proc_args.len);
    if (!procHasAnalyzableHeader(store, proc_id, spec)) return graph;
    const entry_stmt = spec.body.get().?;

    // Pass 1: Structurally index every join point reachable from `entry_stmt`.
    var join_body_by_id = collections.DenseMap(JoinPointId, CFStmtId).init(allocator);
    defer join_body_by_id.deinit();
    {
        var seen = collections.DenseMap(CFStmtId, void).init(allocator);
        defer seen.deinit();
        var stack = std.ArrayList(CFStmtId).empty;
        defer stack.deinit(allocator);
        try seen.put(entry_stmt, {});
        try stack.append(allocator, entry_stmt);

        const PushCtx = struct {
            seen: *collections.DenseMap(CFStmtId, void),
            stack: *std.ArrayList(CFStmtId),
            allocator: Allocator,
            err: ?Allocator.Error = null,
            fn visit(self: *@This(), succ: CFStmtId) void {
                if (self.err != null) return;
                const gop = self.seen.getOrPut(succ) catch |e| {
                    self.err = e;
                    return;
                };
                if (!gop.found_existing) {
                    self.stack.append(self.allocator, succ) catch |e| {
                        self.err = e;
                    };
                }
            }
        };

        while (stack.pop()) |stmt_id| {
            const stmt_ptr = store.getCFStmtImmediate(stmt_id);
            if (stmt_ptr.* == .join) {
                try join_body_by_id.put(stmt_ptr.join.id, stmt_ptr.join.body);
            }
            var ctx: PushCtx = .{ .seen = &seen, .stack = &stack, .allocator = allocator };
            BodyClone.forEachSuccessor(
                store,
                stmt_ptr,
                .{ .switch_edges = .arms_only, .join_body = true },
                &ctx,
                PushCtx.visit,
            );
            if (ctx.err) |e| return e;
        }
    }

    // Pass 2: Build the exact execution flow CFG via `BodyClone.forEachFlowSuccessor`
    // plus `jump -> join.body`.
    var cfg_stmts = std.ArrayList(CFStmtId).empty;
    defer cfg_stmts.deinit(allocator);
    var stmt_to_node = collections.DenseMap(CFStmtId, u32).init(allocator);
    defer stmt_to_node.deinit();
    var cfg_edges = std.ArrayList(FlowEdgeDense).empty;
    defer cfg_edges.deinit(allocator);
    var cfg_rev_edges = std.ArrayList(FlowEdgeDense).empty;
    defer cfg_rev_edges.deinit(allocator);
    var has_unsuitable = false;

    {
        try stmt_to_node.put(entry_stmt, 0);
        try cfg_stmts.append(allocator, entry_stmt);

        const FlowCtx = struct {
            src_node: u32,
            stmt_to_node: *collections.DenseMap(CFStmtId, u32),
            cfg_stmts: *std.ArrayList(CFStmtId),
            cfg_edges: *std.ArrayList(FlowEdgeDense),
            cfg_rev_edges: *std.ArrayList(FlowEdgeDense),
            allocator: Allocator,

            fn addEdge(self: *@This(), target_stmt: CFStmtId) Allocator.Error!void {
                const gop = try self.stmt_to_node.getOrPut(target_stmt);
                if (!gop.found_existing) {
                    const idx: u32 = @intCast(self.cfg_stmts.items.len);
                    gop.value_ptr.* = idx;
                    try self.cfg_stmts.append(self.allocator, target_stmt);
                }
                const dst_node = gop.value_ptr.*;
                try self.cfg_edges.append(self.allocator, .{ .src = self.src_node, .dst = dst_node });
                try self.cfg_rev_edges.append(self.allocator, .{ .src = dst_node, .dst = self.src_node });
            }
        };

        var qi: usize = 0;
        while (qi < cfg_stmts.items.len) : (qi += 1) {
            const stmt_id = cfg_stmts.items[qi];
            const stmt = store.getCFStmt(stmt_id);
            if (stmt == .dyn or stmt == .arena_enter or stmt == .arena_exit) {
                has_unsuitable = true;
                break;
            }
            var ctx: FlowCtx = .{
                .src_node = @intCast(qi),
                .stmt_to_node = &stmt_to_node,
                .cfg_stmts = &cfg_stmts,
                .cfg_edges = &cfg_edges,
                .cfg_rev_edges = &cfg_rev_edges,
                .allocator = allocator,
            };
            try BodyClone.forEachFlowSuccessor(store, stmt, &ctx, FlowCtx.addEdge);
            if (stmt == .jump) {
                const target_body = join_body_by_id.get(stmt.jump.target).?;
                try ctx.addEdge(target_body);
            }
        }
    }

    if (has_unsuitable) return graph;
    graph.is_analyzable = true;

    const node_count = cfg_stmts.items.len;
    var cfg_fwd = try buildCsr(allocator, node_count, cfg_edges.items);
    defer cfg_fwd.deinit(allocator);
    var cfg_rev = try buildCsr(allocator, node_count, cfg_rev_edges.items);
    defer cfg_rev.deinit(allocator);

    // Pass 3: Tarjan SCC + natural loop identification.
    const scc_id = try allocator.alloc(u32, node_count);
    defer allocator.free(scc_id);
    const scc_size = try computeTarjanSccs(allocator, node_count, &cfg_fwd, scc_id);
    defer allocator.free(scc_size);

    const CandidateHeader = struct {
        join_id: JoinPointId,
        header_node: u32,
        scc: u32,
    };
    var headers = std.ArrayList(CandidateHeader).empty;
    defer headers.deinit(allocator);
    {
        var jit = join_body_by_id.iterator();
        while (jit.next()) |entry| {
            const body_stmt = entry.value_ptr.*;
            const h_node = stmt_to_node.get(body_stmt) orelse continue;
            const s = scc_id[h_node];
            var is_cyclic = scc_size[s] > 1;
            if (!is_cyclic) {
                for (cfg_fwd.neighbors(h_node)) |succ| {
                    if (succ == h_node) {
                        is_cyclic = true;
                        break;
                    }
                }
            }
            if (is_cyclic) {
                try headers.append(allocator, .{
                    .join_id = entry.key_ptr.*,
                    .header_node = h_node,
                    .scc = s,
                });
            }
        }
        std.mem.sort(CandidateHeader, headers.items, {}, struct {
            fn lt(_: void, a: CandidateHeader, b: CandidateHeader) bool {
                return @backingInt(a.join_id) < @backingInt(b.join_id);
            }
        }.lt);
    }

    // Intern all referenced locals into dense indices `0..local_count - 1`.
    var interner = DenseLocalInterner.init(allocator);
    defer interner.deinit();

    for (0..proc_args.len) |pi| {
        const lid = GuardedList.at(proc_args, pi);
        const d = try interner.intern(store, layouts, ptr_cache, lid);
        if (pi < max_tracked_params) graph.param_dense[pi] = d;
    }

    const InternCtx = struct {
        interner: *DenseLocalInterner,
        store: *const LirStore,
        layouts: *const layout_mod.Store,
        ptr_cache: *PtrLayoutCache,
        fn note(self: *@This(), local: LocalId) Allocator.Error!void {
            _ = try self.interner.intern(self.store, self.layouts, self.ptr_cache, local);
        }
    };
    var ictx: InternCtx = .{ .interner = &interner, .store = store, .layouts = layouts, .ptr_cache = ptr_cache };
    for (cfg_stmts.items) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        try BodyClone.tryForEachStmtRead(store, stmt, &ictx, InternCtx.note);
        try BodyClone.tryForEachStmtDef(store, stmt, &ictx, InternCtx.note);
    }

    const local_count = interner.is_ptr.items.len;
    graph.local_count = @intCast(local_count);
    graph.local_ids = try allocator.dupe(LocalId, interner.ids.items);
    graph.local_is_ptr = try allocator.dupe(bool, interner.is_ptr.items);

    const node_in_cycle = try allocator.alloc(bool, node_count);
    defer allocator.free(node_in_cycle);
    for (0..node_count) |n| {
        var cyclic = scc_size[scc_id[n]] > 1;
        if (!cyclic) {
            for (cfg_fwd.neighbors(@intCast(n))) |succ| {
                if (succ == n) {
                    cyclic = true;
                    break;
                }
            }
        }
        node_in_cycle[n] = cyclic;
    }

    const node_innermost_loop = try allocator.alloc(?u32, node_count);
    defer allocator.free(node_innermost_loop);
    @memset(node_innermost_loop, null);

    const words_per_set: usize = (local_count + 63) / 64;
    var live_in_flat: []u64 = &.{};
    defer allocator.free(live_in_flat);
    if (headers.items.len > 0 and words_per_set > 0) {
        live_in_flat = try computeFlowLiveness(
            allocator,
            store,
            cfg_stmts.items,
            &cfg_fwd,
            &cfg_rev,
            &interner,
            words_per_set,
        );
    }

    if (headers.items.len > 0) {
        var loops = std.ArrayList(LoopInfo).empty;
        errdefer {
            for (loops.items) |lp| allocator.free(lp.live_at_boundary);
            loops.deinit(allocator);
        }
        var loop_members = std.ArrayList([]bool).empty;
        defer {
            for (loop_members.items) |m| allocator.free(m);
            loop_members.deinit(allocator);
        }

        const edge_is_back = try allocator.alloc(bool, cfg_edges.items.len);
        defer allocator.free(edge_is_back);
        @memset(edge_is_back, false);

        const reach_avoiding = try allocator.alloc(bool, node_count);
        defer allocator.free(reach_avoiding);
        const in_this_loop = try allocator.alloc(bool, node_count);
        defer allocator.free(in_this_loop);
        var rstack = std.ArrayList(u32).empty;
        defer rstack.deinit(allocator);

        // Count how many candidate headers map to each CFG node; any shared header node
        // is rejected as non-natural.
        const hdr_counts = try allocator.alloc(u32, node_count);
        defer allocator.free(hdr_counts);
        @memset(hdr_counts, 0);
        for (headers.items) |hdr| hdr_counts[hdr.header_node] += 1;

        for (headers.items) |hdr| {
            const h = hdr.header_node;
            @memset(reach_avoiding, false);
            rstack.clearRetainingCapacity();
            if (h != 0) {
                reach_avoiding[0] = true;
                try rstack.append(allocator, 0);
            }
            while (rstack.pop()) |u| {
                for (cfg_fwd.neighbors(u)) |succ| {
                    if (succ == h or reach_avoiding[succ]) continue;
                    reach_avoiding[succ] = true;
                    try rstack.append(allocator, succ);
                }
            }

            @memset(in_this_loop, false);
            in_this_loop[h] = true;
            var has_backedge = false;
            for (cfg_edges.items, 0..) |e, ei| {
                if (e.dst != h or reach_avoiding[e.src]) continue;
                edge_is_back[ei] = true;
                has_backedge = true;
                if (!in_this_loop[e.src]) {
                    in_this_loop[e.src] = true;
                    try rstack.append(allocator, e.src);
                }
            }
            if (!has_backedge) continue;

            while (rstack.pop()) |u| {
                for (cfg_rev.neighbors(u)) |pred| {
                    if (!in_this_loop[pred] and !reach_avoiding[pred]) {
                        in_this_loop[pred] = true;
                        try rstack.append(allocator, pred);
                    }
                }
            }

            // A natural loop must have its header distinct from node 0 and unshared,
            // and all its incoming edges from outside must land exclusively at `h`.
            var is_natural = (h != 0) and (hdr_counts[h] == 1);
            var member_count: u32 = 0;
            for (0..node_count) |ni| {
                if (!in_this_loop[ni]) continue;
                member_count += 1;
                if (ni != h) {
                    for (cfg_rev.neighbors(@intCast(ni))) |pred| {
                        if (!in_this_loop[pred]) {
                            is_natural = false;
                            break;
                        }
                    }
                }
            }

            const boundary_live = try allocator.alloc(u64, words_per_set);
            errdefer allocator.free(boundary_live);
            @memset(boundary_live, 0);

            if (words_per_set > 0) {
                const h_off = @as(usize, h) * words_per_set;
                for (0..words_per_set) |w| {
                    boundary_live[w] |= live_in_flat[h_off + w];
                }
                for (0..node_count) |ni| {
                    if (!in_this_loop[ni]) continue;
                    for (cfg_fwd.neighbors(@intCast(ni))) |succ| {
                        if (!in_this_loop[succ]) {
                            const s_off = @as(usize, succ) * words_per_set;
                            for (0..words_per_set) |w| {
                                boundary_live[w] |= live_in_flat[s_off + w];
                            }
                        }
                    }
                }
            }

            const loop_idx: u32 = @intCast(loops.items.len);
            try loop_members.ensureUnusedCapacity(allocator, 1);
            try loops.ensureUnusedCapacity(allocator, 1);
            const members_copy = try allocator.dupe(bool, in_this_loop);
            loop_members.appendAssumeCapacity(members_copy);
            loops.appendAssumeCapacity(.{
                .join_id = hdr.join_id,
                .header_node = h,
                .is_natural = is_natural,
                .member_count = member_count,
                .live_at_boundary = boundary_live,
            });

            for (0..node_count) |ni| {
                if (!in_this_loop[ni]) continue;
                if (node_innermost_loop[ni]) |prev_li| {
                    if (member_count < loops.items[prev_li].member_count) {
                        node_innermost_loop[ni] = loop_idx;
                    }
                } else {
                    node_innermost_loop[ni] = loop_idx;
                }
            }
        }

        // Reject irreducible SCCs: remove all dominating backedges and verify remaining
        // graph is acyclic within every loop's SCC.
        var non_back_edges = std.ArrayList(FlowEdgeDense).empty;
        defer non_back_edges.deinit(allocator);
        for (cfg_edges.items, 0..) |e, ei| {
            if (!edge_is_back[ei]) try non_back_edges.append(allocator, e);
        }
        var non_back_fwd = try buildCsr(allocator, node_count, non_back_edges.items);
        defer non_back_fwd.deinit(allocator);
        const nb_scc = try allocator.alloc(u32, node_count);
        defer allocator.free(nb_scc);
        const nb_size = try computeTarjanSccs(allocator, node_count, &non_back_fwd, nb_scc);
        defer allocator.free(nb_size);

        const scc_has_irreducible = try allocator.alloc(bool, scc_size.len);
        defer allocator.free(scc_has_irreducible);
        @memset(scc_has_irreducible, false);
        for (0..node_count) |ni| {
            var cyc = nb_size[nb_scc[ni]] > 1;
            if (!cyc) {
                for (non_back_fwd.neighbors(@intCast(ni))) |succ| {
                    if (succ == ni) {
                        cyc = true;
                        break;
                    }
                }
            }
            if (cyc) scc_has_irreducible[scc_id[ni]] = true;
        }
        for (loops.items) |*lp| {
            if (scc_has_irreducible[scc_id[lp.header_node]]) {
                lp.is_natural = false;
            }
        }
        // Compute immediate enclosing natural loop (`parent_loop`) for each loop.
        for (loops.items, 0..) |*lp, li| {
            var best_parent: ?u32 = null;
            var best_size: u32 = std.math.maxInt(u32);
            for (loops.items, 0..) |outer, lj| {
                if (li == lj) continue;
                if (!loop_members.items[lj][lp.header_node]) continue;
                if (outer.member_count > lp.member_count and outer.member_count < best_size) {
                    best_size = outer.member_count;
                    best_parent = @intCast(lj);
                }
            }
            lp.parent_loop = best_parent;
        }

        graph.loops = try loops.toOwnedSlice(allocator);
    }

    // Pass 4: Build value-flow edges and seed base escape, taint, heap sources, RC touches,
    // allocations, and direct calls.
    graph.local_is_raw_ptr = try allocator.alloc(bool, local_count);
    for (graph.local_ids, 0..) |lid, d| {
        graph.local_is_raw_ptr[d] = layouts.getLayout(store.getLocal(lid).layout_idx).tag == .ptr;
    }
    graph.base_escape = try allocator.alloc(EscapeState, local_count);
    graph.base_taint_no_params = try allocator.alloc(bool, local_count);
    graph.base_rc_touched = try allocator.alloc(bool, local_count);
    graph.base_non_param_heap_source = try allocator.alloc(bool, local_count);
    @memset(graph.base_escape, EscapeState.none);
    @memset(graph.base_taint_no_params, false);
    @memset(graph.base_rc_touched, false);
    @memset(graph.base_non_param_heap_source, false);

    // Raw `.ptr` parameters are never produced by user Roc code; taint them defensively.
    for (0..@min(@as(usize, graph.param_count), max_tracked_params)) |pi| {
        if (graph.param_dense[pi]) |pd| {
            if (graph.local_is_raw_ptr[pd]) {
                graph.base_escape[pd] = EscapeState.external;
                graph.base_taint_no_params[pd] = true;
                graph.base_non_param_heap_source[pd] = true;
            }
        }
    }

    var fwd_flow_edges = std.ArrayList(FlowEdgeDense).empty;
    defer fwd_flow_edges.deinit(allocator);
    var rev_flow_edges = std.ArrayList(FlowEdgeDense).empty;
    defer rev_flow_edges.deinit(allocator);
    var undir_flow_edges = std.ArrayList(FlowEdgeDense).empty;
    defer undir_flow_edges.deinit(allocator);
    var ret_locals_list = std.ArrayList(u32).empty;
    defer ret_locals_list.deinit(allocator);
    var ptr_store_dests_list = std.ArrayList(u32).empty;
    defer ptr_store_dests_list.deinit(allocator);
    var allocs_list = std.ArrayList(RawAllocSite).empty;
    defer allocs_list.deinit(allocator);
    var calls_list = std.ArrayList(DirectCallRecord).empty;
    defer calls_list.deinit(allocator);
    var call_args_dense_list = std.ArrayList(u32).empty;
    defer call_args_dense_list.deinit(allocator);
    var rc_stmts_list = std.ArrayList(RcStmtRecord).empty;
    defer rc_stmts_list.deinit(allocator);

    const EdgeAdder = struct {
        is_ptr: []const bool,
        fwd: *std.ArrayList(FlowEdgeDense),
        rev: *std.ArrayList(FlowEdgeDense),
        undir: *std.ArrayList(FlowEdgeDense),
        allocator: Allocator,

        fn add(self: *@This(), src: u32, dst: u32) Allocator.Error!void {
            if (!self.is_ptr[src] or !self.is_ptr[dst]) return;
            try self.fwd.append(self.allocator, .{ .src = src, .dst = dst });
            try self.rev.append(self.allocator, .{ .src = dst, .dst = src });
            try self.undir.append(self.allocator, .{ .src = src, .dst = dst });
            try self.undir.append(self.allocator, .{ .src = dst, .dst = src });
        }

        fn addBidir(self: *@This(), a: u32, b: u32) Allocator.Error!void {
            try self.add(a, b);
            try self.add(b, a);
        }
    };
    var adder: EdgeAdder = .{
        .is_ptr = graph.local_is_ptr,
        .fwd = &fwd_flow_edges,
        .rev = &rev_flow_edges,
        .undir = &undir_flow_edges,
        .allocator = allocator,
    };
    const taintRawPtr = struct {
        fn f(g: *ProcGraph, d: u32) void {
            if (g.local_is_raw_ptr[d]) {
                g.base_escape[d] = g.base_escape[d].join(EscapeState.external);
                g.base_taint_no_params[d] = true;
                g.base_non_param_heap_source[d] = true;
            }
        }
    }.f;

    for (cfg_stmts.items, 0..) |stmt_id, ni| {
        const stmt = store.getCFStmt(stmt_id);
        const in_cycle = node_in_cycle[ni];
        const enclosing_loop = node_innermost_loop[ni];

        switch (stmt) {
            .assign_ref => |s| {
                const src = interner.get(s.op.source).?;
                const dst = interner.get(s.target).?;
                if (s.op.kind == .local and (graph.local_is_raw_ptr[src] or graph.local_is_raw_ptr[dst])) {
                    try adder.addBidir(src, dst);
                } else {
                    try adder.add(src, dst);
                    taintRawPtr(&graph, src);
                    taintRawPtr(&graph, dst);
                }
            },
            .set_local => |s| {
                const src = interner.get(s.value).?;
                const dst = interner.get(s.target).?;
                if (graph.local_is_raw_ptr[src] or graph.local_is_raw_ptr[dst]) {
                    try adder.addBidir(src, dst);
                } else {
                    try adder.add(src, dst);
                }
            },
            .assign_struct => |s| {
                const dst = interner.get(s.target).?;
                taintRawPtr(&graph, dst);
                const fields = store.getLocalSpan(s.fields);
                for (0..fields.len) |fi| {
                    const src = interner.get(GuardedList.at(fields, fi)).?;
                    try adder.add(src, dst);
                    taintRawPtr(&graph, src);
                }
            },
            .assign_tag => |s| {
                const dst = interner.get(s.target).?;
                taintRawPtr(&graph, dst);
                if (s.payload) |payload| {
                    const src = interner.get(payload).?;
                    try adder.add(src, dst);
                    taintRawPtr(&graph, src);
                }
            },
            .assign_list => |s| {
                const dst = interner.get(s.target).?;
                taintRawPtr(&graph, dst);
                const elems = store.getLocalSpan(s.elems);
                for (0..elems.len) |ei| {
                    const src = interner.get(GuardedList.at(elems, ei)).?;
                    try adder.add(src, dst);
                    taintRawPtr(&graph, src);
                }
                const kind = classifyAllocStmt(store, layouts, stmt);
                if (kind != .none) {
                    try allocs_list.append(allocator, .{
                        .stmt = stmt_id,
                        .target_local = s.target,
                        .target_dense = dst,
                        .kind = kind,
                        .in_cycle = in_cycle,
                        .enclosing_loop = enclosing_loop,
                    });
                } else if (graph.local_is_ptr[dst]) {
                    graph.base_taint_no_params[dst] = true;
                    graph.base_non_param_heap_source[dst] = true;
                }
            },
            .assign_literal => |s| {
                const dst = interner.get(s.target).?;
                taintRawPtr(&graph, dst);
                // Frozen `.static_data`, `.str_literal`, and `.bytes_literal` values
                // are immortal (rc=0 or inline small string, zero heap allocation)
                // and safely coexist with promoted arena/stack values.
                if (graph.local_is_ptr[dst] and s.value != .static_data and s.value != .str_literal and s.value != .bytes_literal) {
                    graph.base_taint_no_params[dst] = true;
                    graph.base_non_param_heap_source[dst] = true;
                }
            },
            .store_struct => |s| {
                const dest = interner.get(s.dest).?;
                if (graph.local_is_ptr[dest]) {
                    graph.base_escape[dest] = graph.base_escape[dest].join(EscapeState.external);
                    graph.base_taint_no_params[dest] = true;
                }
                const fields = store.getLocalSpan(s.fields);
                for (0..fields.len) |fi| {
                    const fld = interner.get(GuardedList.at(fields, fi)).?;
                    if (graph.local_is_ptr[fld]) {
                        graph.base_escape[fld] = graph.base_escape[fld].join(EscapeState.external);
                        graph.base_taint_no_params[fld] = true;
                    }
                }
            },
            .store_tag => |s| {
                const dest = interner.get(s.dest).?;
                if (graph.local_is_ptr[dest]) {
                    graph.base_escape[dest] = graph.base_escape[dest].join(EscapeState.external);
                    graph.base_taint_no_params[dest] = true;
                }
                if (s.payload) |payload| {
                    const p = interner.get(payload).?;
                    if (graph.local_is_ptr[p]) {
                        graph.base_escape[p] = graph.base_escape[p].join(EscapeState.external);
                        graph.base_taint_no_params[p] = true;
                    }
                }
            },
            .assign_low_level => |s| {
                const rc = store.stmtRow(s.rc_effect);
                const args = store.getLocalSpan(s.args);
                const dst = interner.get(s.target).?;
                const alloc_kind = classifyAllocStmt(store, layouts, stmt);
                const arena_compat = isPostArcArenaCompatibleLowLevel(s.op, rc);

                if (alloc_kind != .none) {
                    try allocs_list.append(allocator, .{
                        .stmt = stmt_id,
                        .target_local = s.target,
                        .target_dense = dst,
                        .kind = alloc_kind,
                        .in_cycle = in_cycle,
                        .enclosing_loop = enclosing_loop,
                    });
                } else if (graph.local_is_ptr[dst] and (s.op == .box_box or s.op == .box_alloc_zeroed or s.op == .list_with_capacity or s.op == .list_reserve or s.op == .list_reserve_for_append or s.op == .list_concat or s.op == .str_with_capacity or s.op == .str_concat or s.op == .str_append or s.op == .str_reserve)) {
                    graph.base_taint_no_params[dst] = true;
                    graph.base_non_param_heap_source[dst] = true;
                }

                if (s.op == .ptr_alloca) {
                    // Stack-local TRMC cell: zero heap allocation, zero refcount.
                    if (!graph.local_is_raw_ptr[dst] and graph.local_is_ptr[dst]) {
                        graph.base_taint_no_params[dst] = true;
                        graph.base_non_param_heap_source[dst] = true;
                    }
                } else if (s.op == .ptr_cast) {
                    if (args.len == 1) {
                        const a0 = interner.get(GuardedList.at(args, 0)).?;
                        if (graph.local_is_ptr[a0] and graph.local_is_ptr[dst]) {
                            try adder.addBidir(a0, dst);
                        } else {
                            // Pointer-to-int escape or int-to-pointer forge: taint whichever side carries a pointer.
                            if (graph.local_is_ptr[a0]) {
                                graph.base_escape[a0] = graph.base_escape[a0].join(EscapeState.external);
                                graph.base_taint_no_params[a0] = true;
                            }
                            if (graph.local_is_ptr[dst]) {
                                graph.base_escape[dst] = graph.base_escape[dst].join(EscapeState.external);
                                graph.base_taint_no_params[dst] = true;
                                graph.base_non_param_heap_source[dst] = true;
                            }
                        }
                    } else {
                        for (0..args.len) |ai| {
                            const a = interner.get(GuardedList.at(args, ai)).?;
                            if (graph.local_is_ptr[a]) {
                                graph.base_escape[a] = graph.base_escape[a].join(EscapeState.external);
                                graph.base_taint_no_params[a] = true;
                            }
                        }
                        if (graph.local_is_ptr[dst]) {
                            graph.base_taint_no_params[dst] = true;
                            graph.base_non_param_heap_source[dst] = true;
                        }
                    }
                } else if (s.op == .ptr_store) {
                    if (graph.local_is_ptr[dst]) {
                        graph.base_escape[dst] = graph.base_escape[dst].join(EscapeState.external);
                        graph.base_taint_no_params[dst] = true;
                        graph.base_non_param_heap_source[dst] = true;
                    }
                    if (args.len >= 2) {
                        const p_dest = interner.get(GuardedList.at(args, 0)).?;
                        const p_val = interner.get(GuardedList.at(args, 1)).?;
                        try adder.add(p_val, p_dest);
                        try ptr_store_dests_list.append(allocator, p_dest);
                        taintRawPtr(&graph, p_val);
                        if (!graph.local_is_raw_ptr[p_dest]) {
                            if (graph.local_is_ptr[p_dest]) {
                                graph.base_escape[p_dest] = graph.base_escape[p_dest].join(EscapeState.external);
                                graph.base_taint_no_params[p_dest] = true;
                            }
                            if (graph.local_is_ptr[p_val]) {
                                graph.base_escape[p_val] = graph.base_escape[p_val].join(EscapeState.external);
                                graph.base_taint_no_params[p_val] = true;
                            }
                        }
                    } else {
                        for (0..args.len) |ai| {
                            const a = interner.get(GuardedList.at(args, ai)).?;
                            if (graph.local_is_ptr[a]) {
                                graph.base_escape[a] = graph.base_escape[a].join(EscapeState.external);
                                graph.base_taint_no_params[a] = true;
                            }
                        }
                    }
                } else if (s.op == .ptr_load) {
                    if (args.len >= 1) {
                        const p_src = interner.get(GuardedList.at(args, 0)).?;
                        try adder.add(p_src, dst);
                        taintRawPtr(&graph, dst);
                        if (!graph.local_is_raw_ptr[p_src]) {
                            if (graph.local_is_ptr[p_src]) graph.base_taint_no_params[p_src] = true;
                            if (graph.local_is_ptr[dst]) {
                                graph.base_taint_no_params[dst] = true;
                                graph.base_non_param_heap_source[dst] = true;
                            }
                        }
                    } else if (graph.local_is_ptr[dst]) {
                        graph.base_taint_no_params[dst] = true;
                        graph.base_non_param_heap_source[dst] = true;
                    }
                } else {
                    const flow_mask = rc.retain_args | rc.result_aliases_consumed_args | rc.result_borrows_args | rc.result_shares_args;
                    taintRawPtr(&graph, dst);
                    for (0..args.len) |ai| {
                        const a = interner.get(GuardedList.at(args, ai)).?;
                        taintRawPtr(&graph, a);
                        if (!graph.local_is_ptr[a]) continue;
                        if (ai >= 64) {
                            graph.base_escape[a] = graph.base_escape[a].join(EscapeState.external);
                            graph.base_taint_no_params[a] = true;
                            continue;
                        }
                        const bit = @as(u64, 1) << @intCast(ai);
                        if (graph.local_is_ptr[dst] or (flow_mask & bit) != 0) {
                            try adder.add(a, dst);
                        }
                        if (!arena_compat) {
                            graph.base_taint_no_params[a] = true;
                        }
                    }
                    if (!arena_compat and graph.local_is_ptr[dst]) {
                        graph.base_taint_no_params[dst] = true;
                        if (alloc_kind == .none and rc.may_allocate) {
                            graph.base_non_param_heap_source[dst] = true;
                        }
                    }
                }
            },
            .assign_call => |s| {
                const dst = interner.get(s.target).?;
                taintRawPtr(&graph, dst);
                const ordinary = isDirectCallOrdinary(store, s);
                const args = store.getLocalSpan(s.args);
                const arg_start: u32 = @intCast(call_args_dense_list.items.len);
                for (0..args.len) |ai| {
                    const ad = interner.get(GuardedList.at(args, ai)).?;
                    taintRawPtr(&graph, ad);
                    try call_args_dense_list.append(allocator, ad);
                }
                try calls_list.append(allocator, .{
                    .stmt = stmt_id,
                    .target_local = s.target,
                    .target_dense = dst,
                    .callee = s.proc,
                    .arg_start = arg_start,
                    .arg_len = @intCast(args.len),
                    .is_ordinary = ordinary,
                    .in_cycle = in_cycle,
                    .enclosing_loop = enclosing_loop,
                });
                if (!ordinary) {
                    for (call_args_dense_list.items[arg_start .. arg_start + args.len]) |ad| {
                        if (graph.local_is_ptr[ad]) {
                            graph.base_escape[ad] = graph.base_escape[ad].join(EscapeState.external);
                            graph.base_taint_no_params[ad] = true;
                        }
                    }
                    if (graph.local_is_ptr[dst]) {
                        graph.base_taint_no_params[dst] = true;
                        graph.base_non_param_heap_source[dst] = true;
                    }
                }
            },
            .assign_call_erased => |s| {
                const data = store.stmtRow(s.data);
                const closure = interner.get(data.closure).?;
                if (graph.local_is_ptr[closure]) {
                    graph.base_escape[closure] = graph.base_escape[closure].join(EscapeState.external);
                    graph.base_taint_no_params[closure] = true;
                }
                if (data.reuse_source.get()) |rs| {
                    const rd = interner.get(rs).?;
                    if (graph.local_is_ptr[rd]) {
                        graph.base_escape[rd] = graph.base_escape[rd].join(EscapeState.external);
                        graph.base_taint_no_params[rd] = true;
                    }
                }
                const args = store.getLocalSpan(data.args);
                for (0..args.len) |ai| {
                    const a = interner.get(GuardedList.at(args, ai)).?;
                    if (graph.local_is_ptr[a]) {
                        graph.base_escape[a] = graph.base_escape[a].join(EscapeState.external);
                        graph.base_taint_no_params[a] = true;
                    }
                }
                const dst = interner.get(s.target).?;
                if (graph.local_is_ptr[dst]) {
                    graph.base_taint_no_params[dst] = true;
                    graph.base_non_param_heap_source[dst] = true;
                }
            },
            .assign_packed_erased_fn => |s| {
                const data = store.stmtRow(s.data);
                const dst = interner.get(s.target).?;
                if (data.capture.get()) |cap| {
                    const c = interner.get(cap).?;
                    try adder.add(c, dst);
                    if (graph.local_is_ptr[c]) {
                        graph.base_escape[c] = graph.base_escape[c].join(EscapeState.external);
                        graph.base_taint_no_params[c] = true;
                    }
                }
                if (data.reuse.get()) |reuse| {
                    const r = interner.get(reuse).?;
                    if (graph.local_is_ptr[r]) {
                        graph.base_escape[r] = graph.base_escape[r].join(EscapeState.external);
                        graph.base_taint_no_params[r] = true;
                    }
                }
                if (graph.local_is_ptr[dst]) {
                    graph.base_taint_no_params[dst] = true;
                    graph.base_non_param_heap_source[dst] = true;
                }
            },
            .str_match => |s| {
                const src = interner.get(s.source).?;
                const data = store.stmtRow(s.data);
                const steps = store.getStrMatchSteps(data.steps);
                for (0..steps.len) |si| {
                    switch (GuardedList.at(steps, si).capture) {
                        .discard => {},
                        .view => |cap| {
                            const c = interner.get(cap).?;
                            try adder.add(src, c);
                        },
                    }
                }
            },
            .str_match_set => |s| {
                const src = interner.get(s.source).?;
                const arms = store.getStrMatchArms(s.arms);
                for (0..arms.len) |ai| {
                    const steps = store.getStrMatchSteps(GuardedList.at(arms, ai).steps);
                    for (0..steps.len) |si| {
                        switch (GuardedList.at(steps, si).capture) {
                            .discard => {},
                            .view => |cap| {
                                const c = interner.get(cap).?;
                                try adder.add(src, c);
                            },
                        }
                    }
                }
            },
            .jump => {},
            .ret => |s| {
                const v = interner.get(s.value).?;
                taintRawPtr(&graph, v);
                try ret_locals_list.append(allocator, v);
                if (graph.local_is_ptr[v]) {
                    graph.base_escape[v] = graph.base_escape[v].join(EscapeState.returns_only);
                }
            },
            .incref => |s| {
                const v = interner.get(s.value).?;
                if (graph.local_is_ptr[v]) {
                    graph.base_rc_touched[v] = true;
                    try rc_stmts_list.append(allocator, .{ .stmt = stmt_id, .value_dense = v });
                }
            },
            .decref => |s| {
                const v = interner.get(s.value).?;
                if (graph.local_is_ptr[v]) {
                    graph.base_rc_touched[v] = true;
                    try rc_stmts_list.append(allocator, .{ .stmt = stmt_id, .value_dense = v });
                }
            },
            .decref_if_initialized => |s| {
                const v = interner.get(s.value).?;
                if (graph.local_is_ptr[v]) {
                    graph.base_rc_touched[v] = true;
                    try rc_stmts_list.append(allocator, .{ .stmt = stmt_id, .value_dense = v });
                }
            },
            .free => |s| {
                const v = interner.get(s.value).?;
                if (graph.local_is_ptr[v]) {
                    graph.base_rc_touched[v] = true;
                    try rc_stmts_list.append(allocator, .{ .stmt = stmt_id, .value_dense = v });
                }
            },
            .debug => |s| {
                const m = interner.get(s.message).?;
                if (graph.local_is_ptr[m]) graph.base_taint_no_params[m] = true;
            },
            .expect_err => |s| {
                const m = interner.get(s.message).?;
                if (graph.local_is_ptr[m]) graph.base_taint_no_params[m] = true;
            },
            .crash => |s| {
                if (s.msg.localId()) |m| {
                    const md = interner.get(m).?;
                    if (graph.local_is_ptr[md]) graph.base_taint_no_params[md] = true;
                }
            },
            .init_uninitialized,
            .expect,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .switch_stmt,
            .switch_initialized_payload,
            .join,
            => {},
            .dyn, .arena_enter, .arena_exit => unreachable, // rejected above during flow-CFG walk
        }
    }

    graph.fwd_flow = try buildCsr(allocator, local_count, fwd_flow_edges.items);
    graph.rev_flow = try buildCsr(allocator, local_count, rev_flow_edges.items);
    graph.undir_flow = try buildCsr(allocator, local_count, undir_flow_edges.items);
    graph.ret_locals = try ret_locals_list.toOwnedSlice(allocator);
    graph.ptr_store_dests = try ptr_store_dests_list.toOwnedSlice(allocator);
    graph.call_arg_dense = try call_args_dense_list.toOwnedSlice(allocator);
    graph.calls = try calls_list.toOwnedSlice(allocator);
    graph.allocs = try allocs_list.toOwnedSlice(allocator);
    graph.rc_stmts = try rc_stmts_list.toOwnedSlice(allocator);

    // Precompute `escapes_enclosing_loop` over undirected components so NO alias in the
    // component of a loop-promoted allocation can be live across the loop's backedge or exit.
    if (graph.loops.len > 0 and local_count > 0) {
        const reaches_boundary = try allocator.alloc(bool, local_count);
        defer allocator.free(reaches_boundary);
        var q = std.ArrayList(u32).empty;
        defer q.deinit(allocator);

        for (graph.loops, 0..) |lp, li| {
            @memset(reaches_boundary, false);
            q.clearRetainingCapacity();
            for (0..local_count) |d| {
                if (!graph.local_is_ptr[d]) continue;
                if ((lp.live_at_boundary[d / 64] & (@as(u64, 1) << @intCast(d % 64))) != 0) {
                    reaches_boundary[d] = true;
                    try q.append(allocator, @intCast(d));
                }
            }
            while (q.pop()) |dst| {
                for (graph.undir_flow.neighbors(dst)) |src| {
                    if (graph.local_is_ptr[src] and !reaches_boundary[src]) {
                        reaches_boundary[src] = true;
                        try q.append(allocator, src);
                    }
                }
            }
            for (graph.allocs) |*a| {
                if (a.enclosing_loop) |ali| {
                    if (ali == li) {
                        a.escapes_enclosing_loop = !lp.is_natural or reaches_boundary[a.target_dense];
                    }
                }
            }
            for (graph.calls) |*c| {
                if (c.enclosing_loop) |cli| {
                    if (cli == li) {
                        c.escapes_enclosing_loop = !lp.is_natural or reaches_boundary[c.target_dense];
                    }
                }
            }
        }
    }

    for (graph.allocs) |*a| {
        if (a.in_cycle and a.enclosing_loop == null) a.escapes_enclosing_loop = true;
    }
    for (graph.calls) |*c| {
        if (c.in_cycle and c.enclosing_loop == null) c.escapes_enclosing_loop = true;
    }

    return graph;
}

fn propagateEscapeWithExtras(
    allocator: Allocator,
    graph: *const ProcGraph,
    escape: []EscapeState,
    extra_rev: *const CsrGraph,
) Allocator.Error!void {
    const n = graph.local_count;
    if (n == 0) return;
    const in_q = try allocator.alloc(bool, n);
    defer allocator.free(in_q);
    @memset(in_q, false);
    var work = std.ArrayList(u32).empty;
    defer work.deinit(allocator);
    for (0..n) |v| {
        if (!escape[v].eql(EscapeState.none)) {
            in_q[v] = true;
            try work.append(allocator, @intCast(v));
        }
    }
    while (work.pop()) |dst| {
        in_q[dst] = false;
        const dst_esc = escape[dst];
        for (graph.rev_flow.neighbors(dst)) |src| {
            if (!graph.local_is_ptr[src]) continue;
            const next = escape[src].join(dst_esc);
            if (!next.eql(escape[src])) {
                escape[src] = next;
                if (!in_q[src]) {
                    in_q[src] = true;
                    try work.append(allocator, src);
                }
            }
        }
        if (extra_rev.offsets.len > 0) {
            for (extra_rev.neighbors(dst)) |src| {
                if (!graph.local_is_ptr[src]) continue;
                const next = escape[src].join(dst_esc);
                if (!next.eql(escape[src])) {
                    escape[src] = next;
                    if (!in_q[src]) {
                        in_q[src] = true;
                        try work.append(allocator, src);
                    }
                }
            }
        }
    }
}

fn propagateUndirectedWithExtras(
    allocator: Allocator,
    graph: *const ProcGraph,
    flags: []bool,
    extra_undir: *const CsrGraph,
) Allocator.Error!void {
    const n = graph.local_count;
    if (n == 0) return;
    var work = std.ArrayList(u32).empty;
    defer work.deinit(allocator);
    for (0..n) |v| {
        if (flags[v]) try work.append(allocator, @intCast(v));
    }
    while (work.pop()) |u| {
        for (graph.undir_flow.neighbors(u)) |v| {
            if (!graph.local_is_ptr[v]) continue;
            if (!flags[v]) {
                flags[v] = true;
                try work.append(allocator, v);
            }
        }
        if (extra_undir.offsets.len > 0) {
            for (extra_undir.neighbors(u)) |v| {
                if (!graph.local_is_ptr[v]) continue;
                if (!flags[v]) {
                    flags[v] = true;
                    try work.append(allocator, v);
                }
            }
        }
    }
}

fn propagateForwardWithExtras(
    allocator: Allocator,
    graph: *const ProcGraph,
    flags: []bool,
    extra_fwd: *const CsrGraph,
) Allocator.Error!void {
    const n = graph.local_count;
    if (n == 0) return;
    var work = std.ArrayList(u32).empty;
    defer work.deinit(allocator);
    for (0..n) |v| {
        if (flags[v]) try work.append(allocator, @intCast(v));
    }
    while (work.pop()) |u| {
        for (graph.fwd_flow.neighbors(u)) |v| {
            if (!graph.local_is_ptr[v]) continue;
            if (!flags[v]) {
                flags[v] = true;
                try work.append(allocator, v);
            }
        }
        if (extra_fwd.offsets.len > 0) {
            for (extra_fwd.neighbors(u)) |v| {
                if (!graph.local_is_ptr[v]) continue;
                if (!flags[v]) {
                    flags[v] = true;
                    try work.append(allocator, v);
                }
            }
        }
    }
}

const ProcPhase1Result = struct {
    escape: []EscapeState,
    local_taint: []bool,
    body_taint: []bool,
    extra_undir: CsrGraph,
    summary: ProcSummary,

    fn deinit(self: *ProcPhase1Result, allocator: Allocator) void {
        allocator.free(self.escape);
        allocator.free(self.local_taint);
        allocator.free(self.body_taint);
        self.extra_undir.deinit(allocator);
    }
};

fn solveProcPhase1(
    allocator: Allocator,
    graph: *const ProcGraph,
    summaries: []const ProcSummary,
) Allocator.Error!ProcPhase1Result {
    const n = graph.local_count;
    const escape = try allocator.alloc(EscapeState, n);
    errdefer allocator.free(escape);
    const local_taint = try allocator.alloc(bool, n);
    errdefer allocator.free(local_taint);
    const body_taint = try allocator.alloc(bool, n);
    errdefer allocator.free(body_taint);
    const rc_taint = try allocator.alloc(bool, n);
    defer allocator.free(rc_taint);
    const from_non_param_heap = try allocator.alloc(bool, n);
    defer allocator.free(from_non_param_heap);
    const from_param = try allocator.alloc(bool, n);
    defer allocator.free(from_param);

    @memcpy(escape, graph.base_escape);
    @memcpy(local_taint, graph.base_taint_no_params);
    @memcpy(body_taint, graph.base_taint_no_params);
    @memcpy(rc_taint, graph.base_rc_touched);
    @memcpy(from_non_param_heap, graph.base_non_param_heap_source);
    @memset(from_param, false);

    for (0..max_tracked_params) |pi| {
        if (graph.param_dense[pi]) |pd| {
            if (graph.local_is_ptr[pd]) {
                local_taint[pd] = true;
                from_param[pd] = true;
            }
        }
    }
    if (graph.param_count > max_tracked_params) {
        for (0..n) |v| {
            if (graph.local_is_ptr[v]) {
                body_taint[v] = true;
                local_taint[v] = true;
                from_non_param_heap[v] = true;
            }
        }
    }

    var extra_fwd_list = std.ArrayList(FlowEdgeDense).empty;
    defer extra_fwd_list.deinit(allocator);
    var extra_rev_list = std.ArrayList(FlowEdgeDense).empty;
    defer extra_rev_list.deinit(allocator);
    var extra_undir_list = std.ArrayList(FlowEdgeDense).empty;
    defer extra_undir_list.deinit(allocator);

    for (graph.calls) |call| {
        if (!call.is_ordinary) continue;
        const callee_idx = @backingInt(call.callee);
        std.debug.assert(callee_idx < summaries.len);
        const callee_sum = &summaries[callee_idx];
        const call_args = graph.call_arg_dense[call.arg_start .. call.arg_start + call.arg_len];

        for (call_args, 0..) |arg_d, ai| {
            if (!graph.local_is_ptr[arg_d]) continue;
            const pe = callee_sum.paramEscape(ai);
            if (pe.escapes_extern) {
                escape[arg_d] = escape[arg_d].join(EscapeState.external);
            }
            if (pe.may_return) {
                try extra_fwd_list.append(allocator, .{ .src = arg_d, .dst = call.target_dense });
                try extra_rev_list.append(allocator, .{ .src = call.target_dense, .dst = arg_d });
                try extra_undir_list.append(allocator, .{ .src = arg_d, .dst = call.target_dense });
                try extra_undir_list.append(allocator, .{ .src = call.target_dense, .dst = arg_d });
            }
            if (callee_sum.paramHeapTainted(ai)) {
                body_taint[arg_d] = true;
                local_taint[arg_d] = true;
            } else if (callee_sum.paramRcOnlyTainted(ai)) {
                rc_taint[arg_d] = true;
            }
        }

        if (graph.local_is_ptr[call.target_dense]) {
            if (!callee_sum.is_analyzable or callee_sum.return_may_carry_non_param_heap) {
                body_taint[call.target_dense] = true;
                local_taint[call.target_dense] = true;
                from_non_param_heap[call.target_dense] = true;
            }
        }
    }

    var extra_fwd: CsrGraph = .{};
    defer extra_fwd.deinit(allocator);
    var extra_rev: CsrGraph = .{};
    defer extra_rev.deinit(allocator);
    var extra_undir: CsrGraph = .{};
    errdefer extra_undir.deinit(allocator);
    if (extra_fwd_list.items.len > 0) {
        extra_fwd = try buildCsr(allocator, n, extra_fwd_list.items);
        extra_rev = try buildCsr(allocator, n, extra_rev_list.items);
        extra_undir = try buildCsr(allocator, n, extra_undir_list.items);
    }

    try propagateEscapeWithExtras(allocator, graph, escape, &extra_rev);

    try propagateForwardWithExtras(allocator, graph, from_param, &extra_fwd);

    // Re-check loop boundary escape including `extra_undir` edges from parameter-returning calls,
    // for non-returning allocations/calls only (returning sites allocate in caller's arena).
    var call_boundary_taint = try allocator.alloc(bool, n);
    defer allocator.free(call_boundary_taint);
    @memset(call_boundary_taint, false);
    if (graph.loops.len > 0 and extra_undir.offsets.len > 0) {
        for (graph.loops, 0..) |lp, li| {
            @memset(call_boundary_taint, false);
            for (0..n) |d| {
                if (!graph.local_is_ptr[d]) continue;
                if ((lp.live_at_boundary[d / 64] & (@as(u64, 1) << @intCast(d % 64))) != 0) {
                    call_boundary_taint[d] = true;
                }
            }
            try propagateUndirectedWithExtras(allocator, graph, call_boundary_taint, &extra_undir);
            const li_u32: u32 = @intCast(li);
            for (graph.allocs) |a| {
                if (a.enclosing_loop == li_u32 and !escape[a.target_dense].may_return and call_boundary_taint[a.target_dense]) {
                    local_taint[a.target_dense] = true;
                    body_taint[a.target_dense] = true;
                    from_non_param_heap[a.target_dense] = true;
                }
            }
            for (graph.calls) |c| {
                if (c.enclosing_loop == li_u32 and !escape[c.target_dense].may_return and call_boundary_taint[c.target_dense]) {
                    local_taint[c.target_dense] = true;
                    body_taint[c.target_dense] = true;
                    from_non_param_heap[c.target_dense] = true;
                }
            }
        }
    }

    var ret_has_param = false;
    for (graph.ret_locals) |rd| {
        if (graph.local_is_ptr[rd] and from_param[rd]) {
            ret_has_param = true;
            break;
        }
    }

    const touches_returning = try allocator.alloc(bool, n);
    defer allocator.free(touches_returning);
    for (0..n) |v| {
        touches_returning[v] = graph.local_is_ptr[v] and escape[v].may_return;
    }
    try propagateUndirectedWithExtras(allocator, graph, touches_returning, &extra_undir);

    while (true) {
        var changed = false;
        // A `ptr_store` into a destination reachable from a parameter mutates caller-owned
        // memory, so its destination (and everything stored into it) escapes externally and
        // must remain heap-tainted.
        for (graph.ptr_store_dests) |p_dest| {
            if (from_param[p_dest]) {
                if (!escape[p_dest].escapes_extern) {
                    escape[p_dest] = escape[p_dest].join(EscapeState.external);
                    try propagateEscapeWithExtras(allocator, graph, escape, &extra_rev);
                    changed = true;
                }
                if (!local_taint[p_dest] or !body_taint[p_dest] or !from_non_param_heap[p_dest]) {
                    local_taint[p_dest] = true;
                    body_taint[p_dest] = true;
                    from_non_param_heap[p_dest] = true;
                    changed = true;
                }
            }
        }

        try propagateUndirectedWithExtras(allocator, graph, local_taint, &extra_undir);
        try propagateUndirectedWithExtras(allocator, graph, body_taint, &extra_undir);
        try propagateUndirectedWithExtras(allocator, graph, rc_taint, &extra_undir);
        try propagateForwardWithExtras(allocator, graph, from_non_param_heap, &extra_fwd);

        var ret_cannot_be_caller_arena = ret_has_param;
        if (!ret_cannot_be_caller_arena) {
            for (graph.ret_locals) |rd| {
                if (graph.local_is_ptr[rd] and (from_non_param_heap[rd] or escape[rd].escapes_extern)) {
                    ret_cannot_be_caller_arena = true;
                    break;
                }
            }
        }

        for (graph.allocs) |a| {
            const d = a.target_dense;
            const e = escape[d];
            const forced_heap = local_taint[d] or
                e.escapes_extern or
                (!e.may_return and a.escapes_enclosing_loop) or
                (e.may_return and ret_cannot_be_caller_arena) or
                (!e.may_return and touches_returning[d]);
            if (forced_heap) {
                if (!local_taint[d]) {
                    local_taint[d] = true;
                    changed = true;
                }
                if (!body_taint[d]) {
                    body_taint[d] = true;
                    changed = true;
                }
                if (!from_non_param_heap[d]) {
                    from_non_param_heap[d] = true;
                    changed = true;
                }
            }
        }
        for (graph.calls) |c| {
            if (!c.is_ordinary) continue;
            const d = c.target_dense;
            if (!graph.local_is_ptr[d]) continue;
            const e = escape[d];
            const forced_heap = local_taint[d] or
                e.escapes_extern or
                (!e.may_return and c.escapes_enclosing_loop) or
                (e.may_return and ret_cannot_be_caller_arena) or
                (!e.may_return and touches_returning[d]);
            if (forced_heap) {
                if (!local_taint[d]) {
                    local_taint[d] = true;
                    changed = true;
                }
                if (!body_taint[d]) {
                    body_taint[d] = true;
                    changed = true;
                }
                if (!from_non_param_heap[d]) {
                    from_non_param_heap[d] = true;
                    changed = true;
                }
            }
        }
        if (!changed) break;
    }

    // Two distinct pointer-carrying parameters sharing an undirected component taint each
    // other because a caller could pass heap for one and arena for the other.
    var param_comp_taint: u64 = 0;
    const p_limit = @min(@as(usize, graph.param_count), max_tracked_params);
    if (p_limit > 1) {
        const comp_id = try allocator.alloc(u32, n);
        defer allocator.free(comp_id);
        @memset(comp_id, std.math.maxInt(u32));
        var cwork = std.ArrayList(u32).empty;
        defer cwork.deinit(allocator);
        var next_cid: u32 = 0;
        for (0..n) |v| {
            if (!graph.local_is_ptr[v] or comp_id[v] != std.math.maxInt(u32)) continue;
            comp_id[v] = next_cid;
            try cwork.append(allocator, @intCast(v));
            while (cwork.pop()) |u| {
                for (graph.undir_flow.neighbors(u)) |nb| {
                    if (graph.local_is_ptr[nb] and comp_id[nb] == std.math.maxInt(u32)) {
                        comp_id[nb] = next_cid;
                        try cwork.append(allocator, nb);
                    }
                }
                if (extra_undir.offsets.len > 0) {
                    for (extra_undir.neighbors(u)) |nb| {
                        if (graph.local_is_ptr[nb] and comp_id[nb] == std.math.maxInt(u32)) {
                            comp_id[nb] = next_cid;
                            try cwork.append(allocator, nb);
                        }
                    }
                }
            }
            next_cid += 1;
        }
        for (0..p_limit) |i| {
            const pdi = graph.param_dense[i] orelse continue;
            if (!graph.local_is_ptr[pdi]) continue;
            for (i + 1..p_limit) |j| {
                const pdj = graph.param_dense[j] orelse continue;
                if (!graph.local_is_ptr[pdj]) continue;
                if (comp_id[pdi] == comp_id[pdj]) {
                    param_comp_taint |= (@as(u64, 1) << @intCast(i));
                    param_comp_taint |= (@as(u64, 1) << @intCast(j));
                }
            }
        }
    }

    var sum: ProcSummary = .{
        .is_analyzable = true,
        .param_escape = @splat(EscapeState.none),
        .param_heap_tainted = param_comp_taint,
        .param_rc_only_tainted = 0,
        .return_alloc_escape = EscapeState.none,
        .return_may_carry_non_param_heap = false,
        .return_may_carry_param = ret_has_param,
        .has_local_allocs = graph.allocs.len > 0,
        .has_return_arena_alloc = false,
        .return_arena_unbounded = false,
        .param_count = graph.param_count,
    };

    for (0..p_limit) |pi| {
        if (graph.param_dense[pi]) |pd| {
            if (graph.local_is_ptr[pd]) {
                sum.param_escape[pi] = escape[pd];
                const bit = @as(u64, 1) << @intCast(pi);
                if (body_taint[pd] or
                    escape[pd].escapes_extern or
                    ((escape[pd].may_return or touches_returning[pd]) and rc_taint[pd]))
                {
                    sum.param_heap_tainted |= bit;
                } else if (rc_taint[pd] and (sum.param_heap_tainted & bit) == 0) {
                    sum.param_rc_only_tainted |= bit;
                }
            }
        }
    }
    if (graph.param_count > max_tracked_params) {
        sum.param_heap_tainted = std.math.maxInt(u64);
        sum.param_rc_only_tainted = 0;
    }

    for (graph.ret_locals) |rd| {
        if (graph.local_is_ptr[rd] and from_non_param_heap[rd]) {
            sum.return_may_carry_non_param_heap = true;
            break;
        }
    }

    for (graph.allocs) |a| {
        const d = a.target_dense;
        if (!local_taint[d] and escape[d].may_return) {
            sum.return_alloc_escape = sum.return_alloc_escape.join(escape[d]);
        }
    }
    for (graph.calls) |c| {
        if (!c.is_ordinary) continue;
        const d = c.target_dense;
        if (graph.local_is_ptr[d] and !local_taint[d] and escape[d].may_return) {
            sum.return_alloc_escape = sum.return_alloc_escape.join(escape[d]);
        }
    }

    return .{
        .escape = escape,
        .local_taint = local_taint,
        .body_taint = body_taint,
        .extra_undir = extra_undir,
        .summary = sum,
    };
}

const ProcDecision = struct {
    /// Per `graph.allocs[i]` final storage class.
    alloc_classes: []StorageClass = &.{},
    /// Per `graph.calls[i]` caller-arena scope.
    call_scopes: []CallArenaScope = &.{},
    /// Dense locals eligible for RC elision in the ORIGINAL (non-`takes_caller_arena`) proc.
    elide_local_orig: []bool = &.{},
    /// Dense locals eligible for RC elision in the CLONED (`takes_caller_arena`) proc.
    elide_local_clone: []bool = &.{},
    /// Active loop join IDs in original proc (for `loop_iter_arena` allocs/calls).
    active_loops_orig: []JoinPointId = &.{},
    /// Active loop join IDs in cloned proc (for `loop_iter_arena` allocs/calls).
    active_loops_clone: []JoinPointId = &.{},
    uses_arena_orig: bool = false,
    has_stack_orig: bool = false,
    has_any_change_orig: bool = false,

    fn deinit(self: *ProcDecision, allocator: Allocator) void {
        allocator.free(self.alloc_classes);
        allocator.free(self.call_scopes);
        allocator.free(self.elide_local_orig);
        allocator.free(self.elide_local_clone);
        allocator.free(self.active_loops_orig);
        allocator.free(self.active_loops_clone);
        self.* = .{};
    }
};

/// Exact structural classification of which pure caller-arena callees perform an
/// asymptotically unbounded number of arena allocations per call:
///   1. A promotable allocation or caller-arena call inside a CFG loop (`in_cycle`),
///   2. Membership in a returning-caller-arena call cycle (self-recursion or mutual
///      recursion SCC of size >= 2), or
///   3. Transitive reachability along returning-caller-arena edges to an unbounded callee.
fn computeReturnArenaUnbounded(
    allocator: Allocator,
    graphs: []const ProcGraph,
    phase1_results: []const ?ProcPhase1Result,
    summaries: []ProcSummary,
) Allocator.Error!void {
    const proc_count = graphs.len;
    if (proc_count == 0) return;

    var edges = std.ArrayList(FlowEdgeDense).empty;
    defer edges.deinit(allocator);

    for (0..proc_count) |pi| {
        if (!graphs[pi].is_analyzable or !summaries[pi].isCallerArenaCallee()) continue;
        const g = &graphs[pi];
        const res = &phase1_results[pi].?;

        // 1. CFG-cyclic returning allocation or inner loop-iteration dynamic container.
        for (g.allocs) |a| {
            if (!a.in_cycle) continue;
            const d = a.target_dense;
            if (res.local_taint[d]) continue;
            const e = res.escape[d];
            if (e.escapes_extern) continue;
            if (e.may_return or (!a.escapes_enclosing_loop and a.enclosing_loop != null and a.kind == .dynamic_container)) {
                summaries[pi].return_arena_unbounded = true;
                break;
            }
        }

        // 2. Returning-caller-arena call edges and CFG-cyclic caller-arena calls.
        for (g.calls) |c| {
            if (!c.is_ordinary) continue;
            const d = c.target_dense;
            if (!g.local_is_ptr[d] or res.local_taint[d]) continue;
            const e = res.escape[d];
            if (e.escapes_extern) continue;
            const callee_idx: usize = @backingInt(c.callee);
            if (!summaries[callee_idx].isCallerArenaCallee()) continue;

            if (c.in_cycle and (e.may_return or (!c.escapes_enclosing_loop and c.enclosing_loop != null))) {
                summaries[pi].return_arena_unbounded = true;
            }
            if (e.may_return) {
                try edges.append(allocator, .{ .src = @intCast(pi), .dst = @intCast(callee_idx) });
                if (callee_idx == pi) {
                    summaries[pi].return_arena_unbounded = true;
                }
            }
        }
    }

    if (edges.items.len == 0) return;

    var call_csr = try buildCsr(allocator, proc_count, edges.items);
    defer call_csr.deinit(allocator);

    // Iterative Tarjan SCC to detect mutual-recursion cycles (SCC size >= 2).
    const unvisited = std.math.maxInt(u32);
    const index_of = try allocator.alloc(u32, proc_count);
    defer allocator.free(index_of);
    @memset(index_of, unvisited);
    const lowlink = try allocator.alloc(u32, proc_count);
    defer allocator.free(lowlink);
    const on_stack = try allocator.alloc(bool, proc_count);
    defer allocator.free(on_stack);
    @memset(on_stack, false);

    var tarjan_stack = std.ArrayList(u32).empty;
    defer tarjan_stack.deinit(allocator);
    const DfsFrame = struct { node: u32, edge_idx: u32 };
    var dfs_stack = std.ArrayList(DfsFrame).empty;
    defer dfs_stack.deinit(allocator);

    var next_index: u32 = 0;
    for (0..proc_count) |root_usize| {
        if (!summaries[root_usize].isCallerArenaCallee()) continue;
        if (index_of[root_usize] != unvisited) continue;

        const root: u32 = @intCast(root_usize);
        index_of[root] = next_index;
        lowlink[root] = next_index;
        next_index += 1;
        try tarjan_stack.append(allocator, root);
        on_stack[root] = true;
        try dfs_stack.append(allocator, .{ .node = root, .edge_idx = 0 });

        while (dfs_stack.items.len > 0) {
            const top = &dfs_stack.items[dfs_stack.items.len - 1];
            const v = top.node;
            const nbrs = call_csr.neighbors(v);
            if (top.edge_idx < nbrs.len) {
                const w = nbrs[top.edge_idx];
                top.edge_idx += 1;
                if (index_of[w] == unvisited) {
                    index_of[w] = next_index;
                    lowlink[w] = next_index;
                    next_index += 1;
                    try tarjan_stack.append(allocator, w);
                    on_stack[w] = true;
                    try dfs_stack.append(allocator, .{ .node = w, .edge_idx = 0 });
                } else if (on_stack[w]) {
                    lowlink[v] = @min(lowlink[v], index_of[w]);
                }
            } else {
                _ = dfs_stack.pop();
                if (dfs_stack.items.len > 0) {
                    const parent = dfs_stack.items[dfs_stack.items.len - 1].node;
                    lowlink[parent] = @min(lowlink[parent], lowlink[v]);
                }
                if (lowlink[v] == index_of[v]) {
                    const scc_end = tarjan_stack.items.len;
                    var scc_start = scc_end;
                    while (scc_start > 0) {
                        scc_start -= 1;
                        const w = tarjan_stack.items[scc_start];
                        on_stack[w] = false;
                        if (w == v) break;
                    }
                    if (scc_end - scc_start >= 2) {
                        for (tarjan_stack.items[scc_start..scc_end]) |w| {
                            summaries[w].return_arena_unbounded = true;
                        }
                    }
                    tarjan_stack.shrinkRetainingCapacity(scc_start);
                }
            }
        }
    }

    // 3. Monotone backward propagation along returning-caller-arena edges.
    while (true) {
        var changed = false;
        for (0..proc_count) |pi| {
            if (!summaries[pi].isCallerArenaCallee() or summaries[pi].return_arena_unbounded) continue;
            for (call_csr.neighbors(@intCast(pi))) |callee_u32| {
                if (summaries[callee_u32].return_arena_unbounded) {
                    summaries[pi].return_arena_unbounded = true;
                    changed = true;
                    break;
                }
            }
        }
        if (!changed) break;
    }
}

fn buildProcDecision(
    allocator: Allocator,
    graph: *const ProcGraph,
    phase1: *const ProcPhase1Result,
    summaries: []const ProcSummary,
) Allocator.Error!ProcDecision {
    var dec: ProcDecision = .{};
    errdefer dec.deinit(allocator);

    const n = graph.local_count;
    dec.alloc_classes = try allocator.alloc(StorageClass, graph.allocs.len);
    dec.call_scopes = try allocator.alloc(CallArenaScope, graph.calls.len);
    dec.elide_local_orig = try allocator.alloc(bool, n);
    dec.elide_local_clone = try allocator.alloc(bool, n);
    @memset(dec.alloc_classes, .heap);
    @memset(dec.call_scopes, .none);
    @memset(dec.elide_local_orig, false);
    @memset(dec.elide_local_clone, false);

    if (!graph.is_analyzable) return dec;
    const self_is_caller_arena = summaries[@backingInt(graph.proc_id)].isCallerArenaCallee();

    var loop_used_orig = try allocator.alloc(bool, graph.loops.len);
    defer allocator.free(loop_used_orig);
    @memset(loop_used_orig, false);
    var loop_used_clone = try allocator.alloc(bool, graph.loops.len);
    defer allocator.free(loop_used_clone);
    @memset(loop_used_clone, false);
    // Any loop containing a returning allocation/call (into the caller's arena)
    // must NOT reset the arena on its backedge or exit, because that would destroy
    // nodes of the value being returned.
    var loop_forbids_reset = try allocator.alloc(bool, graph.loops.len);
    defer allocator.free(loop_forbids_reset);
    @memset(loop_forbids_reset, false);

    // Pass A: Identify returning allocations and calls into the caller's arena
    // (including TRMC returning-loop builders like `make_tree`).
    for (graph.allocs, 0..) |a, ai| {
        const d = a.target_dense;
        if (phase1.local_taint[d]) continue;
        const e = phase1.escape[d];
        if (e.escapes_extern) continue;
        if (e.may_return and self_is_caller_arena) {
            dec.alloc_classes[ai] = .callee_return_arena_candidate;
            var cur = a.enclosing_loop;
            while (cur) |li| : (cur = graph.loops[li].parent_loop) {
                loop_forbids_reset[li] = true;
            }
        }
    }
    for (graph.calls, 0..) |c, ci| {
        if (!c.is_ordinary) continue;
        const d = c.target_dense;
        if (!graph.local_is_ptr[d] or phase1.local_taint[d]) continue;
        if (!summaries[@backingInt(c.callee)].isCallerArenaCallee()) continue;
        const e = phase1.escape[d];
        if (e.escapes_extern) continue;
        if (e.may_return and self_is_caller_arena) {
            dec.call_scopes[ci] = .caller_arena;
            var cur = c.enclosing_loop;
            while (cur) |li| : (cur = graph.loops[li].parent_loop) {
                loop_forbids_reset[li] = true;
            }
        }
    }

    // Pass B: Classify non-returning allocations and calls.
    var dec_heap_taint = try allocator.alloc(bool, n);
    defer allocator.free(dec_heap_taint);
    @memset(dec_heap_taint, false);
    var any_dec_heap_taint = false;

    for (graph.allocs, 0..) |a, ai| {
        const d = a.target_dense;
        if (phase1.local_taint[d]) continue;
        const e = phase1.escape[d];
        if (e.escapes_extern or e.may_return) continue;

        if (!a.in_cycle) {
            dec.alloc_classes[ai] = switch (a.kind) {
                .fixed_box => .stack_promote,
                // Non-cyclic dynamic containers perform O(1) allocations; keep them on
                // the heap instead of opening a ScopedArena slab for one site.
                .dynamic_container => .heap,
                .none => .heap,
            };
        } else if (!a.escapes_enclosing_loop) {
            if (a.enclosing_loop) |li| {
                dec.alloc_classes[ai] = switch (a.kind) {
                    .fixed_box => .stack_promote,
                    .dynamic_container => if (!loop_forbids_reset[li]) .loop_iter_arena else .heap,
                    .none => .heap,
                };
            }
        }
        if (dec.alloc_classes[ai] == .heap) {
            dec_heap_taint[d] = true;
            any_dec_heap_taint = true;
        }
    }

    for (graph.calls, 0..) |c, ci| {
        if (!c.is_ordinary) continue;
        const d = c.target_dense;
        if (!graph.local_is_ptr[d]) continue;
        if (phase1.local_taint[d]) continue;
        const callee_sum = &summaries[@backingInt(c.callee)];
        if (!callee_sum.isCallerArenaCallee()) continue;

        const e = phase1.escape[d];
        if (e.escapes_extern or e.may_return) continue;

        if (!c.in_cycle) {
            // Only open a proc-scoped arena for a non-cyclic call when the callee's
            // transitive arena workload is asymptotically unbounded (cyclic/recursive).
            if (callee_sum.return_arena_unbounded) {
                dec.call_scopes[ci] = .proc_scope;
            }
        } else if (!c.escapes_enclosing_loop) {
            if (c.enclosing_loop) |li| {
                if (!loop_forbids_reset[li]) {
                    dec.call_scopes[ci] = .loop_iter;
                }
            }
        }
        if (dec.call_scopes[ci] == .none) {
            dec_heap_taint[d] = true;
            any_dec_heap_taint = true;
        }
    }

    // If any non-returning alloc/call fell back to `.heap`/`.none` (e.g. due to
    // `loop_forbids_reset`), demote every other site in its undirected component
    // so promoted storage never mixes with heap values.
    if (any_dec_heap_taint) {
        try propagateUndirectedWithExtras(allocator, graph, dec_heap_taint, &phase1.extra_undir);
        for (graph.allocs, 0..) |a, ai| {
            if (dec_heap_taint[a.target_dense] and dec.alloc_classes[ai] != .callee_return_arena_candidate) {
                dec.alloc_classes[ai] = .heap;
            }
        }
        for (graph.calls, 0..) |c, ci| {
            if (dec_heap_taint[c.target_dense] and dec.call_scopes[ci] != .caller_arena) {
                dec.call_scopes[ci] = .none;
            }
        }
    }

    // Record active loops only for surviving `.loop_iter_arena` / `.loop_iter` sites.
    for (graph.allocs, 0..) |a, ai| {
        if (dec.alloc_classes[ai] == .loop_iter_arena) {
            const li = a.enclosing_loop.?;
            loop_used_orig[li] = true;
            loop_used_clone[li] = true;
        }
    }
    for (graph.calls, 0..) |c, ci| {
        if (dec.call_scopes[ci] == .loop_iter) {
            const li = c.enclosing_loop.?;
            loop_used_orig[li] = true;
            loop_used_clone[li] = true;
        }
    }

    // Seed pure-promoted components for RC elision in original vs cloned proc.
    for (graph.allocs, 0..) |a, ai| {
        const cls = dec.alloc_classes[ai];
        switch (cls) {
            .heap => {},
            .stack_promote => {
                dec.elide_local_orig[a.target_dense] = true;
                dec.elide_local_clone[a.target_dense] = true;
                dec.has_stack_orig = true;
            },
            .proc_scoped_arena, .loop_iter_arena => {
                dec.elide_local_orig[a.target_dense] = true;
                dec.elide_local_clone[a.target_dense] = true;
                dec.uses_arena_orig = true;
            },
            .callee_return_arena_candidate => {
                dec.elide_local_clone[a.target_dense] = true;
            },
        }
    }
    for (graph.calls, 0..) |c, ci| {
        switch (dec.call_scopes[ci]) {
            .none => {},
            .proc_scope, .loop_iter => {
                dec.elide_local_orig[c.target_dense] = true;
                dec.elide_local_clone[c.target_dense] = true;
                dec.uses_arena_orig = true;
            },
            .caller_arena => {
                dec.elide_local_clone[c.target_dense] = true;
            },
        }
    }

    try propagateUndirectedWithExtras(allocator, graph, dec.elide_local_orig, &phase1.extra_undir);
    try propagateUndirectedWithExtras(allocator, graph, dec.elide_local_clone, &phase1.extra_undir);

    // Defensive invariant check: no tainted local may ever be in an elided component.
    for (0..n) |v| {
        std.debug.assert(!dec.elide_local_orig[v] or !phase1.local_taint[v]);
        std.debug.assert(!dec.elide_local_clone[v] or !phase1.local_taint[v]);
    }

    var active_orig = std.ArrayList(JoinPointId).empty;
    defer active_orig.deinit(allocator);
    var active_clone = std.ArrayList(JoinPointId).empty;
    defer active_clone.deinit(allocator);
    for (graph.loops, 0..) |lp, li| {
        if (loop_used_orig[li]) try active_orig.append(allocator, lp.join_id);
        if (loop_used_clone[li]) try active_clone.append(allocator, lp.join_id);
    }
    dec.active_loops_orig = try active_orig.toOwnedSlice(allocator);
    dec.active_loops_clone = try active_clone.toOwnedSlice(allocator);
    dec.has_any_change_orig = dec.uses_arena_orig or dec.has_stack_orig;

    return dec;
}

/// Set `LowLevelExtra.alloc_storage` on an existing `assign_low_level` statement.
fn stampLowLevelStorage(store: *LirStore, stmt_id: CFStmtId, storage: LIR.AllocStorage) Allocator.Error!void {
    const old_extra = store.getCFStmtImmediate(stmt_id).assign_low_level.extra;
    var extra = store.stmtRowOrDefault(old_extra);
    extra.alloc_storage = storage;
    const new_extra = try store.addStmtRow(LIR.LowLevelExtra, extra);
    store.getCFStmtPtr(stmt_id).assign_low_level.extra = new_extra;
}

/// Key identifying a demanded specialized variant of an original procedure:
/// - `takes_caller_arena`: receives the caller's active `ScopedArena` pointer and
///   allocates returning objects directly into it (`make_tree__arena`).
/// - `arena_param_mask`: bitmask of `param_rc_only_tainted` pointer parameters
///   guaranteed non-heap at every call site to this variant, whose explicit RC
///   statements are elided (`check_tree__arena_read`).
const VariantKey = struct {
    proc: u32,
    takes_caller_arena: bool,
    arena_param_mask: u64,
};

const CallRewrite = struct {
    target: LirProcSpecId,
    pass_arena: bool,
};

/// Rewrite an `assign_call` statement to target `new_callee`, setting
/// `CallExtra.pass_arena = true` when `pass_arena` is true.
fn stampArenaCall(store: *LirStore, stmt_id: CFStmtId, new_callee: LirProcSpecId, pass_arena: bool) Allocator.Error!void {
    const call_ptr = &store.getCFStmtPtr(stmt_id).assign_call;
    call_ptr.proc = new_callee;
    if (pass_arena) {
        var extra = store.stmtRowOrDefault(call_ptr.extra);
        extra.pass_arena = true;
        call_ptr.extra = try store.addStmtRow(LIR.CallExtra, extra);
    }
}

fn computeVariantElideLocals(
    allocator: Allocator,
    graph: *const ProcGraph,
    phase1: *const ProcPhase1Result,
    dec: *const ProcDecision,
    takes_caller_arena: bool,
    arena_param_mask: u64,
) Allocator.Error![]bool {
    const base_elide = if (takes_caller_arena) dec.elide_local_clone else dec.elide_local_orig;
    const elide = try allocator.dupe(bool, base_elide);
    errdefer allocator.free(elide);
    if (arena_param_mask != 0) {
        const p_limit = @min(@as(usize, graph.param_count), max_tracked_params);
        for (0..p_limit) |pi| {
            if ((arena_param_mask & (@as(u64, 1) << @intCast(pi))) == 0) continue;
            if (graph.param_dense[pi]) |pd| {
                elide[pd] = true;
            }
        }
        try propagateUndirectedWithExtras(allocator, graph, elide, &phase1.extra_undir);
    }
    for (0..graph.local_count) |v| {
        std.debug.assert(!elide[v] or !phase1.body_taint[v]);
    }
    return elide;
}

fn localIdLessThan(_: void, a: LocalId, b: LocalId) bool {
    return @backingInt(a) < @backingInt(b);
}

fn uniqueSortedLocals(locals: []LocalId) usize {
    if (locals.len == 0) return 0;
    var write: usize = 1;
    for (locals[1..]) |local| {
        if (local != locals[write - 1]) {
            locals[write] = local;
            write += 1;
        }
    }
    return write;
}

const ArenaCloneRewriter = struct {
    alloc_storage_by_stmt: *const collections.DenseMap(CFStmtId, LIR.AllocStorage),
    call_rewrite_by_stmt: *const collections.DenseMap(CFStmtId, CallRewrite),
    elide_rc_stmts: *const collections.DenseMap(CFStmtId, void),
    stats: *RunStats,

    /// Intercept elided RC statements, promoted allocations, and rewritten calls during cloning.
    pub fn interceptStmt(
        self: *ArenaCloneRewriter,
        _: anytype,
        stmt_id: CFStmtId,
        stmt: LIR.CFStmt,
        _: LIR.StmtOrigin,
    ) Allocator.Error!BodyClone.Intercept {
        if (self.elide_rc_stmts.contains(stmt_id)) {
            return BodyClone.Intercept.one(BodyClone.linearNext(stmt));
        }
        if (self.alloc_storage_by_stmt.contains(stmt_id)) {
            return BodyClone.Intercept.one(BodyClone.linearNext(stmt));
        }
        if (self.call_rewrite_by_stmt.contains(stmt_id)) {
            return BodyClone.Intercept.one(BodyClone.linearNext(stmt));
        }
        return .none;
    }

    /// Emit the rewritten statement (or bypass an elided RC statement) after cloning children.
    pub fn finishIntercept(
        self: *ArenaCloneRewriter,
        cloner: anytype,
        stmt_id: CFStmtId,
        stmt: LIR.CFStmt,
        origin: LIR.StmtOrigin,
        cloned: []const CFStmtId,
    ) Allocator.Error!CFStmtId {
        if (self.elide_rc_stmts.contains(stmt_id)) {
            self.stats.elided_rc_stmts += 1;
            return cloned[0];
        }
        if (self.alloc_storage_by_stmt.get(stmt_id)) |storage| {
            var new_origin = origin;
            new_origin.kind = .arena_lower;
            switch (stmt) {
                .assign_low_level => |s| {
                    var extra = cloner.store.stmtRowOrDefault(s.extra);
                    extra.alloc_storage = storage;
                    return try cloner.store.addCFStmt(.{ .assign_low_level = .{
                        .target = try cloner.mapLocal(s.target),
                        .op = s.op,
                        .rc_effect = s.rc_effect,
                        .args = try cloner.mapLocalSpan(s.args),
                        .extra = try cloner.store.addStmtRow(LIR.LowLevelExtra, extra),
                        .next = cloned[0],
                    } }, new_origin);
                },
                .assign_list => |s| {
                    return try cloner.store.addCFStmt(.{ .assign_list = .{
                        .target = try cloner.mapLocal(s.target),
                        .elems = try cloner.mapLocalSpan(s.elems),
                        .storage = storage,
                        .next = cloned[0],
                    } }, new_origin);
                },
                .init_uninitialized,
                .assign_ref,
                .assign_literal,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_struct,
                .assign_tag,
                .store_struct,
                .store_tag,
                .set_local,
                .debug,
                .expect,
                .expect_err,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .arena_enter,
                .arena_exit,
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .join,
                .jump,
                .ret,
                .crash,
                .dyn,
                => unreachable, // alloc_storage_by_stmt only contains assign_low_level or assign_list
            }
        }
        if (self.call_rewrite_by_stmt.get(stmt_id)) |rw| {
            var new_origin = origin;
            new_origin.kind = .arena_lower;
            const s = stmt.assign_call;
            const new_extra = if (rw.pass_arena) blk: {
                var extra = cloner.store.stmtRowOrDefault(s.extra);
                extra.pass_arena = true;
                self.stats.pass_arena_calls += 1;
                break :blk try cloner.store.addStmtRow(LIR.CallExtra, extra);
            } else s.extra;
            return try cloner.store.addCFStmt(.{ .assign_call = .{
                .target = try cloner.mapLocal(s.target),
                .proc = rw.target,
                .args = try cloner.mapLocalSpan(s.args),
                .tail_call = s.tail_call,
                .extra = new_extra,
                .next = cloned[0],
            } }, new_origin);
        }
        unreachable; // interceptStmt only returns children for elided RC, stamped alloc, or rewritten call
    }
};

fn collectProcJoinPoints(
    allocator: Allocator,
    store: *LirStore,
    entry_stmt: CFStmtId,
) Allocator.Error!LIR.JoinPointSpan {
    var seen = collections.DenseMap(CFStmtId, void).init(allocator);
    defer seen.deinit();
    var work = std.ArrayList(CFStmtId).empty;
    defer work.deinit(allocator);
    var joins = std.ArrayList(LIR.JoinPoint).empty;
    defer joins.deinit(allocator);

    try seen.put(entry_stmt, {});
    try work.append(allocator, entry_stmt);

    const PushCtx = struct {
        seen: *collections.DenseMap(CFStmtId, void),
        work: *std.ArrayList(CFStmtId),
        allocator: Allocator,
        err: ?Allocator.Error = null,
        fn visit(self: *@This(), succ: CFStmtId) void {
            if (self.err != null) return;
            const gop = self.seen.getOrPut(succ) catch |e| {
                self.err = e;
                return;
            };
            if (!gop.found_existing) {
                self.work.append(self.allocator, succ) catch |e| {
                    self.err = e;
                };
            }
        }
    };

    while (work.pop()) |stmt_id| {
        const stmt_ptr = store.getCFStmtImmediate(stmt_id);
        if (stmt_ptr.* == .join) {
            const j = stmt_ptr.join;
            try joins.append(allocator, .{
                .id = j.id,
                .params = j.params,
                .body = j.body,
            });
        }
        var pctx: PushCtx = .{ .seen = &seen, .work = &work, .allocator = allocator };
        BodyClone.forEachSuccessor(
            store,
            stmt_ptr,
            .{ .switch_edges = .arms_only, .join_body = true },
            &pctx,
            PushCtx.visit,
        );
        if (pctx.err) |e| return e;
    }

    if (joins.items.len == 0) return LIR.JoinPointSpan.empty();
    std.mem.sort(LIR.JoinPoint, joins.items, {}, struct {
        fn lt(_: void, a: LIR.JoinPoint, b: LIR.JoinPoint) bool {
            return @backingInt(a.id) < @backingInt(b.id);
        }
    }.lt);
    return try store.addJoinPointSpan(joins.items);
}

fn calleeVariantKeyForCall(
    graph: *const ProcGraph,
    dec: *const ProcDecision,
    summaries: []const ProcSummary,
    elide_locals: []const bool,
    takes_caller_arena: bool,
    call_idx: usize,
) ?VariantKey {
    const c = graph.calls[call_idx];
    if (!c.is_ordinary) return null;
    const callee_takes_arena = switch (dec.call_scopes[call_idx]) {
        .proc_scope, .loop_iter => true,
        .caller_arena => takes_caller_arena,
        .none => false,
    };
    const callee_sum = &summaries[@backingInt(c.callee)];
    var callee_mask: u64 = 0;
    if (callee_sum.param_rc_only_tainted != 0) {
        const call_args = graph.call_arg_dense[c.arg_start .. c.arg_start + c.arg_len];
        for (call_args, 0..) |arg_d, ai| {
            if (ai < max_tracked_params and elide_locals[arg_d] and callee_sum.paramRcOnlyTainted(ai)) {
                callee_mask |= (@as(u64, 1) << @intCast(ai));
            }
        }
    }
    if (!callee_takes_arena and callee_mask == 0) return null;
    return .{
        .proc = @backingInt(c.callee),
        .takes_caller_arena = callee_takes_arena,
        .arena_param_mask = callee_mask,
    };
}

fn cloneVariantProc(
    allocator: Allocator,
    store: *LirStore,
    key: VariantKey,
    variant_id: LirProcSpecId,
    graph: *const ProcGraph,
    phase1: *const ProcPhase1Result,
    dec: *const ProcDecision,
    summaries: []const ProcSummary,
    variant_map: *const std.AutoArrayHashMapUnmanaged(VariantKey, LirProcSpecId),
    stats: *RunStats,
) Allocator.Error!void {
    const source_id: LirProcSpecId = @fromBackingInt(key.proc);
    var alloc_storage_by_stmt = collections.DenseMap(CFStmtId, LIR.AllocStorage).init(allocator);
    defer alloc_storage_by_stmt.deinit();
    var call_rewrite_by_stmt = collections.DenseMap(CFStmtId, CallRewrite).init(allocator);
    defer call_rewrite_by_stmt.deinit();
    var elide_rc_stmts = collections.DenseMap(CFStmtId, void).init(allocator);
    defer elide_rc_stmts.deinit();

    const elide_locals = try computeVariantElideLocals(allocator, graph, phase1, dec, key.takes_caller_arena, key.arena_param_mask);
    defer allocator.free(elide_locals);

    for (graph.allocs, 0..) |a, ai| {
        switch (dec.alloc_classes[ai]) {
            .heap => {},
            .stack_promote => {
                try alloc_storage_by_stmt.put(a.stmt, .stack_frame);
                stats.stack_promoted_allocs += 1;
            },
            .proc_scoped_arena => {
                try alloc_storage_by_stmt.put(a.stmt, .scoped_arena);
                stats.proc_arena_allocs += 1;
            },
            .loop_iter_arena => {
                try alloc_storage_by_stmt.put(a.stmt, .scoped_arena);
                stats.loop_arena_allocs += 1;
            },
            .callee_return_arena_candidate => {
                if (key.takes_caller_arena) {
                    try alloc_storage_by_stmt.put(a.stmt, .scoped_arena);
                    stats.proc_arena_allocs += 1;
                }
            },
        }
    }
    for (graph.calls, 0..) |c, ci| {
        if (calleeVariantKeyForCall(graph, dec, summaries, elide_locals, key.takes_caller_arena, ci)) |ckey| {
            const target_clone = variant_map.get(ckey).?;
            try call_rewrite_by_stmt.put(c.stmt, .{
                .target = target_clone,
                .pass_arena = ckey.takes_caller_arena,
            });
        }
    }
    for (graph.rc_stmts) |rc| {
        if (elide_locals[rc.value_dense]) {
            try elide_rc_stmts.put(rc.stmt, {});
        }
    }

    const source_spec = store.getProcSpec(source_id);
    const source_body = source_spec.body.get().?;
    const source_args_len = store.getLocalSpan(source_spec.args).len;

    var variant_args = try std.ArrayList(LocalId).initCapacity(allocator, source_args_len);
    defer variant_args.deinit(allocator);

    var cloner = try BodyClone.BodyCloner(ArenaCloneRewriter).initWithAllocator(
        store,
        .{
            .alloc_storage_by_stmt = &alloc_storage_by_stmt,
            .call_rewrite_by_stmt = &call_rewrite_by_stmt,
            .elide_rc_stmts = &elide_rc_stmts,
            .stats = stats,
        },
        allocator,
    );
    defer cloner.deinit();

    for (0..source_args_len) |index| {
        const source_arg = GuardedList.at(store.getLocalSpan(source_spec.args), index);
        variant_args.appendAssumeCapacity(try cloner.mapLocal(source_arg));
    }

    const source_frame_len = store.getLocalSpan(source_spec.frame_locals).len;
    for (0..source_frame_len) |index| {
        _ = try cloner.mapLocal(GuardedList.at(store.getLocalSpan(source_spec.frame_locals), index));
    }

    const cloned_body = try cloner.cloneStmt(source_body);

    var frame_locals = try std.ArrayList(LocalId).initCapacity(allocator, cloner.new_locals.items.len);
    defer frame_locals.deinit(allocator);
    frame_locals.appendSliceAssumeCapacity(cloner.new_locals.items);
    std.mem.sort(LocalId, frame_locals.items, {}, localIdLessThan);
    const unique_len = uniqueSortedLocals(frame_locals.items);

    const args_span = try store.addLocalSpan(variant_args.items);
    const frame_span = try store.addLocalSpan(frame_locals.items[0..unique_len]);
    const join_points_span = try collectProcJoinPoints(allocator, store, cloned_body);

    const variant_ptr = store.getProcSpecPtr(variant_id);
    variant_ptr.args = args_span;
    variant_ptr.frame_locals = frame_span;
    variant_ptr.join_points = join_points_span;
    variant_ptr.body = .some(cloned_body);
}

/// Bypass every statement in `elided` across the procedure body of `proc_id`.
fn elideRcStmtsInProc(
    allocator: Allocator,
    store: *LirStore,
    proc_id: LirProcSpecId,
    elided: *const collections.DenseMap(CFStmtId, void),
) Allocator.Error!u32 {
    if (elided.count() == 0) return 0;
    const spec = store.getProcSpec(proc_id);
    const orig_body = spec.body.get() orelse return 0;

    const ResolveCtx = struct {
        store: *const LirStore,
        elided: *const collections.DenseMap(CFStmtId, void),
        fn resolve(self: @This(), start: CFStmtId) CFStmtId {
            var cur = start;
            while (self.elided.contains(cur)) {
                cur = BodyClone.linearNext(self.store.getCFStmt(cur));
            }
            return cur;
        }
    };
    const rctx: ResolveCtx = .{ .store = store, .elided = elided };

    var seen = collections.DenseMap(CFStmtId, void).init(allocator);
    defer seen.deinit();
    var work = std.ArrayList(CFStmtId).empty;
    defer work.deinit(allocator);

    const new_body = rctx.resolve(orig_body);
    store.getProcSpecPtr(proc_id).body = .some(new_body);
    const joins = store.getJoinPointSpanMut(spec.join_points);
    for (0..joins.len) |ji| {
        const jp = GuardedList.atPtr(joins, ji);
        jp.body = rctx.resolve(jp.body);
    }
    try seen.put(new_body, {});
    try work.append(allocator, new_body);

    const PushCtx = struct {
        seen: *collections.DenseMap(CFStmtId, void),
        work: *std.ArrayList(CFStmtId),
        allocator: Allocator,
        err: ?Allocator.Error = null,
        fn visit(self: *@This(), succ: CFStmtId) void {
            if (self.err != null) return;
            const gop = self.seen.getOrPut(succ) catch |e| {
                self.err = e;
                return;
            };
            if (!gop.found_existing) {
                self.work.append(self.allocator, succ) catch |e| {
                    self.err = e;
                };
            }
        }
    };

    while (work.pop()) |stmt_id| {
        BodyClone.redirectSuccessors(store, stmt_id, rctx, ResolveCtx.resolve);
        var pctx: PushCtx = .{ .seen = &seen, .work = &work, .allocator = allocator };
        BodyClone.forEachSuccessor(
            store,
            store.getCFStmtImmediate(stmt_id),
            .{ .switch_edges = .arms_only, .join_body = true },
            &pctx,
            PushCtx.visit,
        );
        if (pctx.err) |e| return e;
    }

    return @intCast(elided.count());
}

const MarkEntry = struct {
    slot: u16,
    depth: u16,
    join_id: ?JoinPointId,
};

fn isTerminalStmt(stmt: LIR.CFStmt) bool {
    return switch (stmt) {
        .ret, .crash, .expect_err, .runtime_error, .comptime_exhaustiveness_failed => true,
        .init_uninitialized,
        .assign_ref,
        .assign_literal,
        .assign_call,
        .assign_call_erased,
        .assign_packed_erased_fn,
        .assign_low_level,
        .assign_list,
        .assign_struct,
        .assign_tag,
        .store_struct,
        .store_tag,
        .set_local,
        .debug,
        .expect,
        .incref,
        .decref,
        .decref_if_initialized,
        .free,
        .arena_enter,
        .arena_exit,
        .switch_stmt,
        .switch_initialized_payload,
        .str_match,
        .str_match_set,
        .join,
        .jump,
        .dyn,
        => false,
    };
}

fn markEntriesEql(a: []const MarkEntry, b: []const MarkEntry) bool {
    if (a.len != b.len) return false;
    for (a, b) |ma, mb| {
        if (ma.slot != mb.slot or ma.depth != mb.depth) return false;
    }
    return true;
}

/// Build a linear chain of `arena_exit` / `arena_enter` statements terminating at `tail`.
fn emitTransitionChain(
    allocator: Allocator,
    store: *LirStore,
    from_stack: []const MarkEntry,
    to_stack: []const MarkEntry,
    backedge_loop: ?MarkEntry,
    is_terminal: bool,
    takes_caller_arena: bool,
    tail: CFStmtId,
    origin_template: LIR.StmtOrigin,
    stats: *RunStats,
) Allocator.Error!CFStmtId {
    var ops = std.ArrayList(LIR.CFStmt).empty;
    defer ops.deinit(allocator);

    if (is_terminal) {
        // Pop every open mark innermost-to-outermost; depth 0 uses `.deinit` for owning procs.
        var idx: usize = from_stack.len;
        while (idx > 0) {
            idx -= 1;
            const m = from_stack[idx];
            const mode: LIR.ArenaExitMode = if (!takes_caller_arena and m.depth == 0) .deinit else .reset;
            try ops.append(allocator, .{ .arena_exit = .{
                .mark_slot = m.slot,
                .depth = m.depth,
                .mode = mode,
                .next = tail,
            } });
            stats.arena_exit_stmts += 1;
        }
    } else if (backedge_loop) |bl| {
        // Exit any inner loops strictly deeper than `bl`, then reset `bl` retaining its first slab.
        var idx: usize = from_stack.len;
        while (idx > 0) {
            idx -= 1;
            const m = from_stack[idx];
            if (m.slot == bl.slot and m.depth == bl.depth) {
                try ops.append(allocator, .{ .arena_exit = .{
                    .mark_slot = m.slot,
                    .depth = m.depth,
                    .mode = .reset_retaining_first_slab,
                    .next = tail,
                } });
                stats.arena_exit_stmts += 1;
                break;
            }
            try ops.append(allocator, .{ .arena_exit = .{
                .mark_slot = m.slot,
                .depth = m.depth,
                .mode = .reset,
                .next = tail,
            } });
            stats.arena_exit_stmts += 1;
        }
    } else {
        // General edge transition: pop from `from_stack` down to common prefix, then push `to_stack`.
        var common: usize = 0;
        const min_len = @min(from_stack.len, to_stack.len);
        while (common < min_len and
            from_stack[common].slot == to_stack[common].slot and
            from_stack[common].depth == to_stack[common].depth)
        {
            common += 1;
        }
        var idx: usize = from_stack.len;
        while (idx > common) {
            idx -= 1;
            const m = from_stack[idx];
            try ops.append(allocator, .{ .arena_exit = .{
                .mark_slot = m.slot,
                .depth = m.depth,
                .mode = .reset,
                .next = tail,
            } });
            stats.arena_exit_stmts += 1;
        }
        for (to_stack[common..]) |m| {
            try ops.append(allocator, .{ .arena_enter = .{
                .mark_slot = m.slot,
                .depth = m.depth,
                .next = tail,
            } });
            stats.arena_enter_stmts += 1;
        }
    }

    if (ops.items.len == 0) return tail;

    var origin = origin_template;
    origin.kind = .arena_lower;

    var cur_next = tail;
    var k: usize = ops.items.len;
    while (k > 0) {
        k -= 1;
        var st = ops.items[k];
        switch (st) {
            .arena_enter => |*ae| ae.next = cur_next,
            .arena_exit => |*ax| ax.next = cur_next,
            .init_uninitialized,
            .assign_ref,
            .assign_literal,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .store_struct,
            .store_tag,
            .set_local,
            .debug,
            .expect,
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .jump,
            .ret,
            .crash,
            .dyn,
            => unreachable, // ops_buf holds only arena_enter and arena_exit
        }
        cur_next = try store.addCFStmt(st, origin);
    }
    return cur_next;
}

/// Insert exact LIFO `arena_enter` and `arena_exit` statements across `proc_id` and record
/// `ProcArenaInfo`.
fn insertArenaScopesInProc(
    allocator: Allocator,
    store: *LirStore,
    proc_id: LirProcSpecId,
    takes_caller_arena: bool,
    active_loop_joins: []const JoinPointId,
    stats: *RunStats,
) Allocator.Error!void {
    const spec = store.getProcSpec(proc_id);
    const orig_body = spec.body.get().?;

    // If a caller-arena clone has no inner active loop arenas, it needs zero marks of its own.
    if (takes_caller_arena and active_loop_joins.len == 0) {
        store.setProcArenaInfo(proc_id, .{ .takes_caller_arena = true, .mark_count = 0 });
        return;
    }

    // Pass 1: Collect all joins in this proc.
    var join_body_by_id = collections.DenseMap(JoinPointId, CFStmtId).init(allocator);
    defer join_body_by_id.deinit();
    var join_stmts = std.ArrayList(CFStmtId).empty;
    defer join_stmts.deinit(allocator);
    {
        var seen = collections.DenseMap(CFStmtId, void).init(allocator);
        defer seen.deinit();
        var stack = std.ArrayList(CFStmtId).empty;
        defer stack.deinit(allocator);
        try seen.put(orig_body, {});
        try stack.append(allocator, orig_body);

        const PushCtx = struct {
            seen: *collections.DenseMap(CFStmtId, void),
            stack: *std.ArrayList(CFStmtId),
            allocator: Allocator,
            err: ?Allocator.Error = null,
            fn visit(self: *@This(), succ: CFStmtId) void {
                if (self.err != null) return;
                const gop = self.seen.getOrPut(succ) catch |e| {
                    self.err = e;
                    return;
                };
                if (!gop.found_existing) {
                    self.stack.append(self.allocator, succ) catch |e| {
                        self.err = e;
                    };
                }
            }
        };

        while (stack.pop()) |stmt_id| {
            const stmt_ptr = store.getCFStmtImmediate(stmt_id);
            if (stmt_ptr.* == .join) {
                try join_body_by_id.put(stmt_ptr.join.id, stmt_ptr.join.body);
                try join_stmts.append(allocator, stmt_id);
            }
            var ctx: PushCtx = .{ .seen = &seen, .stack = &stack, .allocator = allocator };
            BodyClone.forEachSuccessor(
                store,
                stmt_ptr,
                .{ .switch_edges = .arms_only, .join_body = true },
                &ctx,
                PushCtx.visit,
            );
            if (ctx.err) |e| return e;
        }
    }

    // Pass 2: Build flow CFG.
    var cfg_stmts = std.ArrayList(CFStmtId).empty;
    defer cfg_stmts.deinit(allocator);
    var stmt_to_node = collections.DenseMap(CFStmtId, u32).init(allocator);
    defer stmt_to_node.deinit();
    var cfg_edges = std.ArrayList(FlowEdgeDense).empty;
    defer cfg_edges.deinit(allocator);
    var cfg_rev_edges = std.ArrayList(FlowEdgeDense).empty;
    defer cfg_rev_edges.deinit(allocator);

    {
        try stmt_to_node.put(orig_body, 0);
        try cfg_stmts.append(allocator, orig_body);

        const FlowCtx = struct {
            src_node: u32,
            stmt_to_node: *collections.DenseMap(CFStmtId, u32),
            cfg_stmts: *std.ArrayList(CFStmtId),
            cfg_edges: *std.ArrayList(FlowEdgeDense),
            cfg_rev_edges: *std.ArrayList(FlowEdgeDense),
            allocator: Allocator,

            fn addEdge(self: *@This(), target_stmt: CFStmtId) Allocator.Error!void {
                const gop = try self.stmt_to_node.getOrPut(target_stmt);
                if (!gop.found_existing) {
                    const idx: u32 = @intCast(self.cfg_stmts.items.len);
                    gop.value_ptr.* = idx;
                    try self.cfg_stmts.append(self.allocator, target_stmt);
                }
                const dst_node = gop.value_ptr.*;
                try self.cfg_edges.append(self.allocator, .{ .src = self.src_node, .dst = dst_node });
                try self.cfg_rev_edges.append(self.allocator, .{ .src = dst_node, .dst = self.src_node });
            }
        };

        var qi: usize = 0;
        while (qi < cfg_stmts.items.len) : (qi += 1) {
            const stmt_id = cfg_stmts.items[qi];
            const stmt = store.getCFStmt(stmt_id);
            var ctx: FlowCtx = .{
                .src_node = @intCast(qi),
                .stmt_to_node = &stmt_to_node,
                .cfg_stmts = &cfg_stmts,
                .cfg_edges = &cfg_edges,
                .cfg_rev_edges = &cfg_rev_edges,
                .allocator = allocator,
            };
            try BodyClone.forEachFlowSuccessor(store, stmt, &ctx, FlowCtx.addEdge);
            if (stmt == .jump) {
                const target_body = join_body_by_id.get(stmt.jump.target).?;
                try ctx.addEdge(target_body);
            }
        }
    }

    const node_count = cfg_stmts.items.len;
    var cfg_fwd = try buildCsr(allocator, node_count, cfg_edges.items);
    defer cfg_fwd.deinit(allocator);
    var cfg_rev = try buildCsr(allocator, node_count, cfg_rev_edges.items);
    defer cfg_rev.deinit(allocator);

    // Pass 3: Compute natural-loop node sets for each active loop join.
    const ActiveLoop = struct {
        join_id: JoinPointId,
        header_node: u32,
        slot: u16,
        member_count: u32,
        members: []bool,
    };
    var active_loops = std.ArrayList(ActiveLoop).empty;
    defer {
        for (active_loops.items) |al| allocator.free(al.members);
        active_loops.deinit(allocator);
    }

    const base_slot: u16 = if (takes_caller_arena) 0 else 1;
    const reach_avoiding = try allocator.alloc(bool, node_count);
    defer allocator.free(reach_avoiding);
    var rstack = std.ArrayList(u32).empty;
    defer rstack.deinit(allocator);

    for (active_loop_joins) |jid| {
        if (base_slot + active_loops.items.len >= std.math.maxInt(u15)) break;
        const body_stmt = join_body_by_id.get(jid) orelse continue;
        const h = stmt_to_node.get(body_stmt) orelse continue;
        if (h == 0) continue;

        // Deduplicate post-elision loop headers: if RC elision collapsed two active
        // loop headers onto the same CFStmtId, share one mark slot for that header.
        var dup_header = false;
        for (active_loops.items) |existing| {
            if (existing.header_node == h) {
                dup_header = true;
                break;
            }
        }
        if (dup_header) continue;

        @memset(reach_avoiding, false);
        rstack.clearRetainingCapacity();
        if (h != 0) {
            reach_avoiding[0] = true;
            try rstack.append(allocator, 0);
        }
        while (rstack.pop()) |u| {
            for (cfg_fwd.neighbors(u)) |succ| {
                if (succ == h or reach_avoiding[succ]) continue;
                reach_avoiding[succ] = true;
                try rstack.append(allocator, succ);
            }
        }

        const members = try allocator.alloc(bool, node_count);
        errdefer allocator.free(members);
        @memset(members, false);
        members[h] = true;
        var has_back = false;
        for (cfg_edges.items) |e| {
            if (e.dst != h or reach_avoiding[e.src]) continue;
            has_back = true;
            if (!members[e.src]) {
                members[e.src] = true;
                try rstack.append(allocator, e.src);
            }
        }
        if (!has_back) {
            allocator.free(members);
            continue;
        }
        while (rstack.pop()) |u| {
            for (cfg_rev.neighbors(u)) |pred| {
                if (!members[pred] and !reach_avoiding[pred]) {
                    members[pred] = true;
                    try rstack.append(allocator, pred);
                }
            }
        }
        var count: u32 = 0;
        for (members) |m| {
            if (m) count += 1;
        }
        const slot: u16 = base_slot + @as(u16, @intCast(active_loops.items.len));
        try active_loops.append(allocator, .{
            .join_id = jid,
            .header_node = h,
            .slot = slot,
            .member_count = count,
            .members = members,
        });
    }

    // Sort active loops outermost-first (descending `member_count`) so every node's open
    // mark stack is strictly ordered outermost-to-innermost.
    std.mem.sort(ActiveLoop, active_loops.items, {}, struct {
        fn gt(_: void, a: ActiveLoop, b: ActiveLoop) bool {
            if (a.member_count != b.member_count) return a.member_count > b.member_count;
            return @backingInt(a.join_id) < @backingInt(b.join_id);
        }
    }.gt);
    for (active_loops.items, 0..) |*al, idx| {
        al.slot = base_slot + @as(u16, @intCast(idx));
    }

    const mark_count: u15 = @intCast(base_slot + active_loops.items.len);
    store.setProcArenaInfo(proc_id, .{
        .takes_caller_arena = takes_caller_arena,
        .mark_count = mark_count,
    });
    if (@as(usize, mark_count) * 24 >= LIR.stack_probe_page_size) {
        store.getProcSpecPtr(proc_id).stack_probe = .required;
    }
    if (mark_count == 0) return;

    // Build per-node exact open mark stack `node_stacks[n]`.
    const node_stacks = try allocator.alloc([]MarkEntry, node_count);
    defer {
        for (node_stacks) |s| allocator.free(s);
        allocator.free(node_stacks);
    }
    var tmp_stack = std.ArrayList(MarkEntry).empty;
    defer tmp_stack.deinit(allocator);

    for (0..node_count) |ni| {
        tmp_stack.clearRetainingCapacity();
        if (!takes_caller_arena) {
            try tmp_stack.append(allocator, .{ .slot = 0, .depth = 0, .join_id = null });
        }
        for (active_loops.items) |al| {
            if (al.members[ni]) {
                try tmp_stack.append(allocator, .{
                    .slot = al.slot,
                    .depth = @intCast(tmp_stack.items.len),
                    .join_id = al.join_id,
                });
            }
        }
        node_stacks[ni] = try allocator.dupe(MarkEntry, tmp_stack.items);
    }

    // Helper: detect if edge `u -> v` is a backedge to an active loop header `v`.
    const findBackedgeLoop = struct {
        fn find(loops: []const ActiveLoop, stack_u: []const MarkEntry, v: u32) ?MarkEntry {
            for (loops) |al| {
                if (al.header_node == v) {
                    for (stack_u) |m| {
                        if (m.slot == al.slot) return m;
                    }
                }
            }
            return null;
        }
    }.find;

    // Pass 4: Build pre-wrappers for terminals (`ret`, `crash`, etc.) and `jump` nodes.
    // `entry_of[n]` is the CFStmtId incoming edges to node `n` should target.
    const entry_of = try allocator.alloc(CFStmtId, node_count);
    defer allocator.free(entry_of);
    for (cfg_stmts.items, 0..) |stmt_id, ni| {
        entry_of[ni] = stmt_id;
    }

    for (cfg_stmts.items, 0..) |stmt_id, ni| {
        const stmt = store.getCFStmt(stmt_id);
        const orig = store.stmtOrigin(stmt_id);
        if (isTerminalStmt(stmt)) {
            entry_of[ni] = try emitTransitionChain(
                allocator,
                store,
                node_stacks[ni],
                &.{},
                null,
                true,
                takes_caller_arena,
                stmt_id,
                orig,
                stats,
            );
        } else if (stmt == .jump) {
            const target_body = join_body_by_id.get(stmt.jump.target).?;
            const dst_node = stmt_to_node.get(target_body).?;
            const bl = findBackedgeLoop(active_loops.items, node_stacks[ni], dst_node);
            entry_of[ni] = try emitTransitionChain(
                allocator,
                store,
                node_stacks[ni],
                node_stacks[dst_node],
                bl,
                false,
                takes_caller_arena,
                stmt_id,
                orig,
                stats,
            );
        }
    }

    // Pass 5: Splice edge transitions on every non-`jump`, non-terminal CFG edge `u -> v`.
    const spliceEdge = struct {
        fn apply(
            alloc: Allocator,
            st: *LirStore,
            s_to_n: *const collections.DenseMap(CFStmtId, u32),
            stacks: []const []MarkEntry,
            entries: []const CFStmtId,
            loops: []const ActiveLoop,
            u_node: u32,
            v_stmt: CFStmtId,
            tca: bool,
            origin: LIR.StmtOrigin,
            st_stats: *RunStats,
        ) Allocator.Error!CFStmtId {
            const v_node = s_to_n.get(v_stmt) orelse return v_stmt;
            const target_entry = entries[v_node];
            const bl = findBackedgeLoop(loops, stacks[u_node], v_node);
            return try emitTransitionChain(
                alloc,
                st,
                stacks[u_node],
                stacks[v_node],
                bl,
                false,
                tca,
                target_entry,
                origin,
                st_stats,
            );
        }
    }.apply;

    for (cfg_stmts.items, 0..) |u_stmt, u_idx| {
        const u_node: u32 = @intCast(u_idx);
        const stmt_copy = store.getCFStmt(u_stmt);
        const orig = store.stmtOrigin(u_stmt);

        switch (stmt_copy) {
            inline .init_uninitialized,
            .assign_ref,
            .assign_literal,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .store_struct,
            .store_tag,
            .set_local,
            .debug,
            .expect,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .arena_enter,
            .arena_exit,
            => |s| {
                const new_next = try spliceEdge(allocator, store, &stmt_to_node, node_stacks, entry_of, active_loops.items, u_node, s.next, takes_caller_arena, orig, stats);
                BodyClone.setLinearNext(store.getCFStmtPtr(u_stmt), new_next);
            },
            .join => |s| {
                const new_rem = try spliceEdge(allocator, store, &stmt_to_node, node_stacks, entry_of, active_loops.items, u_node, s.remainder, takes_caller_arena, orig, stats);
                store.getCFStmtPtr(u_stmt).join.remainder = new_rem;
            },
            .switch_stmt => |s| {
                const branch_count = store.getCFSwitchBranches(s.branches).len;
                for (0..branch_count) |bi| {
                    const old_body = GuardedList.at(store.getCFSwitchBranches(s.branches), bi).body;
                    const new_body = try spliceEdge(allocator, store, &stmt_to_node, node_stacks, entry_of, active_loops.items, u_node, old_body, takes_caller_arena, orig, stats);
                    GuardedList.atPtr(store.getCFSwitchBranchesMut(s.branches), bi).body = new_body;
                }
                const new_def = try spliceEdge(allocator, store, &stmt_to_node, node_stacks, entry_of, active_loops.items, u_node, s.default_branch, takes_caller_arena, orig, stats);
                const sw_ptr = &store.getCFStmtPtr(u_stmt).switch_stmt;
                sw_ptr.default_branch = new_def;
                if (s.continuation) |cont| {
                    if (stmt_to_node.get(cont)) |cn| {
                        sw_ptr.continuation = if (markEntriesEql(node_stacks[u_node], node_stacks[cn])) entry_of[cn] else null;
                    } else {
                        sw_ptr.continuation = null;
                    }
                }
            },
            .switch_initialized_payload => |s| {
                const new_init = try spliceEdge(allocator, store, &stmt_to_node, node_stacks, entry_of, active_loops.items, u_node, s.initialized_branch, takes_caller_arena, orig, stats);
                const new_uninit = try spliceEdge(allocator, store, &stmt_to_node, node_stacks, entry_of, active_loops.items, u_node, s.uninitialized_branch, takes_caller_arena, orig, stats);
                const sw_ptr = &store.getCFStmtPtr(u_stmt).switch_initialized_payload;
                sw_ptr.initialized_branch = new_init;
                sw_ptr.uninitialized_branch = new_uninit;
            },
            .str_match => |s| {
                const new_m = try spliceEdge(allocator, store, &stmt_to_node, node_stacks, entry_of, active_loops.items, u_node, s.on_match, takes_caller_arena, orig, stats);
                const new_miss = try spliceEdge(allocator, store, &stmt_to_node, node_stacks, entry_of, active_loops.items, u_node, s.on_miss, takes_caller_arena, orig, stats);
                const sm_ptr = &store.getCFStmtPtr(u_stmt).str_match;
                sm_ptr.on_match = new_m;
                sm_ptr.on_miss = new_miss;
            },
            .str_match_set => |s| {
                const arm_count = store.getStrMatchArms(s.arms).len;
                for (0..arm_count) |ai| {
                    const old_m = GuardedList.at(store.getStrMatchArms(s.arms), ai).on_match;
                    const new_m = try spliceEdge(allocator, store, &stmt_to_node, node_stacks, entry_of, active_loops.items, u_node, old_m, takes_caller_arena, orig, stats);
                    GuardedList.atPtr(store.getStrMatchArmsMut(s.arms), ai).on_match = new_m;
                }
                const new_miss = try spliceEdge(allocator, store, &stmt_to_node, node_stacks, entry_of, active_loops.items, u_node, s.on_miss, takes_caller_arena, orig, stats);
                store.getCFStmtPtr(u_stmt).str_match_set.on_miss = new_miss;
            },
            .jump,
            .ret,
            .crash,
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            => {},
            .dyn => unreachable, // rejected during buildProcGraph
        }
    }

    // Update any `join.body` (and matching `LirProcSpec.join_points` entry) whose
    // original statement received a pre-wrapper (`entry_of`).
    for (join_stmts.items) |j_stmt| {
        const old_body = store.getCFStmtImmediate(j_stmt).join.body;
        if (stmt_to_node.get(old_body)) |bn| {
            store.getCFStmtPtr(j_stmt).join.body = entry_of[bn];
        }
    }
    const proc_joins = store.getJoinPointSpanMut(store.getProcSpec(proc_id).join_points);
    for (0..proc_joins.len) |ji| {
        const jp = GuardedList.atPtr(proc_joins, ji);
        if (stmt_to_node.get(jp.body)) |bn| {
            jp.body = entry_of[bn];
        }
    }

    // Pass 6: Prepend proc-entry transition (`[] -> node_stacks[0]`) onto `entry_of[0]`.
    const new_proc_entry = try emitTransitionChain(
        allocator,
        store,
        &.{},
        node_stacks[0],
        null,
        false,
        takes_caller_arena,
        entry_of[0],
        store.stmtOrigin(orig_body),
        stats,
    );
    store.getProcSpecPtr(proc_id).body = .some(new_proc_entry);
}

/// Run the post-ARC scoped-arena lowering pass over all procedures in `store`.
///
/// Rewrites eligible allocations, specializes demanded caller-arena callees, drops RC
/// statements on proven pure-promoted components, and inserts explicit LIFO
/// `arena_enter` / `arena_exit` statements with `ProcArenaInfo` metadata.
pub fn run(
    allocator: Allocator,
    store: *LirStore,
    layouts: *const layout_mod.Store,
) Allocator.Error!RunStats {
    var stats: RunStats = .{};
    const orig_proc_count = store.procSpecCount();
    if (orig_proc_count == 0) return stats;

    var ptr_cache = try PtrLayoutCache.init(allocator, layouts);
    defer ptr_cache.deinit(allocator);

    // Phase 0: Build per-procedure post-ARC CFG + value-flow graphs.
    const graphs = try allocator.alloc(ProcGraph, orig_proc_count);
    for (graphs, 0..) |*g, i| {
        g.* = .{ .proc_id = @fromBackingInt(@intCast(i)) };
    }
    defer {
        for (graphs) |*g| g.deinit(allocator);
        allocator.free(graphs);
    }

    for (0..orig_proc_count) |pi| {
        graphs[pi] = try buildProcGraph(allocator, store, layouts, &ptr_cache, @fromBackingInt(@intCast(pi)));
    }

    // Phase 1: Strictly monotone interprocedural fixpoint for escape, taint, and heap sources.
    const summaries = try allocator.alloc(ProcSummary, orig_proc_count);
    defer allocator.free(summaries);
    for (0..orig_proc_count) |pi| {
        if (graphs[pi].is_analyzable) {
            summaries[pi] = .{
                .is_analyzable = true,
                .param_escape = @splat(EscapeState.none),
                .param_heap_tainted = 0,
                .return_alloc_escape = EscapeState.none,
                .return_may_carry_non_param_heap = false,
                .return_may_carry_param = false,
                .has_local_allocs = graphs[pi].allocs.len > 0,
                .has_return_arena_alloc = false,
                .return_arena_unbounded = false,
                .param_count = graphs[pi].param_count,
            };
        } else {
            summaries[pi] = .{
                .is_analyzable = false,
                .param_count = graphs[pi].param_count,
            };
        }
    }

    const phase1_results = try allocator.alloc(?ProcPhase1Result, orig_proc_count);
    @memset(phase1_results, null);
    defer {
        for (phase1_results) |*r| {
            if (r.*) |*res| res.deinit(allocator);
        }
        allocator.free(phase1_results);
    }

    while (true) {
        var changed = false;
        for (0..orig_proc_count) |pi| {
            if (!graphs[pi].is_analyzable) continue;
            var res = try solveProcPhase1(allocator, &graphs[pi], summaries);
            if (!res.summary.eql(summaries[pi])) {
                summaries[pi] = res.summary;
                changed = true;
            }
            if (phase1_results[pi]) |*old| old.deinit(allocator);
            phase1_results[pi] = res;
        }
        if (!changed) break;
    }

    // Phase 2: Monotone least fixpoint for `has_return_arena_alloc` (discovering pure
    // returning arena callees, including recursive and TRMC returning-loop builders like `make_tree`).
    while (true) {
        var changed = false;
        for (0..orig_proc_count) |pi| {
            if (!graphs[pi].is_analyzable) continue;
            if (summaries[pi].has_return_arena_alloc) continue;
            const res = &phase1_results[pi].?;
            var has_ret_alloc = false;
            for (graphs[pi].allocs) |a| {
                const d = a.target_dense;
                if (!res.local_taint[d] and res.escape[d].may_return and !res.escape[d].escapes_extern) {
                    has_ret_alloc = true;
                    break;
                }
            }
            if (!has_ret_alloc) {
                for (graphs[pi].calls) |c| {
                    if (!c.is_ordinary) continue;
                    const d = c.target_dense;
                    if (graphs[pi].local_is_ptr[d] and
                        !res.local_taint[d] and
                        res.escape[d].may_return and
                        !res.escape[d].escapes_extern and
                        summaries[@backingInt(c.callee)].isCallerArenaCallee())
                    {
                        has_ret_alloc = true;
                        break;
                    }
                }
            }
            if (has_ret_alloc) {
                summaries[pi].has_return_arena_alloc = true;
                changed = true;
            }
        }
        if (!changed) break;
    }

    // Phase 2b: Exact cyclic-amortization classification (`return_arena_unbounded`).
    // A caller-arena callee has an asymptotically unbounded arena workload iff it allocates
    // inside a CFG cycle (returning loop or inner `loop_iter_arena`), participates in a
    // returning-caller-arena call cycle (self or mutual recursion), or transitively calls
    // an unbounded caller-arena callee.
    try computeReturnArenaUnbounded(allocator, graphs, phase1_results, summaries);

    // Phase 3: Compute per-procedure promotion & RC-elision decisions.
    const decisions = try allocator.alloc(ProcDecision, orig_proc_count);
    for (decisions) |*d| d.* = .{};
    defer {
        for (decisions) |*d| d.deinit(allocator);
        allocator.free(decisions);
    }
    for (0..orig_proc_count) |pi| {
        if (!graphs[pi].is_analyzable) continue;
        decisions[pi] = try buildProcDecision(allocator, &graphs[pi], &phase1_results[pi].?, summaries);
    }

    // Phase 4: Transitive demand for specialized variants `(proc, takes_caller_arena, arena_param_mask)`.
    var variant_map = std.AutoArrayHashMapUnmanaged(VariantKey, LirProcSpecId){};
    defer variant_map.deinit(allocator);
    var variant_work = std.ArrayList(VariantKey).empty;
    defer variant_work.deinit(allocator);

    for (0..orig_proc_count) |pi| {
        if (!graphs[pi].is_analyzable) continue;
        for (0..graphs[pi].calls.len) |ci| {
            if (calleeVariantKeyForCall(&graphs[pi], &decisions[pi], summaries, decisions[pi].elide_local_orig, false, ci)) |ckey| {
                decisions[pi].has_any_change_orig = true;
                const gop = try variant_map.getOrPut(allocator, ckey);
                if (!gop.found_existing) {
                    gop.value_ptr.* = undefined; // reserved below before Phase 5
                    try variant_work.append(allocator, ckey);
                }
            }
        }
    }
    while (variant_work.pop()) |vkey| {
        const pi = vkey.proc;
        const elide = try computeVariantElideLocals(allocator, &graphs[pi], &phase1_results[pi].?, &decisions[pi], vkey.takes_caller_arena, vkey.arena_param_mask);
        defer allocator.free(elide);
        for (0..graphs[pi].calls.len) |ci| {
            if (calleeVariantKeyForCall(&graphs[pi], &decisions[pi], summaries, elide, vkey.takes_caller_arena, ci)) |ckey| {
                const gop = try variant_map.getOrPut(allocator, ckey);
                if (!gop.found_existing) {
                    gop.value_ptr.* = undefined; // reserved below before Phase 5
                    try variant_work.append(allocator, ckey);
                }
            }
        }
    }

    // Reserve LirProcSpecIds for all demanded clones before cloning bodies so recursive
    // and mutually recursive arena calls resolve in a single pass.
    for (variant_map.keys(), variant_map.values()) |vkey, *slot| {
        const src_id: LirProcSpecId = @fromBackingInt(vkey.proc);
        const src_spec = store.getProcSpec(src_id);
        var tag_buf: [32]u8 = undefined;
        const tag = std.fmt.bufPrint(&tag_buf, "a{d}_m{x}", .{
            @intFromBool(vkey.takes_caller_arena),
            vkey.arena_param_mask,
        }) catch unreachable; // "a0_m" + up to 16 hex digits <= 20 bytes < 32
        const variant_id = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = src_spec.identity.derived("scoped-arena", tag),
            .code_key = if (src_spec.code_key) |k| (LIR.ProcIdentity{ .bytes = k }).derived("scoped-arena", tag).bytes else null,
            .args = src_spec.args,
            .frame_locals = src_spec.frame_locals,
            .body = .none,
            .ret_layout = src_spec.ret_layout,
            .abi = .roc,
            .emission_unit = src_spec.emission_unit,
            .tail_transform = src_spec.tail_transform,
            .shapes = src_spec.shapes,
            .stack_probe = src_spec.stack_probe,
        }, store.procLoc(src_id));
        try store.copyProcDebugInfo(variant_id, src_id);
        slot.* = variant_id;
        stats.callee_arena_clones += 1;
    }

    // Phase 5: Clone demanded specialized variants BEFORE mutating original procedures.
    for (variant_map.keys(), variant_map.values()) |vkey, variant_id| {
        const pi = vkey.proc;
        try cloneVariantProc(
            allocator,
            store,
            vkey,
            variant_id,
            &graphs[pi],
            &phase1_results[pi].?,
            &decisions[pi],
            summaries,
            &variant_map,
            &stats,
        );
        var added_stack_bytes: usize = 0;
        for (graphs[pi].allocs, 0..) |a, ai| {
            if (decisions[pi].alloc_classes[ai] == .stack_promote) {
                added_stack_bytes +|= boxPayloadByteSize(store, layouts, a.target_local);
            }
        }
        if (vkey.takes_caller_arena or decisions[pi].uses_arena_orig) {
            try insertArenaScopesInProc(
                allocator,
                store,
                variant_id,
                vkey.takes_caller_arena,
                if (vkey.takes_caller_arena) decisions[pi].active_loops_clone else decisions[pi].active_loops_orig,
                &stats,
            );
            const clone_info = store.procArenaInfo(variant_id);
            if (!vkey.takes_caller_arena) added_stack_bytes +|= 40;
            added_stack_bytes +|= @as(usize, clone_info.mark_count) * 24;
        }
        if (added_stack_bytes >= LIR.stack_probe_page_size) {
            store.getProcSpecPtr(variant_id).stack_probe = .required;
        }
    }

    // Phase 6: Mutate original procedures (stamp storage, rewrite pass_arena calls, elide
    // RC on pure-promoted components, and insert explicit LIFO arena scopes).
    var elide_rc_map = collections.DenseMap(CFStmtId, void).init(allocator);
    defer elide_rc_map.deinit();

    for (0..orig_proc_count) |pi| {
        if (!graphs[pi].is_analyzable) continue;
        if (!decisions[pi].has_any_change_orig) continue;
        const proc_id: LirProcSpecId = @fromBackingInt(@intCast(pi));

        var added_stack_bytes: usize = 0;
        for (graphs[pi].allocs, 0..) |a, ai| {
            switch (decisions[pi].alloc_classes[ai]) {
                .heap, .callee_return_arena_candidate => {},
                .stack_promote => {
                    try stampLowLevelStorage(store, a.stmt, .stack_frame);
                    added_stack_bytes +|= boxPayloadByteSize(store, layouts, a.target_local);
                    stats.stack_promoted_allocs += 1;
                },
                .proc_scoped_arena => {
                    switch (store.getCFStmtPtr(a.stmt).*) {
                        .assign_low_level => try stampLowLevelStorage(store, a.stmt, .scoped_arena),
                        .assign_list => |*al| al.storage = .scoped_arena,
                        .init_uninitialized,
                        .assign_ref,
                        .assign_literal,
                        .assign_call,
                        .assign_call_erased,
                        .assign_packed_erased_fn,
                        .assign_struct,
                        .assign_tag,
                        .store_struct,
                        .store_tag,
                        .set_local,
                        .debug,
                        .expect,
                        .expect_err,
                        .runtime_error,
                        .comptime_exhaustiveness_failed,
                        .incref,
                        .decref,
                        .decref_if_initialized,
                        .free,
                        .arena_enter,
                        .arena_exit,
                        .switch_stmt,
                        .switch_initialized_payload,
                        .str_match,
                        .str_match_set,
                        .join,
                        .jump,
                        .ret,
                        .crash,
                        .dyn,
                        => unreachable, // allocs contains only assign_low_level or assign_list
                    }
                    stats.proc_arena_allocs += 1;
                },
                .loop_iter_arena => {
                    switch (store.getCFStmtPtr(a.stmt).*) {
                        .assign_low_level => try stampLowLevelStorage(store, a.stmt, .scoped_arena),
                        .assign_list => |*al| al.storage = .scoped_arena,
                        .init_uninitialized,
                        .assign_ref,
                        .assign_literal,
                        .assign_call,
                        .assign_call_erased,
                        .assign_packed_erased_fn,
                        .assign_struct,
                        .assign_tag,
                        .store_struct,
                        .store_tag,
                        .set_local,
                        .debug,
                        .expect,
                        .expect_err,
                        .runtime_error,
                        .comptime_exhaustiveness_failed,
                        .incref,
                        .decref,
                        .decref_if_initialized,
                        .free,
                        .arena_enter,
                        .arena_exit,
                        .switch_stmt,
                        .switch_initialized_payload,
                        .str_match,
                        .str_match_set,
                        .join,
                        .jump,
                        .ret,
                        .crash,
                        .dyn,
                        => unreachable, // allocs contains only assign_low_level or assign_list
                    }
                    stats.loop_arena_allocs += 1;
                },
            }
        }

        for (graphs[pi].calls, 0..) |c, ci| {
            if (calleeVariantKeyForCall(&graphs[pi], &decisions[pi], summaries, decisions[pi].elide_local_orig, false, ci)) |ckey| {
                const target_clone = variant_map.get(ckey).?;
                try stampArenaCall(store, c.stmt, target_clone, ckey.takes_caller_arena);
                if (ckey.takes_caller_arena) stats.pass_arena_calls += 1;
            }
        }

        elide_rc_map.clearRetainingCapacity();
        for (graphs[pi].rc_stmts) |rc| {
            if (decisions[pi].elide_local_orig[rc.value_dense]) {
                try elide_rc_map.put(rc.stmt, {});
            }
        }
        stats.elided_rc_stmts += try elideRcStmtsInProc(allocator, store, proc_id, &elide_rc_map);

        if (decisions[pi].uses_arena_orig) {
            try insertArenaScopesInProc(
                allocator,
                store,
                proc_id,
                false,
                decisions[pi].active_loops_orig,
                &stats,
            );
            const orig_info = store.procArenaInfo(proc_id);
            // `ScopedArena` struct (40B on 64-bit) + `mark_count` saved `Mark`s (24B each).
            added_stack_bytes +|= 40;
            added_stack_bytes +|= @as(usize, orig_info.mark_count) * 24;
        }
        if (added_stack_bytes >= LIR.stack_probe_page_size) {
            store.getProcSpecPtr(proc_id).stack_probe = .required;
        }
    }

    return stats;
}

// Genuinely Independent Structural Certifier (shares ZERO analysis helpers with `run`)

const CertMark = struct {
    slot: u16,
    depth: u16,
};

fn certMarkStacksEql(a: []const CertMark, b: []const CertMark) bool {
    if (a.len != b.len) return false;
    for (a, b) |ma, mb| {
        if (ma.slot != mb.slot or ma.depth != mb.depth) return false;
    }
    return true;
}

fn certLayoutHasPtr(layouts: *const layout_mod.Store, idx: layout_mod.Idx, visiting: []u8) bool {
    if (idx == .opaque_ptr) return true;
    const raw: usize = @backingInt(idx);
    std.debug.assert(raw < visiting.len);
    if (visiting[raw] == 1) return false;
    if (visiting[raw] == 2 or visiting[raw] == 3) return true;
    visiting[raw] = 3;
    const lv = layouts.getLayout(idx);
    const has: bool = switch (lv.tag) {
        .scalar => switch (lv.getScalar().tag) {
            .str, .opaque_ptr => true,
            .int, .frac, .vector => false,
        },
        .box, .box_of_zst, .list, .list_of_zst, .ptr, .erased_callable, .dynamic => true,
        .struct_ => blk: {
            const info = layouts.getStructInfo(lv);
            if (info.contains_refcounted) break :blk true;
            for (0..info.fields.len) |fi| {
                const fld = info.fields.get(@intCast(fi));
                if (fld.is_padding) continue;
                if (certLayoutHasPtr(layouts, fld.layout, visiting)) break :blk true;
            }
            break :blk false;
        },
        .tag_union => blk: {
            const info = layouts.getTagUnionInfo(lv);
            if (info.contains_refcounted) break :blk true;
            for (0..info.variants.len) |vi| {
                if (certLayoutHasPtr(layouts, info.variants.get(@intCast(vi)).payload_layout, visiting)) break :blk true;
            }
            break :blk false;
        },
        .closure => certLayoutHasPtr(layouts, lv.getClosure().captures_layout_idx, visiting),
        .zst, .hole => false,
    };
    visiting[raw] = if (has) 2 else 1;
    return has;
}

fn certIsNonZstBoxLayout(store: *const LirStore, layouts: *const layout_mod.Store, local: LocalId) bool {
    const lv = layouts.getLayout(store.localLayout(local));
    if (lv.tag != .box) return false;
    const elem_idx: layout_mod.Idx = @fromBackingInt(lv.data);
    std.debug.assert(@backingInt(elem_idx) < layouts.layouts.len());
    return layouts.layoutSizeAlign(layouts.getLayout(elem_idx)).size > 0;
}

fn certIsNonZstListLayout(store: *const LirStore, layouts: *const layout_mod.Store, local: LocalId) bool {
    const lv = layouts.getLayout(store.localLayout(local));
    if (lv.tag != .list) return false;
    const elem_idx: layout_mod.Idx = @fromBackingInt(lv.data);
    std.debug.assert(@backingInt(elem_idx) < layouts.layouts.len());
    return layouts.layoutSizeAlign(layouts.getLayout(elem_idx)).size > 0;
}

fn certIsStrLayout(store: *const LirStore, layouts: *const layout_mod.Store, local: LocalId) bool {
    const lv = layouts.getLayout(store.localLayout(local));
    return lv.tag == .scalar and lv.getScalar().tag == .str;
}

fn certHeaderAnalyzable(spec: LIR.LirProcSpec) bool {
    return spec.body.get() != null and
        spec.hosted.get() == null and
        !spec.external and
        spec.abi == .roc and
        !spec.is_static_initializer and
        spec.erased_reuse_arg == .none and
        spec.erased_capture_arg == .none and
        spec.dyn_result == .none and
        !spec.may_leave_pending and
        !spec.uses_pending_cell and
        !spec.reads_caller_drives and
        !spec.tail_carry and
        spec.tail_group == .none;
}

/// Independently verifies that a non-analyzable procedure body contains zero
/// arena statements, zero promoted storage stamps, zero `pass_arena` calls,
/// zero calls to `takes_caller_arena` procedures, and zero value escapes of
/// `takes_caller_arena` procedures (via `proc_ref`, `assign_packed_erased_fn`,
/// or `dyn(.closure)`).
fn verifyNonAnalyzableBody(
    allocator: Allocator,
    store: *const LirStore,
    entry_stmt: CFStmtId,
) VerifyError!void {
    var seen = collections.DenseMap(CFStmtId, void).init(allocator);
    defer seen.deinit();
    var st = std.ArrayList(CFStmtId).empty;
    defer st.deinit(allocator);
    try seen.put(entry_stmt, {});
    try st.append(allocator, entry_stmt);

    const Ctx = struct {
        seen: *collections.DenseMap(CFStmtId, void),
        st: *std.ArrayList(CFStmtId),
        allocator: Allocator,
        err: ?Allocator.Error = null,
        fn v(self: *@This(), succ: CFStmtId) void {
            if (self.err != null) return;
            const gop = self.seen.getOrPut(succ) catch |e| {
                self.err = e;
                return;
            };
            if (!gop.found_existing) {
                self.st.append(self.allocator, succ) catch |e| {
                    self.err = e;
                };
            }
        }
    };

    while (st.pop()) |sid| {
        const sp = store.getCFStmtImmediate(sid);
        switch (sp.*) {
            .arena_enter, .arena_exit => return error.NonAnalyzableProcMutated,
            .assign_low_level => |ll| {
                if (store.stmtRowOrDefault(ll.extra).alloc_storage != .heap) {
                    return error.NonAnalyzableProcMutated;
                }
            },
            .assign_list => |al| {
                if (al.storage != .heap) return error.NonAnalyzableProcMutated;
            },
            .assign_call => |ac| {
                if (store.stmtRowOrDefault(ac.extra).pass_arena) {
                    return error.NonAnalyzableProcMutated;
                }
                if (store.procArenaInfo(ac.proc).takes_caller_arena) {
                    return error.PassArenaAbiMismatch;
                }
            },
            .assign_literal => |al| {
                if (al.value == .proc_ref and store.procArenaInfo(al.value.proc_ref).takes_caller_arena) {
                    return error.CallerArenaProcEscapedAsValue;
                }
            },
            .assign_packed_erased_fn => |ap| {
                if (store.procArenaInfo(store.stmtRow(ap.data).proc).takes_caller_arena) {
                    return error.CallerArenaProcEscapedAsValue;
                }
            },
            .dyn => |d| {
                const dop = store.stmtRow(d.data);
                if (dop == .closure and store.procArenaInfo(dop.closure.proc).takes_caller_arena) {
                    return error.CallerArenaProcEscapedAsValue;
                }
            },
            .init_uninitialized,
            .assign_ref,
            .assign_call_erased,
            .assign_struct,
            .assign_tag,
            .store_struct,
            .store_tag,
            .set_local,
            .debug,
            .expect,
            .expect_err,
            .crash,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .jump,
            .ret,
            => {},
        }
        var c: Ctx = .{ .seen = &seen, .st = &st, .allocator = allocator };
        BodyClone.forEachSuccessor(store, sp, .{ .switch_edges = .arms_only, .join_body = true }, &c, Ctx.v);
        if (c.err) |e| return e;
    }
}

fn certLowLevelArenaSafe(op: LIR.LowLevel, rc: LIR.LowLevel.RcEffect) bool {
    if (op == .box_box or
        op == .box_alloc_zeroed or
        op == .list_with_capacity or
        op == .list_reserve or
        op == .list_reserve_for_append or
        op == .list_append_unsafe or
        op == .list_concat or
        op == .str_with_capacity or
        op == .str_concat or
        op == .str_append or
        op == .str_reserve or
        op == .box_unbox_borrowed or
        op == .list_get_unsafe or
        op == .ptr_alloca or
        op == .ptr_cast or
        op == .ptr_store or
        op == .ptr_load)
    {
        return true;
    }
    if (op == .crash) {
        return false;
    }
    if (op.observesRefcount() or op.mutatesMemory()) return false;
    return !rc.may_allocate and
        !rc.may_retain_or_release and
        rc.may_runtime_uniqueness_check_args == 0 and
        rc.consume_args == 0 and
        rc.retain_args == 0 and
        rc.result_shares_args == 0 and
        !rc.retain_result;
}

const CertProcSummary = struct {
    analyzable: bool = false,
    param_count: u32 = 0,
    param_extern: u64 = std.math.maxInt(u64),
    param_returns: u64 = std.math.maxInt(u64),
    param_tainted: u64 = std.math.maxInt(u64),
    ret_has_heap: bool = true,
    ret_has_param: bool = true,
};

const CertProcData = struct {
    analyzable: bool = false,
    has_promoted_or_arena: bool = false,
    takes_caller_arena: bool = false,
    mark_count: u16 = 0,
    param_count: u32 = 0,
    cfg_stmts: []CFStmtId = &.{},
    cfg_edges: []FlowEdgeDense = &.{},
    node_stacks: [][]CertMark = &.{},
    local_ids: []LocalId = &.{},
    local_is_ptr: []bool = &.{},
    local_is_raw_ptr: []bool = &.{},
    param_dense: [max_tracked_params]?u32 = @splat(null),
    ret_locals: []u32 = &.{},
    ptr_store_dests: []u32 = &.{},
    base_extern: []bool = &.{},
    base_ret: []bool = &.{},
    base_taint: []bool = &.{},
    base_rc: []bool = &.{},
    base_heap_src: []bool = &.{},
    undir_edges: []FlowEdgeDense = &.{},
    fwd_edges: []FlowEdgeDense = &.{},
    promoted_sites: []struct {
        node: u32,
        target_dense: u32,
        storage: LIR.AllocStorage,
        is_call: bool,
    } = &.{},
    calls: []struct {
        callee: LirProcSpecId,
        target_dense: u32,
        arg_start: u32,
        arg_len: u32,
        ordinary: bool,
        pass_arena: bool,
    } = &.{},
    call_args: []u32 = &.{},

    fn deinit(self: *CertProcData, allocator: Allocator) void {
        allocator.free(self.cfg_stmts);
        allocator.free(self.cfg_edges);
        for (self.node_stacks) |s| allocator.free(s);
        allocator.free(self.node_stacks);
        allocator.free(self.local_ids);
        allocator.free(self.local_is_ptr);
        allocator.free(self.local_is_raw_ptr);
        allocator.free(self.ret_locals);
        allocator.free(self.ptr_store_dests);
        allocator.free(self.base_extern);
        allocator.free(self.base_ret);
        allocator.free(self.base_taint);
        allocator.free(self.base_rc);
        allocator.free(self.base_heap_src);
        allocator.free(self.undir_edges);
        allocator.free(self.fwd_edges);
        allocator.free(self.promoted_sites);
        allocator.free(self.calls);
        allocator.free(self.call_args);
        self.* = .{};
    }
};

/// Genuinely independent structural and soundness certifier for lowered scoped-arena LIR.
///
/// Independently verifies every procedure in `store`:
/// 1. Exact LIFO mark-stack discipline (`hTop`) across all CFG edges, merges, and terminals.
/// 2. Active-arena requirement on every `.scoped_arena` allocation and `pass_arena` call.
/// 3. Exact ABI agreement: `CallExtra.pass_arena == ProcArenaInfo.takes_caller_arena`.
/// 4. Non-ZST box requirement on `.stack_frame` allocations.
/// 5. Zero remaining RC statements, zero heap sources, zero incompatible ops, zero
///    tainted callee arguments, and zero invalid escapes in any promoted component (S1/S3/S4).
/// 6. Exact backward-liveness use-after-reset check across every `arena_exit` (S2).
pub fn verifyLowered(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
) VerifyError!void {
    const proc_count = store.procSpecCount();
    if (proc_count == 0) return;

    const layout_vis = try allocator.alloc(u8, @intCast(layouts.layouts.len()));
    defer allocator.free(layout_vis);
    @memset(layout_vis, 0);

    const procs = try allocator.alloc(CertProcData, proc_count);
    for (procs) |*p| p.* = .{};
    defer {
        for (procs) |*p| p.deinit(allocator);
        allocator.free(procs);
    }

    // Step 1: Independently inspect every procedure's CFG, LIFO mark stack, ABI flags,
    // storage stamps, and value-flow facts.
    for (0..proc_count) |pi| {
        const proc_id: LirProcSpecId = @fromBackingInt(@intCast(pi));
        const spec = store.getProcSpec(proc_id);
        const info = store.procArenaInfo(proc_id);
        const header_ok = certHeaderAnalyzable(spec);

        procs[pi].takes_caller_arena = info.takes_caller_arena;
        procs[pi].mark_count = info.mark_count;
        procs[pi].param_count = @intCast(store.getLocalSpan(spec.args).len);

        if (spec.exported and info.takes_caller_arena) {
            return error.InvalidArenaMetadata;
        }

        if (!header_ok) {
            if (info.usesScopedArena()) return error.NonAnalyzableProcMutated;
            if (spec.body.get()) |entry_stmt| {
                try verifyNonAnalyzableBody(allocator, store, entry_stmt);
            }
            continue;
        }
        const entry_stmt = spec.body.get().?;

        // Collect all join bodies structurally.
        var join_bodies = collections.DenseMap(JoinPointId, CFStmtId).init(allocator);
        defer join_bodies.deinit();
        {
            var seen = collections.DenseMap(CFStmtId, void).init(allocator);
            defer seen.deinit();
            var st = std.ArrayList(CFStmtId).empty;
            defer st.deinit(allocator);
            try seen.put(entry_stmt, {});
            try st.append(allocator, entry_stmt);
            const Ctx = struct {
                seen: *collections.DenseMap(CFStmtId, void),
                st: *std.ArrayList(CFStmtId),
                allocator: Allocator,
                err: ?Allocator.Error = null,
                fn v(self: *@This(), succ: CFStmtId) void {
                    if (self.err != null) return;
                    const gop = self.seen.getOrPut(succ) catch |e| {
                        self.err = e;
                        return;
                    };
                    if (!gop.found_existing) {
                        self.st.append(self.allocator, succ) catch |e| {
                            self.err = e;
                        };
                    }
                }
            };
            while (st.pop()) |sid| {
                const sp = store.getCFStmtImmediate(sid);
                if (sp.* == .join) {
                    try join_bodies.put(sp.join.id, sp.join.body);
                }
                var c: Ctx = .{ .seen = &seen, .st = &st, .allocator = allocator };
                BodyClone.forEachSuccessor(store, sp, .{ .switch_edges = .arms_only, .join_body = true }, &c, Ctx.v);
                if (c.err) |e| return e;
            }
        }

        // Verify `LirProcSpec.join_points` stays in lockstep with `CFStmt.join.body`.
        if (spec.join_points.len > 0) {
            const jps = store.getJoinPointSpan(spec.join_points);
            for (0..jps.len) |ji| {
                const jp = GuardedList.at(jps, ji);
                if (join_bodies.get(jp.id)) |expected_body| {
                    if (jp.body != expected_body) return error.InvalidArenaMetadata;
                }
            }
        }

        var committed = false;

        // Build exact flow CFG.
        var cfg_stmts = std.ArrayList(CFStmtId).empty;
        errdefer cfg_stmts.deinit(allocator);
        var stmt_to_node = collections.DenseMap(CFStmtId, u32).init(allocator);
        defer stmt_to_node.deinit();
        var cfg_edges = std.ArrayList(FlowEdgeDense).empty;
        errdefer cfg_edges.deinit(allocator);
        var saw_dyn = false;
        var saw_promoted_or_arena = info.usesScopedArena();

        {
            try stmt_to_node.put(entry_stmt, 0);
            try cfg_stmts.append(allocator, entry_stmt);
            const FCtx = struct {
                src: u32,
                map: *collections.DenseMap(CFStmtId, u32),
                stmts: *std.ArrayList(CFStmtId),
                edges: *std.ArrayList(FlowEdgeDense),
                allocator: Allocator,
                fn add(self: *@This(), tgt: CFStmtId) Allocator.Error!void {
                    const gop = try self.map.getOrPut(tgt);
                    if (!gop.found_existing) {
                        gop.value_ptr.* = @intCast(self.stmts.items.len);
                        try self.stmts.append(self.allocator, tgt);
                    }
                    try self.edges.append(self.allocator, .{ .src = self.src, .dst = gop.value_ptr.* });
                }
            };
            var qi: usize = 0;
            while (qi < cfg_stmts.items.len) : (qi += 1) {
                const sid = cfg_stmts.items[qi];
                const stmt = store.getCFStmt(sid);
                if (stmt == .dyn) saw_dyn = true;
                if (stmt == .arena_enter or stmt == .arena_exit) saw_promoted_or_arena = true;
                if (stmt == .assign_literal and stmt.assign_literal.value == .proc_ref) {
                    const ref_proc = stmt.assign_literal.value.proc_ref;
                    if (store.procArenaInfo(ref_proc).takes_caller_arena) {
                        return error.CallerArenaProcEscapedAsValue;
                    }
                }
                if (stmt == .assign_packed_erased_fn) {
                    const ref_proc = store.stmtRow(stmt.assign_packed_erased_fn.data).proc;
                    if (store.procArenaInfo(ref_proc).takes_caller_arena) {
                        return error.CallerArenaProcEscapedAsValue;
                    }
                }
                if (stmt == .assign_low_level) {
                    const extra = store.stmtRowOrDefault(stmt.assign_low_level.extra);
                    if (extra.alloc_storage != .heap) saw_promoted_or_arena = true;
                }
                if (stmt == .assign_list and stmt.assign_list.storage != .heap) {
                    saw_promoted_or_arena = true;
                }
                if (stmt == .assign_call) {
                    const extra = store.stmtRowOrDefault(stmt.assign_call.extra);
                    const callee_takes = store.procArenaInfo(stmt.assign_call.proc).takes_caller_arena;
                    if (extra.pass_arena != callee_takes) return error.PassArenaAbiMismatch;
                    if (extra.pass_arena) {
                        if (stmt.assign_call.tail_call.isSite() or extra.frame_call != .ordinary or extra.drive != .none) {
                            return error.PassArenaAbiMismatch;
                        }
                        saw_promoted_or_arena = true;
                    }
                }

                var fc: FCtx = .{
                    .src = @intCast(qi),
                    .map = &stmt_to_node,
                    .stmts = &cfg_stmts,
                    .edges = &cfg_edges,
                    .allocator = allocator,
                };
                try BodyClone.forEachFlowSuccessor(store, stmt, &fc, FCtx.add);
                if (stmt == .jump) {
                    try fc.add(join_bodies.get(stmt.jump.target).?);
                }
            }
        }

        if (saw_dyn) {
            if (saw_promoted_or_arena) return error.NonAnalyzableProcMutated;
            try verifyNonAnalyzableBody(allocator, store, entry_stmt);
            cfg_stmts.deinit(allocator);
            cfg_edges.deinit(allocator);
            continue;
        }

        const node_count = cfg_stmts.items.len;
        var cfg_fwd = try buildCsr(allocator, node_count, cfg_edges.items);
        defer cfg_fwd.deinit(allocator);

        // LIFO mark-stack dataflow verification (`hTop`).
        const final_stacks = stack_blk: {
            const visited_stack = try allocator.alloc(?[]CertMark, node_count);
            @memset(visited_stack, null);
            errdefer {
                for (visited_stack) |ms| {
                    if (ms) |s| allocator.free(s);
                }
                allocator.free(visited_stack);
            }

            var bfs = std.ArrayList(u32).empty;
            defer bfs.deinit(allocator);
            visited_stack[0] = try allocator.alloc(CertMark, 0);
            try bfs.append(allocator, 0);

            var next_buf = std.ArrayList(CertMark).empty;
            defer next_buf.deinit(allocator);

            var bi: usize = 0;
            while (bi < bfs.items.len) : (bi += 1) {
                const u = bfs.items[bi];
                const in_stack = visited_stack[u].?;
                const stmt = store.getCFStmt(cfg_stmts.items[u]);

                next_buf.clearRetainingCapacity();
                try next_buf.appendSlice(allocator, in_stack);

                switch (stmt) {
                    .arena_enter => |ae| {
                        if (ae.mark_slot >= info.mark_count) return error.MarkSlotOutOfBounds;
                        if (ae.depth != next_buf.items.len) return error.InvalidArenaDepth;
                        for (next_buf.items) |m| {
                            if (m.slot == ae.mark_slot) return error.DuplicateActiveMarkSlot;
                        }
                        try next_buf.append(allocator, .{ .slot = ae.mark_slot, .depth = ae.depth });
                    },
                    .arena_exit => |ax| {
                        if (ax.mark_slot >= info.mark_count) return error.MarkSlotOutOfBounds;
                        if (next_buf.items.len == 0) return error.UnbalancedArenaStack;
                        const top = next_buf.items[next_buf.items.len - 1];
                        if (top.slot != ax.mark_slot or top.depth != ax.depth) return error.UnbalancedArenaStack;
                        switch (ax.mode) {
                            .reset => {
                                if (!info.takes_caller_arena and ax.depth == 0) return error.InvalidResetAtDepthZero;
                                _ = next_buf.pop();
                            },
                            .reset_retaining_first_slab => {
                                if (!info.takes_caller_arena and ax.depth == 0) return error.InvalidResetAtDepthZero;
                            },
                            .deinit => {
                                if (info.takes_caller_arena) return error.InvalidDeinitInCallerArenaProc;
                                if (next_buf.items.len != 1 or ax.depth != 0 or ax.mark_slot != 0) {
                                    return error.UnbalancedArenaStack;
                                }
                                _ = next_buf.pop();
                            },
                        }
                    },
                    .ret, .crash, .expect_err, .runtime_error, .comptime_exhaustiveness_failed => {
                        if (next_buf.items.len != 0) return error.UnclosedArenaAtTerminal;
                    },
                    .assign_low_level => |ll| {
                        const extra = store.stmtRowOrDefault(ll.extra);
                        const storage = extra.alloc_storage;
                        if (storage == .scoped_arena) {
                            if (!info.takes_caller_arena and next_buf.items.len == 0) {
                                return error.ScopedArenaAllocWithoutActiveArena;
                            }
                            if (extra.dyn_elem_desc) return error.InvalidArenaMetadata;
                            const valid_op = ((ll.op == .box_box or ll.op == .box_alloc_zeroed) and certIsNonZstBoxLayout(store, layouts, ll.target)) or
                                ((ll.op == .list_with_capacity or ll.op == .list_reserve or ll.op == .list_reserve_for_append or ll.op == .list_concat) and certIsNonZstListLayout(store, layouts, ll.target)) or
                                ((ll.op == .str_with_capacity or ll.op == .str_concat or ll.op == .str_append or ll.op == .str_reserve) and certIsStrLayout(store, layouts, ll.target));
                            if (!valid_op) return error.InvalidArenaMetadata;
                        } else if (storage == .stack_frame) {
                            if (extra.dyn_elem_desc or (ll.op != .box_box and ll.op != .box_alloc_zeroed) or !certIsNonZstBoxLayout(store, layouts, ll.target)) {
                                return error.InvalidStackFrameAlloc;
                            }
                        }
                    },
                    .assign_list => |al| {
                        if (al.storage == .scoped_arena) {
                            if (!info.takes_caller_arena and next_buf.items.len == 0) {
                                return error.ScopedArenaAllocWithoutActiveArena;
                            }
                            if (store.getLocalSpan(al.elems).len == 0 or !certIsNonZstListLayout(store, layouts, al.target)) {
                                return error.InvalidArenaMetadata;
                            }
                        } else if (al.storage == .stack_frame) {
                            return error.InvalidStackFrameAlloc;
                        }
                    },
                    .assign_call => |ac| {
                        if (store.stmtRowOrDefault(ac.extra).pass_arena) {
                            if (!info.takes_caller_arena and next_buf.items.len == 0) {
                                return error.ScopedArenaAllocWithoutActiveArena;
                            }
                        }
                    },
                    .init_uninitialized,
                    .assign_ref,
                    .assign_literal,
                    .assign_call_erased,
                    .assign_packed_erased_fn,
                    .assign_struct,
                    .assign_tag,
                    .store_struct,
                    .store_tag,
                    .set_local,
                    .debug,
                    .expect,
                    .incref,
                    .decref,
                    .decref_if_initialized,
                    .free,
                    .switch_stmt,
                    .switch_initialized_payload,
                    .str_match,
                    .str_match_set,
                    .join,
                    .jump,
                    => {},
                    .dyn => unreachable, // rejected above
                }

                for (cfg_fwd.neighbors(u)) |v| {
                    if (visited_stack[v]) |prev| {
                        if (!certMarkStacksEql(prev, next_buf.items)) return error.MergeArenaStackMismatch;
                    } else {
                        visited_stack[v] = try allocator.dupe(CertMark, next_buf.items);
                        try bfs.append(allocator, v);
                    }
                }
            }

            const out = try allocator.alloc([]CertMark, node_count);
            for (0..node_count) |ni| {
                out[ni] = visited_stack[ni].?;
            }
            allocator.free(visited_stack);
            break :stack_blk out;
        };
        errdefer if (!committed) {
            for (final_stacks) |s| allocator.free(s);
            allocator.free(final_stacks);
        };

        // Intern locals and extract independent value-flow facts.
        var lmap = collections.DenseMap(LocalId, u32).init(allocator);
        defer lmap.deinit();
        var lids = std.ArrayList(LocalId).empty;
        errdefer lids.deinit(allocator);
        var lptr = std.ArrayList(bool).empty;
        errdefer lptr.deinit(allocator);

        const Intern = struct {
            lmap: *collections.DenseMap(LocalId, u32),
            lids: *std.ArrayList(LocalId),
            lptr: *std.ArrayList(bool),
            store: *const LirStore,
            layouts: *const layout_mod.Store,
            vis: []u8,
            allocator: Allocator,
            fn add(self: *@This(), l: LocalId) Allocator.Error!u32 {
                const gop = try self.lmap.getOrPut(l);
                if (!gop.found_existing) {
                    const idx: u32 = @intCast(self.lids.items.len);
                    gop.value_ptr.* = idx;
                    try self.lids.append(self.allocator, l);
                    try self.lptr.append(self.allocator, certLayoutHasPtr(self.layouts, self.store.localLayout(l), self.vis));
                }
                return gop.value_ptr.*;
            }
            fn note(self: *@This(), l: LocalId) Allocator.Error!void {
                _ = try self.add(l);
            }
        };
        var intern: Intern = .{
            .lmap = &lmap,
            .lids = &lids,
            .lptr = &lptr,
            .store = store,
            .layouts = layouts,
            .vis = layout_vis,
            .allocator = allocator,
        };
        const proc_args = store.getLocalSpan(spec.args);
        for (0..proc_args.len) |ai| {
            const d = try intern.add(GuardedList.at(proc_args, ai));
            if (ai < max_tracked_params) procs[pi].param_dense[ai] = d;
        }
        for (cfg_stmts.items) |sid| {
            const stmt = store.getCFStmt(sid);
            try BodyClone.tryForEachStmtRead(store, stmt, &intern, Intern.note);
            try BodyClone.tryForEachStmtDef(store, stmt, &intern, Intern.note);
        }

        const n_locals = lids.items.len;
        const local_is_raw_ptr = try allocator.alloc(bool, n_locals);
        errdefer if (!committed) allocator.free(local_is_raw_ptr);
        for (lids.items, 0..) |lid, li| {
            local_is_raw_ptr[li] = layouts.getLayout(store.localLayout(lid)).tag == .ptr;
        }
        const base_extern = try allocator.alloc(bool, n_locals);
        errdefer if (!committed) allocator.free(base_extern);
        const base_ret = try allocator.alloc(bool, n_locals);
        errdefer if (!committed) allocator.free(base_ret);
        const base_taint = try allocator.alloc(bool, n_locals);
        errdefer if (!committed) allocator.free(base_taint);
        const base_rc = try allocator.alloc(bool, n_locals);
        errdefer if (!committed) allocator.free(base_rc);
        const base_heap_src = try allocator.alloc(bool, n_locals);
        errdefer if (!committed) allocator.free(base_heap_src);
        @memset(base_extern, false);
        @memset(base_ret, false);
        @memset(base_taint, false);
        @memset(base_rc, false);
        @memset(base_heap_src, false);

        for (0..@min(@as(usize, procs[pi].param_count), max_tracked_params)) |ai| {
            if (procs[pi].param_dense[ai]) |pd| {
                if (local_is_raw_ptr[pd]) {
                    base_extern[pd] = true;
                    base_taint[pd] = true;
                    base_heap_src[pd] = true;
                }
            }
        }

        var undir_edges = std.ArrayList(FlowEdgeDense).empty;
        errdefer undir_edges.deinit(allocator);
        var fwd_edges = std.ArrayList(FlowEdgeDense).empty;
        errdefer fwd_edges.deinit(allocator);
        var ret_locals = std.ArrayList(u32).empty;
        errdefer ret_locals.deinit(allocator);
        var ptr_store_dests = std.ArrayList(u32).empty;
        errdefer ptr_store_dests.deinit(allocator);
        var prom_sites = std.ArrayList(@TypeOf(procs[pi].promoted_sites[0])).empty;
        errdefer prom_sites.deinit(allocator);
        var call_list = std.ArrayList(@TypeOf(procs[pi].calls[0])).empty;
        errdefer call_list.deinit(allocator);
        var call_args = std.ArrayList(u32).empty;
        errdefer call_args.deinit(allocator);

        const addFlow = struct {
            fn f(alloc: Allocator, lp: []const bool, fwd: *std.ArrayList(FlowEdgeDense), undir: *std.ArrayList(FlowEdgeDense), s: u32, d: u32) Allocator.Error!void {
                if (!lp[s] or !lp[d]) return;
                try fwd.append(alloc, .{ .src = s, .dst = d });
                try undir.append(alloc, .{ .src = s, .dst = d });
                try undir.append(alloc, .{ .src = d, .dst = s });
            }
        }.f;
        const addBidirFlow = struct {
            fn f(alloc: Allocator, lp: []const bool, fwd: *std.ArrayList(FlowEdgeDense), undir: *std.ArrayList(FlowEdgeDense), a: u32, b: u32) Allocator.Error!void {
                try addFlow(alloc, lp, fwd, undir, a, b);
                try addFlow(alloc, lp, fwd, undir, b, a);
            }
        }.f;
        const certTaintRawPtr = struct {
            fn f(raw: []const bool, ext_s: []bool, taint_s: []bool, heap_s: []bool, d: u32) void {
                if (raw[d]) {
                    ext_s[d] = true;
                    taint_s[d] = true;
                    heap_s[d] = true;
                }
            }
        }.f;

        for (cfg_stmts.items, 0..) |sid, ni| {
            const stmt = store.getCFStmt(sid);
            switch (stmt) {
                .assign_ref => |s| {
                    const src = lmap.get(s.op.source).?;
                    const dst = lmap.get(s.target).?;
                    if (s.op.kind == .local and (local_is_raw_ptr[src] or local_is_raw_ptr[dst])) {
                        try addBidirFlow(allocator, lptr.items, &fwd_edges, &undir_edges, src, dst);
                    } else {
                        try addFlow(allocator, lptr.items, &fwd_edges, &undir_edges, src, dst);
                        certTaintRawPtr(local_is_raw_ptr, base_extern, base_taint, base_heap_src, src);
                        certTaintRawPtr(local_is_raw_ptr, base_extern, base_taint, base_heap_src, dst);
                    }
                },
                .set_local => |s| {
                    const src = lmap.get(s.value).?;
                    const dst = lmap.get(s.target).?;
                    if (local_is_raw_ptr[src] or local_is_raw_ptr[dst]) {
                        try addBidirFlow(allocator, lptr.items, &fwd_edges, &undir_edges, src, dst);
                    } else {
                        try addFlow(allocator, lptr.items, &fwd_edges, &undir_edges, src, dst);
                    }
                },
                .assign_struct => |s| {
                    const dst = lmap.get(s.target).?;
                    certTaintRawPtr(local_is_raw_ptr, base_extern, base_taint, base_heap_src, dst);
                    const flds = store.getLocalSpan(s.fields);
                    for (0..flds.len) |fi| {
                        const fd = lmap.get(GuardedList.at(flds, fi)).?;
                        try addFlow(allocator, lptr.items, &fwd_edges, &undir_edges, fd, dst);
                        certTaintRawPtr(local_is_raw_ptr, base_extern, base_taint, base_heap_src, fd);
                    }
                },
                .assign_tag => |s| {
                    const dst = lmap.get(s.target).?;
                    certTaintRawPtr(local_is_raw_ptr, base_extern, base_taint, base_heap_src, dst);
                    if (s.payload) |p| {
                        const pd = lmap.get(p).?;
                        try addFlow(allocator, lptr.items, &fwd_edges, &undir_edges, pd, dst);
                        certTaintRawPtr(local_is_raw_ptr, base_extern, base_taint, base_heap_src, pd);
                    }
                },
                .assign_list => |s| {
                    const dst = lmap.get(s.target).?;
                    certTaintRawPtr(local_is_raw_ptr, base_extern, base_taint, base_heap_src, dst);
                    const elems = store.getLocalSpan(s.elems);
                    for (0..elems.len) |ei| {
                        const ed = lmap.get(GuardedList.at(elems, ei)).?;
                        try addFlow(allocator, lptr.items, &fwd_edges, &undir_edges, ed, dst);
                        certTaintRawPtr(local_is_raw_ptr, base_extern, base_taint, base_heap_src, ed);
                    }
                    if (s.storage != .heap) {
                        try prom_sites.append(allocator, .{ .node = @intCast(ni), .target_dense = dst, .storage = s.storage, .is_call = false });
                    } else if (lptr.items[dst]) {
                        base_taint[dst] = true;
                        base_heap_src[dst] = true;
                    }
                },
                .assign_literal => |s| {
                    const dst = lmap.get(s.target).?;
                    certTaintRawPtr(local_is_raw_ptr, base_extern, base_taint, base_heap_src, dst);
                    if (lptr.items[dst] and s.value != .static_data and s.value != .str_literal and s.value != .bytes_literal) {
                        base_taint[dst] = true;
                        base_heap_src[dst] = true;
                    }
                },
                .store_struct => |s| {
                    const d = lmap.get(s.dest).?;
                    if (lptr.items[d]) {
                        base_extern[d] = true;
                        base_taint[d] = true;
                    }
                    const flds = store.getLocalSpan(s.fields);
                    for (0..flds.len) |fi| {
                        const fd = lmap.get(GuardedList.at(flds, fi)).?;
                        if (lptr.items[fd]) {
                            base_extern[fd] = true;
                            base_taint[fd] = true;
                        }
                    }
                },
                .store_tag => |s| {
                    const d = lmap.get(s.dest).?;
                    if (lptr.items[d]) {
                        base_extern[d] = true;
                        base_taint[d] = true;
                    }
                    if (s.payload) |p| {
                        const pd = lmap.get(p).?;
                        if (lptr.items[pd]) {
                            base_extern[pd] = true;
                            base_taint[pd] = true;
                        }
                    }
                },
                .assign_low_level => |s| {
                    const rc = store.stmtRow(s.rc_effect);
                    const args = store.getLocalSpan(s.args);
                    const dst = lmap.get(s.target).?;
                    const storage = store.stmtRowOrDefault(s.extra).alloc_storage;
                    const safe = certLowLevelArenaSafe(s.op, rc);
                    if (storage != .heap) {
                        try prom_sites.append(allocator, .{ .node = @intCast(ni), .target_dense = dst, .storage = storage, .is_call = false });
                    } else if (lptr.items[dst] and (s.op == .box_box or s.op == .box_alloc_zeroed or s.op == .list_with_capacity or s.op == .list_reserve or s.op == .list_reserve_for_append or s.op == .list_concat or s.op == .str_with_capacity or s.op == .str_concat or s.op == .str_append or s.op == .str_reserve)) {
                        base_taint[dst] = true;
                        base_heap_src[dst] = true;
                    }
                    if (s.op == .ptr_alloca) {
                        if (!local_is_raw_ptr[dst] and lptr.items[dst]) {
                            base_taint[dst] = true;
                            base_heap_src[dst] = true;
                        }
                    } else if (s.op == .ptr_cast) {
                        if (args.len == 1) {
                            const a0 = lmap.get(GuardedList.at(args, 0)).?;
                            if (lptr.items[a0] and lptr.items[dst]) {
                                try addBidirFlow(allocator, lptr.items, &fwd_edges, &undir_edges, a0, dst);
                            } else {
                                if (lptr.items[a0]) {
                                    base_extern[a0] = true;
                                    base_taint[a0] = true;
                                }
                                if (lptr.items[dst]) {
                                    base_extern[dst] = true;
                                    base_taint[dst] = true;
                                    base_heap_src[dst] = true;
                                }
                            }
                        } else {
                            for (0..args.len) |ai| {
                                const a = lmap.get(GuardedList.at(args, ai)).?;
                                if (lptr.items[a]) {
                                    base_extern[a] = true;
                                    base_taint[a] = true;
                                }
                            }
                            if (lptr.items[dst]) {
                                base_taint[dst] = true;
                                base_heap_src[dst] = true;
                            }
                        }
                    } else if (s.op == .ptr_store) {
                        if (lptr.items[dst]) {
                            base_extern[dst] = true;
                            base_taint[dst] = true;
                            base_heap_src[dst] = true;
                        }
                        if (args.len >= 2) {
                            const p_dest = lmap.get(GuardedList.at(args, 0)).?;
                            const p_val = lmap.get(GuardedList.at(args, 1)).?;
                            try addFlow(allocator, lptr.items, &fwd_edges, &undir_edges, p_val, p_dest);
                            try ptr_store_dests.append(allocator, p_dest);
                            certTaintRawPtr(local_is_raw_ptr, base_extern, base_taint, base_heap_src, p_val);
                            if (!local_is_raw_ptr[p_dest]) {
                                if (lptr.items[p_dest]) {
                                    base_extern[p_dest] = true;
                                    base_taint[p_dest] = true;
                                    base_heap_src[p_dest] = true;
                                }
                                if (lptr.items[p_val]) {
                                    base_extern[p_val] = true;
                                    base_taint[p_val] = true;
                                }
                            }
                        } else {
                            for (0..args.len) |ai| {
                                const a = lmap.get(GuardedList.at(args, ai)).?;
                                if (lptr.items[a]) {
                                    base_extern[a] = true;
                                    base_taint[a] = true;
                                }
                            }
                        }
                    } else if (s.op == .ptr_load) {
                        if (args.len >= 1) {
                            const p_src = lmap.get(GuardedList.at(args, 0)).?;
                            try addFlow(allocator, lptr.items, &fwd_edges, &undir_edges, p_src, dst);
                            certTaintRawPtr(local_is_raw_ptr, base_extern, base_taint, base_heap_src, dst);
                            if (!local_is_raw_ptr[p_src]) {
                                if (lptr.items[p_src]) base_taint[p_src] = true;
                                if (lptr.items[dst]) {
                                    base_taint[dst] = true;
                                    base_heap_src[dst] = true;
                                }
                            }
                        } else if (lptr.items[dst]) {
                            base_taint[dst] = true;
                            base_heap_src[dst] = true;
                        }
                    } else {
                        const flow_mask = rc.retain_args | rc.result_aliases_consumed_args | rc.result_borrows_args | rc.result_shares_args;
                        certTaintRawPtr(local_is_raw_ptr, base_extern, base_taint, base_heap_src, dst);
                        for (0..args.len) |ai| {
                            const a = lmap.get(GuardedList.at(args, ai)).?;
                            certTaintRawPtr(local_is_raw_ptr, base_extern, base_taint, base_heap_src, a);
                            if (!lptr.items[a]) continue;
                            if (ai >= 64) {
                                base_extern[a] = true;
                                base_taint[a] = true;
                                continue;
                            }
                            const bit = @as(u64, 1) << @intCast(ai);
                            if (lptr.items[dst] or (flow_mask & bit) != 0) {
                                try addFlow(allocator, lptr.items, &fwd_edges, &undir_edges, a, dst);
                            }
                            if (!safe) base_taint[a] = true;
                        }
                        if (!safe and lptr.items[dst]) {
                            base_taint[dst] = true;
                            if (rc.may_allocate) {
                                base_heap_src[dst] = true;
                            }
                        }
                    }
                },
                .assign_call => |s| {
                    const dst = lmap.get(s.target).?;
                    certTaintRawPtr(local_is_raw_ptr, base_extern, base_taint, base_heap_src, dst);
                    const extra = store.stmtRowOrDefault(s.extra);
                    const ordinary = !s.tail_call.isSite() and extra.frame_call == .ordinary and extra.drive == .none;
                    const args = store.getLocalSpan(s.args);
                    const a_start: u32 = @intCast(call_args.items.len);
                    for (0..args.len) |ai| {
                        const ad = lmap.get(GuardedList.at(args, ai)).?;
                        certTaintRawPtr(local_is_raw_ptr, base_extern, base_taint, base_heap_src, ad);
                        try call_args.append(allocator, ad);
                    }
                    try call_list.append(allocator, .{
                        .callee = s.proc,
                        .target_dense = dst,
                        .arg_start = a_start,
                        .arg_len = @intCast(args.len),
                        .ordinary = ordinary,
                        .pass_arena = extra.pass_arena,
                    });
                    if (extra.pass_arena) {
                        if (lptr.items[dst]) {
                            try prom_sites.append(allocator, .{ .node = @intCast(ni), .target_dense = dst, .storage = .scoped_arena, .is_call = true });
                        }
                    } else if (!ordinary) {
                        for (call_args.items[a_start .. a_start + args.len]) |ad| {
                            if (lptr.items[ad]) {
                                base_extern[ad] = true;
                                base_taint[ad] = true;
                            }
                        }
                        if (lptr.items[dst]) {
                            base_taint[dst] = true;
                            base_heap_src[dst] = true;
                        }
                    }
                },
                .assign_call_erased => |s| {
                    const data = store.stmtRow(s.data);
                    const cl = lmap.get(data.closure).?;
                    if (lptr.items[cl]) {
                        base_extern[cl] = true;
                        base_taint[cl] = true;
                    }
                    if (data.reuse_source.get()) |rs| {
                        const rd = lmap.get(rs).?;
                        if (lptr.items[rd]) {
                            base_extern[rd] = true;
                            base_taint[rd] = true;
                        }
                    }
                    const args = store.getLocalSpan(data.args);
                    for (0..args.len) |ai| {
                        const ad = lmap.get(GuardedList.at(args, ai)).?;
                        if (lptr.items[ad]) {
                            base_extern[ad] = true;
                            base_taint[ad] = true;
                        }
                    }
                    const dst = lmap.get(s.target).?;
                    if (lptr.items[dst]) {
                        base_taint[dst] = true;
                        base_heap_src[dst] = true;
                    }
                },
                .assign_packed_erased_fn => |s| {
                    const data = store.stmtRow(s.data);
                    const dst = lmap.get(s.target).?;
                    if (data.capture.get()) |cap| {
                        const c = lmap.get(cap).?;
                        try addFlow(allocator, lptr.items, &fwd_edges, &undir_edges, c, dst);
                        if (lptr.items[c]) {
                            base_extern[c] = true;
                            base_taint[c] = true;
                        }
                    }
                    if (data.reuse.get()) |r| {
                        const rd = lmap.get(r).?;
                        if (lptr.items[rd]) {
                            base_extern[rd] = true;
                            base_taint[rd] = true;
                        }
                    }
                    if (lptr.items[dst]) {
                        base_taint[dst] = true;
                        base_heap_src[dst] = true;
                    }
                },
                .str_match => |s| {
                    const src = lmap.get(s.source).?;
                    const steps = store.getStrMatchSteps(store.stmtRow(s.data).steps);
                    for (0..steps.len) |si| {
                        switch (GuardedList.at(steps, si).capture) {
                            .discard => {},
                            .view => |c| try addFlow(allocator, lptr.items, &fwd_edges, &undir_edges, src, lmap.get(c).?),
                        }
                    }
                },
                .str_match_set => |s| {
                    const src = lmap.get(s.source).?;
                    const arms = store.getStrMatchArms(s.arms);
                    for (0..arms.len) |ai| {
                        const steps = store.getStrMatchSteps(GuardedList.at(arms, ai).steps);
                        for (0..steps.len) |si| {
                            switch (GuardedList.at(steps, si).capture) {
                                .discard => {},
                                .view => |c| try addFlow(allocator, lptr.items, &fwd_edges, &undir_edges, src, lmap.get(c).?),
                            }
                        }
                    }
                },
                .jump => {},
                .ret => |s| {
                    const v = lmap.get(s.value).?;
                    certTaintRawPtr(local_is_raw_ptr, base_extern, base_taint, base_heap_src, v);
                    try ret_locals.append(allocator, v);
                    if (lptr.items[v]) base_ret[v] = true;
                },
                inline .incref, .decref, .decref_if_initialized, .free => |rc| {
                    const v = lmap.get(rc.value).?;
                    if (lptr.items[v]) base_rc[v] = true;
                },
                .debug => |s| {
                    const m = lmap.get(s.message).?;
                    if (lptr.items[m]) base_taint[m] = true;
                },
                .expect_err => |s| {
                    const m = lmap.get(s.message).?;
                    if (lptr.items[m]) base_taint[m] = true;
                },
                .crash => |s| {
                    if (s.msg.localId()) |m| {
                        const md = lmap.get(m).?;
                        if (lptr.items[md]) base_taint[md] = true;
                    }
                },
                .init_uninitialized,
                .expect,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .arena_enter,
                .arena_exit,
                .switch_stmt,
                .switch_initialized_payload,
                .join,
                => {},
                .dyn => unreachable, // rejected above
            }
        }

        const owned_cfg_stmts = try cfg_stmts.toOwnedSlice(allocator);
        errdefer if (!committed) allocator.free(owned_cfg_stmts);
        const owned_cfg_edges = try cfg_edges.toOwnedSlice(allocator);
        errdefer if (!committed) allocator.free(owned_cfg_edges);
        const owned_local_ids = try lids.toOwnedSlice(allocator);
        errdefer if (!committed) allocator.free(owned_local_ids);
        const owned_local_is_ptr = try lptr.toOwnedSlice(allocator);
        errdefer if (!committed) allocator.free(owned_local_is_ptr);
        const owned_ret_locals = try ret_locals.toOwnedSlice(allocator);
        errdefer if (!committed) allocator.free(owned_ret_locals);
        const owned_ptr_store_dests = try ptr_store_dests.toOwnedSlice(allocator);
        errdefer if (!committed) allocator.free(owned_ptr_store_dests);
        const owned_undir_edges = try undir_edges.toOwnedSlice(allocator);
        errdefer if (!committed) allocator.free(owned_undir_edges);
        const owned_fwd_edges = try fwd_edges.toOwnedSlice(allocator);
        errdefer if (!committed) allocator.free(owned_fwd_edges);
        const owned_promoted_sites = try prom_sites.toOwnedSlice(allocator);
        errdefer if (!committed) allocator.free(owned_promoted_sites);
        const owned_calls = try call_list.toOwnedSlice(allocator);
        errdefer if (!committed) allocator.free(owned_calls);
        const owned_call_args = try call_args.toOwnedSlice(allocator);
        errdefer if (!committed) allocator.free(owned_call_args);

        // No fallible operations remain in this iteration; transfer all slices atomically.
        procs[pi].analyzable = true;
        procs[pi].has_promoted_or_arena = saw_promoted_or_arena;
        procs[pi].cfg_stmts = owned_cfg_stmts;
        procs[pi].cfg_edges = owned_cfg_edges;
        procs[pi].node_stacks = final_stacks;
        procs[pi].local_ids = owned_local_ids;
        procs[pi].local_is_ptr = owned_local_is_ptr;
        procs[pi].local_is_raw_ptr = local_is_raw_ptr;
        procs[pi].ret_locals = owned_ret_locals;
        procs[pi].ptr_store_dests = owned_ptr_store_dests;
        procs[pi].base_extern = base_extern;
        procs[pi].base_ret = base_ret;
        procs[pi].base_taint = base_taint;
        procs[pi].base_rc = base_rc;
        procs[pi].base_heap_src = base_heap_src;
        procs[pi].undir_edges = owned_undir_edges;
        procs[pi].fwd_edges = owned_fwd_edges;
        procs[pi].promoted_sites = owned_promoted_sites;
        procs[pi].calls = owned_calls;
        procs[pi].call_args = owned_call_args;
        committed = true;
    }

    // Step 2: Independent interprocedural fixpoint over lowered procedures.
    const csums = try allocator.alloc(CertProcSummary, proc_count);
    defer allocator.free(csums);
    for (0..proc_count) |pi| {
        if (procs[pi].analyzable) {
            csums[pi] = .{
                .analyzable = true,
                .param_count = procs[pi].param_count,
                .param_extern = 0,
                .param_returns = 0,
                .param_tainted = 0,
                .ret_has_heap = false,
                .ret_has_param = false,
            };
        } else {
            csums[pi] = .{ .analyzable = false, .param_count = procs[pi].param_count };
        }
    }

    while (true) {
        var changed = false;
        for (0..proc_count) |pi| {
            const p = &procs[pi];
            if (!p.analyzable) continue;
            const n = p.local_ids.len;

            const ext = try allocator.dupe(bool, p.base_extern);
            defer allocator.free(ext);
            const retf = try allocator.dupe(bool, p.base_ret);
            defer allocator.free(retf);
            const taint = try allocator.alloc(bool, n);
            defer allocator.free(taint);
            const heap_src = try allocator.dupe(bool, p.base_heap_src);
            defer allocator.free(heap_src);
            const param_src = try allocator.alloc(bool, n);
            defer allocator.free(param_src);
            @memset(param_src, false);
            for (0..@min(@as(usize, p.param_count), max_tracked_params)) |i| {
                if (p.param_dense[i]) |pd| {
                    if (p.local_is_ptr[pd]) param_src[pd] = true;
                }
            }
            for (0..n) |v| {
                taint[v] = p.base_taint[v] or p.base_rc[v];
            }

            var extra_undir = std.ArrayList(FlowEdgeDense).empty;
            defer extra_undir.deinit(allocator);
            var extra_fwd = std.ArrayList(FlowEdgeDense).empty;
            defer extra_fwd.deinit(allocator);

            for (p.calls) |c| {
                if (!c.ordinary) continue;
                const cs = &csums[@backingInt(c.callee)];
                const cargs = p.call_args[c.arg_start .. c.arg_start + c.arg_len];
                for (cargs, 0..) |ad, ai| {
                    if (!p.local_is_ptr[ad]) continue;
                    const oob = !cs.analyzable or ai >= max_tracked_params or ai >= cs.param_count;
                    const bit = if (ai < 64) (@as(u64, 1) << @intCast(ai)) else 0;
                    if (oob or (cs.param_extern & bit) != 0) ext[ad] = true;
                    if (oob or (cs.param_returns & bit) != 0) {
                        try extra_fwd.append(allocator, .{ .src = ad, .dst = c.target_dense });
                        try extra_undir.append(allocator, .{ .src = ad, .dst = c.target_dense });
                        try extra_undir.append(allocator, .{ .src = c.target_dense, .dst = ad });
                    }
                    if (oob or (cs.param_tainted & bit) != 0) taint[ad] = true;
                }
                if (p.local_is_ptr[c.target_dense]) {
                    if (!cs.analyzable or cs.ret_has_heap or (c.pass_arena and cs.ret_has_param)) {
                        taint[c.target_dense] = true;
                        heap_src[c.target_dense] = true;
                    }
                }
            }

            // Propagate `ext` and `retf` backwards along `fwd_edges + extra_fwd`,
            // `heap_src` and `param_src` forwards along `fwd_edges + extra_fwd`,
            // and `taint` + undirected connected components `comp_id` across
            // `undir_edges + extra_undir`.
            const comp_id = try allocator.alloc(u32, n);
            defer allocator.free(comp_id);
            for (0..n) |v| comp_id[v] = @intCast(v);

            var pchanged = true;
            while (pchanged) {
                pchanged = false;
                for (p.ptr_store_dests) |p_dest| {
                    if (param_src[p_dest]) {
                        if (!ext[p_dest]) {
                            ext[p_dest] = true;
                            pchanged = true;
                        }
                        if (!taint[p_dest]) {
                            taint[p_dest] = true;
                            pchanged = true;
                        }
                        if (!heap_src[p_dest]) {
                            heap_src[p_dest] = true;
                            pchanged = true;
                        }
                    }
                }
                for (p.fwd_edges) |e| {
                    if (ext[e.dst] and !ext[e.src]) {
                        ext[e.src] = true;
                        pchanged = true;
                    }
                    if (retf[e.dst] and !retf[e.src]) {
                        retf[e.src] = true;
                        pchanged = true;
                    }
                    if (heap_src[e.src] and !heap_src[e.dst]) {
                        heap_src[e.dst] = true;
                        pchanged = true;
                    }
                    if (param_src[e.src] and !param_src[e.dst]) {
                        param_src[e.dst] = true;
                        pchanged = true;
                    }
                }
                for (extra_fwd.items) |e| {
                    if (ext[e.dst] and !ext[e.src]) {
                        ext[e.src] = true;
                        pchanged = true;
                    }
                    if (retf[e.dst] and !retf[e.src]) {
                        retf[e.src] = true;
                        pchanged = true;
                    }
                    if (heap_src[e.src] and !heap_src[e.dst]) {
                        heap_src[e.dst] = true;
                        pchanged = true;
                    }
                    if (param_src[e.src] and !param_src[e.dst]) {
                        param_src[e.dst] = true;
                        pchanged = true;
                    }
                }
                for (p.undir_edges) |e| {
                    const m = @min(comp_id[e.src], comp_id[e.dst]);
                    if (comp_id[e.src] != m) {
                        comp_id[e.src] = m;
                        pchanged = true;
                    }
                    if (comp_id[e.dst] != m) {
                        comp_id[e.dst] = m;
                        pchanged = true;
                    }
                    if (taint[e.src] and !taint[e.dst]) {
                        taint[e.dst] = true;
                        pchanged = true;
                    }
                }
                for (extra_undir.items) |e| {
                    const m = @min(comp_id[e.src], comp_id[e.dst]);
                    if (comp_id[e.src] != m) {
                        comp_id[e.src] = m;
                        pchanged = true;
                    }
                    if (comp_id[e.dst] != m) {
                        comp_id[e.dst] = m;
                        pchanged = true;
                    }
                    if (taint[e.src] and !taint[e.dst]) {
                        taint[e.dst] = true;
                        pchanged = true;
                    }
                }
            }

            var new_sum = csums[pi];
            const plim = @min(@as(usize, p.param_count), max_tracked_params);
            for (0..plim) |i| {
                const pd = p.param_dense[i] orelse continue;
                if (!p.local_is_ptr[pd]) continue;
                const bit = @as(u64, 1) << @intCast(i);
                if (ext[pd]) new_sum.param_extern |= bit;
                if (retf[pd]) new_sum.param_returns |= bit;
                if (taint[pd]) new_sum.param_tainted |= bit;
                for (i + 1..plim) |j| {
                    const pdj = p.param_dense[j] orelse continue;
                    if (!p.local_is_ptr[pdj]) continue;
                    if (comp_id[pd] == comp_id[pdj]) {
                        new_sum.param_tainted |= bit;
                        new_sum.param_tainted |= (@as(u64, 1) << @intCast(j));
                    }
                }
            }
            if (p.param_count > max_tracked_params) {
                new_sum.param_extern = std.math.maxInt(u64);
                new_sum.param_returns = std.math.maxInt(u64);
                new_sum.param_tainted = std.math.maxInt(u64);
                new_sum.ret_has_heap = true;
                new_sum.ret_has_param = true;
            }
            for (p.ret_locals) |rd| {
                if (p.local_is_ptr[rd] and heap_src[rd]) {
                    new_sum.ret_has_heap = true;
                }
                if (p.local_is_ptr[rd] and param_src[rd]) {
                    new_sum.ret_has_param = true;
                }
            }

            if (new_sum.param_extern != csums[pi].param_extern or
                new_sum.param_returns != csums[pi].param_returns or
                new_sum.param_tainted != csums[pi].param_tainted or
                new_sum.ret_has_heap != csums[pi].ret_has_heap or
                new_sum.ret_has_param != csums[pi].ret_has_param)
            {
                csums[pi] = new_sum;
                changed = true;
            }
        }
        if (!changed) break;
    }

    // Step 3: Verify every promoted site in every procedure for S1, S2, S3, S4.
    for (0..proc_count) |pi| {
        const p = &procs[pi];
        if (!p.analyzable) continue;
        if (p.takes_caller_arena and (csums[pi].ret_has_heap or csums[pi].ret_has_param)) {
            return error.PromotedComponentHeapTainted;
        }
        if (p.promoted_sites.len == 0) continue;

        const n = p.local_ids.len;
        const ext = try allocator.dupe(bool, p.base_extern);
        defer allocator.free(ext);
        const retf = try allocator.dupe(bool, p.base_ret);
        defer allocator.free(retf);
        const heap_taint = try allocator.dupe(bool, p.base_taint);
        defer allocator.free(heap_taint);
        const rc_in_comp = try allocator.dupe(bool, p.base_rc);
        defer allocator.free(rc_in_comp);
        const param_src = try allocator.alloc(bool, n);
        defer allocator.free(param_src);
        @memset(param_src, false);

        for (0..@min(@as(usize, p.param_count), max_tracked_params)) |i| {
            if (p.param_dense[i]) |pd| {
                if (p.local_is_ptr[pd]) {
                    heap_taint[pd] = true;
                    param_src[pd] = true;
                }
            }
        }
        if (p.param_count > max_tracked_params) {
            for (0..n) |v| {
                if (p.local_is_ptr[v]) heap_taint[v] = true;
            }
        }

        var extra_undir = std.ArrayList(FlowEdgeDense).empty;
        defer extra_undir.deinit(allocator);
        var extra_fwd = std.ArrayList(FlowEdgeDense).empty;
        defer extra_fwd.deinit(allocator);

        for (p.calls) |c| {
            if (!c.ordinary) continue;
            const cs = &csums[@backingInt(c.callee)];
            const cargs = p.call_args[c.arg_start .. c.arg_start + c.arg_len];
            for (cargs, 0..) |ad, ai| {
                if (!p.local_is_ptr[ad]) continue;
                const oob = !cs.analyzable or ai >= max_tracked_params or ai >= cs.param_count;
                const bit = if (ai < 64) (@as(u64, 1) << @intCast(ai)) else 0;
                if (oob or (cs.param_extern & bit) != 0) ext[ad] = true;
                if (oob or (cs.param_returns & bit) != 0) {
                    try extra_fwd.append(allocator, .{ .src = ad, .dst = c.target_dense });
                    try extra_undir.append(allocator, .{ .src = ad, .dst = c.target_dense });
                    try extra_undir.append(allocator, .{ .src = c.target_dense, .dst = ad });
                }
                if (oob or (cs.param_tainted & bit) != 0) heap_taint[ad] = true;
            }
            if (p.local_is_ptr[c.target_dense]) {
                if (!cs.analyzable or cs.ret_has_heap or (c.pass_arena and cs.ret_has_param)) {
                    heap_taint[c.target_dense] = true;
                }
            }
        }

        // Compute undirected connected components `comp_id[v]` and propagate `ext`, `retf`,
        // `heap_taint`, and `rc_in_comp`.
        const comp_id = try allocator.alloc(u32, n);
        defer allocator.free(comp_id);
        for (0..n) |v| comp_id[v] = @intCast(v);

        var pchanged = true;
        while (pchanged) {
            pchanged = false;
            for (p.ptr_store_dests) |p_dest| {
                if (param_src[p_dest]) {
                    if (!ext[p_dest]) {
                        ext[p_dest] = true;
                        pchanged = true;
                    }
                    if (!heap_taint[p_dest]) {
                        heap_taint[p_dest] = true;
                        pchanged = true;
                    }
                }
            }
            for (p.fwd_edges) |e| {
                if (ext[e.dst] and !ext[e.src]) {
                    ext[e.src] = true;
                    pchanged = true;
                }
                if (retf[e.dst] and !retf[e.src]) {
                    retf[e.src] = true;
                    pchanged = true;
                }
                if (param_src[e.src] and !param_src[e.dst]) {
                    param_src[e.dst] = true;
                    pchanged = true;
                }
            }
            for (extra_fwd.items) |e| {
                if (ext[e.dst] and !ext[e.src]) {
                    ext[e.src] = true;
                    pchanged = true;
                }
                if (retf[e.dst] and !retf[e.src]) {
                    retf[e.src] = true;
                    pchanged = true;
                }
                if (param_src[e.src] and !param_src[e.dst]) {
                    param_src[e.dst] = true;
                    pchanged = true;
                }
            }
            for (p.undir_edges) |e| {
                const m = @min(comp_id[e.src], comp_id[e.dst]);
                if (comp_id[e.src] != m) {
                    comp_id[e.src] = m;
                    pchanged = true;
                }
                if (comp_id[e.dst] != m) {
                    comp_id[e.dst] = m;
                    pchanged = true;
                }
                if (heap_taint[e.src] and !heap_taint[e.dst]) {
                    heap_taint[e.dst] = true;
                    pchanged = true;
                }
                if (rc_in_comp[e.src] and !rc_in_comp[e.dst]) {
                    rc_in_comp[e.dst] = true;
                    pchanged = true;
                }
            }
            for (extra_undir.items) |e| {
                const m = @min(comp_id[e.src], comp_id[e.dst]);
                if (comp_id[e.src] != m) {
                    comp_id[e.src] = m;
                    pchanged = true;
                }
                if (comp_id[e.dst] != m) {
                    comp_id[e.dst] = m;
                    pchanged = true;
                }
                if (heap_taint[e.src] and !heap_taint[e.dst]) {
                    heap_taint[e.dst] = true;
                    pchanged = true;
                }
                if (rc_in_comp[e.src] and !rc_in_comp[e.dst]) {
                    rc_in_comp[e.dst] = true;
                    pchanged = true;
                }
            }
        }

        // Check S1 (escape), S3 (zero RC), S4 (zero heap mixing) on every promoted site.
        for (p.promoted_sites) |site| {
            const d = site.target_dense;
            if (rc_in_comp[d]) return error.PromotedComponentHasRemainingRc;
            if (heap_taint[d]) return error.PromotedComponentHeapTainted;
            if (ext[d]) return error.PromotedComponentEscapes;
            if (retf[d]) {
                if (!p.takes_caller_arena or site.storage != .scoped_arena or csums[pi].ret_has_heap or csums[pi].ret_has_param) {
                    return error.PromotedComponentEscapes;
                }
            }
        }

        // Check S2 (exact backward-liveness use-after-reset across every `arena_exit`,
        // plus cycle-reentry safety for `.stack_frame` and `.scoped_arena` sites on cycles).
        const node_count = p.cfg_stmts.len;
        const words_per_set: usize = (n + 63) / 64;
        if (words_per_set > 0) {
            var cfg_fwd = try buildCsr(allocator, node_count, p.cfg_edges);
            defer cfg_fwd.deinit(allocator);

            var lmap = collections.DenseMap(LocalId, u32).init(allocator);
            defer lmap.deinit();
            for (p.local_ids, 0..) |lid, li| try lmap.put(lid, @intCast(li));

            const use_flat = try allocator.alloc(u64, node_count * words_per_set);
            defer allocator.free(use_flat);
            const def_flat = try allocator.alloc(u64, node_count * words_per_set);
            defer allocator.free(def_flat);
            const live_in = try allocator.alloc(u64, node_count * words_per_set);
            defer allocator.free(live_in);
            @memset(use_flat, 0);
            @memset(def_flat, 0);
            @memset(live_in, 0);

            const MarkBit = struct {
                lmap: *const collections.DenseMap(LocalId, u32),
                slice: []u64,
                fn set(self: @This(), l: LocalId) void {
                    if (self.lmap.get(l)) |d| self.slice[d / 64] |= (@as(u64, 1) << @intCast(d % 64));
                }
            };
            for (p.cfg_stmts, 0..) |sid, ni| {
                const st = store.getCFStmt(sid);
                const off = ni * words_per_set;
                BodyClone.forEachStmtRead(store, st, MarkBit{ .lmap = &lmap, .slice = use_flat[off .. off + words_per_set] }, MarkBit.set);
                BodyClone.forEachStmtDef(store, st, MarkBit{ .lmap = &lmap, .slice = def_flat[off .. off + words_per_set] }, MarkBit.set);
            }

            var lchanged = true;
            while (lchanged) {
                lchanged = false;
                var ni: usize = node_count;
                while (ni > 0) {
                    ni -= 1;
                    const off = ni * words_per_set;
                    for (0..words_per_set) |w| {
                        var out_w: u64 = 0;
                        for (cfg_fwd.neighbors(@intCast(ni))) |succ| {
                            out_w |= live_in[@as(usize, succ) * words_per_set + w];
                        }
                        const new_in = use_flat[off + w] | (out_w & ~def_flat[off + w]);
                        if (new_in != live_in[off + w]) {
                            live_in[off + w] = new_in;
                            lchanged = true;
                        }
                    }
                }
            }

            // 1. For every `arena_exit(slot, depth, _)` at node `ni`: any `.scoped_arena`
            // site executed while `(slot, depth)` was active on the mark stack must have
            // ZERO locals of its undirected component live at `arena_exit.next`.
            for (p.cfg_stmts, 0..) |sid, ni| {
                const st = store.getCFStmt(sid);
                if (st != .arena_exit) continue;
                const ax = st.arena_exit;
                const succs = cfg_fwd.neighbors(@intCast(ni));
                if (succs.len == 0) continue;
                const next_node = succs[0];
                const live_after = live_in[@as(usize, next_node) * words_per_set .. (@as(usize, next_node) + 1) * words_per_set];

                for (p.promoted_sites) |site| {
                    if (site.storage != .scoped_arena) continue;
                    var under_mark = false;
                    for (p.node_stacks[site.node]) |m| {
                        if (m.slot == ax.mark_slot and m.depth == ax.depth) {
                            under_mark = true;
                            break;
                        }
                    }
                    if (!under_mark) continue;
                    const sc = comp_id[site.target_dense];
                    for (0..n) |v| {
                        if (!p.local_is_ptr[v] or comp_id[v] != sc) continue;
                        if ((live_after[v / 64] & (@as(u64, 1) << @intCast(v % 64))) != 0) {
                            return error.PromotedValueLiveAcrossArenaReset;
                        }
                    }
                }
            }

            // 2. For every `.stack_frame` allocation: if node `site.node` can reach itself
            // in the flow CFG (lies on a cycle), verify NO local forward-reachable from
            // `site.target_dense` (along `fwd_edges + extra_fwd`) is live-in at `site.node`
            // (a live alias from a prior iteration would alias the overwritten single stack
            // slot, while distinct upstream boxes in the same undirected component such as
            // `a` in `b = box_box(a)` or `{a, b}` occupy their own stack slots).
            var all_fwd = std.ArrayList(FlowEdgeDense).empty;
            defer all_fwd.deinit(allocator);
            try all_fwd.ensureTotalCapacity(allocator, p.fwd_edges.len + extra_fwd.items.len);
            all_fwd.appendSliceAssumeCapacity(p.fwd_edges);
            all_fwd.appendSliceAssumeCapacity(extra_fwd.items);
            var val_fwd = try buildCsr(allocator, n, all_fwd.items);
            defer val_fwd.deinit(allocator);

            const reach = try allocator.alloc(bool, node_count);
            defer allocator.free(reach);
            var rwork = std.ArrayList(u32).empty;
            defer rwork.deinit(allocator);
            const fwd_reach = try allocator.alloc(bool, n);
            defer allocator.free(fwd_reach);
            var fwork = std.ArrayList(u32).empty;
            defer fwork.deinit(allocator);

            for (p.promoted_sites) |site| {
                if (site.storage != .stack_frame) continue;
                @memset(reach, false);
                rwork.clearRetainingCapacity();
                for (cfg_fwd.neighbors(site.node)) |succ| {
                    if (!reach[succ]) {
                        reach[succ] = true;
                        try rwork.append(allocator, succ);
                    }
                }
                while (rwork.pop()) |u| {
                    if (u == site.node) break;
                    for (cfg_fwd.neighbors(u)) |succ| {
                        if (!reach[succ]) {
                            reach[succ] = true;
                            try rwork.append(allocator, succ);
                        }
                    }
                }
                if (!reach[site.node]) continue;

                @memset(fwd_reach, false);
                fwork.clearRetainingCapacity();
                fwd_reach[site.target_dense] = true;
                try fwork.append(allocator, site.target_dense);
                while (fwork.pop()) |u| {
                    for (val_fwd.neighbors(u)) |nb| {
                        if (p.local_is_ptr[nb] and !fwd_reach[nb]) {
                            fwd_reach[nb] = true;
                            try fwork.append(allocator, nb);
                        }
                    }
                }

                const live_at_reentry = live_in[@as(usize, site.node) * words_per_set .. (@as(usize, site.node) + 1) * words_per_set];
                for (0..n) |v| {
                    if (!p.local_is_ptr[v] or !fwd_reach[v]) continue;
                    if ((live_at_reentry[v / 64] & (@as(u64, 1) << @intCast(v % 64))) != 0) {
                        return error.PromotedValueLiveAcrossArenaReset;
                    }
                }
            }
        }
    }
}
