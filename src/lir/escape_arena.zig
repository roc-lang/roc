//! Exact interprocedural escape & scoped bump-arena inference over statement-only LIR.
//!
//! Computes a monotone least-fixpoint escape and storage-class summary per procedure
//! strictly from explicit LIR control flow (`BodyClone.forEachFlowSuccessor`),
//! `layout.Store`, and `LowLevel.RcEffect` metadata (zero heuristics or fallbacks):
//!
//! - `.stack_promote`: fixed-size non-escaping, non-heap-tainted `box_box` or
//!   `box_alloc_zeroed` promoted into a procedure frame slot (zero RC). When inside
//!   a loop, permitted only when proven dead at every backedge and every exit edge
//!   of its enclosing natural loop (single stack slot reused across iterations).
//! - `.proc_scoped_arena`: non-escaping, non-heap-tainted dynamic allocation outside
//!   loops, bulk-freed via `ScopedArena.reset` at procedure exit.
//! - `.loop_iter_arena`: non-escaping, non-heap-tainted allocation inside a natural
//!   single-entry loop proven dead at every backedge and every exit edge of that loop,
//!   bulk-freed at iteration end via `ScopedArena.resetRetainingFirstSlab` so peak
//!   memory stays O(1) in trip count.
//! - `.callee_return_arena_candidate`: non-loop-enclosed, non-heap-tainted allocation
//!   whose only escape is `ret` in a pure caller-arena-eligible callee (no heap source
//!   can reach `ret` on any branch), eligible for caller-scoped arena specialization.
//! - `.heap`: any allocation that may escape externally, touch an RC/uniqueness/mutating
//!   builtin, share an undirected value-flow component with any heap source, or survive
//!   a loop backedge or loop exit.
//!
//! Includes `verifyPlan`, a genuinely independent structural certifier that re-checks
//! every procedure, summary, allocation site, and caller-arena call directly from the
//! LIR store without calling any helper from `analyze`.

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
/// Parameters at index `>= max_tracked_params` are conservatively treated as escaping
/// and heap-tainted.
pub const max_tracked_params: usize = 64;

/// 2-bit escape join-semilattice:
/// - `none` (`00`): dead at scope exit, never returned or stored externally.
/// - `returns_only` (`01`): may flow to `ret`, never stored externally.
/// - `external` (`10`): may escape into external, indirect, hosted, frame-tail, or raw-pointer storage.
/// - `top` (`11`): both `may_return` and `escapes_extern`.
pub const EscapeState = packed struct(u2) {
    may_return: bool = false,
    escapes_extern: bool = false,

    /// Proven non-escaping within the enclosing procedure.
    pub const none: EscapeState = .{};
    /// Escapes only via the procedure's return value (caller-arena eligible).
    pub const returns_only: EscapeState = .{ .may_return = true };
    /// Escapes into external, indirect, hosted, frame-tail, or raw-pointer memory.
    pub const external: EscapeState = .{ .escapes_extern = true };
    /// Top element: may both return and escape externally.
    pub const top: EscapeState = .{ .may_return = true, .escapes_extern = true };

    /// Least upper bound in the 2-bit escape lattice.
    pub fn join(a: EscapeState, b: EscapeState) EscapeState {
        return .{
            .may_return = a.may_return or b.may_return,
            .escapes_extern = a.escapes_extern or b.escapes_extern,
        };
    }

    /// Exact equality of two escape states.
    pub fn eql(a: EscapeState, b: EscapeState) bool {
        return a.may_return == b.may_return and a.escapes_extern == b.escapes_extern;
    }

    /// True iff `a <= b` in the escape partial order.
    pub fn leq(a: EscapeState, b: EscapeState) bool {
        return (!a.may_return or b.may_return) and (!a.escapes_extern or b.escapes_extern);
    }
};

/// Exact interprocedural escape and storage-class summary for one procedure.
pub const ProcSummary = struct {
    /// True iff the procedure is an internal `.roc` body with no hosted, external,
    /// static-initializer, erased-reuse, erased-capture, dynamic-result, or `.dyn` ops.
    is_analyzable: bool = false,
    /// Per-parameter escape state for positions `0..max_tracked_params - 1`.
    param_escape: [max_tracked_params]EscapeState = @splat(EscapeState.top),
    /// Bit `i` set iff parameter `i` touches a heap-requiring operation, shares a
    /// storage class with a heap source, or merges with another parameter inside this proc.
    param_heap_tainted: u64 = std.math.maxInt(u64),
    /// Aggregate escape state of non-loop-enclosed arena-eligible allocations birthed
    /// inside this procedure that reach `ret`.
    return_alloc_escape: EscapeState = EscapeState.none,
    /// True iff any non-parameter heap source (literal, external/erased call,
    /// non-eligible/loop-escaped/tainted alloc, or non-pure callee) can reach `ret`.
    return_may_carry_non_param_heap: bool = true,
    /// True iff any pointer-carrying parameter of this procedure can reach `ret`.
    return_may_carry_param: bool = true,
    /// True iff the procedure contains at least one arena-eligible concrete allocation site.
    has_local_allocs: bool = false,
    /// True iff the procedure (or a pure caller-arena callee it returns from) has at
    /// least one non-loop-enclosed, non-tainted, returns-only arena allocation reaching `ret`.
    has_return_arena_alloc: bool = false,
    /// Number of explicit parameters on the procedure.
    param_count: u32 = 0,

    /// Query the escape state of parameter `idx` (conservatively `.top` if out of range
    /// or if the procedure is not analyzable).
    pub fn paramEscape(self: *const ProcSummary, idx: usize) EscapeState {
        if (!self.is_analyzable or idx >= max_tracked_params or idx >= self.param_count) {
            return EscapeState.top;
        }
        return self.param_escape[idx];
    }

    /// True iff parameter `idx` requires heap storage (cannot safely receive a stack- or
    /// arena-promoted pointer from a caller).
    pub fn paramHeapTainted(self: *const ProcSummary, idx: usize) bool {
        if (!self.is_analyzable or idx >= max_tracked_params or idx >= self.param_count) {
            return true;
        }
        return (self.param_heap_tainted & (@as(u64, 1) << @intCast(idx))) != 0;
    }

    /// True iff any heap value (parameter or non-parameter heap source) may reach `ret`.
    pub fn returnMayCarryHeap(self: *const ProcSummary) bool {
        return !self.is_analyzable or self.return_may_carry_non_param_heap or self.return_may_carry_param;
    }

    /// True iff this procedure exclusively births arena-eligible allocations along its
    /// returning paths (zero heap branches that could leak) and its only escape is `ret`.
    pub fn isCallerArenaCallee(self: *const ProcSummary) bool {
        return self.is_analyzable and
            self.has_return_arena_alloc and
            !self.return_may_carry_non_param_heap and
            !self.return_may_carry_param and
            self.return_alloc_escape.may_return and
            !self.return_alloc_escape.escapes_extern;
    }
};

/// Target storage class selected for one concrete LIR allocation statement.
pub const StorageDecision = union(enum) {
    /// Fixed-size non-escaping, non-heap-tainted box promoted into a frame slot (zero RC).
    stack_promote,
    /// Non-escaping, non-heap-tainted dynamic allocation in the procedure's scoped arena.
    proc_scoped_arena,
    /// Non-escaping, non-heap-tainted loop-body allocation proven dead at every backedge
    /// and every exit edge of `JoinPointId`, bulk-freed per iteration.
    loop_iter_arena: JoinPointId,
    /// Non-loop-enclosed, non-heap-tainted allocation whose only escape is `ret` inside
    /// a pure caller-arena callee (`CallerArenaCall`).
    callee_return_arena_candidate,
    /// Allocation that remains on the general refcounted heap.
    heap,
};

/// Scope in which a caller-arena-specialized call allocates its returned structure.
///
/// Regions are not separate arenas. The runtime (`ScopedArena`) is one bump arena with
/// mark/reset, so a region is the stretch of that arena above the mark taken when the
/// region began, and resetting to the mark releases everything allocated since. A plan
/// is only usable if that never releases memory a still-open region owns. The discipline
/// the plan is checked against (`TaggedInterpreter` in `escape_arena_fuzz_test.zig`):
/// - a procedure called without a region marks at entry and resets at exit;
/// - a procedure called with a region does NOT reset at exit, because its returned
///   value sits above its own temporaries; the caller's reset releases both;
/// - a loop marks when it is entered and resets at every backedge and every exit.
pub const ArenaRegion = union(enum) {
    /// Procedure-level scoped arena, reset on procedure exit.
    proc_scope,
    /// Per-iteration scoped arena reset at every backedge and exit of `JoinPointId`.
    loop_iter: JoinPointId,
    /// Forward this caller-arena-eligible procedure's incoming caller arena directly
    /// into a pure caller-arena callee whose result contributes to `ret`.
    caller_arena,
};

/// Classified allocation site produced by `analyze`.
pub const AllocSite = struct {
    proc: LirProcSpecId,
    stmt: CFStmtId,
    target: LocalId,
    escape: EscapeState,
    decision: StorageDecision,
};

/// Call site eligible for callee-into-caller scoped arena specialization.
pub const CallerArenaCall = struct {
    caller: LirProcSpecId,
    call_stmt: CFStmtId,
    callee: LirProcSpecId,
    target: LocalId,
    region: ArenaRegion,
};

/// Complete deterministic escape and arena-allocation plan for a `LirStore`.
pub const Plan = struct {
    allocator: Allocator,
    summaries: []ProcSummary,
    alloc_sites: []AllocSite,
    /// CSR offsets into `alloc_sites` indexed by `@backingInt(proc_id)` (len `proc_count + 1`).
    proc_alloc_offsets: []u32,
    caller_arena_calls: []CallerArenaCall,
    /// CSR offsets into `caller_arena_calls` indexed by `@backingInt(proc_id)` (len `proc_count + 1`).
    proc_caller_call_offsets: []u32,

    /// Release all memory owned by this plan.
    pub fn deinit(self: *Plan) void {
        self.allocator.free(self.summaries);
        self.allocator.free(self.alloc_sites);
        self.allocator.free(self.proc_alloc_offsets);
        self.allocator.free(self.caller_arena_calls);
        self.allocator.free(self.proc_caller_call_offsets);
        self.summaries = &.{};
        self.alloc_sites = &.{};
        self.proc_alloc_offsets = &.{};
        self.caller_arena_calls = &.{};
        self.proc_caller_call_offsets = &.{};
    }

    /// Look up the escape summary of `proc_id`.
    pub fn summaryOf(self: *const Plan, proc_id: LirProcSpecId) *const ProcSummary {
        const idx = @backingInt(proc_id);
        std.debug.assert(idx < self.summaries.len);
        return &self.summaries[idx];
    }

    /// All classified `AllocSite`s belonging to `proc_id` in O(1).
    pub fn allocSitesOfProc(self: *const Plan, proc_id: LirProcSpecId) []const AllocSite {
        const idx = @backingInt(proc_id);
        std.debug.assert(idx + 1 < self.proc_alloc_offsets.len);
        return self.alloc_sites[self.proc_alloc_offsets[idx]..self.proc_alloc_offsets[idx + 1]];
    }

    /// All `CallerArenaCall`s belonging to `caller` in O(1).
    pub fn callerArenaCallsOfProc(self: *const Plan, caller: LirProcSpecId) []const CallerArenaCall {
        const idx = @backingInt(caller);
        std.debug.assert(idx + 1 < self.proc_caller_call_offsets.len);
        return self.caller_arena_calls[self.proc_caller_call_offsets[idx]..self.proc_caller_call_offsets[idx + 1]];
    }

    /// Look up the classified `AllocSite` for `(proc, stmt)`, if present.
    pub fn allocSiteOf(self: *const Plan, proc: LirProcSpecId, stmt: CFStmtId) ?AllocSite {
        for (self.allocSitesOfProc(proc)) |site| {
            if (site.stmt == stmt) return site;
        }
        return null;
    }

    /// Look up the `CallerArenaCall` for `(caller, call_stmt)`, if present.
    pub fn callerArenaCallOf(self: *const Plan, caller: LirProcSpecId, call_stmt: CFStmtId) ?CallerArenaCall {
        for (self.callerArenaCallsOfProc(caller)) |call| {
            if (call.call_stmt == call_stmt) return call;
        }
        return null;
    }
};

/// Errors reported by `verifyPlan` if any promoted site or summary violates an invariant.
pub const VerifyError = Allocator.Error || error{
    PromotedAllocationEscapes,
    PromotedAllocationLoopCarried,
    PromotedAllocationHeapTainted,
    InvalidStackPromoteSite,
    InvalidCallerArenaCall,
    SummaryNotSound,
    InvalidAllocSite,
};

// Layout & LowLevel Classification Helpers (Zero Fallbacks, Zero Heuristics)

/// Memoization table for `layoutMayCarryPointer` (`0 = unknown`, `1 = false`, `2 = true`),
/// preventing exponential re-traversal of DAG-shared non-refcounted structs and tag unions.
const PtrLayoutCache = struct {
    entries: []u2,

    fn init(allocator: Allocator, layouts: *const layout_mod.Store) Allocator.Error!PtrLayoutCache {
        const entries = try allocator.alloc(u2, layouts.layouts.len());
        @memset(entries, 0);
        return .{ .entries = entries };
    }

    fn deinit(self: *PtrLayoutCache, allocator: Allocator) void {
        allocator.free(self.entries);
        self.entries = &.{};
    }

    fn layoutMayCarryPointer(self: *PtrLayoutCache, layouts: *const layout_mod.Store, idx: layout_mod.Idx) bool {
        if (idx == .opaque_ptr) return true;
        const raw = @backingInt(idx);
        std.debug.assert(raw < layouts.layouts.len());
        const cached = self.entries[raw];
        if (cached != 0) return cached == 2;

        const lv = layouts.getLayout(idx);
        const result = switch (lv.tag) {
            .ptr, .dynamic, .box, .box_of_zst, .list, .list_of_zst, .erased_callable => true,
            .scalar => switch (lv.getScalar().tag) {
                .str, .opaque_ptr => true,
                .int, .frac, .vector => false,
            },
            .struct_ => blk: {
                const info = layouts.getStructInfo(lv);
                if (info.contains_refcounted) break :blk true;
                for (0..info.fields.len) |fi| {
                    const field = info.fields.get(@intCast(fi));
                    if (field.is_padding) continue;
                    if (self.layoutMayCarryPointer(layouts, field.layout)) break :blk true;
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

fn isNonZstBoxLayout(store: *const LirStore, layouts: *const layout_mod.Store, local: LocalId) bool {
    const idx = store.localLayout(local);
    std.debug.assert(@backingInt(idx) < layouts.layouts.len());
    const lv = layouts.getLayout(idx);
    if (lv.tag != .box) return false;
    const payload_idx: layout_mod.Idx = @fromBackingInt(lv.data);
    std.debug.assert(@backingInt(payload_idx) < layouts.layouts.len());
    const payload_lv = layouts.getLayout(payload_idx);
    return layouts.layoutSizeAlign(payload_lv).size > 0;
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

/// Explicit allowlist of concrete LIR statements eligible for stack or scoped-arena
/// allocation. Every other allocating op (copy-on-write `runtimeUniqueness` ops,
/// `result_shares_args` ops, ZST boxes/lists, empty list literals) stays on the heap.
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
        if (s.op == .box_box or s.op == .box_alloc_zeroed) {
            return if (isNonZstBoxLayout(store, layouts, s.target)) .fixed_box else .none;
        }
        if (s.op == .list_with_capacity) {
            return if (isNonZstListLayout(store, layouts, s.target)) .dynamic_container else .none;
        }
        if (s.op == .str_with_capacity) {
            return if (isStrLayout(store, layouts, s.target)) .dynamic_container else .none;
        }
    }
    return .none;
}

/// True iff `op` is safe to execute on stack- or arena-promoted containers (never
/// calls `roc_dealloc`/`roc_realloc`, never reads or mutates a refcount header).
///
/// - Consuming `.box_unbox` releases its box and is NEVER arena-compatible.
/// - Borrowing projections (`.box_unbox_borrowed`, `.list_get_unsafe`) retain their
///   result (`RcEffect.retain_result`), which is a zero-RC no-op only when the target
///   layout carries no pointers (`!target_is_ptr`).
/// - Raw pointer ops (`.ptr_alloca`, `.ptr_store`, `.ptr_load`, `.ptr_cast`) and
///   `.crash` are never arena-compatible.
fn isArenaCompatibleLowLevel(op: LIR.LowLevel, rc: LIR.LowLevel.RcEffect, target_is_ptr: bool) bool {
    if (op == .box_box or
        op == .box_alloc_zeroed or
        op == .list_with_capacity or
        op == .str_with_capacity)
    {
        return true;
    }
    if (op == .box_unbox_borrowed or op == .list_get_unsafe) {
        return !target_is_ptr;
    }
    if (op == .ptr_alloca or op == .ptr_store or op == .ptr_load or op == .ptr_cast or op == .crash) {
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
        // Any non-`.none` PendingDrive (including `.always`, which replaces `target`
        // with a pending erased call's arbitrary heap result) is non-ordinary.
        if (extra.drive != .none) return false;
    }
    return true;
}

fn procHasAnalyzableHeader(spec: LIR.LirProcSpec) bool {
    return spec.body != .none and
        spec.hosted.get() == null and
        !spec.external and
        spec.abi == .roc and
        !spec.is_static_initializer and
        spec.erased_reuse_arg == .none and
        spec.erased_capture_arg == .none and
        spec.dyn_result == .none;
}

// Exact Flow CFG, Natural Loops, and Liveness (O(V + E))

const LoopInfo = struct {
    join_id: JoinPointId,
    header_node: u32,
    /// False iff the loop's SCC also holds a cycle with several entries (an irreducible
    /// cycle), which no header bounds. Nothing in such an SCC is promoted.
    is_natural: bool,
    /// Number of CFG nodes belonging to this loop (innermost loop = smallest `member_count`).
    member_count: u32,
    /// Dense local indices live at `header_node` (backedge) or any exit target of this loop.
    live_at_boundary: []u64,
};

const FlowEdgeDense = struct {
    src: u32,
    dst: u32,
};

const DirectCallRecord = struct {
    stmt: CFStmtId,
    target_local: LocalId,
    target_dense: u32,
    callee: LirProcSpecId,
    arg_start: u32,
    arg_len: u32,
    is_ordinary: bool,
    /// True iff the statement lies on some CFG cycle.
    in_cycle: bool,
    /// Index into `ProcGraph.loops` of the innermost natural loop, or `null` if there is none.
    enclosing_loop: ?u32,
    /// True iff `target_dense` can reach a local live at `enclosing_loop`'s backedge or exit,
    /// or the statement is on a cycle that no natural loop bounds.
    escapes_enclosing_loop: bool = false,
};

const RawAllocSite = struct {
    stmt: CFStmtId,
    target_local: LocalId,
    target_dense: u32,
    kind: AllocKind,
    /// True iff the statement lies on some CFG cycle.
    in_cycle: bool,
    /// Index into `ProcGraph.loops` of the innermost natural loop, or `null` if there is none.
    enclosing_loop: ?u32,
    /// True iff `target_dense` can reach a local live at `enclosing_loop`'s backedge or exit,
    /// or the statement is on a cycle that no natural loop bounds.
    escapes_enclosing_loop: bool = false,
};

/// CSR adjacency list over dense vertex indices `0..V-1`.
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

const ProcGraph = struct {
    proc_id: LirProcSpecId,
    is_analyzable: bool = false,
    param_count: u32 = 0,
    param_dense: [max_tracked_params]?u32 = @splat(null),

    /// Dense local index `0..local_count - 1` for locals referenced in this proc.
    local_count: u32 = 0,
    local_is_ptr: []bool = &.{},
    ret_locals: []u32 = &.{},

    /// Base escape states seeded purely inside this proc (before interprocedural calls).
    base_escape: []EscapeState = &.{},
    /// Base `heap_tainted` flags from incompatible ops, literals, non-eligible allocs,
    /// external/erased calls, and non-ordinary calls (excludes this proc's own params).
    base_taint_no_params: []bool = &.{},
    /// Concrete non-param heap sources inside this proc.
    base_non_param_heap_source: []bool = &.{},

    /// CSR forward value-flow graph (`src -> dst`).
    fwd_flow: CsrGraph = .{},
    /// CSR reverse value-flow graph (`dst -> src`).
    rev_flow: CsrGraph = .{},
    /// CSR undirected value-flow graph (`src <-> dst`).
    undir_flow: CsrGraph = .{},

    /// Loops discovered in this procedure via exact Tarjan SCC + natural-loop analysis.
    loops: []LoopInfo = &.{},
    /// Flat array of dense arg indices referenced by `calls`.
    call_arg_dense: []u32 = &.{},
    /// Direct calls inside this procedure.
    calls: []DirectCallRecord = &.{},
    /// Arena-eligible concrete allocation sites in discovery order.
    allocs: []RawAllocSite = &.{},

    fn deinit(self: *ProcGraph, allocator: Allocator) void {
        allocator.free(self.local_is_ptr);
        allocator.free(self.ret_locals);
        allocator.free(self.base_escape);
        allocator.free(self.base_taint_no_params);
        allocator.free(self.base_non_param_heap_source);
        self.fwd_flow.deinit(allocator);
        self.rev_flow.deinit(allocator);
        self.undir_flow.deinit(allocator);
        for (self.loops) |lp| {
            allocator.free(lp.live_at_boundary);
        }
        allocator.free(self.loops);
        allocator.free(self.call_arg_dense);
        allocator.free(self.calls);
        allocator.free(self.allocs);
        self.* = .{ .proc_id = self.proc_id };
    }
};

const DenseLocalInterner = struct {
    allocator: Allocator,
    map: collections.DenseMap(LocalId, u32),
    is_ptr: std.ArrayList(bool) = .empty,

    fn init(allocator: Allocator) DenseLocalInterner {
        return .{ .allocator = allocator, .map = collections.DenseMap(LocalId, u32).init(allocator) };
    }

    fn deinit(self: *DenseLocalInterner) void {
        self.map.deinit();
        self.is_ptr.deinit(self.allocator);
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
            const id: u32 = @intCast(self.is_ptr.items.len);
            gop.value_ptr.* = id;
            try self.is_ptr.append(self.allocator, ptr_cache.localMayCarryPointer(store, layouts, local));
        }
        return gop.value_ptr.*;
    }

    fn get(self: *const DenseLocalInterner, local: LocalId) ?u32 {
        return self.map.get(local);
    }
};

/// Build the exact flow CFG, Tarjan SCC loops, per-loop boundary liveness, and
/// CSR value-flow graphs for a single procedure in O(V + E).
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
    if (!procHasAnalyzableHeader(spec)) return graph;
    const entry_stmt = spec.body.get().?;

    // Pass 1: Structurally index every join point reachable from `entry_stmt`
    // (without walking `switch.continuation`, which is release metadata).
    var join_body_by_id = collections.DenseMap(JoinPointId, CFStmtId).init(allocator);
    defer join_body_by_id.deinit();
    var join_params_by_id = collections.DenseMap(JoinPointId, LIR.LocalSpan).init(allocator);
    defer join_params_by_id.deinit();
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
                try join_params_by_id.put(stmt_ptr.join.id, stmt_ptr.join.params);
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

    // Pass 2: Build the EXACT execution flow CFG via `BodyClone.forEachFlowSuccessor`
    // plus `jump -> join.body`. Dead join bodies are never visited.
    var cfg_stmts = std.ArrayList(CFStmtId).empty;
    defer cfg_stmts.deinit(allocator);
    var stmt_to_node = collections.DenseMap(CFStmtId, u32).init(allocator);
    defer stmt_to_node.deinit();
    var cfg_edges = std.ArrayList(FlowEdgeDense).empty;
    defer cfg_edges.deinit(allocator);
    var cfg_rev_edges = std.ArrayList(FlowEdgeDense).empty;
    defer cfg_rev_edges.deinit(allocator);
    var has_dyn = false;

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
            if (stmt == .dyn) {
                has_dyn = true;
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

    if (has_dyn) return graph;
    graph.is_analyzable = true;

    const node_count = cfg_stmts.items.len;
    var cfg_fwd = try buildCsr(allocator, node_count, cfg_edges.items);
    defer cfg_fwd.deinit(allocator);
    var cfg_rev = try buildCsr(allocator, node_count, cfg_rev_edges.items);
    defer cfg_rev.deinit(allocator);

    // Pass 3: Tarjan SCC over the exact flow CFG to detect ALL loops (including
    // nested loops, self-loops, and mutual two-join cycles `J1 <-> J2`).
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
    graph.local_is_ptr = try allocator.dupe(bool, interner.is_ptr.items);

    // Every CFG node that lies on some cycle: its SCC has several nodes, or it jumps to itself.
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

    // Compute natural-loop membership, the innermost natural loop per CFG node, and
    // backward liveness at every loop's backedge and exit targets.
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

        // `edge_is_back[i]` marks `cfg_edges[i]` as a backedge: its target is a loop
        // header that dominates its source.
        const edge_is_back = try allocator.alloc(bool, cfg_edges.items.len);
        defer allocator.free(edge_is_back);
        @memset(edge_is_back, false);

        const reach_avoiding = try allocator.alloc(bool, node_count);
        defer allocator.free(reach_avoiding);
        const in_this_loop = try allocator.alloc(bool, node_count);
        defer allocator.free(in_this_loop);
        var rstack = std.ArrayList(u32).empty;
        defer rstack.deinit(allocator);

        for (headers.items) |hdr| {
            const h = hdr.header_node;

            // `h` dominates exactly the nodes the entry (node 0) cannot reach once `h`
            // is removed from the CFG.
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

            // The natural loop of `h` is `h` plus every node that reaches a backedge
            // source without passing through `h`. An edge into `h` from a node `h` does
            // not dominate is a loop entry, not a backedge: following it backward would
            // pull the enclosing loop into this one.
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
            // A join reached only by forward jumps heads no natural loop: it is a merge
            // point inside a loop body, or one entry of an irreducible cycle.
            if (!has_backedge) continue;
            while (rstack.pop()) |u| {
                for (cfg_rev.neighbors(u)) |pred| {
                    if (!in_this_loop[pred]) {
                        in_this_loop[pred] = true;
                        try rstack.append(allocator, pred);
                    }
                }
            }

            var member_count: u32 = 0;
            for (in_this_loop) |is_member| {
                if (is_member) member_count += 1;
            }

            try loops.ensureUnusedCapacity(allocator, 1);
            const boundary = try allocator.alloc(u64, words_per_set);
            @memset(boundary, 0);
            if (words_per_set > 0) {
                const hdr_row = live_in_flat[h * words_per_set .. (h + 1) * words_per_set];
                for (0..words_per_set) |w| boundary[w] |= hdr_row[w];

                for (0..node_count) |n| {
                    if (!in_this_loop[n]) continue;
                    for (cfg_fwd.neighbors(@intCast(n))) |succ| {
                        if (!in_this_loop[succ]) {
                            const succ_row = live_in_flat[succ * words_per_set .. (succ + 1) * words_per_set];
                            for (0..words_per_set) |w| boundary[w] |= succ_row[w];
                        }
                    }
                }
                if (join_params_by_id.get(hdr.join_id)) |jparams| {
                    const jspan = store.getLocalSpan(jparams);
                    for (0..jspan.len) |jpi| {
                        const plid = GuardedList.at(jspan, jpi);
                        if (interner.get(plid)) |d| {
                            boundary[d / 64] |= @as(u64, 1) << @intCast(d % 64);
                        }
                    }
                }
            }

            const li: u32 = @intCast(loops.items.len);
            loops.appendAssumeCapacity(.{
                .join_id = hdr.join_id,
                .header_node = h,
                .is_natural = true,
                .member_count = member_count,
                .live_at_boundary = boundary,
            });

            // Natural loops with different headers are nested or disjoint, so the
            // smallest loop holding a node is its innermost one.
            for (0..node_count) |n| {
                if (!in_this_loop[n]) continue;
                if (node_innermost_loop[n]) |prev_li| {
                    if (member_count < loops.items[prev_li].member_count) {
                        node_innermost_loop[n] = li;
                    }
                } else {
                    node_innermost_loop[n] = li;
                }
            }
        }

        // A CFG whose loops are all natural is acyclic once every backedge is removed.
        // A cycle that survives has several entries, so no header above bounds its
        // iterations and "innermost natural loop" says nothing about how often its
        // statements run. Mark every loop of such an SCC non-natural.
        {
            var fwd_only_edges = std.ArrayList(FlowEdgeDense).empty;
            defer fwd_only_edges.deinit(allocator);
            for (cfg_edges.items, 0..) |e, ei| {
                if (!edge_is_back[ei]) try fwd_only_edges.append(allocator, e);
            }
            var fwd_only = try buildCsr(allocator, node_count, fwd_only_edges.items);
            defer fwd_only.deinit(allocator);
            const fwd_scc_id = try allocator.alloc(u32, node_count);
            defer allocator.free(fwd_scc_id);
            const fwd_scc_size = try computeTarjanSccs(allocator, node_count, &fwd_only, fwd_scc_id);
            defer allocator.free(fwd_scc_size);

            const scc_irreducible = try allocator.alloc(bool, scc_size.len);
            defer allocator.free(scc_irreducible);
            @memset(scc_irreducible, false);
            for (0..node_count) |n| {
                if (fwd_scc_size[fwd_scc_id[n]] > 1) scc_irreducible[scc_id[n]] = true;
            }
            for (loops.items) |*lp| {
                if (scc_irreducible[scc_id[lp.header_node]]) lp.is_natural = false;
            }
        }

        graph.loops = try loops.toOwnedSlice(allocator);
    }

    // Pass 4: Extract value-flow edges, base escapes, heap sources, taint seeds,
    // direct calls, and arena-eligible allocation sites.
    graph.base_escape = try allocator.alloc(EscapeState, local_count);
    @memset(graph.base_escape, EscapeState.none);
    graph.base_taint_no_params = try allocator.alloc(bool, local_count);
    @memset(graph.base_taint_no_params, false);
    graph.base_non_param_heap_source = try allocator.alloc(bool, local_count);
    @memset(graph.base_non_param_heap_source, false);

    var fwd_flow_edges = std.ArrayList(FlowEdgeDense).empty;
    defer fwd_flow_edges.deinit(allocator);
    var rev_flow_edges = std.ArrayList(FlowEdgeDense).empty;
    defer rev_flow_edges.deinit(allocator);
    var undir_flow_edges = std.ArrayList(FlowEdgeDense).empty;
    defer undir_flow_edges.deinit(allocator);
    var ret_locals_list = std.ArrayList(u32).empty;
    defer ret_locals_list.deinit(allocator);
    var call_args_dense_list = std.ArrayList(u32).empty;
    defer call_args_dense_list.deinit(allocator);
    var calls_list = std.ArrayList(DirectCallRecord).empty;
    defer calls_list.deinit(allocator);
    var allocs_list = std.ArrayList(RawAllocSite).empty;
    defer allocs_list.deinit(allocator);

    const FlowAdder = struct {
        fwd: *std.ArrayList(FlowEdgeDense),
        rev: *std.ArrayList(FlowEdgeDense),
        undir: *std.ArrayList(FlowEdgeDense),
        is_ptr: []const bool,
        allocator: Allocator,

        fn add(self: *@This(), src: u32, dst: u32) Allocator.Error!void {
            if (src == dst) return;
            if (!self.is_ptr[src] and !self.is_ptr[dst]) return;
            try self.fwd.append(self.allocator, .{ .src = src, .dst = dst });
            try self.rev.append(self.allocator, .{ .src = dst, .dst = src });
            try self.undir.append(self.allocator, .{ .src = src, .dst = dst });
            try self.undir.append(self.allocator, .{ .src = dst, .dst = src });
        }
    };
    var adder: FlowAdder = .{
        .fwd = &fwd_flow_edges,
        .rev = &rev_flow_edges,
        .undir = &undir_flow_edges,
        .is_ptr = graph.local_is_ptr,
        .allocator = allocator,
    };

    for (cfg_stmts.items, 0..) |stmt_id, node_idx| {
        const stmt = store.getCFStmt(stmt_id);
        const enclosing_loop = node_innermost_loop[node_idx];
        const in_cycle = node_in_cycle[node_idx];

        switch (stmt) {
            .assign_ref => |s| {
                const src = interner.get(BodyClone.refOpSource(s.op)).?;
                const dst = interner.get(s.target).?;
                try adder.add(src, dst);
            },
            .set_local => |s| {
                const src = interner.get(s.value).?;
                const dst = interner.get(s.target).?;
                try adder.add(src, dst);
            },
            .assign_struct => |s| {
                const dst = interner.get(s.target).?;
                const fields = store.getLocalSpan(s.fields);
                for (0..fields.len) |fi| {
                    const src = interner.get(GuardedList.at(fields, fi)).?;
                    try adder.add(src, dst);
                }
            },
            .assign_tag => |s| {
                if (s.payload) |payload| {
                    const src = interner.get(payload).?;
                    const dst = interner.get(s.target).?;
                    try adder.add(src, dst);
                }
            },
            .assign_list => |s| {
                const dst = interner.get(s.target).?;
                const elems = store.getLocalSpan(s.elems);
                for (0..elems.len) |ei| {
                    const src = interner.get(GuardedList.at(elems, ei)).?;
                    try adder.add(src, dst);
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
                if (graph.local_is_ptr[dst]) {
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
                const arena_compat = isArenaCompatibleLowLevel(s.op, rc, graph.local_is_ptr[dst]);

                if (alloc_kind != .none) {
                    try allocs_list.append(allocator, .{
                        .stmt = stmt_id,
                        .target_local = s.target,
                        .target_dense = dst,
                        .kind = alloc_kind,
                        .in_cycle = in_cycle,
                        .enclosing_loop = enclosing_loop,
                    });
                }

                if (s.op == .ptr_store) {
                    if (args.len >= 2) {
                        const p_dest = interner.get(GuardedList.at(args, 0)).?;
                        const p_val = interner.get(GuardedList.at(args, 1)).?;
                        try adder.add(p_val, p_dest);
                        if (graph.local_is_ptr[p_dest]) {
                            graph.base_non_param_heap_source[p_dest] = true;
                        }
                    }
                    for (0..args.len) |ai| {
                        const a = interner.get(GuardedList.at(args, ai)).?;
                        if (graph.local_is_ptr[a]) {
                            graph.base_escape[a] = graph.base_escape[a].join(EscapeState.external);
                            graph.base_taint_no_params[a] = true;
                        }
                    }
                } else {
                    const flow_mask = rc.retain_args | rc.result_aliases_consumed_args | rc.result_borrows_args | rc.result_shares_args;
                    for (0..args.len) |ai| {
                        const a = interner.get(GuardedList.at(args, ai)).?;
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
                        if (alloc_kind == .none and (rc.may_allocate or s.op == .ptr_alloca or s.op == .ptr_load or s.op == .ptr_cast)) {
                            graph.base_non_param_heap_source[dst] = true;
                        }
                    }
                }
            },
            .assign_call => |s| {
                const dst = interner.get(s.target).?;
                const ordinary = isDirectCallOrdinary(store, s);
                const args = store.getLocalSpan(s.args);
                const arg_start: u32 = @intCast(call_args_dense_list.items.len);
                for (0..args.len) |ai| {
                    const ad = interner.get(GuardedList.at(args, ai)).?;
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
            .ret => |s| {
                const v = interner.get(s.value).?;
                try ret_locals_list.append(allocator, v);
                if (graph.local_is_ptr[v]) {
                    graph.base_escape[v] = graph.base_escape[v].join(EscapeState.returns_only);
                }
            },
            .incref => |s| {
                const v = interner.get(s.value).?;
                if (graph.local_is_ptr[v]) graph.base_taint_no_params[v] = true;
            },
            .decref => |s| {
                const v = interner.get(s.value).?;
                if (graph.local_is_ptr[v]) graph.base_taint_no_params[v] = true;
            },
            .decref_if_initialized => |s| {
                const v = interner.get(s.value).?;
                if (graph.local_is_ptr[v]) graph.base_taint_no_params[v] = true;
            },
            .free => |s| {
                const v = interner.get(s.value).?;
                if (graph.local_is_ptr[v]) graph.base_taint_no_params[v] = true;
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
            .arena_enter,
            .arena_exit,
            .switch_stmt,
            .switch_initialized_payload,
            .join,
            .jump,
            => {},
            .dyn => unreachable, // rejected above during flow-CFG walk
        }
    }

    graph.fwd_flow = try buildCsr(allocator, local_count, fwd_flow_edges.items);
    graph.rev_flow = try buildCsr(allocator, local_count, rev_flow_edges.items);
    graph.undir_flow = try buildCsr(allocator, local_count, undir_flow_edges.items);
    graph.ret_locals = try ret_locals_list.toOwnedSlice(allocator);
    graph.call_arg_dense = try call_args_dense_list.toOwnedSlice(allocator);
    graph.calls = try calls_list.toOwnedSlice(allocator);
    graph.allocs = try allocs_list.toOwnedSlice(allocator);

    // Precompute `escapes_enclosing_loop` for each allocation and direct call inside a loop
    // by reverse-walking `rev_flow` from `loop.live_at_boundary` (exact O(L + E) per loop).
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
                for (graph.rev_flow.neighbors(dst)) |src| {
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

    // A statement on a cycle that no natural loop contains has no iteration boundary to
    // be dead at, so it is treated as escaping.
    for (graph.allocs) |*a| {
        if (a.in_cycle and a.enclosing_loop == null) a.escapes_enclosing_loop = true;
    }
    for (graph.calls) |*c| {
        if (c.in_cycle and c.enclosing_loop == null) c.escapes_enclosing_loop = true;
    }

    return graph;
}

/// Iterative Tarjan SCC on CSR graph `fwd` (O(V + E)).
/// Writes each node's SCC index into `scc_id` (in reverse topological order: sinks get
/// lower SCC IDs than their predecessors) and returns owned `scc_size` slice.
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

/// Exact backward read-before-def liveness over the flow CFG using dense bitsets.
fn computeFlowLiveness(
    allocator: Allocator,
    store: *const LirStore,
    cfg_stmts: []const CFStmtId,
    cfg_fwd: *const CsrGraph,
    cfg_rev: *const CsrGraph,
    interner: *const DenseLocalInterner,
    words_per_set: usize,
) Allocator.Error![]u64 {
    const n = cfg_stmts.len;
    const reads_flat = try allocator.alloc(u64, n * words_per_set);
    defer allocator.free(reads_flat);
    const defs_flat = try allocator.alloc(u64, n * words_per_set);
    defer allocator.free(defs_flat);
    @memset(reads_flat, 0);
    @memset(defs_flat, 0);

    const BitCtx = struct {
        row: []u64,
        interner: *const DenseLocalInterner,
        fn note(self: *@This(), local: LocalId) void {
            const d = self.interner.get(local).?;
            self.row[d / 64] |= @as(u64, 1) << @intCast(d % 64);
        }
    };

    for (cfg_stmts, 0..) |stmt_id, ni| {
        const stmt = store.getCFStmt(stmt_id);
        var rctx: BitCtx = .{
            .row = reads_flat[ni * words_per_set .. (ni + 1) * words_per_set],
            .interner = interner,
        };
        BodyClone.forEachStmtRead(store, stmt, &rctx, BitCtx.note);

        if (stmt != .join) {
            var dctx: BitCtx = .{
                .row = defs_flat[ni * words_per_set .. (ni + 1) * words_per_set],
                .interner = interner,
            };
            BodyClone.forEachStmtDef(store, stmt, &dctx, BitCtx.note);
        }
    }

    const live_in = try allocator.alloc(u64, n * words_per_set);
    errdefer allocator.free(live_in);
    @memcpy(live_in, reads_flat);

    const in_queue = try allocator.alloc(bool, n);
    defer allocator.free(in_queue);
    @memset(in_queue, true);
    var worklist = std.ArrayList(u32).empty;
    defer worklist.deinit(allocator);
    try worklist.ensureTotalCapacity(allocator, n);
    var i: usize = n;
    while (i > 0) {
        i -= 1;
        worklist.appendAssumeCapacity(@intCast(i));
    }

    while (worklist.pop()) |u| {
        in_queue[u] = false;
        const u_in = live_in[u * words_per_set .. (u + 1) * words_per_set];
        const u_reads = reads_flat[u * words_per_set .. (u + 1) * words_per_set];
        const u_defs = defs_flat[u * words_per_set .. (u + 1) * words_per_set];
        var changed = false;
        for (0..words_per_set) |w| {
            var out_w: u64 = 0;
            for (cfg_fwd.neighbors(u)) |succ| {
                out_w |= live_in[succ * words_per_set + w];
            }
            const next_w = u_reads[w] | (out_w & ~u_defs[w]);
            if (next_w != u_in[w]) {
                u_in[w] = next_w;
                changed = true;
            }
        }
        if (changed) {
            for (cfg_rev.neighbors(u)) |pred| {
                if (!in_queue[pred]) {
                    in_queue[pred] = true;
                    try worklist.append(allocator, pred);
                }
            }
        }
    }

    return live_in;
}

// Linear-Time Per-Procedure Solver & Two-Phase Monotone SCC Fixpoint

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
    summary: ProcSummary,

    fn deinit(self: *ProcPhase1Result, allocator: Allocator) void {
        allocator.free(self.escape);
        allocator.free(self.local_taint);
    }
};

/// Strictly monotone Phase 1 evaluation for one procedure: computes exact escapes,
/// bidirectional `local_taint`/`body_taint`, `return_may_carry_non_param_heap`, and
/// `return_may_carry_param` from current `summaries`. Does NOT read `has_return_arena_alloc`.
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
    defer allocator.free(body_taint);
    const from_non_param_heap = try allocator.alloc(bool, n);
    defer allocator.free(from_non_param_heap);
    const from_param = try allocator.alloc(bool, n);
    defer allocator.free(from_param);

    @memcpy(escape, graph.base_escape);
    @memcpy(body_taint, graph.base_taint_no_params);
    @memcpy(local_taint, graph.base_taint_no_params);
    @memcpy(from_non_param_heap, graph.base_non_param_heap_source);
    @memset(from_param, false);

    // Seed this proc's pointer-carrying parameters in `local_taint` and `from_param`.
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
            }
        }

        if (graph.local_is_ptr[call.target_dense]) {
            if (!callee_sum.is_analyzable or callee_sum.return_may_carry_non_param_heap or call.escapes_enclosing_loop) {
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
    defer extra_undir.deinit(allocator);
    if (extra_fwd_list.items.len > 0) {
        extra_fwd = try buildCsr(allocator, n, extra_fwd_list.items);
        extra_rev = try buildCsr(allocator, n, extra_rev_list.items);
        extra_undir = try buildCsr(allocator, n, extra_undir_list.items);
    }

    try propagateEscapeWithExtras(allocator, graph, escape, &extra_rev);

    // Precompute parameter reachability to `ret`: if ANY pointer-carrying parameter can
    // reach `ret`, this procedure cannot be a pure `isCallerArenaCallee()`, so every
    // returning local allocation or call inside it runs on the heap and makes
    // `return_may_carry_non_param_heap = true`.
    try propagateForwardWithExtras(allocator, graph, from_param, &extra_fwd);
    var ret_has_param = false;
    for (graph.ret_locals) |rd| {
        if (graph.local_is_ptr[rd] and from_param[rd]) {
            ret_has_param = true;
            break;
        }
    }

    // Track undirected components that touch any returning local (`escape[d].may_return`).
    // A returning allocation (`.callee_return_arena_candidate`) runs on the heap when its
    // procedure is entered via its unspecialized entry point, and in the caller's arena when
    // entered via a `CallerArenaCall`. Any non-returning allocation or call sharing an
    // undirected component with a returning value cannot safely live in either `.proc_scoped_arena`
    // (heap leak on unspecialized entry) or `.heap` (RC on caller arena), so mixed
    // returning/non-returning components must stay entirely `.heap` (fixes C5a & C5b).
    const touches_returning = try allocator.alloc(bool, n);
    defer allocator.free(touches_returning);
    for (0..n) |v| {
        touches_returning[v] = graph.local_is_ptr[v] and escape[v].may_return;
    }
    try propagateUndirectedWithExtras(allocator, graph, touches_returning, &extra_undir);

    // Fixpoint between taint and forced-heap allocations (so wrapping a loop-escaped,
    // externally-escaping, or mixed returning/non-returning heap allocation taints its
    // entire undirected component).
    while (true) {
        try propagateUndirectedWithExtras(allocator, graph, local_taint, &extra_undir);
        try propagateUndirectedWithExtras(allocator, graph, body_taint, &extra_undir);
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

        var added = false;
        for (graph.allocs) |a| {
            const d = a.target_dense;
            const esc = escape[d];
            const forced_heap = esc.escapes_extern or
                a.escapes_enclosing_loop or
                (a.in_cycle and esc.may_return) or
                (!esc.may_return and touches_returning[d]) or
                (esc.may_return and ret_cannot_be_caller_arena);
            if (forced_heap or local_taint[d]) {
                if (!from_non_param_heap[d]) {
                    from_non_param_heap[d] = true;
                    added = true;
                }
                if (!local_taint[d]) {
                    local_taint[d] = true;
                    added = true;
                }
                if (forced_heap and !body_taint[d]) {
                    body_taint[d] = true;
                    added = true;
                }
            }
        }
        // Force to heap any ordinary call inside a cycle returning out of this proc,
        // or any non-returning call touching a returning value in the same component,
        // or any returning call to an allocating callee when this proc cannot be caller-arena.
        for (graph.calls) |c| {
            if (!c.is_ordinary or !graph.local_is_ptr[c.target_dense]) continue;
            const esc = escape[c.target_dense];
            const csum = &summaries[@backingInt(c.callee)];
            const callee_may_return_alloc = csum.has_local_allocs or csum.return_alloc_escape.may_return;
            const forced_heap = (c.in_cycle and esc.may_return) or
                (!esc.may_return and touches_returning[c.target_dense]) or
                (esc.may_return and ret_cannot_be_caller_arena and callee_may_return_alloc);
            if (forced_heap or (local_taint[c.target_dense] and callee_may_return_alloc)) {
                if (!from_non_param_heap[c.target_dense]) {
                    from_non_param_heap[c.target_dense] = true;
                    added = true;
                }
                if (!local_taint[c.target_dense]) {
                    local_taint[c.target_dense] = true;
                    added = true;
                }
                if (forced_heap and !body_taint[c.target_dense]) {
                    body_taint[c.target_dense] = true;
                    added = true;
                }
            }
        }
        if (!added) break;
    }

    try propagateForwardWithExtras(allocator, graph, from_non_param_heap, &extra_fwd);

    // Taint any pointer-carrying parameter that merges with another pointer-carrying
    // parameter or with a local allocation in this proc.
    const param_owner = try allocator.alloc(?u32, n);
    defer allocator.free(param_owner);
    @memset(param_owner, null);
    var merged_param_mask: u64 = 0;
    {
        var work = std.ArrayList(u32).empty;
        defer work.deinit(allocator);
        for (0..max_tracked_params) |pi| {
            const pd = graph.param_dense[pi] orelse continue;
            if (!graph.local_is_ptr[pd]) continue;
            if (param_owner[pd]) |prev_pi| {
                merged_param_mask |= (@as(u64, 1) << @intCast(pi)) | (@as(u64, 1) << @intCast(prev_pi));
                continue;
            }
            param_owner[pd] = @intCast(pi);
            work.clearRetainingCapacity();
            try work.append(allocator, pd);
            while (work.pop()) |u| {
                for (graph.undir_flow.neighbors(u)) |v| {
                    if (!graph.local_is_ptr[v]) continue;
                    if (param_owner[v]) |other| {
                        if (other != pi) {
                            merged_param_mask |= (@as(u64, 1) << @intCast(pi)) | (@as(u64, 1) << @intCast(other));
                        }
                    } else {
                        param_owner[v] = @intCast(pi);
                        try work.append(allocator, v);
                    }
                }
                if (extra_undir.offsets.len > 0) {
                    for (extra_undir.neighbors(u)) |v| {
                        if (!graph.local_is_ptr[v]) continue;
                        if (param_owner[v]) |other| {
                            if (other != pi) {
                                merged_param_mask |= (@as(u64, 1) << @intCast(pi)) | (@as(u64, 1) << @intCast(other));
                            }
                        } else {
                            param_owner[v] = @intCast(pi);
                            try work.append(allocator, v);
                        }
                    }
                }
            }
        }
    }
    for (graph.allocs) |a| {
        if (param_owner[a.target_dense]) |owner_pi| {
            merged_param_mask |= @as(u64, 1) << @intCast(owner_pi);
        }
    }
    for (graph.calls) |c| {
        if (!c.is_ordinary or !graph.local_is_ptr[c.target_dense]) continue;
        const csum = &summaries[@backingInt(c.callee)];
        if (csum.has_local_allocs or csum.return_alloc_escape.may_return) {
            if (param_owner[c.target_dense]) |owner_pi| {
                merged_param_mask |= @as(u64, 1) << @intCast(owner_pi);
            }
        }
    }

    var summary: ProcSummary = .{
        .is_analyzable = true,
        .param_escape = @splat(EscapeState.top),
        .param_heap_tainted = std.math.maxInt(u64),
        .return_alloc_escape = EscapeState.none,
        .return_may_carry_non_param_heap = false,
        .return_may_carry_param = false,
        .has_local_allocs = graph.allocs.len > 0,
        .has_return_arena_alloc = false,
        .param_count = graph.param_count,
    };

    var tainted_mask: u64 = 0;
    const tracked = @min(@as(usize, graph.param_count), max_tracked_params);
    for (0..tracked) |pi| {
        const pd = graph.param_dense[pi].?;
        summary.param_escape[pi] = escape[pd];
        if (graph.local_is_ptr[pd] and (body_taint[pd] or (merged_param_mask & (@as(u64, 1) << @intCast(pi))) != 0)) {
            tainted_mask |= @as(u64, 1) << @intCast(pi);
        }
    }
    if (tracked < max_tracked_params) {
        tainted_mask |= (~@as(u64, 0)) << @intCast(tracked);
    }
    summary.param_heap_tainted = tainted_mask;

    for (graph.allocs) |a| {
        const esc = escape[a.target_dense];
        if (esc.may_return) {
            summary.return_alloc_escape = summary.return_alloc_escape.join(esc);
        }
    }
    for (graph.calls) |c| {
        if (!c.is_ordinary) continue;
        const esc = escape[c.target_dense];
        if (esc.may_return and summaries[@backingInt(c.callee)].return_alloc_escape.may_return) {
            summary.return_alloc_escape = summary.return_alloc_escape.join(esc);
        }
    }
    for (graph.ret_locals) |rd| {
        if (!graph.local_is_ptr[rd]) continue;
        if (from_non_param_heap[rd]) summary.return_may_carry_non_param_heap = true;
        if (from_param[rd]) summary.return_may_carry_param = true;
        if (escape[rd].escapes_extern) {
            summary.return_alloc_escape = summary.return_alloc_escape.join(EscapeState.top);
        }
    }

    return .{
        .escape = escape,
        .local_taint = local_taint,
        .summary = summary,
    };
}

fn phase1SummaryChanged(old: *const ProcSummary, new: *const ProcSummary) bool {
    if (old.return_may_carry_non_param_heap != new.return_may_carry_non_param_heap) return true;
    if (old.return_may_carry_param != new.return_may_carry_param) return true;
    if (old.param_heap_tainted != new.param_heap_tainted) return true;
    if (!old.return_alloc_escape.eql(new.return_alloc_escape)) return true;
    const tracked = @min(@as(usize, old.param_count), max_tracked_params);
    for (0..tracked) |pi| {
        if (!old.param_escape[pi].eql(new.param_escape[pi])) return true;
    }
    return false;
}

/// Run exact whole-program escape and scoped-arena inference over every procedure in `store`.
pub fn analyze(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
) Allocator.Error!Plan {
    const proc_count = store.procSpecCount();
    var ptr_cache = try PtrLayoutCache.init(allocator, layouts);
    defer ptr_cache.deinit(allocator);

    var graphs = try allocator.alloc(ProcGraph, proc_count);
    var built_graphs: usize = 0;
    errdefer {
        for (graphs[0..built_graphs]) |*g| g.deinit(allocator);
        allocator.free(graphs);
    }
    for (0..proc_count) |pi| {
        graphs[pi] = try buildProcGraph(allocator, store, layouts, &ptr_cache, @fromBackingInt(@intCast(pi)));
        built_graphs += 1;
    }
    defer {
        for (graphs) |*g| g.deinit(allocator);
        allocator.free(graphs);
    }

    const summaries = try allocator.alloc(ProcSummary, proc_count);
    errdefer allocator.free(summaries);

    // Initialize bottom state for analyzable procedures, top (conservative) for non-analyzable.
    for (0..proc_count) |pi| {
        const g = &graphs[pi];
        if (g.is_analyzable) {
            const tracked = @min(@as(usize, g.param_count), max_tracked_params);
            const unused_mask: u64 = if (tracked < max_tracked_params) (~@as(u64, 0)) << @intCast(tracked) else 0;
            summaries[pi] = .{
                .is_analyzable = true,
                .param_escape = @splat(EscapeState.none),
                .param_heap_tainted = unused_mask,
                .return_alloc_escape = EscapeState.none,
                .return_may_carry_non_param_heap = false,
                .return_may_carry_param = false,
                .has_local_allocs = g.allocs.len > 0,
                .has_return_arena_alloc = false,
                .param_count = g.param_count,
            };
        } else {
            summaries[pi] = .{
                .is_analyzable = false,
                .param_escape = @splat(EscapeState.top),
                .param_heap_tainted = std.math.maxInt(u64),
                .return_alloc_escape = EscapeState.top,
                .return_may_carry_non_param_heap = true,
                .return_may_carry_param = true,
                .has_local_allocs = false,
                .has_return_arena_alloc = false,
                .param_count = g.param_count,
            };
        }
    }

    // Build forward & reverse call graph for bottom-up Tarjan SCC fixpoint (O(P + Calls)).
    var cg_fwd_edges = std.ArrayList(FlowEdgeDense).empty;
    defer cg_fwd_edges.deinit(allocator);
    var cg_rev_edges = std.ArrayList(FlowEdgeDense).empty;
    defer cg_rev_edges.deinit(allocator);
    for (0..proc_count) |pi| {
        const g = &graphs[pi];
        if (!g.is_analyzable) continue;
        for (g.calls) |c| {
            if (!c.is_ordinary) continue;
            const ci: u32 = @backingInt(c.callee);
            std.debug.assert(ci < proc_count);
            try cg_fwd_edges.append(allocator, .{ .src = @intCast(pi), .dst = ci });
            try cg_rev_edges.append(allocator, .{ .src = ci, .dst = @intCast(pi) });
        }
    }
    var cg_fwd = try buildCsr(allocator, proc_count, cg_fwd_edges.items);
    defer cg_fwd.deinit(allocator);
    var cg_rev = try buildCsr(allocator, proc_count, cg_rev_edges.items);
    defer cg_rev.deinit(allocator);

    const cg_scc_id = try allocator.alloc(u32, proc_count);
    defer allocator.free(cg_scc_id);
    const cg_scc_size = try computeTarjanSccs(allocator, proc_count, &cg_fwd, cg_scc_id);
    defer allocator.free(cg_scc_size);

    // Group procedures by SCC id (Tarjan emits sinks first => `0..num_sccs-1` is bottom-up!).
    const num_sccs = cg_scc_size.len;
    const scc_offsets = try allocator.alloc(u32, num_sccs + 1);
    defer allocator.free(scc_offsets);
    @memset(scc_offsets, 0);
    for (0..proc_count) |pi| scc_offsets[cg_scc_id[pi] + 1] += 1;
    var acc_off: u32 = 0;
    for (0..num_sccs) |s| {
        acc_off += scc_offsets[s + 1];
        scc_offsets[s + 1] = acc_off;
    }
    const scc_members = try allocator.alloc(u32, proc_count);
    defer allocator.free(scc_members);
    {
        const cur = try allocator.alloc(u32, num_sccs);
        defer allocator.free(cur);
        @memcpy(cur, scc_offsets[0..num_sccs]);
        for (0..proc_count) |pi| {
            const s = cg_scc_id[pi];
            scc_members[cur[s]] = @intCast(pi);
            cur[s] += 1;
        }
    }

    // Phase 1: Strictly monotone SCC worklist fixpoint (callees before callers).
    {
        const in_work = try allocator.alloc(bool, proc_count);
        defer allocator.free(in_work);
        @memset(in_work, false);
        var work = std.ArrayList(u32).empty;
        defer work.deinit(allocator);

        for (0..num_sccs) |sid| {
            const members = scc_members[scc_offsets[sid]..scc_offsets[sid + 1]];
            for (members) |p| {
                if (graphs[p].is_analyzable) {
                    in_work[p] = true;
                    try work.append(allocator, p);
                }
            }
            while (work.pop()) |p| {
                in_work[p] = false;
                var res = try solveProcPhase1(allocator, &graphs[p], summaries);
                defer res.deinit(allocator);
                if (phase1SummaryChanged(&summaries[p], &res.summary)) {
                    summaries[p] = res.summary;
                    // Re-queue callers inside the same SCC (callers in higher SCCs haven't run yet).
                    for (cg_rev.neighbors(p)) |caller| {
                        if (cg_scc_id[caller] == sid and graphs[caller].is_analyzable and !in_work[caller]) {
                            in_work[caller] = true;
                            try work.append(allocator, caller);
                        }
                    }
                }
            }
        }
    }

    // Phase 2: Strictly monotone propagation of `has_return_arena_alloc` (`false -> true`)
    // now that all escapes and heap-taint sets are final.
    // First compute final per-proc `escape` and `local_taint` once and cache them for Phase 2 + 3!
    const final_escapes = try allocator.alloc([]EscapeState, proc_count);
    const final_taints = try allocator.alloc([]bool, proc_count);
    var built_final: usize = 0;
    errdefer {
        for (0..built_final) |pi| {
            allocator.free(final_escapes[pi]);
            allocator.free(final_taints[pi]);
        }
        allocator.free(final_escapes);
        allocator.free(final_taints);
    }
    for (0..proc_count) |pi| {
        if (graphs[pi].is_analyzable) {
            const res = try solveProcPhase1(allocator, &graphs[pi], summaries);
            final_escapes[pi] = res.escape;
            final_taints[pi] = res.local_taint;
            summaries[pi] = res.summary;
        } else {
            final_escapes[pi] = &.{};
            final_taints[pi] = &.{};
        }
        built_final += 1;
    }
    defer {
        for (0..proc_count) |pi| {
            allocator.free(final_escapes[pi]);
            allocator.free(final_taints[pi]);
        }
        allocator.free(final_escapes);
        allocator.free(final_taints);
    }

    {
        var work = std.ArrayList(u32).empty;
        defer work.deinit(allocator);
        const in_work = try allocator.alloc(bool, proc_count);
        defer allocator.free(in_work);
        @memset(in_work, false);

        // Seed procs that directly birth a non-loop-enclosed, non-tainted, returns-only arena alloc.
        for (0..proc_count) |pi| {
            const g = &graphs[pi];
            if (!g.is_analyzable) continue;
            if (summaries[pi].returnMayCarryHeap()) continue;
            for (g.allocs) |a| {
                const esc = final_escapes[pi][a.target_dense];
                if (!a.in_cycle and !final_taints[pi][a.target_dense] and esc.may_return and !esc.escapes_extern) {
                    summaries[pi].has_return_arena_alloc = true;
                    summaries[pi].return_alloc_escape = summaries[pi].return_alloc_escape.join(EscapeState.returns_only);
                    break;
                }
            }
            if (summaries[pi].isCallerArenaCallee()) {
                for (cg_rev.neighbors(@intCast(pi))) |caller| {
                    if (graphs[caller].is_analyzable and !summaries[caller].has_return_arena_alloc and !in_work[caller]) {
                        in_work[caller] = true;
                        try work.append(allocator, caller);
                    }
                }
            }
        }

        // Propagate transitively: a pure wrapper proc returning the result of a pure
        // caller-arena callee is itself a caller-arena callee!
        while (work.pop()) |pi| {
            in_work[pi] = false;
            if (summaries[pi].has_return_arena_alloc or summaries[pi].returnMayCarryHeap()) continue;
            const g = &graphs[pi];
            for (g.calls) |c| {
                if (!c.is_ordinary or c.in_cycle) continue;
                const callee_sum = &summaries[@backingInt(c.callee)];
                if (!callee_sum.isCallerArenaCallee()) continue;
                const esc = final_escapes[pi][c.target_dense];
                if (!final_taints[pi][c.target_dense] and esc.may_return and !esc.escapes_extern) {
                    summaries[pi].has_return_arena_alloc = true;
                    summaries[pi].return_alloc_escape = summaries[pi].return_alloc_escape.join(EscapeState.returns_only);
                    break;
                }
            }
            if (summaries[pi].isCallerArenaCallee()) {
                for (cg_rev.neighbors(pi)) |caller| {
                    if (graphs[caller].is_analyzable and !summaries[caller].has_return_arena_alloc and !in_work[caller]) {
                        in_work[caller] = true;
                        try work.append(allocator, caller);
                    }
                }
            }
        }
    }

    // Phase 3: Classify every `AllocSite` and `CallerArenaCall` with CSR offsets per proc.
    var alloc_sites = std.ArrayList(AllocSite).empty;
    errdefer alloc_sites.deinit(allocator);
    var caller_calls = std.ArrayList(CallerArenaCall).empty;
    errdefer caller_calls.deinit(allocator);

    const proc_alloc_offsets = try allocator.alloc(u32, proc_count + 1);
    errdefer allocator.free(proc_alloc_offsets);
    const proc_caller_call_offsets = try allocator.alloc(u32, proc_count + 1);
    errdefer allocator.free(proc_caller_call_offsets);

    for (0..proc_count) |pi| {
        proc_alloc_offsets[pi] = @intCast(alloc_sites.items.len);
        proc_caller_call_offsets[pi] = @intCast(caller_calls.items.len);

        const g = &graphs[pi];
        if (!g.is_analyzable) continue;
        const proc_id: LirProcSpecId = @fromBackingInt(@intCast(pi));
        const esc_arr = final_escapes[pi];
        const taint_arr = final_taints[pi];
        const proc_is_caller_arena = summaries[pi].isCallerArenaCallee();

        for (g.allocs) |a| {
            const esc = esc_arr[a.target_dense];
            const tainted = taint_arr[a.target_dense];
            const decision: StorageDecision = blk: {
                if (tainted or esc.escapes_extern) break :blk .heap;
                if (a.in_cycle) {
                    // On a cycle: ONLY allocations local to one iteration of the innermost
                    // natural loop (dead at its backedge AND all its exits, never returning)
                    // may be promoted. `escapes_enclosing_loop` is set when there is no such loop.
                    if (a.escapes_enclosing_loop or esc.may_return) break :blk .heap;
                    const lp = g.loops[a.enclosing_loop.?];
                    std.debug.assert(lp.is_natural);
                    if (a.kind == .fixed_box) break :blk .stack_promote;
                    break :blk .{ .loop_iter_arena = lp.join_id };
                }
                if (esc.may_return) {
                    if (proc_is_caller_arena) break :blk .callee_return_arena_candidate;
                    break :blk .heap;
                }
                if (a.kind == .fixed_box) break :blk .stack_promote;
                break :blk .proc_scoped_arena;
            };
            try alloc_sites.append(allocator, .{
                .proc = proc_id,
                .stmt = a.stmt,
                .target = a.target_local,
                .escape = esc,
                .decision = decision,
            });
        }

        for (g.calls) |c| {
            if (!c.is_ordinary) continue;
            const callee_sum = &summaries[@backingInt(c.callee)];
            if (!callee_sum.isCallerArenaCallee()) continue;
            const esc = esc_arr[c.target_dense];
            if (taint_arr[c.target_dense] or esc.escapes_extern) continue;

            const region: ArenaRegion = if (esc.may_return) blk: {
                if (!proc_is_caller_arena or c.in_cycle) continue;
                break :blk .caller_arena;
            } else if (c.in_cycle) blk: {
                if (c.escapes_enclosing_loop) continue;
                const lp = g.loops[c.enclosing_loop.?];
                std.debug.assert(lp.is_natural);
                break :blk .{ .loop_iter = lp.join_id };
            } else .proc_scope;

            try caller_calls.append(allocator, .{
                .caller = proc_id,
                .call_stmt = c.stmt,
                .callee = c.callee,
                .target = c.target_local,
                .region = region,
            });
        }
    }
    proc_alloc_offsets[proc_count] = @intCast(alloc_sites.items.len);
    proc_caller_call_offsets[proc_count] = @intCast(caller_calls.items.len);

    return .{
        .allocator = allocator,
        .summaries = summaries,
        .alloc_sites = try alloc_sites.toOwnedSlice(allocator),
        .proc_alloc_offsets = proc_alloc_offsets,
        .caller_arena_calls = try caller_calls.toOwnedSlice(allocator),
        .proc_caller_call_offsets = proc_caller_call_offsets,
    };
}

// Genuinely Independent Structural Plan Certifier (`verifyPlan`)
//
// `verifyPlan` shares ZERO graph builders, ZERO loop builders, and ZERO solvers
// with `analyze`. It independently:
// 1. Walks every procedure (analyzable AND non-analyzable) directly from `store`.
// 2. Verifies summary analyzability, `param_count`, `param_escape`,
//    `param_heap_tainted`, and caller-arena purity directly via forward path walks.
// 3. For every promoted `AllocSite` and `CallerArenaCall`, walks the independent
//    forward value-closure and undirected storage-class component to verify:
//    - no external escape, no RC/uniqueness/mutating op, no storage-class mixing
//      with any heap source,
//    - exact forward 2-state CFG reachability proving no promoted value inside a
//      cycle is ever read after crossing a loop backedge or exiting the loop!

const VerifierProcView = struct {
    stmts: []CFStmtId,
    stmt_to_idx: collections.DenseMap(CFStmtId, u32),
    join_body: collections.DenseMap(JoinPointId, CFStmtId),
    join_params: collections.DenseMap(JoinPointId, LIR.LocalSpan),
    /// Directed value edges `src -> dst` extracted directly by statement inspection.
    fwd_val_edges: []FlowEdgeDense,
    /// Statements referencing each local (read/def) are scanned directly over `stmts`.
    local_to_id: collections.DenseMap(LocalId, u32),
    id_is_ptr: []bool,

    fn deinit(self: *VerifierProcView, allocator: Allocator) void {
        allocator.free(self.stmts);
        self.stmt_to_idx.deinit();
        self.join_body.deinit();
        self.join_params.deinit();
        allocator.free(self.fwd_val_edges);
        self.local_to_id.deinit();
        allocator.free(self.id_is_ptr);
    }
};

fn verifierBuildView(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    ptr_cache: *PtrLayoutCache,
    summaries: []const ProcSummary,
    entry_stmt: CFStmtId,
    spec_args: LIR.LocalSpan,
) Allocator.Error!?VerifierProcView {
    // 1. Index join statements structurally.
    var join_body = collections.DenseMap(JoinPointId, CFStmtId).init(allocator);
    errdefer join_body.deinit();
    var join_params = collections.DenseMap(JoinPointId, LIR.LocalSpan).init(allocator);
    errdefer join_params.deinit();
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
            fn v(self: *@This(), s: CFStmtId) void {
                if (self.err != null) return;
                const gop = self.seen.getOrPut(s) catch |e| {
                    self.err = e;
                    return;
                };
                if (!gop.found_existing) {
                    self.st.append(self.allocator, s) catch |e| {
                        self.err = e;
                    };
                }
            }
        };
        while (st.pop()) |sid| {
            const sptr = store.getCFStmtImmediate(sid);
            if (sptr.* == .join) {
                try join_body.put(sptr.join.id, sptr.join.body);
                try join_params.put(sptr.join.id, sptr.join.params);
            }
            var ctx: Ctx = .{ .seen = &seen, .st = &st, .allocator = allocator };
            BodyClone.forEachSuccessor(store, sptr, .{ .switch_edges = .arms_only, .join_body = true }, &ctx, Ctx.v);
            if (ctx.err) |e| return e;
        }
    }

    // 2. Collect flow-reachable statements.
    var stmts = std.ArrayList(CFStmtId).empty;
    errdefer stmts.deinit(allocator);
    var stmt_to_idx = collections.DenseMap(CFStmtId, u32).init(allocator);
    errdefer stmt_to_idx.deinit();
    try stmt_to_idx.put(entry_stmt, 0);
    try stmts.append(allocator, entry_stmt);

    const AddSucc = struct {
        stmt_to_idx: *collections.DenseMap(CFStmtId, u32),
        stmts: *std.ArrayList(CFStmtId),
        allocator: Allocator,
        fn push(self: *@This(), s: CFStmtId) Allocator.Error!void {
            const gop = try self.stmt_to_idx.getOrPut(s);
            if (!gop.found_existing) {
                gop.value_ptr.* = @intCast(self.stmts.items.len);
                try self.stmts.append(self.allocator, s);
            }
        }
    };
    var qi: usize = 0;
    while (qi < stmts.items.len) : (qi += 1) {
        const sid = stmts.items[qi];
        const stmt = store.getCFStmt(sid);
        if (stmt == .dyn) {
            stmts.deinit(allocator);
            stmt_to_idx.deinit();
            join_body.deinit();
            join_params.deinit();
            return null;
        }
        var add_ctx: AddSucc = .{ .stmt_to_idx = &stmt_to_idx, .stmts = &stmts, .allocator = allocator };
        try BodyClone.forEachFlowSuccessor(store, stmt, &add_ctx, AddSucc.push);
        if (stmt == .jump) {
            try add_ctx.push(join_body.get(stmt.jump.target).?);
        }
    }

    // 3. Intern locals and collect directed value edges.
    var local_to_id = collections.DenseMap(LocalId, u32).init(allocator);
    errdefer local_to_id.deinit();
    var id_is_ptr = std.ArrayList(bool).empty;
    errdefer id_is_ptr.deinit(allocator);

    const internLocal = struct {
        fn f(
            alloc: Allocator,
            st: *const LirStore,
            ls: *const layout_mod.Store,
            cache: *PtrLayoutCache,
            map: *collections.DenseMap(LocalId, u32),
            ptrs: *std.ArrayList(bool),
            lid: LocalId,
        ) Allocator.Error!u32 {
            const gop = try map.getOrPut(lid);
            if (!gop.found_existing) {
                gop.value_ptr.* = @intCast(ptrs.items.len);
                try ptrs.append(alloc, cache.localMayCarryPointer(st, ls, lid));
            }
            return gop.value_ptr.*;
        }
    }.f;

    const pargs = store.getLocalSpan(spec_args);
    for (0..pargs.len) |pi| {
        _ = try internLocal(allocator, store, layouts, ptr_cache, &local_to_id, &id_is_ptr, GuardedList.at(pargs, pi));
    }

    const LocalCollector = struct {
        alloc: Allocator,
        store: *const LirStore,
        layouts: *const layout_mod.Store,
        cache: *PtrLayoutCache,
        map: *collections.DenseMap(LocalId, u32),
        ptrs: *std.ArrayList(bool),
        fn note(self: *@This(), lid: LocalId) Allocator.Error!void {
            _ = try internLocal(self.alloc, self.store, self.layouts, self.cache, self.map, self.ptrs, lid);
        }
    };
    var lc: LocalCollector = .{
        .alloc = allocator,
        .store = store,
        .layouts = layouts,
        .cache = ptr_cache,
        .map = &local_to_id,
        .ptrs = &id_is_ptr,
    };
    for (stmts.items) |sid| {
        const stmt = store.getCFStmt(sid);
        try BodyClone.tryForEachStmtRead(store, stmt, &lc, LocalCollector.note);
        try BodyClone.tryForEachStmtDef(store, stmt, &lc, LocalCollector.note);
    }

    var edges = std.ArrayList(FlowEdgeDense).empty;
    errdefer edges.deinit(allocator);

    const addValEdge = struct {
        fn f(alloc: Allocator, list: *std.ArrayList(FlowEdgeDense), ptrs: []const bool, u: u32, v: u32) Allocator.Error!void {
            if (u != v and (ptrs[u] or ptrs[v])) {
                try list.append(alloc, .{ .src = u, .dst = v });
            }
        }
    }.f;

    for (stmts.items) |sid| {
        const stmt = store.getCFStmt(sid);
        switch (stmt) {
            .assign_ref => |s| try addValEdge(allocator, &edges, id_is_ptr.items, local_to_id.get(BodyClone.refOpSource(s.op)).?, local_to_id.get(s.target).?),
            .set_local => |s| try addValEdge(allocator, &edges, id_is_ptr.items, local_to_id.get(s.value).?, local_to_id.get(s.target).?),
            .assign_struct => |s| {
                const dst = local_to_id.get(s.target).?;
                const fields = store.getLocalSpan(s.fields);
                for (0..fields.len) |fi| try addValEdge(allocator, &edges, id_is_ptr.items, local_to_id.get(GuardedList.at(fields, fi)).?, dst);
            },
            .assign_tag => |s| if (s.payload) |p| try addValEdge(allocator, &edges, id_is_ptr.items, local_to_id.get(p).?, local_to_id.get(s.target).?),
            .assign_list => |s| {
                const dst = local_to_id.get(s.target).?;
                const elems = store.getLocalSpan(s.elems);
                for (0..elems.len) |ei| try addValEdge(allocator, &edges, id_is_ptr.items, local_to_id.get(GuardedList.at(elems, ei)).?, dst);
            },
            .assign_low_level => |s| {
                const args = store.getLocalSpan(s.args);
                if (s.op == .ptr_store) {
                    if (args.len >= 2) {
                        const p_dest = local_to_id.get(GuardedList.at(args, 0)).?;
                        const p_val = local_to_id.get(GuardedList.at(args, 1)).?;
                        try addValEdge(allocator, &edges, id_is_ptr.items, p_val, p_dest);
                    }
                } else {
                    const dst = local_to_id.get(s.target).?;
                    const rc = store.stmtRow(s.rc_effect);
                    const flow_mask = rc.retain_args | rc.result_aliases_consumed_args | rc.result_borrows_args | rc.result_shares_args;
                    for (0..args.len) |ai| {
                        const a = local_to_id.get(GuardedList.at(args, ai)).?;
                        if (!id_is_ptr.items[a] or ai >= 64) continue;
                        if (id_is_ptr.items[dst] or (flow_mask & (@as(u64, 1) << @intCast(ai))) != 0) {
                            try addValEdge(allocator, &edges, id_is_ptr.items, a, dst);
                        }
                    }
                }
            },
            .assign_call => |s| if (isDirectCallOrdinary(store, s)) {
                const dst = local_to_id.get(s.target).?;
                const callee_sum = &summaries[@backingInt(s.proc)];
                const args = store.getLocalSpan(s.args);
                for (0..args.len) |ai| {
                    const a = local_to_id.get(GuardedList.at(args, ai)).?;
                    if (id_is_ptr.items[a] and callee_sum.paramEscape(ai).may_return) {
                        try addValEdge(allocator, &edges, id_is_ptr.items, a, dst);
                    }
                }
            },
            .assign_packed_erased_fn => |s| {
                const data = store.stmtRow(s.data);
                if (data.capture.get()) |cap| {
                    try addValEdge(allocator, &edges, id_is_ptr.items, local_to_id.get(cap).?, local_to_id.get(s.target).?);
                }
            },
            .str_match => |s| {
                const src = local_to_id.get(s.source).?;
                const steps = store.getStrMatchSteps(store.stmtRow(s.data).steps);
                for (0..steps.len) |si| switch (GuardedList.at(steps, si).capture) {
                    .discard => {},
                    .view => |cap| try addValEdge(allocator, &edges, id_is_ptr.items, src, local_to_id.get(cap).?),
                };
            },
            .str_match_set => |s| {
                const src = local_to_id.get(s.source).?;
                const arms = store.getStrMatchArms(s.arms);
                for (0..arms.len) |ai| {
                    const steps = store.getStrMatchSteps(GuardedList.at(arms, ai).steps);
                    for (0..steps.len) |si| switch (GuardedList.at(steps, si).capture) {
                        .discard => {},
                        .view => |cap| try addValEdge(allocator, &edges, id_is_ptr.items, src, local_to_id.get(cap).?),
                    };
                }
            },
            .init_uninitialized,
            .assign_literal,
            .assign_call_erased,
            .store_struct,
            .store_tag,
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
            .join,
            .jump,
            .ret,
            .crash,
            => {},
            .dyn => unreachable, // rejected above during flow walk
        }
    }

    return .{
        .stmts = try stmts.toOwnedSlice(allocator),
        .stmt_to_idx = stmt_to_idx,
        .join_body = join_body,
        .join_params = join_params,
        .fwd_val_edges = try edges.toOwnedSlice(allocator),
        .local_to_id = local_to_id,
        .id_is_ptr = try id_is_ptr.toOwnedSlice(allocator),
    };
}

/// Independent forward CFG check: returns `true` iff `start_stmt` can reach itself
/// along a non-empty path of flow edges (i.e. lies inside some CFG cycle).
fn verifierStmtInCycleExact(
    allocator: Allocator,
    store: *const LirStore,
    view: *const VerifierProcView,
    start_stmt: CFStmtId,
) Allocator.Error!bool {
    const start_idx = view.stmt_to_idx.get(start_stmt).?;
    const visited = try allocator.alloc(bool, view.stmts.len);
    defer allocator.free(visited);
    @memset(visited, false);
    var stack = std.ArrayList(u32).empty;
    defer stack.deinit(allocator);

    const StepCtx = struct {
        start_idx: u32,
        hit_start: *bool,
        visited: []bool,
        stack: *std.ArrayList(u32),
        view: *const VerifierProcView,
        allocator: Allocator,

        fn push(self: *@This(), succ: CFStmtId) Allocator.Error!void {
            const idx = self.view.stmt_to_idx.get(succ).?;
            if (idx == self.start_idx) {
                self.hit_start.* = true;
                return;
            }
            if (!self.visited[idx]) {
                self.visited[idx] = true;
                try self.stack.append(self.allocator, idx);
            }
        }
    };

    var hit_start = false;
    var ctx: StepCtx = .{
        .start_idx = start_idx,
        .hit_start = &hit_start,
        .visited = visited,
        .stack = &stack,
        .view = view,
        .allocator = allocator,
    };
    const s0 = store.getCFStmt(start_stmt);
    try BodyClone.forEachFlowSuccessor(store, s0, &ctx, StepCtx.push);
    if (s0 == .jump) try ctx.push(view.join_body.get(s0.jump.target).?);

    while (!hit_start) {
        const cur_idx = stack.pop() orelse break;
        const s = store.getCFStmt(view.stmts[cur_idx]);
        try BodyClone.forEachFlowSuccessor(store, s, &ctx, StepCtx.push);
        if (s == .jump) try ctx.push(view.join_body.get(s.jump.target).?);
    }
    return hit_start;
}

/// Forward check that the promoted allocation (or caller-arena call) at `site_stmt` is
/// local to one iteration of the loop headed by join `loop_id`:
/// 1. `loop_id` heads a natural loop containing `site_stmt`. The loop is the header plus
///    every statement that reaches a backedge source without passing the header; a
///    backedge is an edge into the header from a statement the header dominates.
/// 2. The loop is tight around `site_stmt`: no path leads from `site_stmt` back to itself
///    without passing the header, so the site runs at most once per iteration.
/// 3. No declared join parameter of `loop_id` is in `fwd_closure`.
/// 4. No local in `fwd_closure` is read after control crosses the iteration boundary (a
///    backedge into the header, or an edge leaving the loop) unless it was redefined
///    after the crossing. A redefinition before the crossing proves nothing, because it
///    may copy the same object (`prev = cur`).
fn verifierCheckLoopIterationBounded(
    allocator: Allocator,
    store: *const LirStore,
    view: *const VerifierProcView,
    site_stmt: CFStmtId,
    loop_id: JoinPointId,
    fwd_closure: []const bool,
) VerifyError!void {
    const n = view.stmts.len;
    const site_idx = view.stmt_to_idx.get(site_stmt).?;
    const body_stmt = view.join_body.get(loop_id) orelse return error.PromotedAllocationLoopCarried;
    const header_idx = view.stmt_to_idx.get(body_stmt) orelse return error.PromotedAllocationLoopCarried;

    // Successor and predecessor edges of every flow-reachable statement.
    var succ_edges = std.ArrayList(FlowEdgeDense).empty;
    defer succ_edges.deinit(allocator);
    var pred_edges = std.ArrayList(FlowEdgeDense).empty;
    defer pred_edges.deinit(allocator);
    {
        const EdgeCtx = struct {
            u: u32,
            view: *const VerifierProcView,
            succ: *std.ArrayList(FlowEdgeDense),
            pred: *std.ArrayList(FlowEdgeDense),
            allocator: Allocator,
            fn push(self: *@This(), s: CFStmtId) Allocator.Error!void {
                const v = self.view.stmt_to_idx.get(s).?;
                try self.succ.append(self.allocator, .{ .src = self.u, .dst = v });
                try self.pred.append(self.allocator, .{ .src = v, .dst = self.u });
            }
        };
        for (0..n) |u| {
            var ctx: EdgeCtx = .{
                .u = @intCast(u),
                .view = view,
                .succ = &succ_edges,
                .pred = &pred_edges,
                .allocator = allocator,
            };
            const s = store.getCFStmt(view.stmts[u]);
            try BodyClone.forEachFlowSuccessor(store, s, &ctx, EdgeCtx.push);
            if (s == .jump) try ctx.push(view.join_body.get(s.jump.target).?);
        }
    }
    var succs = try buildCsr(allocator, n, succ_edges.items);
    defer succs.deinit(allocator);
    var preds = try buildCsr(allocator, n, pred_edges.items);
    defer preds.deinit(allocator);

    var stack = std.ArrayList(u32).empty;
    defer stack.deinit(allocator);

    // The header dominates exactly the statements the procedure entry (index 0) cannot
    // reach once the header is removed.
    const reach_avoiding_header = try allocator.alloc(bool, n);
    defer allocator.free(reach_avoiding_header);
    @memset(reach_avoiding_header, false);
    if (header_idx != 0) {
        reach_avoiding_header[0] = true;
        try stack.append(allocator, 0);
    }
    while (stack.pop()) |u| {
        for (succs.neighbors(u)) |v| {
            if (v == header_idx or reach_avoiding_header[v]) continue;
            reach_avoiding_header[v] = true;
            try stack.append(allocator, v);
        }
    }

    // Natural loop: header plus everything that reaches a backedge source without
    // passing the header. Every member is dominated by the header, so the header is the
    // loop's only entry.
    const loop_nodes = try allocator.alloc(bool, n);
    defer allocator.free(loop_nodes);
    @memset(loop_nodes, false);
    loop_nodes[header_idx] = true;
    var has_backedge = false;
    for (preds.neighbors(header_idx)) |p| {
        if (reach_avoiding_header[p]) continue; // a loop entry, not a backedge
        has_backedge = true;
        if (!loop_nodes[p]) {
            loop_nodes[p] = true;
            try stack.append(allocator, p);
        }
    }
    if (!has_backedge) return error.PromotedAllocationLoopCarried;
    while (stack.pop()) |u| {
        for (preds.neighbors(u)) |p| {
            if (!loop_nodes[p]) {
                loop_nodes[p] = true;
                try stack.append(allocator, p);
            }
        }
    }
    if (!loop_nodes[site_idx]) return error.PromotedAllocationLoopCarried;

    // Tightness: inside the loop and without passing the header, the site must not reach
    // itself. Otherwise it sits in an inner cycle and runs many times per iteration.
    {
        const seen = try allocator.alloc(bool, n);
        defer allocator.free(seen);
        @memset(seen, false);
        try stack.append(allocator, site_idx);
        while (stack.pop()) |u| {
            for (succs.neighbors(u)) |v| {
                if (v == header_idx or !loop_nodes[v]) continue;
                if (v == site_idx) return error.PromotedAllocationLoopCarried;
                if (!seen[v]) {
                    seen[v] = true;
                    try stack.append(allocator, v);
                }
            }
        }
    }

    // No declared join parameter of the loop may hold the promoted value.
    if (view.join_params.get(loop_id)) |jparams| {
        const span = store.getLocalSpan(jparams);
        for (0..span.len) |jpi| {
            if (view.local_to_id.get(GuardedList.at(span, jpi))) |ld| {
                if (fwd_closure[ld]) return error.PromotedAllocationLoopCarried;
            }
        }
    }

    // For every local `d` in `fwd_closure`, search `(statement, crossed)` states forward
    // from the site. Stepping into the header or out of the loop sets `crossed`. A
    // statement reached with `crossed` set must not read `d`; one that defines `d` (other
    // than a `join`, which only declares its parameters) ends the search along that path.
    const vis0 = try allocator.alloc(bool, n);
    defer allocator.free(vis0);
    const vis1 = try allocator.alloc(bool, n);
    defer allocator.free(vis1);
    const State = struct { node: u32, crossed: bool };
    var work = std.ArrayList(State).empty;
    defer work.deinit(allocator);

    const Probe = struct {
        target_d: u32,
        view: *const VerifierProcView,
        hit: bool = false,
        fn note(self: *@This(), lid: LocalId) void {
            if (self.view.local_to_id.get(lid)) |ld| {
                if (ld == self.target_d) self.hit = true;
            }
        }
    };

    for (fwd_closure, 0..) |in_cl, d_usize| {
        if (!in_cl) continue;
        const d: u32 = @intCast(d_usize);
        @memset(vis0, false);
        @memset(vis1, false);
        work.clearRetainingCapacity();

        for (succs.neighbors(site_idx)) |v| {
            const crossed = v == header_idx or !loop_nodes[v];
            const vis = if (crossed) vis1 else vis0;
            if (!vis[v]) {
                vis[v] = true;
                try work.append(allocator, .{ .node = v, .crossed = crossed });
            }
        }

        while (work.pop()) |st| {
            if (st.crossed) {
                const stmt = store.getCFStmt(view.stmts[st.node]);
                var rprobe: Probe = .{ .target_d = d, .view = view };
                BodyClone.forEachStmtRead(store, stmt, &rprobe, Probe.note);
                if (rprobe.hit) return error.PromotedAllocationLoopCarried;
                if (stmt != .join) {
                    var dprobe: Probe = .{ .target_d = d, .view = view };
                    BodyClone.forEachStmtDef(store, stmt, &dprobe, Probe.note);
                    if (dprobe.hit) continue; // redefined after the crossing
                }
            }
            for (succs.neighbors(st.node)) |v| {
                const crossed = st.crossed or v == header_idx or !loop_nodes[v];
                const vis = if (crossed) vis1 else vis0;
                if (!vis[v]) {
                    vis[v] = true;
                    try work.append(allocator, .{ .node = v, .crossed = crossed });
                }
            }
        }
    }
}

/// A `.stack_promote` site on a cycle reuses one frame slot every time it runs. That is
/// sound only if some join heads a loop for which `verifierCheckLoopIterationBounded`
/// holds for the site. Tightness makes that loop the innermost one, so at most one join
/// can qualify.
fn verifierCheckStackSlotReuse(
    allocator: Allocator,
    store: *const LirStore,
    view: *const VerifierProcView,
    site_stmt: CFStmtId,
    fwd_closure: []const bool,
) VerifyError!void {
    for (view.stmts) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        if (stmt != .join) continue;
        verifierCheckLoopIterationBounded(allocator, store, view, site_stmt, stmt.join.id, fwd_closure) catch |err| switch (err) {
            error.PromotedAllocationLoopCarried => continue,
            else => |e| return e,
        };
        return;
    }
    return error.PromotedAllocationLoopCarried;
}

/// Independently verify every summary, `AllocSite`, and `CallerArenaCall` in `plan`
/// directly against `store` and `layouts`, without invoking any helper from `analyze`.
pub fn verifyPlan(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    plan: *const Plan,
) VerifyError!void {
    const proc_count = store.procSpecCount();
    if (plan.summaries.len != proc_count) return error.SummaryNotSound;
    if (plan.proc_alloc_offsets.len != proc_count + 1) return error.InvalidAllocSite;
    if (plan.proc_caller_call_offsets.len != proc_count + 1) return error.InvalidCallerArenaCall;

    // Verify CSR offsets are monotone and cover the exact slices.
    if (plan.proc_alloc_offsets[0] != 0 or plan.proc_alloc_offsets[proc_count] != plan.alloc_sites.len) {
        return error.InvalidAllocSite;
    }
    if (plan.proc_caller_call_offsets[0] != 0 or plan.proc_caller_call_offsets[proc_count] != plan.caller_arena_calls.len) {
        return error.InvalidCallerArenaCall;
    }
    for (0..proc_count) |pi| {
        if (plan.proc_alloc_offsets[pi] > plan.proc_alloc_offsets[pi + 1]) return error.InvalidAllocSite;
        if (plan.proc_caller_call_offsets[pi] > plan.proc_caller_call_offsets[pi + 1]) return error.InvalidCallerArenaCall;
    }

    var ptr_cache = try PtrLayoutCache.init(allocator, layouts);
    defer ptr_cache.deinit(allocator);

    for (0..proc_count) |pi| {
        const proc_id: LirProcSpecId = @fromBackingInt(@intCast(pi));
        const spec = store.getProcSpec(proc_id);
        const summary = &plan.summaries[pi];
        const actual_param_count: u32 = @intCast(store.getLocalSpan(spec.args).len);
        if (summary.param_count != actual_param_count) return error.SummaryNotSound;

        const proc_sites = plan.allocSitesOfProc(proc_id);
        const proc_calls = plan.callerArenaCallsOfProc(proc_id);
        for (proc_sites) |site| {
            if (site.proc != proc_id) return error.InvalidAllocSite;
        }
        for (proc_calls) |call| {
            if (call.caller != proc_id) return error.InvalidCallerArenaCall;
        }

        // Check header analyzability and `.dyn` absence independently.
        var maybe_view: ?VerifierProcView = null;
        if (procHasAnalyzableHeader(spec)) {
            maybe_view = try verifierBuildView(allocator, store, layouts, &ptr_cache, plan.summaries, spec.body.get().?, spec.args);
        }
        defer if (maybe_view) |*v| v.deinit(allocator);

        if (maybe_view == null) {
            if (summary.is_analyzable or summary.isCallerArenaCallee()) return error.SummaryNotSound;
            for (proc_sites) |site| {
                if (site.decision != .heap) return error.InvalidAllocSite;
            }
            if (proc_calls.len != 0) return error.InvalidCallerArenaCall;
            continue;
        }
        if (!summary.is_analyzable) {
            for (proc_sites) |site| {
                if (site.decision != .heap) return error.InvalidAllocSite;
            }
            if (proc_calls.len != 0) return error.InvalidCallerArenaCall;
            continue;
        }

        const view = &maybe_view.?;
        const lcount = view.id_is_ptr.len;

        // Build independent forward & undirected value CSR graphs for this proc.
        var fwd_val = try buildCsr(allocator, lcount, view.fwd_val_edges);
        defer fwd_val.deinit(allocator);
        var undir_list = std.ArrayList(FlowEdgeDense).empty;
        defer undir_list.deinit(allocator);
        for (view.fwd_val_edges) |e| {
            try undir_list.append(allocator, e);
            try undir_list.append(allocator, .{ .src = e.dst, .dst = e.src });
        }
        var undir_val = try buildCsr(allocator, lcount, undir_list.items);
        defer undir_val.deinit(allocator);

        // Index heap-classified alloc sites and CallerArenaCalls in this proc,
        // rejecting duplicate entries for the same statement (L3).
        const seen_alloc_stmt = try allocator.alloc(bool, view.stmts.len);
        defer allocator.free(seen_alloc_stmt);
        @memset(seen_alloc_stmt, false);
        const seen_call_stmt = try allocator.alloc(bool, view.stmts.len);
        defer allocator.free(seen_call_stmt);
        @memset(seen_call_stmt, false);
        const is_promoted_alloc_stmt = try allocator.alloc(bool, view.stmts.len);
        defer allocator.free(is_promoted_alloc_stmt);
        @memset(is_promoted_alloc_stmt, false);
        const is_promoted_call_stmt = try allocator.alloc(bool, view.stmts.len);
        defer allocator.free(is_promoted_call_stmt);
        @memset(is_promoted_call_stmt, false);

        for (proc_sites) |site| {
            const sidx = view.stmt_to_idx.get(site.stmt) orelse return error.InvalidAllocSite;
            if (seen_alloc_stmt[sidx]) return error.InvalidAllocSite;
            seen_alloc_stmt[sidx] = true;
            const stmt = store.getCFStmt(site.stmt);
            const def_t = BodyClone.definedTarget(stmt) orelse return error.InvalidAllocSite;
            if (def_t != site.target) return error.InvalidAllocSite;
            if (site.decision != .heap) is_promoted_alloc_stmt[sidx] = true;
        }
        for (proc_calls) |call| {
            const sidx = view.stmt_to_idx.get(call.call_stmt) orelse return error.InvalidCallerArenaCall;
            if (seen_call_stmt[sidx]) return error.InvalidCallerArenaCall;
            seen_call_stmt[sidx] = true;
            const stmt = store.getCFStmt(call.call_stmt);
            if (stmt != .assign_call) return error.InvalidCallerArenaCall;
            if (stmt.assign_call.proc != call.callee or stmt.assign_call.target != call.target) {
                return error.InvalidCallerArenaCall;
            }
            if (!isDirectCallOrdinary(store, stmt.assign_call)) return error.InvalidCallerArenaCall;
            if (!plan.summaryOf(call.callee).isCallerArenaCallee()) return error.InvalidCallerArenaCall;
            is_promoted_call_stmt[sidx] = true;
        }

        // Classify per-local concrete facts directly by scanning every reachable statement.
        const is_non_param_heap_src = try allocator.alloc(bool, lcount);
        defer allocator.free(is_non_param_heap_src);
        const is_param_local = try allocator.alloc(bool, lcount);
        defer allocator.free(is_param_local);
        const is_direct_ext = try allocator.alloc(bool, lcount);
        defer allocator.free(is_direct_ext);
        const is_direct_ret = try allocator.alloc(bool, lcount);
        defer allocator.free(is_direct_ret);
        const is_direct_taint = try allocator.alloc(bool, lcount);
        defer allocator.free(is_direct_taint);
        @memset(is_non_param_heap_src, false);
        @memset(is_param_local, false);
        @memset(is_direct_ext, false);
        @memset(is_direct_ret, false);
        @memset(is_direct_taint, false);

        const pargs = store.getLocalSpan(spec.args);
        for (0..pargs.len) |api| {
            const pd = view.local_to_id.get(GuardedList.at(pargs, api)).?;
            if (view.id_is_ptr[pd]) is_param_local[pd] = true;
        }

        for (view.stmts, 0..) |sid, sidx| {
            const stmt = store.getCFStmt(sid);
            switch (stmt) {
                .ret => |s| {
                    const d = view.local_to_id.get(s.value).?;
                    if (view.id_is_ptr[d]) is_direct_ret[d] = true;
                },
                .assign_literal => |s| {
                    const d = view.local_to_id.get(s.target).?;
                    if (view.id_is_ptr[d]) {
                        is_non_param_heap_src[d] = true;
                        is_direct_taint[d] = true;
                    }
                },
                .assign_list => |s| {
                    const d = view.local_to_id.get(s.target).?;
                    if (view.id_is_ptr[d] and !is_promoted_alloc_stmt[sidx]) {
                        is_non_param_heap_src[d] = true;
                        is_direct_taint[d] = true;
                    }
                },
                .store_struct => |s| {
                    const dest = view.local_to_id.get(s.dest).?;
                    if (view.id_is_ptr[dest]) {
                        is_direct_ext[dest] = true;
                        is_direct_taint[dest] = true;
                    }
                    const fields = store.getLocalSpan(s.fields);
                    for (0..fields.len) |fi| {
                        const fld = view.local_to_id.get(GuardedList.at(fields, fi)).?;
                        if (view.id_is_ptr[fld]) {
                            is_direct_ext[fld] = true;
                            is_direct_taint[fld] = true;
                        }
                    }
                },
                .store_tag => |s| {
                    const dest = view.local_to_id.get(s.dest).?;
                    if (view.id_is_ptr[dest]) {
                        is_direct_ext[dest] = true;
                        is_direct_taint[dest] = true;
                    }
                    if (s.payload) |p| {
                        const pd = view.local_to_id.get(p).?;
                        if (view.id_is_ptr[pd]) {
                            is_direct_ext[pd] = true;
                            is_direct_taint[pd] = true;
                        }
                    }
                },
                .assign_low_level => |s| {
                    const rc = store.stmtRow(s.rc_effect);
                    const dst = view.local_to_id.get(s.target).?;
                    const args = store.getLocalSpan(s.args);
                    const compat = isArenaCompatibleLowLevel(s.op, rc, view.id_is_ptr[dst]);
                    const akind = classifyAllocStmt(store, layouts, stmt);
                    if (akind != .none and !is_promoted_alloc_stmt[sidx] and view.id_is_ptr[dst]) {
                        is_non_param_heap_src[dst] = true;
                        is_direct_taint[dst] = true;
                    }
                    if (s.op == .ptr_store) {
                        if (args.len >= 2) {
                            const p_dest = view.local_to_id.get(GuardedList.at(args, 0)).?;
                            if (view.id_is_ptr[p_dest]) is_non_param_heap_src[p_dest] = true;
                        }
                        for (0..args.len) |ai| {
                            const a = view.local_to_id.get(GuardedList.at(args, ai)).?;
                            if (view.id_is_ptr[a]) {
                                is_direct_ext[a] = true;
                                is_direct_taint[a] = true;
                            }
                        }
                    } else {
                        for (0..args.len) |ai| {
                            const a = view.local_to_id.get(GuardedList.at(args, ai)).?;
                            if (!view.id_is_ptr[a]) continue;
                            if (ai >= 64) {
                                is_direct_ext[a] = true;
                                is_direct_taint[a] = true;
                            } else if (!compat) {
                                is_direct_taint[a] = true;
                            }
                        }
                        if (!compat and view.id_is_ptr[dst]) {
                            is_direct_taint[dst] = true;
                            if (akind == .none and (rc.may_allocate or s.op == .ptr_alloca or s.op == .ptr_load or s.op == .ptr_cast)) {
                                is_non_param_heap_src[dst] = true;
                            }
                        }
                    }
                },
                .assign_call => |s| {
                    const dst = view.local_to_id.get(s.target).?;
                    const args = store.getLocalSpan(s.args);
                    if (!isDirectCallOrdinary(store, s)) {
                        for (0..args.len) |ai| {
                            const a = view.local_to_id.get(GuardedList.at(args, ai)).?;
                            if (view.id_is_ptr[a]) {
                                is_direct_ext[a] = true;
                                is_direct_taint[a] = true;
                            }
                        }
                        if (view.id_is_ptr[dst]) {
                            is_non_param_heap_src[dst] = true;
                            is_direct_taint[dst] = true;
                        }
                    } else {
                        const csum = plan.summaryOf(s.proc);
                        for (0..args.len) |ai| {
                            const a = view.local_to_id.get(GuardedList.at(args, ai)).?;
                            if (!view.id_is_ptr[a]) continue;
                            if (csum.paramEscape(ai).escapes_extern) is_direct_ext[a] = true;
                            if (csum.paramHeapTainted(ai)) is_direct_taint[a] = true;
                        }
                        if (view.id_is_ptr[dst] and !is_promoted_call_stmt[sidx]) {
                            // Any call to an unanalyzable callee, a callee that may return a
                            // non-param heap value, or a caller-arena callee that was NOT
                            // explicitly promoted into `plan.caller_arena_calls` runs on the
                            // heap at runtime and is therefore a heap source!
                            if (!csum.is_analyzable or csum.return_may_carry_non_param_heap or csum.isCallerArenaCallee()) {
                                is_non_param_heap_src[dst] = true;
                                is_direct_taint[dst] = true;
                            }
                        }
                    }
                },
                .assign_call_erased => |s| {
                    const data = store.stmtRow(s.data);
                    const cl = view.local_to_id.get(data.closure).?;
                    if (view.id_is_ptr[cl]) {
                        is_direct_ext[cl] = true;
                        is_direct_taint[cl] = true;
                    }
                    if (data.reuse_source.get()) |rs| {
                        const rd = view.local_to_id.get(rs).?;
                        if (view.id_is_ptr[rd]) {
                            is_direct_ext[rd] = true;
                            is_direct_taint[rd] = true;
                        }
                    }
                    const args = store.getLocalSpan(data.args);
                    for (0..args.len) |ai| {
                        const a = view.local_to_id.get(GuardedList.at(args, ai)).?;
                        if (view.id_is_ptr[a]) {
                            is_direct_ext[a] = true;
                            is_direct_taint[a] = true;
                        }
                    }
                    const dst = view.local_to_id.get(s.target).?;
                    if (view.id_is_ptr[dst]) {
                        is_non_param_heap_src[dst] = true;
                        is_direct_taint[dst] = true;
                    }
                },
                .assign_packed_erased_fn => |s| {
                    const data = store.stmtRow(s.data);
                    if (data.capture.get()) |cap| {
                        const c = view.local_to_id.get(cap).?;
                        if (view.id_is_ptr[c]) {
                            is_direct_ext[c] = true;
                            is_direct_taint[c] = true;
                        }
                    }
                    if (data.reuse.get()) |r| {
                        const rd = view.local_to_id.get(r).?;
                        if (view.id_is_ptr[rd]) {
                            is_direct_ext[rd] = true;
                            is_direct_taint[rd] = true;
                        }
                    }
                    const dst = view.local_to_id.get(s.target).?;
                    if (view.id_is_ptr[dst]) {
                        is_non_param_heap_src[dst] = true;
                        is_direct_taint[dst] = true;
                    }
                },
                .incref => |s| if (view.id_is_ptr[view.local_to_id.get(s.value).?]) {
                    is_direct_taint[view.local_to_id.get(s.value).?] = true;
                },
                .decref => |s| if (view.id_is_ptr[view.local_to_id.get(s.value).?]) {
                    is_direct_taint[view.local_to_id.get(s.value).?] = true;
                },
                .decref_if_initialized => |s| if (view.id_is_ptr[view.local_to_id.get(s.value).?]) {
                    is_direct_taint[view.local_to_id.get(s.value).?] = true;
                },
                .free => |s| if (view.id_is_ptr[view.local_to_id.get(s.value).?]) {
                    is_direct_taint[view.local_to_id.get(s.value).?] = true;
                },
                .debug => |s| if (view.id_is_ptr[view.local_to_id.get(s.message).?]) {
                    is_direct_taint[view.local_to_id.get(s.message).?] = true;
                },
                .expect_err => |s| if (view.id_is_ptr[view.local_to_id.get(s.message).?]) {
                    is_direct_taint[view.local_to_id.get(s.message).?] = true;
                },
                .crash => |s| if (s.msg.localId()) |m| {
                    const md = view.local_to_id.get(m).?;
                    if (view.id_is_ptr[md]) is_direct_taint[md] = true;
                },
                .init_uninitialized,
                .assign_ref,
                .assign_struct,
                .assign_tag,
                .set_local,
                .expect,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .arena_enter,
                .arena_exit,
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .join,
                .jump,
                => {},
                .dyn => unreachable, // rejected above during flow walk
            }
        }

        const fwd_closure = try allocator.alloc(bool, lcount);
        defer allocator.free(fwd_closure);
        const undir_comp = try allocator.alloc(bool, lcount);
        defer allocator.free(undir_comp);
        var bfs_stack = std.ArrayList(u32).empty;
        defer bfs_stack.deinit(allocator);

        const computeReach = struct {
            fn run(
                alloc: Allocator,
                csr: *const CsrGraph,
                is_ptr: []const bool,
                start: u32,
                out: []bool,
                stack: *std.ArrayList(u32),
            ) Allocator.Error!void {
                @memset(out, false);
                stack.clearRetainingCapacity();
                out[start] = true;
                try stack.append(alloc, start);
                while (stack.pop()) |u| {
                    for (csr.neighbors(u)) |v| {
                        if (is_ptr[v] and !out[v]) {
                            out[v] = true;
                            try stack.append(alloc, v);
                        }
                    }
                }
            }
        }.run;

        // 1. Independently verify `summary.param_escape` and `summary.param_heap_tainted`.
        const tracked = @min(pargs.len, max_tracked_params);
        for (0..tracked) |api| {
            const pd = view.local_to_id.get(GuardedList.at(pargs, api)).?;
            if (!view.id_is_ptr[pd]) continue;
            try computeReach(allocator, &fwd_val, view.id_is_ptr, pd, fwd_closure, &bfs_stack);
            var actual_esc = EscapeState.none;
            for (0..lcount) |d| {
                if (!fwd_closure[d]) continue;
                if (is_direct_ret[d]) actual_esc.may_return = true;
                if (is_direct_ext[d]) actual_esc.escapes_extern = true;
            }
            if (!actual_esc.leq(summary.paramEscape(api))) return error.SummaryNotSound;
            if (actual_esc.may_return and !summary.return_may_carry_param) return error.SummaryNotSound;

            try computeReach(allocator, &undir_val, view.id_is_ptr, pd, undir_comp, &bfs_stack);
            var needs_taint = false;
            for (0..lcount) |d| {
                if (!undir_comp[d]) continue;
                if (is_direct_taint[d] or is_non_param_heap_src[d]) needs_taint = true;
                if (d != pd and is_param_local[d]) needs_taint = true;
            }
            if (needs_taint and !summary.paramHeapTainted(api)) return error.SummaryNotSound;
        }

        // 2. Independently verify `return_may_carry_non_param_heap` for EVERY analyzable
        //    procedure (C6), and verify caller-arena purity when `isCallerArenaCallee()` is true.
        for (0..lcount) |d| {
            if (!is_non_param_heap_src[d] and !is_param_local[d]) continue;
            try computeReach(allocator, &fwd_val, view.id_is_ptr, @intCast(d), fwd_closure, &bfs_stack);
            var hits_ret = false;
            for (0..lcount) |v| {
                if (fwd_closure[v] and is_direct_ret[v]) {
                    hits_ret = true;
                    break;
                }
            }
            if (!hits_ret) continue;
            if (is_non_param_heap_src[d] and !summary.return_may_carry_non_param_heap) {
                return error.SummaryNotSound;
            }
            if (is_param_local[d] and !summary.return_may_carry_param) {
                return error.SummaryNotSound;
            }
            if (summary.isCallerArenaCallee()) return error.SummaryNotSound;
        }

        // Index promoted local-only vs returning site targets so we can verify zero
        // undirected mixing between returning and non-returning regions (C5b).
        const is_local_promoted_target = try allocator.alloc(bool, lcount);
        defer allocator.free(is_local_promoted_target);
        @memset(is_local_promoted_target, false);
        for (proc_sites) |site| {
            switch (site.decision) {
                .stack_promote, .proc_scoped_arena, .loop_iter_arena => {
                    is_local_promoted_target[view.local_to_id.get(site.target).?] = true;
                },
                .callee_return_arena_candidate, .heap => {},
            }
        }
        for (proc_calls) |call| {
            switch (call.region) {
                .proc_scope, .loop_iter => {
                    is_local_promoted_target[view.local_to_id.get(call.target).?] = true;
                },
                .caller_arena => {},
            }
        }

        // 3. Independently verify every `AllocSite` in this procedure.
        for (proc_sites) |site| {
            if (site.decision == .heap) continue;
            const stmt = store.getCFStmt(site.stmt);
            const akind = classifyAllocStmt(store, layouts, stmt);
            if (akind == .none) return error.InvalidAllocSite;
            if (site.decision == .stack_promote and akind != .fixed_box) {
                return error.InvalidStackPromoteSite;
            }

            const td = view.local_to_id.get(site.target).?;
            try computeReach(allocator, &fwd_val, view.id_is_ptr, td, fwd_closure, &bfs_stack);
            try computeReach(allocator, &undir_val, view.id_is_ptr, td, undir_comp, &bfs_stack);

            // Check storage-class isolation & RC-op compatibility across undirected component.
            var undir_hits_ret = false;
            var undir_hits_local_promoted = false;
            for (0..lcount) |d| {
                if (!undir_comp[d]) continue;
                if (is_direct_taint[d] or is_non_param_heap_src[d] or is_param_local[d]) {
                    return error.PromotedAllocationHeapTainted;
                }
                if (is_direct_ret[d]) undir_hits_ret = true;
                if (is_local_promoted_target[d]) undir_hits_local_promoted = true;
            }

            // Check escape bounds across forward closure.
            var reaches_ret = false;
            var reaches_ext = false;
            for (0..lcount) |d| {
                if (!fwd_closure[d]) continue;
                if (is_direct_ret[d]) reaches_ret = true;
                if (is_direct_ext[d]) reaches_ext = true;
            }
            if (reaches_ext) return error.PromotedAllocationEscapes;

            const in_cycle = try verifierStmtInCycleExact(allocator, store, view, site.stmt);
            switch (site.decision) {
                .stack_promote => {
                    if (reaches_ret) return error.PromotedAllocationEscapes;
                    if (undir_hits_ret) return error.PromotedAllocationHeapTainted;
                    if (in_cycle) {
                        try verifierCheckStackSlotReuse(allocator, store, view, site.stmt, fwd_closure);
                    }
                },
                .proc_scoped_arena => {
                    if (reaches_ret) return error.PromotedAllocationEscapes;
                    if (undir_hits_ret) return error.PromotedAllocationHeapTainted;
                    if (in_cycle) return error.PromotedAllocationLoopCarried;
                },
                .loop_iter_arena => |lid| {
                    if (reaches_ret) return error.PromotedAllocationEscapes;
                    if (undir_hits_ret) return error.PromotedAllocationHeapTainted;
                    if (!in_cycle) return error.PromotedAllocationLoopCarried;
                    try verifierCheckLoopIterationBounded(allocator, store, view, site.stmt, lid, fwd_closure);
                },
                .callee_return_arena_candidate => {
                    if (!reaches_ret) return error.InvalidAllocSite;
                    if (!summary.isCallerArenaCallee()) return error.SummaryNotSound;
                    if (undir_hits_local_promoted) return error.PromotedAllocationHeapTainted;
                    if (in_cycle) return error.PromotedAllocationLoopCarried;
                },
                .heap => unreachable, // skipped above
            }
        }

        // 4. Independently verify every `CallerArenaCall` in this procedure.
        for (proc_calls) |call| {
            const td = view.local_to_id.get(call.target).?;
            try computeReach(allocator, &fwd_val, view.id_is_ptr, td, fwd_closure, &bfs_stack);
            try computeReach(allocator, &undir_val, view.id_is_ptr, td, undir_comp, &bfs_stack);

            var undir_hits_ret = false;
            var undir_hits_local_promoted = false;
            for (0..lcount) |d| {
                if (!undir_comp[d]) continue;
                if (is_direct_taint[d] or is_non_param_heap_src[d] or is_param_local[d]) {
                    return error.InvalidCallerArenaCall;
                }
                if (is_direct_ret[d]) undir_hits_ret = true;
                if (is_local_promoted_target[d]) undir_hits_local_promoted = true;
            }
            var reaches_ret = false;
            var reaches_ext = false;
            for (0..lcount) |d| {
                if (!fwd_closure[d]) continue;
                if (is_direct_ret[d]) reaches_ret = true;
                if (is_direct_ext[d]) reaches_ext = true;
            }
            if (reaches_ext) return error.InvalidCallerArenaCall;

            const in_cycle = try verifierStmtInCycleExact(allocator, store, view, call.call_stmt);
            switch (call.region) {
                .proc_scope => {
                    if (reaches_ret or undir_hits_ret or in_cycle) return error.InvalidCallerArenaCall;
                },
                .loop_iter => |lid| {
                    if (reaches_ret or undir_hits_ret or !in_cycle) return error.InvalidCallerArenaCall;
                    verifierCheckLoopIterationBounded(allocator, store, view, call.call_stmt, lid, fwd_closure) catch {
                        return error.InvalidCallerArenaCall;
                    };
                },
                .caller_arena => {
                    if (!reaches_ret or !summary.isCallerArenaCallee() or in_cycle or undir_hits_local_promoted) {
                        return error.InvalidCallerArenaCall;
                    }
                },
            }
        }
    }
}

// Unit Tests & Negative Certifier Mutation Tests (Covering C3-C9, H1)

const TestBuilder = struct {
    allocator: Allocator,
    store: LirStore,
    layouts: layout_mod.Store,
    box_u64: layout_mod.Idx,
    list_u64: layout_mod.Idx,
    box_list_u64: layout_mod.Idx,
    ptr_u64: layout_mod.Idx,
    next_proc_ordinal: u32 = 1,

    fn init(allocator: Allocator) Allocator.Error!TestBuilder {
        var layouts = try layout_mod.Store.init(allocator, .u64);
        errdefer layouts.deinit();
        const box_u64 = try layouts.insertLayout(layout_mod.Layout.box(.u64));
        const list_u64 = try layouts.insertLayout(layout_mod.Layout.list(.u64));
        const box_list_u64 = try layouts.insertLayout(layout_mod.Layout.box(list_u64));
        const ptr_u64 = try layouts.insertLayout(layout_mod.Layout.ptr(.u64));
        const store = LirStore.init(allocator);
        return .{
            .allocator = allocator,
            .store = store,
            .layouts = layouts,
            .box_u64 = box_u64,
            .list_u64 = list_u64,
            .box_list_u64 = box_list_u64,
            .ptr_u64 = ptr_u64,
        };
    }

    fn deinit(self: *TestBuilder) void {
        self.store.deinit();
        self.layouts.deinit();
    }

    fn newLocal(self: *TestBuilder, lay: layout_mod.Idx) Allocator.Error!LocalId {
        return self.store.addLocal(.{ .layout_idx = lay });
    }

    fn addStmt(self: *TestBuilder, stmt: LIR.CFStmt) Allocator.Error!CFStmtId {
        return self.store.addCFStmt(stmt, LIR.StmtOrigin.test_fixture);
    }

    fn addProc(self: *TestBuilder, args: []const LocalId, ret_layout: layout_mod.Idx) Allocator.Error!LirProcSpecId {
        const ordinal = self.next_proc_ordinal;
        self.next_proc_ordinal += 1;
        const arg_span = try self.store.addLocalSpan(args);
        const base = @import("base");
        return self.store.addProcSpec(.{
            .name = LIR.Symbol.fromRaw(ordinal),
            .identity = LIR.ProcIdentity.forTest(ordinal),
            .args = arg_span,
            .ret_layout = ret_layout,
        }, base.SourceLoc.none);
    }

    fn rcRow(self: *TestBuilder, rc: LIR.LowLevel.RcEffect) Allocator.Error!LIR.StmtRowId(LIR.LowLevel.RcEffect) {
        return self.store.addStmtRow(LIR.LowLevel.RcEffect, rc);
    }

    fn u64Lit(val: i64) LIR.LiteralValue {
        return .{ .i64_literal = .{ .value = val, .layout_idx = .u64 } };
    }
};

test "escape_arena: non-escaping box_box is stack_promote and non-escaping list is proc_scoped_arena" {
    var tb = try TestBuilder.init(std.testing.allocator);
    defer tb.deinit();

    const p = try tb.addProc(&.{}, .u64);
    const val = try tb.newLocal(.u64);
    const boxed = try tb.newLocal(tb.box_u64);
    const unboxed = try tb.newLocal(.u64);
    const list_loc = try tb.newLocal(tb.list_u64);
    const len_loc = try tb.newLocal(.u64);

    const s_ret = try tb.addStmt(.{ .ret = .{ .value = len_loc } });
    const s_len = try tb.addStmt(.{ .assign_low_level = .{
        .target = len_loc,
        .op = .list_len,
        .rc_effect = try tb.rcRow(LIR.LowLevel.list_len.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{list_loc}),
        .next = s_ret,
    } });
    const s_list = try tb.addStmt(.{ .assign_list = .{
        .target = list_loc,
        .elems = try tb.store.addLocalSpan(&.{unboxed}),
        .next = s_len,
    } });
    const s_unbox = try tb.addStmt(.{ .assign_low_level = .{
        .target = unboxed,
        .op = .box_unbox_borrowed,
        .rc_effect = try tb.rcRow(LIR.LowLevel.box_unbox_borrowed.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{boxed}),
        .next = s_list,
    } });
    const s_box = try tb.addStmt(.{ .assign_low_level = .{
        .target = boxed,
        .op = .box_box,
        .rc_effect = try tb.rcRow(LIR.LowLevel.box_box.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{val}),
        .next = s_unbox,
    } });
    const s_lit = try tb.addStmt(.{ .assign_literal = .{
        .target = val,
        .value = TestBuilder.u64Lit(42),
        .next = s_box,
    } });
    tb.store.setProcSpecBody(p, s_lit);

    var plan = try analyze(std.testing.allocator, &tb.store, &tb.layouts);
    defer plan.deinit();
    try verifyPlan(std.testing.allocator, &tb.store, &tb.layouts, &plan);

    try std.testing.expectEqual(StorageDecision.stack_promote, plan.allocSiteOf(p, s_box).?.decision);
    try std.testing.expectEqual(StorageDecision.proc_scoped_arena, plan.allocSiteOf(p, s_list).?.decision);
}

test "escape_arena C3: ptr_store into external destination escapes value to heap" {
    var tb = try TestBuilder.init(std.testing.allocator);
    defer tb.deinit();

    const out_ptr = try tb.newLocal(tb.ptr_u64);
    const p = try tb.addProc(&.{out_ptr}, .u64);
    const v = try tb.newLocal(.u64);
    const b = try tb.newLocal(tb.box_u64);
    const zst = try tb.newLocal(.zst);
    const ret_v = try tb.newLocal(.u64);

    const s_ret = try tb.addStmt(.{ .ret = .{ .value = ret_v } });
    const s_lit_ret = try tb.addStmt(.{ .assign_literal = .{ .target = ret_v, .value = TestBuilder.u64Lit(0), .next = s_ret } });
    const s_store = try tb.addStmt(.{ .assign_low_level = .{
        .target = zst,
        .op = .ptr_store,
        .rc_effect = try tb.rcRow(LIR.LowLevel.ptr_store.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{ out_ptr, b }),
        .next = s_lit_ret,
    } });
    const s_box = try tb.addStmt(.{ .assign_low_level = .{
        .target = b,
        .op = .box_box,
        .rc_effect = try tb.rcRow(LIR.LowLevel.box_box.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{v}),
        .next = s_store,
    } });
    const s_lit = try tb.addStmt(.{ .assign_literal = .{ .target = v, .value = TestBuilder.u64Lit(7), .next = s_box } });
    tb.store.setProcSpecBody(p, s_lit);

    var plan = try analyze(std.testing.allocator, &tb.store, &tb.layouts);
    defer plan.deinit();
    try verifyPlan(std.testing.allocator, &tb.store, &tb.layouts, &plan);

    const site = plan.allocSiteOf(p, s_box).?;
    try std.testing.expect(site.escape.escapes_extern);
    try std.testing.expectEqual(StorageDecision.heap, site.decision);
}

test "escape_arena C4: list passed to list_set (runtimeUniqueness) and Box(HeapList) stay heap" {
    var tb = try TestBuilder.init(std.testing.allocator);
    defer tb.deinit();

    const p = try tb.addProc(&.{}, .u64);
    const zero = try tb.newLocal(.u64);
    const list1 = try tb.newLocal(tb.list_u64);
    const list2 = try tb.newLocal(tb.list_u64);
    const outer_box = try tb.newLocal(tb.box_list_u64);
    const len_v = try tb.newLocal(.u64);

    const s_ret = try tb.addStmt(.{ .ret = .{ .value = len_v } });
    const s_lit_ret = try tb.addStmt(.{ .assign_literal = .{ .target = len_v, .value = TestBuilder.u64Lit(1), .next = s_ret } });
    const s_outer_box = try tb.addStmt(.{ .assign_low_level = .{
        .target = outer_box,
        .op = .box_box,
        .rc_effect = try tb.rcRow(LIR.LowLevel.box_box.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{list2}),
        .next = s_lit_ret,
    } });
    const s_set = try tb.addStmt(.{ .assign_low_level = .{
        .target = list2,
        .op = .list_set,
        .rc_effect = try tb.rcRow(LIR.LowLevel.list_set.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{ list1, zero, zero }),
        .next = s_outer_box,
    } });
    const s_list = try tb.addStmt(.{ .assign_list = .{
        .target = list1,
        .elems = try tb.store.addLocalSpan(&.{zero}),
        .next = s_set,
    } });
    const s_zero = try tb.addStmt(.{ .assign_literal = .{ .target = zero, .value = TestBuilder.u64Lit(0), .next = s_list } });
    tb.store.setProcSpecBody(p, s_zero);

    var plan = try analyze(std.testing.allocator, &tb.store, &tb.layouts);
    defer plan.deinit();
    try verifyPlan(std.testing.allocator, &tb.store, &tb.layouts, &plan);

    // `list1` feeds `list_set` -> heap_tainted -> stays `.heap`.
    try std.testing.expectEqual(StorageDecision.heap, plan.allocSiteOf(p, s_list).?.decision);
    // `outer_box` wraps `list2` (heap_tainted!) -> stays `.heap` (zero interior heap leak!).
    try std.testing.expectEqual(StorageDecision.heap, plan.allocSiteOf(p, s_outer_box).?.decision);
}

test "escape_arena C5: bidirectional heap_taint prevents join storage-class disagreement" {
    var tb = try TestBuilder.init(std.testing.allocator);
    defer tb.deinit();

    const cond = try tb.newLocal(.u64);
    const heap_param = try tb.newLocal(tb.box_u64);
    const p = try tb.addProc(&.{ cond, heap_param }, .u64);
    const v = try tb.newLocal(.u64);
    const local_b = try tb.newLocal(tb.box_u64);
    const merged = try tb.newLocal(tb.box_u64);
    const unboxed = try tb.newLocal(.u64);
    const join_id: JoinPointId = @fromBackingInt(1);

    const s_ret = try tb.addStmt(.{ .ret = .{ .value = unboxed } });
    const s_unbox = try tb.addStmt(.{ .assign_low_level = .{
        .target = unboxed,
        .op = .box_unbox_borrowed,
        .rc_effect = try tb.rcRow(LIR.LowLevel.box_unbox_borrowed.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{merged}),
        .next = s_ret,
    } });
    const s_jump_a = try tb.addStmt(.{ .jump = .{ .target = join_id } });
    const s_set_a = try tb.addStmt(.{ .set_local = .{ .target = merged, .value = local_b, .mode = .initialize_join_param, .next = s_jump_a } });
    const s_box = try tb.addStmt(.{ .assign_low_level = .{
        .target = local_b,
        .op = .box_box,
        .rc_effect = try tb.rcRow(LIR.LowLevel.box_box.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{v}),
        .next = s_set_a,
    } });
    const s_lit = try tb.addStmt(.{ .assign_literal = .{ .target = v, .value = TestBuilder.u64Lit(5), .next = s_box } });
    const s_jump_b = try tb.addStmt(.{ .jump = .{ .target = join_id } });
    const s_set_b = try tb.addStmt(.{ .set_local = .{ .target = merged, .value = heap_param, .mode = .initialize_join_param, .next = s_jump_b } });
    const branches = try tb.store.addCFSwitchBranches(&.{.{ .value = 0, .body = s_lit }});
    const s_sw = try tb.addStmt(.{ .switch_stmt = .{ .cond = cond, .branches = branches, .default_branch = s_set_b } });
    const s_join = try tb.addStmt(.{ .join = .{
        .id = join_id,
        .params = try tb.store.addLocalSpan(&.{merged}),
        .body = s_unbox,
        .remainder = s_sw,
    } });
    tb.store.setProcSpecBody(p, s_join);

    var plan = try analyze(std.testing.allocator, &tb.store, &tb.layouts);
    defer plan.deinit();
    try verifyPlan(std.testing.allocator, &tb.store, &tb.layouts, &plan);

    // `local_b` joins with `heap_param` -> bidirectional taint forces `local_b` to `.heap`.
    try std.testing.expectEqual(StorageDecision.heap, plan.allocSiteOf(p, s_box).?.decision);
    try std.testing.expect(plan.summaryOf(p).paramHeapTainted(1));
}

test "escape_arena C6: loop-exit escaping alloc stays heap while post-loop alloc is proc_scoped_arena" {
    var tb = try TestBuilder.init(std.testing.allocator);
    defer tb.deinit();

    const cond = try tb.newLocal(.u64);
    const p = try tb.addProc(&.{cond}, .u64);
    const v = try tb.newLocal(.u64);
    const loop_temp = try tb.newLocal(tb.list_u64);
    const loop_exit_list = try tb.newLocal(tb.list_u64);
    const after_list = try tb.newLocal(tb.list_u64);
    const len1 = try tb.newLocal(.u64);
    const len2 = try tb.newLocal(.u64);
    const loop_join: JoinPointId = @fromBackingInt(1);

    // Post-loop code: reads `loop_exit_list` (which escaped the loop exit!) and allocates `after_list`.
    const s_ret = try tb.addStmt(.{ .ret = .{ .value = len2 } });
    const s_len2 = try tb.addStmt(.{ .assign_low_level = .{
        .target = len2,
        .op = .list_len,
        .rc_effect = try tb.rcRow(LIR.LowLevel.list_len.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{after_list}),
        .next = s_ret,
    } });
    const s_after_list = try tb.addStmt(.{ .assign_list = .{
        .target = after_list,
        .elems = try tb.store.addLocalSpan(&.{len1}),
        .next = s_len2,
    } });
    const s_len_exit = try tb.addStmt(.{ .assign_low_level = .{
        .target = len1,
        .op = .list_len,
        .rc_effect = try tb.rcRow(LIR.LowLevel.list_len.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{loop_exit_list}),
        .next = s_after_list,
    } });

    // Inside loop body: allocates `loop_temp` (dies inside iteration) and `loop_exit_list`
    // (live across exit edge into `s_len_exit`!).
    const s_back = try tb.addStmt(.{ .jump = .{ .target = loop_join } });
    const branches = try tb.store.addCFSwitchBranches(&.{.{ .value = 0, .body = s_len_exit }});
    const s_sw = try tb.addStmt(.{ .switch_stmt = .{ .cond = cond, .branches = branches, .default_branch = s_back } });
    const s_len_temp = try tb.addStmt(.{ .assign_low_level = .{
        .target = len1,
        .op = .list_len,
        .rc_effect = try tb.rcRow(LIR.LowLevel.list_len.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{loop_temp}),
        .next = s_sw,
    } });
    const s_loop_exit_alloc = try tb.addStmt(.{ .assign_list = .{
        .target = loop_exit_list,
        .elems = try tb.store.addLocalSpan(&.{v}),
        .next = s_len_temp,
    } });
    const s_loop_temp_alloc = try tb.addStmt(.{ .assign_list = .{
        .target = loop_temp,
        .elems = try tb.store.addLocalSpan(&.{v}),
        .next = s_loop_exit_alloc,
    } });
    const s_enter = try tb.addStmt(.{ .jump = .{ .target = loop_join } });
    const s_lit = try tb.addStmt(.{ .assign_literal = .{ .target = v, .value = TestBuilder.u64Lit(1), .next = s_enter } });
    const s_join = try tb.addStmt(.{ .join = .{
        .id = loop_join,
        .params = LIR.LocalSpan.empty(),
        .body = s_loop_temp_alloc,
        .remainder = s_lit,
    } });
    tb.store.setProcSpecBody(p, s_join);

    var plan = try analyze(std.testing.allocator, &tb.store, &tb.layouts);
    defer plan.deinit();
    try verifyPlan(std.testing.allocator, &tb.store, &tb.layouts, &plan);

    // 1. `loop_temp` is dead at both backedge AND exit -> `.loop_iter_arena(loop_join)`.
    try std.testing.expectEqual(StorageDecision{ .loop_iter_arena = loop_join }, plan.allocSiteOf(p, s_loop_temp_alloc).?.decision);
    // 2. `loop_exit_list` is live across loop exit -> MUST stay `.heap` (no UAF!).
    try std.testing.expectEqual(StorageDecision.heap, plan.allocSiteOf(p, s_loop_exit_alloc).?.decision);
    // 3. `after_list` is strictly post-loop (NOT in loop!) -> `.proc_scoped_arena`!
    try std.testing.expectEqual(StorageDecision.proc_scoped_arena, plan.allocSiteOf(p, s_after_list).?.decision);
}

test "escape_arena C7: frame-replacing tail call escapes caller arguments to heap" {
    var tb = try TestBuilder.init(std.testing.allocator);
    defer tb.deinit();

    // Callee: read-only consumer of box.
    const c_arg = try tb.newLocal(tb.box_u64);
    const callee = try tb.addProc(&.{c_arg}, .u64);
    const c_unbox = try tb.newLocal(.u64);
    const c_ret = try tb.addStmt(.{ .ret = .{ .value = c_unbox } });
    const c_body = try tb.addStmt(.{ .assign_low_level = .{
        .target = c_unbox,
        .op = .box_unbox_borrowed,
        .rc_effect = try tb.rcRow(LIR.LowLevel.box_unbox_borrowed.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{c_arg}),
        .next = c_ret,
    } });
    tb.store.setProcSpecBody(callee, c_body);

    // Caller passes local box into a frame-replacing tail call (destroys caller frame!).
    const caller = try tb.addProc(&.{}, .u64);
    const v = try tb.newLocal(.u64);
    const b = try tb.newLocal(tb.box_u64);
    const res = try tb.newLocal(.u64);
    const s_ret = try tb.addStmt(.{ .ret = .{ .value = res } });
    const call_extra = try tb.store.addStmtRow(LIR.CallExtra, .{ .frame_call = .forward });
    const s_call = try tb.addStmt(.{ .assign_call = .{
        .target = res,
        .proc = callee,
        .args = try tb.store.addLocalSpan(&.{b}),
        .extra = call_extra,
        .next = s_ret,
    } });
    const s_box = try tb.addStmt(.{ .assign_low_level = .{
        .target = b,
        .op = .box_box,
        .rc_effect = try tb.rcRow(LIR.LowLevel.box_box.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{v}),
        .next = s_call,
    } });
    const s_lit = try tb.addStmt(.{ .assign_literal = .{ .target = v, .value = TestBuilder.u64Lit(9), .next = s_box } });
    tb.store.setProcSpecBody(caller, s_lit);

    var plan = try analyze(std.testing.allocator, &tb.store, &tb.layouts);
    defer plan.deinit();
    try verifyPlan(std.testing.allocator, &tb.store, &tb.layouts, &plan);

    try std.testing.expectEqual(StorageDecision.heap, plan.allocSiteOf(caller, s_box).?.decision);
}

test "escape_arena C8: caller-arena specialization accepts pure make + read-only check, rejects mixed heap branch" {
    var tb = try TestBuilder.init(std.testing.allocator);
    defer tb.deinit();

    // Pure `make_pure(x) -> Box(u64)`: allocates box and returns it.
    const mp_x = try tb.newLocal(.u64);
    const make_pure = try tb.addProc(&.{mp_x}, tb.box_u64);
    const mp_b = try tb.newLocal(tb.box_u64);
    const mp_ret = try tb.addStmt(.{ .ret = .{ .value = mp_b } });
    const mp_box = try tb.addStmt(.{ .assign_low_level = .{
        .target = mp_b,
        .op = .box_box,
        .rc_effect = try tb.rcRow(LIR.LowLevel.box_box.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{mp_x}),
        .next = mp_ret,
    } });
    tb.store.setProcSpecBody(make_pure, mp_box);

    // Mixed `make_mixed(cond, heap_b) -> Box(u64)`: returns `heap_b` on one branch, local box on other.
    const mm_cond = try tb.newLocal(.u64);
    const mm_heap = try tb.newLocal(tb.box_u64);
    const make_mixed = try tb.addProc(&.{ mm_cond, mm_heap }, tb.box_u64);
    const mm_v = try tb.newLocal(.u64);
    const mm_b = try tb.newLocal(tb.box_u64);
    const mm_ret_a = try tb.addStmt(.{ .ret = .{ .value = mm_b } });
    const mm_box = try tb.addStmt(.{ .assign_low_level = .{
        .target = mm_b,
        .op = .box_box,
        .rc_effect = try tb.rcRow(LIR.LowLevel.box_box.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{mm_v}),
        .next = mm_ret_a,
    } });
    const mm_lit = try tb.addStmt(.{ .assign_literal = .{ .target = mm_v, .value = TestBuilder.u64Lit(1), .next = mm_box } });
    const mm_ret_b = try tb.addStmt(.{ .ret = .{ .value = mm_heap } });
    const mm_brs = try tb.store.addCFSwitchBranches(&.{.{ .value = 0, .body = mm_lit }});
    const mm_sw = try tb.addStmt(.{ .switch_stmt = .{ .cond = mm_cond, .branches = mm_brs, .default_branch = mm_ret_b } });
    tb.store.setProcSpecBody(make_mixed, mm_sw);

    // Read-only `check(b) -> u64`.
    const chk_b = try tb.newLocal(tb.box_u64);
    const check_proc = try tb.addProc(&.{chk_b}, .u64);
    const chk_u = try tb.newLocal(.u64);
    const chk_ret = try tb.addStmt(.{ .ret = .{ .value = chk_u } });
    const chk_unbox = try tb.addStmt(.{ .assign_low_level = .{
        .target = chk_u,
        .op = .box_unbox_borrowed,
        .rc_effect = try tb.rcRow(LIR.LowLevel.box_unbox_borrowed.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{chk_b}),
        .next = chk_ret,
    } });
    tb.store.setProcSpecBody(check_proc, chk_unbox);

    // `main()` calls `check(make_pure(5))`!
    const main_proc = try tb.addProc(&.{}, .u64);
    const m_five = try tb.newLocal(.u64);
    const m_tree = try tb.newLocal(tb.box_u64);
    const m_ans = try tb.newLocal(.u64);
    const m_ret = try tb.addStmt(.{ .ret = .{ .value = m_ans } });
    const m_chk = try tb.addStmt(.{ .assign_call = .{
        .target = m_ans,
        .proc = check_proc,
        .args = try tb.store.addLocalSpan(&.{m_tree}),
        .next = m_ret,
    } });
    const m_mk = try tb.addStmt(.{ .assign_call = .{
        .target = m_tree,
        .proc = make_pure,
        .args = try tb.store.addLocalSpan(&.{m_five}),
        .next = m_chk,
    } });
    const m_lit = try tb.addStmt(.{ .assign_literal = .{ .target = m_five, .value = TestBuilder.u64Lit(5), .next = m_mk } });
    tb.store.setProcSpecBody(main_proc, m_lit);

    var plan = try analyze(std.testing.allocator, &tb.store, &tb.layouts);
    defer plan.deinit();
    try verifyPlan(std.testing.allocator, &tb.store, &tb.layouts, &plan);

    try std.testing.expect(plan.summaryOf(make_pure).isCallerArenaCallee());
    try std.testing.expect(!plan.summaryOf(make_mixed).isCallerArenaCallee());
    try std.testing.expect(!plan.summaryOf(check_proc).paramHeapTainted(0));
    try std.testing.expectEqual(StorageDecision.callee_return_arena_candidate, plan.allocSiteOf(make_pure, mp_box).?.decision);
    try std.testing.expectEqual(StorageDecision.heap, plan.allocSiteOf(make_mixed, mm_box).?.decision);
    const call = plan.callerArenaCallOf(main_proc, m_mk).?;
    try std.testing.expectEqual(ArenaRegion.proc_scope, call.region);
}

test "escape_arena H1 negative certifier tests: verifyPlan catches every corrupted plan variant" {
    var tb = try TestBuilder.init(std.testing.allocator);
    defer tb.deinit();

    // Build a small program with:
    // 1. A returning box (`make_box`)
    // 2. A loop-exit-escaping list + non-escaping list (`loop_proc`)
    // 3. A heap-tainted list (`tainted_proc`)
    // 4. A caller calling `make_box` (`caller_proc`)
    const mb_x = try tb.newLocal(.u64);
    const make_box = try tb.addProc(&.{mb_x}, tb.box_u64);
    const mb_b = try tb.newLocal(tb.box_u64);
    const mb_ret = try tb.addStmt(.{ .ret = .{ .value = mb_b } });
    const mb_alloc = try tb.addStmt(.{ .assign_low_level = .{
        .target = mb_b,
        .op = .box_box,
        .rc_effect = try tb.rcRow(LIR.LowLevel.box_box.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{mb_x}),
        .next = mb_ret,
    } });
    tb.store.setProcSpecBody(make_box, mb_alloc);

    const hp = try tb.newLocal(tb.list_u64);
    const tainted_proc = try tb.addProc(&.{hp}, .u64);
    const tv = try tb.newLocal(.u64);
    const tlist = try tb.newLocal(tb.list_u64);
    const tset = try tb.newLocal(tb.list_u64);
    const tlen = try tb.newLocal(.u64);
    const t_ret = try tb.addStmt(.{ .ret = .{ .value = tlen } });
    const t_len = try tb.addStmt(.{ .assign_low_level = .{
        .target = tlen,
        .op = .list_len,
        .rc_effect = try tb.rcRow(LIR.LowLevel.list_len.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{tset}),
        .next = t_ret,
    } });
    const t_mut = try tb.addStmt(.{ .assign_low_level = .{
        .target = tset,
        .op = .list_set,
        .rc_effect = try tb.rcRow(LIR.LowLevel.list_set.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{ tlist, tv, tv }),
        .next = t_len,
    } });
    const t_alloc = try tb.addStmt(.{ .assign_list = .{
        .target = tlist,
        .elems = try tb.store.addLocalSpan(&.{tv}),
        .next = t_mut,
    } });
    const t_lit = try tb.addStmt(.{ .assign_literal = .{ .target = tv, .value = TestBuilder.u64Lit(0), .next = t_alloc } });
    tb.store.setProcSpecBody(tainted_proc, t_lit);

    const caller_proc = try tb.addProc(&.{}, .u64);
    const cv = try tb.newLocal(.u64);
    const cb = try tb.newLocal(tb.box_u64);
    const clist = try tb.newLocal(tb.list_u64);
    const clen = try tb.newLocal(.u64);
    const c_ret = try tb.addStmt(.{ .ret = .{ .value = clen } });
    const c_len = try tb.addStmt(.{ .assign_low_level = .{
        .target = clen,
        .op = .list_len,
        .rc_effect = try tb.rcRow(LIR.LowLevel.list_len.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{clist}),
        .next = c_ret,
    } });
    const c_list = try tb.addStmt(.{ .assign_list = .{
        .target = clist,
        .elems = try tb.store.addLocalSpan(&.{cv}),
        .next = c_len,
    } });
    const c_call = try tb.addStmt(.{ .assign_call = .{
        .target = cb,
        .proc = make_box,
        .args = try tb.store.addLocalSpan(&.{cv}),
        .next = c_list,
    } });
    const c_lit = try tb.addStmt(.{ .assign_literal = .{ .target = cv, .value = TestBuilder.u64Lit(3), .next = c_call } });
    tb.store.setProcSpecBody(caller_proc, c_lit);

    var plan = try analyze(std.testing.allocator, &tb.store, &tb.layouts);
    defer plan.deinit();
    try verifyPlan(std.testing.allocator, &tb.store, &tb.layouts, &plan);

    // Mutation 1: Promote a returning allocation to `.stack_promote` -> PromotedAllocationEscapes!
    {
        const idx = plan.proc_alloc_offsets[@backingInt(make_box)];
        const orig = plan.alloc_sites[idx].decision;
        plan.alloc_sites[idx].decision = .stack_promote;
        defer plan.alloc_sites[idx].decision = orig;
        try std.testing.expectError(error.PromotedAllocationEscapes, verifyPlan(std.testing.allocator, &tb.store, &tb.layouts, &plan));
    }

    // Mutation 2: Promote a `list_set`-tainted allocation to `.proc_scoped_arena` -> PromotedAllocationHeapTainted!
    {
        const idx = plan.proc_alloc_offsets[@backingInt(tainted_proc)];
        const orig = plan.alloc_sites[idx].decision;
        plan.alloc_sites[idx].decision = .proc_scoped_arena;
        defer plan.alloc_sites[idx].decision = orig;
        try std.testing.expectError(error.PromotedAllocationHeapTainted, verifyPlan(std.testing.allocator, &tb.store, &tb.layouts, &plan));
    }

    // Mutation 3: Promote a list allocation (`assign_list`) to `.stack_promote` -> InvalidStackPromoteSite!
    {
        const idx = plan.proc_alloc_offsets[@backingInt(caller_proc)];
        const orig = plan.alloc_sites[idx].decision;
        plan.alloc_sites[idx].decision = .stack_promote;
        defer plan.alloc_sites[idx].decision = orig;
        try std.testing.expectError(error.InvalidStackPromoteSite, verifyPlan(std.testing.allocator, &tb.store, &tb.layouts, &plan));
    }

    // Mutation 4: Promote a non-loop allocation to `.loop_iter_arena` -> PromotedAllocationLoopCarried!
    {
        const idx = plan.proc_alloc_offsets[@backingInt(caller_proc)];
        const orig = plan.alloc_sites[idx].decision;
        plan.alloc_sites[idx].decision = .{ .loop_iter_arena = @fromBackingInt(99) };
        defer plan.alloc_sites[idx].decision = orig;
        try std.testing.expectError(error.PromotedAllocationLoopCarried, verifyPlan(std.testing.allocator, &tb.store, &tb.layouts, &plan));
    }

    // Mutation 5: Corrupt `CallerArenaCall` region to `.loop_iter` outside a loop -> InvalidCallerArenaCall!
    {
        const idx = plan.proc_caller_call_offsets[@backingInt(caller_proc)];
        const orig = plan.caller_arena_calls[idx].region;
        plan.caller_arena_calls[idx].region = .{ .loop_iter = @fromBackingInt(1) };
        defer plan.caller_arena_calls[idx].region = orig;
        try std.testing.expectError(error.InvalidCallerArenaCall, verifyPlan(std.testing.allocator, &tb.store, &tb.layouts, &plan));
    }

    // Mutation 6: Corrupt `summary.param_count` -> SummaryNotSound!
    {
        const orig = plan.summaries[@backingInt(tainted_proc)].param_count;
        plan.summaries[@backingInt(tainted_proc)].param_count = 99;
        defer plan.summaries[@backingInt(tainted_proc)].param_count = orig;
        try std.testing.expectError(error.SummaryNotSound, verifyPlan(std.testing.allocator, &tb.store, &tb.layouts, &plan));
    }

    // Mutation 7: Corrupt `site.target` to wrong local -> InvalidAllocSite!
    {
        const idx = plan.proc_alloc_offsets[@backingInt(caller_proc)];
        const orig = plan.alloc_sites[idx].target;
        plan.alloc_sites[idx].target = cv;
        defer plan.alloc_sites[idx].target = orig;
        try std.testing.expectError(error.InvalidAllocSite, verifyPlan(std.testing.allocator, &tb.store, &tb.layouts, &plan));
    }

    // Mutation 8 (C6): Forge `return_may_carry_non_param_heap = false` on a proc returning
    // a heap value (with `isCallerArenaCallee() == false`) -> SummaryNotSound!
    {
        // Build a tiny heap-returning proc inside a fresh store to test C6 directly.
        var tb2 = try TestBuilder.init(std.testing.allocator);
        defer tb2.deinit();
        const hp2 = try tb2.newLocal(tb2.list_u64);
        const p2 = try tb2.addProc(&.{hp2}, tb2.list_u64);
        const z = try tb2.newLocal(.u64);
        const l1 = try tb2.newLocal(tb2.list_u64);
        const l2 = try tb2.newLocal(tb2.list_u64);
        const r = try tb2.addStmt(.{ .ret = .{ .value = l2 } });
        const m = try tb2.addStmt(.{ .assign_low_level = .{
            .target = l2,
            .op = .list_set,
            .rc_effect = try tb2.rcRow(LIR.LowLevel.list_set.rcEffect()),
            .args = try tb2.store.addLocalSpan(&.{ l1, z, z }),
            .next = r,
        } });
        const a = try tb2.addStmt(.{ .assign_list = .{
            .target = l1,
            .elems = try tb2.store.addLocalSpan(&.{z}),
            .next = m,
        } });
        const lit = try tb2.addStmt(.{ .assign_literal = .{ .target = z, .value = TestBuilder.u64Lit(0), .next = a } });
        tb2.store.setProcSpecBody(p2, lit);

        var plan2 = try analyze(std.testing.allocator, &tb2.store, &tb2.layouts);
        defer plan2.deinit();
        try verifyPlan(std.testing.allocator, &tb2.store, &tb2.layouts, &plan2);
        try std.testing.expect(plan2.summaries[@backingInt(p2)].return_may_carry_non_param_heap);

        plan2.summaries[@backingInt(p2)].return_may_carry_non_param_heap = false;
        try std.testing.expectError(error.SummaryNotSound, verifyPlan(std.testing.allocator, &tb2.store, &tb2.layouts, &plan2));
    }
}

test "escape_arena review2 C1+C2: nested loop inner carry stays heap and verifyPlan catches alias exit UAF" {
    var tb = try TestBuilder.init(std.testing.allocator);
    defer tb.deinit();

    // Nested loop: H_out (id=1) encloses H_in (id=2). `b = box_box(j)` is carried across
    // H_in via `carry_b`, but BOTH `b` and `carry_b` are dead before H_out's backedge/exit.
    const n_arg = try tb.newLocal(.u64);
    const p = try tb.addProc(&.{n_arg}, .u64);
    const i_loc = try tb.newLocal(.u64);
    const j_loc = try tb.newLocal(.u64);
    const carry_b = try tb.newLocal(tb.box_u64);
    const init_b = try tb.newLocal(tb.box_u64);
    const inner_b = try tb.newLocal(tb.box_u64);
    const unboxed = try tb.newLocal(.u64);
    const h_out: JoinPointId = @fromBackingInt(1);
    const h_in: JoinPointId = @fromBackingInt(2);

    const s_ret = try tb.addStmt(.{ .ret = .{ .value = unboxed } });
    const s_out_back = try tb.addStmt(.{ .jump = .{ .target = h_out } });
    const out_br = try tb.store.addCFSwitchBranches(&.{.{ .value = 0, .body = s_ret }});
    const s_out_sw = try tb.addStmt(.{ .switch_stmt = .{ .cond = i_loc, .branches = out_br, .default_branch = s_out_back } });

    const s_in_back = try tb.addStmt(.{ .jump = .{ .target = h_in } });
    const s_set_carry = try tb.addStmt(.{ .set_local = .{ .target = carry_b, .value = inner_b, .mode = .initialize_join_param, .next = s_in_back } });
    const in_br = try tb.store.addCFSwitchBranches(&.{.{ .value = 0, .body = s_out_sw }});
    const s_in_sw = try tb.addStmt(.{ .switch_stmt = .{ .cond = j_loc, .branches = in_br, .default_branch = s_set_carry } });
    const s_unbox = try tb.addStmt(.{ .assign_low_level = .{
        .target = unboxed,
        .op = .box_unbox_borrowed,
        .rc_effect = try tb.rcRow(LIR.LowLevel.box_unbox_borrowed.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{carry_b}),
        .next = s_in_sw,
    } });
    const s_inner_box = try tb.addStmt(.{ .assign_low_level = .{
        .target = inner_b,
        .op = .box_box,
        .rc_effect = try tb.rcRow(LIR.LowLevel.box_box.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{j_loc}),
        .next = s_unbox,
    } });

    const s_enter_in = try tb.addStmt(.{ .jump = .{ .target = h_in } });
    const s_set_init_carry = try tb.addStmt(.{ .set_local = .{ .target = carry_b, .value = init_b, .mode = .initialize_join_param, .next = s_enter_in } });
    const s_set_j = try tb.addStmt(.{ .set_local = .{ .target = j_loc, .value = i_loc, .mode = .initialize_join_param, .next = s_set_init_carry } });
    const s_init_box = try tb.addStmt(.{ .assign_low_level = .{
        .target = init_b,
        .op = .box_box,
        .rc_effect = try tb.rcRow(LIR.LowLevel.box_box.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{i_loc}),
        .next = s_set_j,
    } });
    const s_in_join = try tb.addStmt(.{ .join = .{
        .id = h_in,
        .params = try tb.store.addLocalSpan(&.{ j_loc, carry_b }),
        .body = s_inner_box,
        .remainder = s_init_box,
    } });

    const s_enter_out = try tb.addStmt(.{ .jump = .{ .target = h_out } });
    const s_set_i = try tb.addStmt(.{ .set_local = .{ .target = i_loc, .value = n_arg, .mode = .initialize_join_param, .next = s_enter_out } });
    const s_out_join = try tb.addStmt(.{ .join = .{
        .id = h_out,
        .params = try tb.store.addLocalSpan(&.{i_loc}),
        .body = s_in_join,
        .remainder = s_set_i,
    } });
    tb.store.setProcSpecBody(p, s_out_join);

    var plan = try analyze(std.testing.allocator, &tb.store, &tb.layouts);
    defer plan.deinit();
    try verifyPlan(std.testing.allocator, &tb.store, &tb.layouts, &plan);

    // `inner_b` is carried across H_in -> MUST stay `.heap`, and corrupting BOTH
    // `init_b` and `inner_b` to `.stack_promote` MUST be rejected by `verifyPlan`
    // specifically with `PromotedAllocationLoopCarried` (not merely taint)!
    try std.testing.expectEqual(StorageDecision.heap, plan.allocSiteOf(p, s_inner_box).?.decision);
    for (plan.alloc_sites) |*site| {
        if (site.stmt == s_inner_box or site.stmt == s_init_box) site.decision = .stack_promote;
    }
    defer {
        for (plan.alloc_sites) |*site| {
            if (site.stmt == s_inner_box or site.stmt == s_init_box) site.decision = .heap;
        }
    }
    try std.testing.expectError(error.PromotedAllocationLoopCarried, verifyPlan(std.testing.allocator, &tb.store, &tb.layouts, &plan));
}

test "escape_arena review2 C3+C4+C5+H1: ptr_alloca/ptr_load, box_unbox, List(Box), cac_interior_leak, PendingDrive.always" {
    var tb = try TestBuilder.init(std.testing.allocator);
    defer tb.deinit();

    // C3: `sneaky_callee` returns a ptr_load from ptr_alloca on one branch and local box on other.
    const ptr_box = try tb.layouts.insertLayout(layout_mod.Layout.ptr(tb.box_u64));
    const sc_cond = try tb.newLocal(.u64);
    const sneaky = try tb.addProc(&.{sc_cond}, tb.box_u64);
    const sc_v = try tb.newLocal(.u64);
    const sc_b1 = try tb.newLocal(tb.box_u64);
    const sc_p = try tb.newLocal(ptr_box);
    const sc_hb = try tb.newLocal(tb.box_u64);
    const sc_zst = try tb.newLocal(.zst);
    const sc_loaded = try tb.newLocal(tb.box_u64);
    const sc_ret1 = try tb.addStmt(.{ .ret = .{ .value = sc_b1 } });
    const sc_box1 = try tb.addStmt(.{ .assign_low_level = .{
        .target = sc_b1,
        .op = .box_box,
        .rc_effect = try tb.rcRow(LIR.LowLevel.box_box.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{sc_v}),
        .next = sc_ret1,
    } });
    const sc_ret2 = try tb.addStmt(.{ .ret = .{ .value = sc_loaded } });
    const sc_load = try tb.addStmt(.{ .assign_low_level = .{
        .target = sc_loaded,
        .op = .ptr_load,
        .rc_effect = try tb.rcRow(LIR.LowLevel.ptr_load.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{sc_p}),
        .next = sc_ret2,
    } });
    const sc_store = try tb.addStmt(.{ .assign_low_level = .{
        .target = sc_zst,
        .op = .ptr_store,
        .rc_effect = try tb.rcRow(LIR.LowLevel.ptr_store.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{ sc_p, sc_hb }),
        .next = sc_load,
    } });
    const sc_box2 = try tb.addStmt(.{ .assign_low_level = .{
        .target = sc_hb,
        .op = .box_box,
        .rc_effect = try tb.rcRow(LIR.LowLevel.box_box.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{sc_v}),
        .next = sc_store,
    } });
    const sc_alloca = try tb.addStmt(.{ .assign_low_level = .{
        .target = sc_p,
        .op = .ptr_alloca,
        .rc_effect = try tb.rcRow(LIR.LowLevel.ptr_alloca.rcEffect()),
        .args = LIR.LocalSpan.empty(),
        .next = sc_box2,
    } });
    const sc_br = try tb.store.addCFSwitchBranches(&.{.{ .value = 0, .body = sc_box1 }});
    const sc_sw = try tb.addStmt(.{ .switch_stmt = .{ .cond = sc_cond, .branches = sc_br, .default_branch = sc_alloca } });
    const sc_lit = try tb.addStmt(.{ .assign_literal = .{ .target = sc_v, .value = TestBuilder.u64Lit(1), .next = sc_sw } });
    tb.store.setProcSpecBody(sneaky, sc_lit);

    // C4a: `consume` executes consuming `box_unbox` -> paramHeapTainted(0) == true.
    const co_b = try tb.newLocal(tb.box_u64);
    const consume = try tb.addProc(&.{co_b}, .u64);
    const co_u = try tb.newLocal(.u64);
    const co_ret = try tb.addStmt(.{ .ret = .{ .value = co_u } });
    const co_unbox = try tb.addStmt(.{ .assign_low_level = .{
        .target = co_u,
        .op = .box_unbox,
        .rc_effect = try tb.rcRow(LIR.LowLevel.box_unbox.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{co_b}),
        .next = co_ret,
    } });
    tb.store.setProcSpecBody(consume, co_unbox);

    // C4b: `extract` calls `list_get_unsafe` on `List(Box(u64))` -> pointer-carrying result -> tainted!
    const list_box_u64 = try tb.layouts.insertLayout(layout_mod.Layout.list(tb.box_u64));
    const ex_xs = try tb.newLocal(list_box_u64);
    const extract = try tb.addProc(&.{ex_xs}, tb.box_u64);
    const ex_z = try tb.newLocal(.u64);
    const ex_b = try tb.newLocal(tb.box_u64);
    const ex_ret = try tb.addStmt(.{ .ret = .{ .value = ex_b } });
    const ex_get = try tb.addStmt(.{ .assign_low_level = .{
        .target = ex_b,
        .op = .list_get_unsafe,
        .rc_effect = try tb.rcRow(LIR.LowLevel.list_get_unsafe.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{ ex_xs, ex_z }),
        .next = ex_ret,
    } });
    const ex_lit = try tb.addStmt(.{ .assign_literal = .{ .target = ex_z, .value = TestBuilder.u64Lit(0), .next = ex_get } });
    tb.store.setProcSpecBody(extract, ex_lit);

    // C5b: `cac_interior_leak` wraps returning `c` inside non-returning `outer` list.
    const cl_proc = try tb.addProc(&.{}, tb.box_u64);
    const cl_x = try tb.newLocal(.u64);
    const cl_c = try tb.newLocal(tb.box_u64);
    const cl_outer = try tb.newLocal(list_box_u64);
    const cl_len = try tb.newLocal(.u64);
    const cl_ret = try tb.addStmt(.{ .ret = .{ .value = cl_c } });
    const cl_s_len = try tb.addStmt(.{ .assign_low_level = .{
        .target = cl_len,
        .op = .list_len,
        .rc_effect = try tb.rcRow(LIR.LowLevel.list_len.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{cl_outer}),
        .next = cl_ret,
    } });
    const cl_s_outer = try tb.addStmt(.{ .assign_list = .{
        .target = cl_outer,
        .elems = try tb.store.addLocalSpan(&.{cl_c}),
        .next = cl_s_len,
    } });
    const cl_s_c = try tb.addStmt(.{ .assign_low_level = .{
        .target = cl_c,
        .op = .box_box,
        .rc_effect = try tb.rcRow(LIR.LowLevel.box_box.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{cl_x}),
        .next = cl_s_outer,
    } });
    const cl_s_lit = try tb.addStmt(.{ .assign_literal = .{ .target = cl_x, .value = TestBuilder.u64Lit(5), .next = cl_s_c } });
    tb.store.setProcSpecBody(cl_proc, cl_s_lit);

    // H1: `PendingDrive.always` forces caller's argument box to `.heap`.
    const ro_b = try tb.newLocal(tb.box_u64);
    const ro_callee = try tb.addProc(&.{ro_b}, .u64);
    const ro_u = try tb.newLocal(.u64);
    const ro_ret = try tb.addStmt(.{ .ret = .{ .value = ro_u } });
    const ro_unbox = try tb.addStmt(.{ .assign_low_level = .{
        .target = ro_u,
        .op = .box_unbox_borrowed,
        .rc_effect = try tb.rcRow(LIR.LowLevel.box_unbox_borrowed.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{ro_b}),
        .next = ro_ret,
    } });
    tb.store.setProcSpecBody(ro_callee, ro_unbox);

    const h1_caller = try tb.addProc(&.{}, .u64);
    const h1_x = try tb.newLocal(.u64);
    const h1_b = try tb.newLocal(tb.box_u64);
    const h1_res = try tb.newLocal(.u64);
    const h1_ret = try tb.addStmt(.{ .ret = .{ .value = h1_res } });
    const h1_extra = try tb.store.addStmtRow(LIR.CallExtra, .{ .drive = .always });
    const h1_call = try tb.addStmt(.{ .assign_call = .{
        .target = h1_res,
        .proc = ro_callee,
        .args = try tb.store.addLocalSpan(&.{h1_b}),
        .extra = h1_extra,
        .next = h1_ret,
    } });
    const h1_box = try tb.addStmt(.{ .assign_low_level = .{
        .target = h1_b,
        .op = .box_box,
        .rc_effect = try tb.rcRow(LIR.LowLevel.box_box.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{h1_x}),
        .next = h1_call,
    } });
    const h1_lit = try tb.addStmt(.{ .assign_literal = .{ .target = h1_x, .value = TestBuilder.u64Lit(2), .next = h1_box } });
    tb.store.setProcSpecBody(h1_caller, h1_lit);

    // M1: pure transitive wrapper `wrap_make` calling `make_pure` gets `.caller_arena`!
    const mp_x = try tb.newLocal(.u64);
    const make_pure = try tb.addProc(&.{mp_x}, tb.box_u64);
    const mp_b = try tb.newLocal(tb.box_u64);
    const mp_ret = try tb.addStmt(.{ .ret = .{ .value = mp_b } });
    const mp_box = try tb.addStmt(.{ .assign_low_level = .{
        .target = mp_b,
        .op = .box_box,
        .rc_effect = try tb.rcRow(LIR.LowLevel.box_box.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{mp_x}),
        .next = mp_ret,
    } });
    tb.store.setProcSpecBody(make_pure, mp_box);

    const wm_x = try tb.newLocal(.u64);
    const wrap_make = try tb.addProc(&.{wm_x}, tb.box_u64);
    const wm_b = try tb.newLocal(tb.box_u64);
    const wm_ret = try tb.addStmt(.{ .ret = .{ .value = wm_b } });
    const wm_call = try tb.addStmt(.{ .assign_call = .{
        .target = wm_b,
        .proc = make_pure,
        .args = try tb.store.addLocalSpan(&.{wm_x}),
        .next = wm_ret,
    } });
    tb.store.setProcSpecBody(wrap_make, wm_call);

    var plan = try analyze(std.testing.allocator, &tb.store, &tb.layouts);
    defer plan.deinit();
    try verifyPlan(std.testing.allocator, &tb.store, &tb.layouts, &plan);

    // C3 assertions:
    try std.testing.expect(!plan.summaryOf(sneaky).isCallerArenaCallee());
    try std.testing.expect(plan.summaryOf(sneaky).return_may_carry_non_param_heap);
    try std.testing.expectEqual(StorageDecision.heap, plan.allocSiteOf(sneaky, sc_box1).?.decision);

    // C4 assertions:
    try std.testing.expect(plan.summaryOf(consume).paramHeapTainted(0));
    try std.testing.expect(plan.summaryOf(extract).paramHeapTainted(0));

    // C5b assertions:
    try std.testing.expect(!plan.summaryOf(cl_proc).isCallerArenaCallee());
    try std.testing.expectEqual(StorageDecision.heap, plan.allocSiteOf(cl_proc, cl_s_c).?.decision);
    try std.testing.expectEqual(StorageDecision.heap, plan.allocSiteOf(cl_proc, cl_s_outer).?.decision);

    // H1 assertion:
    try std.testing.expectEqual(StorageDecision.heap, plan.allocSiteOf(h1_caller, h1_box).?.decision);

    // M1 assertion: explicit `.caller_arena` forwarding region!
    try std.testing.expect(plan.summaryOf(wrap_make).isCallerArenaCallee());
    try std.testing.expectEqual(ArenaRegion.caller_arena, plan.callerArenaCallOf(wrap_make, wm_call).?.region);
}

test "escape_arena re-audit C1: param joined with unpromoted caller-arena call is paramHeapTainted" {
    var tb = try TestBuilder.init(std.testing.allocator);
    defer tb.deinit();

    // `make_pure(x) -> Box(u64)`: isCallerArenaCallee() == true.
    const mp_x = try tb.newLocal(.u64);
    const make_pure = try tb.addProc(&.{mp_x}, tb.box_u64);
    const mp_b = try tb.newLocal(tb.box_u64);
    const mp_ret = try tb.addStmt(.{ .ret = .{ .value = mp_b } });
    const mp_box = try tb.addStmt(.{ .assign_low_level = .{
        .target = mp_b,
        .op = .box_box,
        .rc_effect = try tb.rcRow(LIR.LowLevel.box_box.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{mp_x}),
        .next = mp_ret,
    } });
    tb.store.setProcSpecBody(make_pure, mp_box);

    // `caller_param_join(cond, p0)` joins `c = make_pure(5)` with param `p0`.
    const cpj_cond = try tb.newLocal(.u64);
    const cpj_p0 = try tb.newLocal(tb.box_u64);
    const cpj = try tb.addProc(&.{ cpj_cond, cpj_p0 }, .u64);
    const cpj_x = try tb.newLocal(.u64);
    const cpj_c = try tb.newLocal(tb.box_u64);
    const cpj_m = try tb.newLocal(tb.box_u64);
    const cpj_u = try tb.newLocal(.u64);
    const jid: JoinPointId = @fromBackingInt(1);

    const s_ret = try tb.addStmt(.{ .ret = .{ .value = cpj_u } });
    const s_unbox = try tb.addStmt(.{ .assign_low_level = .{
        .target = cpj_u,
        .op = .box_unbox_borrowed,
        .rc_effect = try tb.rcRow(LIR.LowLevel.box_unbox_borrowed.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{cpj_m}),
        .next = s_ret,
    } });
    const s_jmp0 = try tb.addStmt(.{ .jump = .{ .target = jid } });
    const s_set0 = try tb.addStmt(.{ .set_local = .{ .target = cpj_m, .value = cpj_c, .mode = .initialize_join_param, .next = s_jmp0 } });
    const s_call = try tb.addStmt(.{ .assign_call = .{
        .target = cpj_c,
        .proc = make_pure,
        .args = try tb.store.addLocalSpan(&.{cpj_x}),
        .next = s_set0,
    } });
    const s_jmp1 = try tb.addStmt(.{ .jump = .{ .target = jid } });
    const s_set1 = try tb.addStmt(.{ .set_local = .{ .target = cpj_m, .value = cpj_p0, .mode = .initialize_join_param, .next = s_jmp1 } });
    const brs = try tb.store.addCFSwitchBranches(&.{.{ .value = 0, .body = s_call }});
    const s_sw = try tb.addStmt(.{ .switch_stmt = .{ .cond = cpj_cond, .branches = brs, .default_branch = s_set1 } });
    const s_lit = try tb.addStmt(.{ .assign_literal = .{ .target = cpj_x, .value = TestBuilder.u64Lit(5), .next = s_sw } });
    const s_join = try tb.addStmt(.{ .join = .{
        .id = jid,
        .params = try tb.store.addLocalSpan(&.{cpj_m}),
        .body = s_unbox,
        .remainder = s_lit,
    } });
    tb.store.setProcSpecBody(cpj, s_join);

    // `main()` passes a local box to `caller_param_join`: MUST stay `.heap`!
    const main_proc = try tb.addProc(&.{}, .u64);
    const m_cond = try tb.newLocal(.u64);
    const m_v = try tb.newLocal(.u64);
    const m_b = try tb.newLocal(tb.box_u64);
    const m_res = try tb.newLocal(.u64);
    const m_ret = try tb.addStmt(.{ .ret = .{ .value = m_res } });
    const m_call = try tb.addStmt(.{ .assign_call = .{
        .target = m_res,
        .proc = cpj,
        .args = try tb.store.addLocalSpan(&.{ m_cond, m_b }),
        .next = m_ret,
    } });
    const m_box = try tb.addStmt(.{ .assign_low_level = .{
        .target = m_b,
        .op = .box_box,
        .rc_effect = try tb.rcRow(LIR.LowLevel.box_box.rcEffect()),
        .args = try tb.store.addLocalSpan(&.{m_v}),
        .next = m_call,
    } });
    const m_lv = try tb.addStmt(.{ .assign_literal = .{ .target = m_v, .value = TestBuilder.u64Lit(99), .next = m_box } });
    const m_lc = try tb.addStmt(.{ .assign_literal = .{ .target = m_cond, .value = TestBuilder.u64Lit(1), .next = m_lv } });
    tb.store.setProcSpecBody(main_proc, m_lc);

    var plan = try analyze(std.testing.allocator, &tb.store, &tb.layouts);
    defer plan.deinit();
    try verifyPlan(std.testing.allocator, &tb.store, &tb.layouts, &plan);

    try std.testing.expect(plan.summaryOf(cpj).paramHeapTainted(1));
    try std.testing.expectEqual(StorageDecision.heap, plan.allocSiteOf(main_proc, m_box).?.decision);
}
