//! Exact post-RangeProve counted-loop auto-vectorization planner, structural
//! certifier, and 128-bit LIR SIMD rewriter (Stage 2A.2).
//!
//! Architecture:
//! - Zero heuristics, zero fallbacks, zero workarounds.
//! - Consumes explicit LIR control-flow (`join`/`jump`, `switch_stmt`),
//!   explicit bounds proven by kill-aware CFG dominator facts (`list_len`
//!   dominating loop entry without intervening redefinition), explicit
//!   contiguous stride-1 operations (`list_get_unsafe`, `list_set_in_place_unsafe`),
//!   and explicit arithmetic/overflow opcodes (`LowLevel`).
//! - Strictly preserves exact IEEE-754 floating-point semantics:
//!   floating-point horizontal reductions are categorically rejected, while
//!   pure lane-wise float maps (`f32x4`, `f64x2`) are planned cleanly for
//!   Stage 2B backend emission.
//! - Strictly preserves exact Roc signed/unsigned overflow trap semantics:
//!   signed checked addition reductions are categorically rejected because
//!   reassociation can mask an intermediate overflow trap, while unsigned
//!   checked addition reductions and elementwise checked maps are planned for
//!   Stage 2B guarded-store emission.
//! - Gates immediate 128-bit SIMD rewriting (`can_rewrite_now`) strictly to
//!   operations, lane widths, and ownership contracts verified across all
//!   current Roc backends (LLVM, Dev x86_64/AArch64, Wasm) and ARC + ArcCertify.
//! - Pairs analysis (`analyzeProc`) with a genuinely independent structural
//!   certifier (`verifyPlan`) that re-derives every loop invariant and field
//!   of `VectorLoopCandidate` directly from `LirStore` and `layout.Store`.

const std = @import("std");
const Allocator = std.mem.Allocator;
const base = @import("base");
const collections = @import("collections");
const layout_mod = @import("layout");
const core = @import("lir_core");
const BodyClone = @import("body_clone.zig");

const LIR = core.LIR;
const LirStore = core.LirStore;
const LowLevel = base.LowLevel;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;
const JoinPointId = LIR.JoinPointId;
const LirProcSpecId = LIR.LirProcSpecId;
const StmtOrigin = LIR.StmtOrigin;
const GuardedList = collections.GuardedList;

/// Supported scalar lane element kinds for 128-bit SIMD vectorization.
pub const ElemKind = enum(u8) {
    u8,
    i8,
    u16,
    i16,
    u32,
    i32,
    u64,
    i64,
    f32,
    f64,

    /// Number of lanes packed in a 128-bit SIMD vector register.
    pub fn lanes(self: ElemKind) u8 {
        return switch (self) {
            .u8, .i8 => 16,
            .u16, .i16 => 8,
            .u32, .i32, .f32 => 4,
            .u64, .i64, .f64 => 2,
        };
    }

    /// Byte width of one scalar element.
    pub fn elemBytes(self: ElemKind) u8 {
        return switch (self) {
            .u8, .i8 => 1,
            .u16, .i16 => 2,
            .u32, .i32, .f32 => 4,
            .u64, .i64, .f64 => 8,
        };
    }

    /// True if this element kind is an IEEE-754 floating-point lane type.
    pub fn isFloat(self: ElemKind) bool {
        return switch (self) {
            .f32, .f64 => true,
            .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64 => false,
        };
    }

    /// True if this element kind is a signed integer lane type.
    pub fn isSignedInt(self: ElemKind) bool {
        return switch (self) {
            .i8, .i16, .i32, .i64 => true,
            .u8, .u16, .u32, .u64, .f32, .f64 => false,
        };
    }

    /// True if this element kind is an unsigned integer lane type.
    pub fn isUnsignedInt(self: ElemKind) bool {
        return switch (self) {
            .u8, .u16, .u32, .u64 => true,
            .i8, .i16, .i32, .i64, .f32, .f64 => false,
        };
    }

    /// True if all current Roc backends (LLVM, Dev, Wasm) support `simd_load_16_unchecked`
    /// for lists of this element kind.
    ///
    /// Dev `LirCodeGen.generateSimdLoad` currently asserts `elem_size` in `{1, 2, 4}`;
    /// 8-byte integer and float vector loads are planned for Stage 2B.
    pub fn canEmitSimdLoadNow(self: ElemKind) bool {
        return switch (self) {
            .u8, .i8, .u16, .i16, .u32, .i32 => true,
            .u64, .i64, .f32, .f64 => false,
        };
    }

    /// True if all current Roc backends and ARC support `simd_store_16_unchecked`
    /// for lists of this element kind.
    ///
    /// `simd_store_16_unchecked` uses `.runtimeUniqueness(arg_1)` with a 1-byte
    /// `listClone` fallback in `dev_wrappers.zig`, so only 1-byte element lists
    /// (`u8`, `i8`) are sound until Stage 2B adds unconditional in-place
    /// `simd_store_16_in_place_unchecked`.
    pub fn canEmitSimdStoreNow(self: ElemKind) bool {
        return switch (self) {
            .u8, .i8 => true,
            .u16, .i16, .u32, .i32, .u64, .i64, .f32, .f64 => false,
        };
    }

    /// Corresponding scalar `layout.Idx`.
    pub fn toScalarLayoutIdx(self: ElemKind) layout_mod.Idx {
        return switch (self) {
            .u8 => .u8,
            .i8 => .i8,
            .u16 => .u16,
            .i16 => .i16,
            .u32 => .u32,
            .i32 => .i32,
            .u64 => .u64,
            .i64 => .i64,
            .f32 => .f32,
            .f64 => .f64,
        };
    }

    /// Corresponding existing 128-bit integer SIMD `layout.Idx`, or null for float
    /// vectors (which land in Stage 2B).
    pub fn toVectorLayoutIdx(self: ElemKind) ?layout_mod.Idx {
        return switch (self) {
            .u8 => .u8x16,
            .i8 => .i8x16,
            .u16 => .u16x8,
            .i16 => .i16x8,
            .u32 => .u32x4,
            .i32 => .i32x4,
            .u64 => .u64x2,
            .i64 => .i64x2,
            .f32, .f64 => null,
        };
    }

    /// Decode a scalar `layout.Idx` into an `ElemKind`, or null if unsupported.
    pub fn fromScalarLayout(layouts: *const layout_mod.Store, idx: layout_mod.Idx) ?ElemKind {
        const lay = layouts.getLayout(idx);
        if (lay.tag != .scalar) return null;
        const sc = lay.getScalar();
        return switch (sc.tag) {
            .int => switch (sc.getInt()) {
                .u8 => .u8,
                .i8 => .i8,
                .u16 => .u16,
                .i16 => .i16,
                .u32 => .u32,
                .i32 => .i32,
                .u64 => .u64,
                .i64 => .i64,
                .u128, .i128 => null,
            },
            .frac => switch (sc.getFrac()) {
                .f32 => .f32,
                .f64 => .f64,
                .dec => null,
            },
            .str, .opaque_ptr, .vector => null,
        };
    }

    /// Decode a `List(T)` layout into its element `ElemKind`, or null if not a supported list.
    pub fn fromListLayout(layouts: *const layout_mod.Store, idx: layout_mod.Idx) ?ElemKind {
        const lay = layouts.getLayout(idx);
        if (lay.tag != .list) return null;
        return fromScalarLayout(layouts, lay.getIdx());
    }
};

/// Associative and commutative integer reduction operator.
pub const ReductionOp = enum(u8) {
    add_wrap,
    bit_xor,
    bit_or,
    bit_and,

    /// Bit-pattern identity element for initializing the vector accumulator lanes.
    pub fn identityBits(self: ReductionOp, kind: ElemKind) i64 {
        return switch (self) {
            .add_wrap, .bit_xor, .bit_or => 0,
            .bit_and => switch (kind) {
                .u8 => @as(i64, @bitCast(@as(u64, 0xff))),
                .u16 => @as(i64, @bitCast(@as(u64, 0xffff))),
                .u32 => @as(i64, @bitCast(@as(u64, 0xffff_ffff))),
                .u64, .i8, .i16, .i32, .i64 => -1,
                .f32, .f64 => 0,
            },
        };
    }

    /// Corresponding 128-bit SIMD lane-wise op.
    pub fn toSimdOp(self: ReductionOp) LowLevel {
        return switch (self) {
            .add_wrap => .simd_add_wrap,
            .bit_xor => .simd_xor,
            .bit_or => .simd_or,
            .bit_and => .simd_and,
        };
    }

    /// Corresponding scalar op for horizontal lane folding.
    pub fn toScalarOp(self: ReductionOp) LowLevel {
        return switch (self) {
            .add_wrap => .num_int_add_wrap,
            .bit_xor => .num_bitwise_xor,
            .bit_or => .num_bitwise_or,
            .bit_and => .num_bitwise_and,
        };
    }
};

/// Overflow handling classification for a vectorizable loop body.
pub const OverflowMode = enum(u8) {
    /// All arithmetic in the body is wrapping, proven-no-overflow, bitwise, or float.
    none,
    /// Contains checked integer addition (`num_int_add_crash_on_overflow`); requires
    /// Stage 2B SIMD overflow check before storing or retiring.
    checked_add,
    /// Contains checked integer subtraction (`num_int_sub_crash_on_overflow`); requires
    /// Stage 2B SIMD overflow check before storing or retiring.
    checked_sub,
    /// Contains multiple checked overflow operations; requires Stage 2B guarded emission.
    checked_mixed,
};

/// High-level loop shape recognized by the planner.
pub const LoopKind = enum(u8) {
    /// Contiguous integer horizontal reduction (no stores).
    int_reduction,
    /// Contiguous integer elementwise map (one or more stores, with optional reductions).
    int_elemwise_map,
    /// Contiguous integer loop containing checked-overflow arithmetic (planned for Stage 2B).
    int_checked_guarded,
    /// Contiguous IEEE-754 float elementwise map (no float reductions; planned for Stage 2B).
    float_elemwise_map,
};

/// One contiguous stride-1 load inside a vectorizable loop body.
pub const LoadSite = struct {
    stmt: CFStmtId,
    target: LocalId,
    list_local: LocalId,
    elem_kind: ElemKind,
};

/// One contiguous stride-1 in-place destination store tracked by a join parameter.
pub const StoreSlot = struct {
    param_index: u32,
    param_local: LocalId,
    store_stmt: CFStmtId,
    value_local: LocalId,
    result_local: LocalId,
    elem_kind: ElemKind,
    same_index_inplace: bool,
};

/// One associative + commutative integer reduction accumulator tracked by a join parameter.
pub const ReductionSlot = struct {
    param_index: u32,
    param_local: LocalId,
    op: ReductionOp,
    elem_kind: ElemKind,
    update_stmt: CFStmtId,
    rhs_local: LocalId,
    result_local: LocalId,
};

/// One pure lane-wise operation inside the straight-line loop body.
pub const BodyOpKind = enum(u8) {
    load,
    store,
    unary,
    binary,
    reduction_update,
    copy_local,
    literal,
};

/// Record of one statement inside the vectorizable loop body in execution order.
pub const BodyOp = struct {
    stmt: CFStmtId,
    kind: BodyOpKind,
    op: ?LowLevel,
    target: LocalId,
    arg0: ?LocalId,
    arg1: ?LocalId,
    literal_value: ?LIR.LiteralValue,
};

/// Certified exact vectorization plan for one counted loop.
pub const VectorLoopCandidate = struct {
    proc: LirProcSpecId,
    join_stmt: CFStmtId,
    join_id: JoinPointId,
    cond_stmt: CFStmtId,
    header_switch: CFStmtId,
    true_is_branch: bool,
    iv_param_index: u32,
    iv_local: LocalId,
    limit_local: LocalId,
    start_local: LocalId,
    step_stmt: CFStmtId,
    step_result_local: LocalId,
    body_head: CFStmtId,
    exit_head: CFStmtId,
    backedge_jump: CFStmtId,
    entry_jump: CFStmtId,
    loop_kind: LoopKind,
    elem_kind: ElemKind,
    lanes: u8,
    overflow_mode: OverflowMode,
    proven_in_bounds: bool,
    can_rewrite_now: bool,
    loads: []LoadSite,
    stores: []StoreSlot,
    reductions: []ReductionSlot,
    body_ops: []BodyOp,
    param_inits: []LocalId,

    /// Free all owned slices on this candidate.
    pub fn deinit(self: *VectorLoopCandidate, allocator: Allocator) void {
        allocator.free(self.loads);
        allocator.free(self.stores);
        allocator.free(self.reductions);
        allocator.free(self.body_ops);
        allocator.free(self.param_inits);
    }
};

/// Complete vectorization plan for a procedure or program.
pub const Plan = struct {
    candidates: []VectorLoopCandidate,

    /// Release all memory owned by this plan.
    pub fn deinit(self: *Plan, allocator: Allocator) void {
        for (self.candidates) |*c| c.deinit(allocator);
        allocator.free(self.candidates);
    }
};

/// Explicit verification errors raised by the independent structural certifier `verifyPlan`.
pub const VerifyError = error{
    DuplicateCandidate,
    InvalidProcBody,
    InvalidJoinStmt,
    InvalidIvParam,
    InvalidConditionStmt,
    InvalidHeaderSwitch,
    NonSingleEntryOrBackedge,
    InvalidInductionStep,
    InvalidBodyStatement,
    NonContiguousAccess,
    AliasingOrHazardViolation,
    InvalidReductionOp,
    FloatReductionForbidden,
    SignedCheckedReductionForbidden,
    LiveOutBodyLocal,
    UnprovenBounds,
    ElemKindOrLaneMismatch,
    InvalidRewriteEligibility,
    PlanMetadataMismatch,
};

/// Analyze all procedures in `store` and return a certified vectorization `Plan`.
pub fn analyzeProgram(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
) Allocator.Error!Plan {
    var all: std.ArrayList(VectorLoopCandidate) = .empty;
    errdefer {
        for (all.items) |*c| c.deinit(allocator);
        all.deinit(allocator);
    }

    const proc_count = store.getProcSpecs().len;
    for (0..proc_count) |p_idx| {
        const proc_id: LirProcSpecId = @fromBackingInt(@intCast(p_idx));
        const proc_plan = try analyzeProc(allocator, store, layouts, proc_id);
        defer allocator.free(proc_plan.candidates);
        for (proc_plan.candidates) |cand| {
            try all.append(allocator, cand);
        }
    }

    return .{ .candidates = try all.toOwnedSlice(allocator) };
}

/// Analyze one procedure in `store` for exact post-RangeProve vectorizable counted loops.
pub fn analyzeProc(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    proc_id: LirProcSpecId,
) Allocator.Error!Plan {
    const spec = store.getProcSpec(proc_id);
    if (!procEligibleForVectorize(spec)) {
        return .{ .candidates = try allocator.alloc(VectorLoopCandidate, 0) };
    }
    const root = spec.body.get() orelse return .{ .candidates = try allocator.alloc(VectorLoopCandidate, 0) };

    var joins: std.ArrayList(CFStmtId) = .empty;
    defer joins.deinit(allocator);

    var join_body_map = std.AutoHashMap(u32, CFStmtId).init(allocator);
    defer join_body_map.deinit();

    var visited = std.AutoHashMap(u32, void).init(allocator);
    defer visited.deinit();

    var worklist: std.ArrayList(CFStmtId) = .empty;
    defer worklist.deinit(allocator);

    try worklist.append(allocator, root);
    while (worklist.pop()) |stmt_id| {
        const raw = @backingInt(stmt_id);
        if ((try visited.getOrPut(raw)).found_existing) continue;
        const stmt = store.getCFStmt(stmt_id);
        if (stmt == .join) {
            try joins.append(allocator, stmt_id);
            try join_body_map.put(@backingInt(stmt.join.id), stmt.join.body);
            try worklist.append(allocator, stmt.join.body);
        }
        const Ctx = struct {
            alloc: Allocator,
            wl: *std.ArrayList(CFStmtId),
            fn visit(ctx: @This(), succ: CFStmtId) Allocator.Error!void {
                try ctx.wl.append(ctx.alloc, succ);
            }
        };
        try BodyClone.forEachFlowSuccessor(store, stmt, Ctx{ .alloc = allocator, .wl = &worklist }, Ctx.visit);
    }

    if (joins.items.len == 0) {
        return .{ .candidates = try allocator.alloc(VectorLoopCandidate, 0) };
    }

    var jump_counts = std.AutoHashMap(u32, u32).init(allocator);
    defer jump_counts.deinit();
    var it = visited.keyIterator();
    while (it.next()) |raw_ptr| {
        const sid: CFStmtId = @fromBackingInt(raw_ptr.*);
        const s = store.getCFStmt(sid);
        if (s == .jump) {
            const gop = try jump_counts.getOrPut(@backingInt(s.jump.target));
            if (gop.found_existing) {
                gop.value_ptr.* += 1;
            } else {
                gop.value_ptr.* = 1;
            }
        }
    }

    var candidates: std.ArrayList(VectorLoopCandidate) = .empty;
    errdefer {
        for (candidates.items) |*c| c.deinit(allocator);
        candidates.deinit(allocator);
    }

    for (joins.items) |join_stmt| {
        if (try recognizeCountedLoop(allocator, store, layouts, proc_id, root, join_stmt, &jump_counts, &join_body_map)) |cand| {
            try candidates.append(allocator, cand);
        }
    }

    return .{ .candidates = try candidates.toOwnedSlice(allocator) };
}

fn procEligibleForVectorize(spec: LIR.LirProcSpec) bool {
    return spec.body != .none and
        spec.hosted.get() == null and
        !spec.external and
        spec.abi == .roc and
        !spec.is_static_initializer and
        spec.erased_reuse_arg == .none and
        spec.erased_capture_arg == .none and
        spec.dyn_result == .none;
}

const DomFacts = struct {
    len_of_list: std.AutoHashMap(u32, LocalId),
    alias_of: std.AutoHashMap(u32, LocalId),
    int_literals: std.AutoHashMap(u32, i64),

    fn init(allocator: Allocator) DomFacts {
        return .{
            .len_of_list = std.AutoHashMap(u32, LocalId).init(allocator),
            .alias_of = std.AutoHashMap(u32, LocalId).init(allocator),
            .int_literals = std.AutoHashMap(u32, i64).init(allocator),
        };
    }

    fn deinit(self: *DomFacts) void {
        self.len_of_list.deinit();
        self.alias_of.deinit();
        self.int_literals.deinit();
    }

    /// Kill every fact referencing `local` as either key or value (redefinition invalidation).
    fn killLocal(self: *DomFacts, allocator: Allocator, local: LocalId) Allocator.Error!void {
        const raw = @backingInt(local);
        _ = self.len_of_list.remove(raw);
        _ = self.alias_of.remove(raw);
        _ = self.int_literals.remove(raw);

        var dead_keys: std.ArrayList(u32) = .empty;
        defer dead_keys.deinit(allocator);

        {
            var it = self.len_of_list.iterator();
            while (it.next()) |e| {
                if (@backingInt(e.value_ptr.*) == raw) {
                    try dead_keys.append(allocator, e.key_ptr.*);
                }
            }
            for (dead_keys.items) |k| _ = self.len_of_list.remove(k);
        }

        dead_keys.clearRetainingCapacity();
        {
            var it = self.alias_of.iterator();
            while (it.next()) |e| {
                if (@backingInt(e.value_ptr.*) == raw) {
                    try dead_keys.append(allocator, e.key_ptr.*);
                }
            }
            for (dead_keys.items) |k| _ = self.alias_of.remove(k);
        }
    }

    fn resolveRoot(self: *const DomFacts, local: LocalId) LocalId {
        var cur = local;
        var steps: u32 = 0;
        while (steps < 32) : (steps += 1) {
            const next = self.alias_of.get(@backingInt(cur)) orelse break;
            if (@backingInt(next) == @backingInt(cur)) break;
            cur = next;
        }
        return cur;
    }

    fn provesLimitForList(self: *const DomFacts, limit_local: LocalId, list_local: LocalId) bool {
        const list_root = self.resolveRoot(list_local);
        var cur = limit_local;
        var steps: u32 = 0;
        while (steps < 32) : (steps += 1) {
            if (self.len_of_list.get(@backingInt(cur))) |measured_list| {
                if (@backingInt(self.resolveRoot(measured_list)) == @backingInt(list_root)) {
                    return true;
                }
            }
            const next = self.alias_of.get(@backingInt(cur)) orelse break;
            if (@backingInt(next) == @backingInt(cur)) break;
            cur = next;
        }
        return false;
    }
};

/// Exact kill-aware CFG dominator fact collector from `proc_root` to `target_stmt`.
///
/// Works across arbitrary structured control flow (including `switch_stmt`, e.g.,
/// `LoopAppendPromote`'s `list_owned_unique` guard, diamonds, and earlier loops):
/// 1. Builds the reachable pre-target CFG (stopping outgoing edges at `target_stmt`).
/// 2. Computes `can_reach_target` via backward BFS from `target_stmt`.
/// 3. For each fact-producing statement `d` with `can_reach_target[d]`:
///    - Proves strict dominance: `target_stmt` is unreachable from `proc_root` if `d` is removed.
///    - Proves no intervening kill: no statement reachable from `succs(d)` inside
///      `can_reach_target` (stopping at `target_stmt`) defines the fact's key or source local.
fn collectKillAwareDomFacts(
    allocator: Allocator,
    store: *const LirStore,
    proc_root: CFStmtId,
    target_stmt: CFStmtId,
    join_body_map: *const std.AutoHashMap(u32, CFStmtId),
    facts: *DomFacts,
) Allocator.Error!bool {
    var nodes: std.ArrayList(CFStmtId) = .empty;
    defer nodes.deinit(allocator);
    var id_to_idx = std.AutoHashMap(u32, usize).init(allocator);
    defer id_to_idx.deinit();

    var work: std.ArrayList(CFStmtId) = .empty;
    defer work.deinit(allocator);
    try work.append(allocator, proc_root);

    while (work.pop()) |sid| {
        const gop = try id_to_idx.getOrPut(@backingInt(sid));
        if (gop.found_existing) continue;
        gop.value_ptr.* = nodes.items.len;
        try nodes.append(allocator, sid);

        const stmt = store.getCFStmt(sid);
        if (stmt == .join) {
            try work.append(allocator, stmt.join.body);
        }
        if (stmt == .jump) {
            if (join_body_map.get(@backingInt(stmt.jump.target))) |jb| {
                try work.append(allocator, jb);
            }
        }
        const Ctx = struct {
            alloc: Allocator,
            wl: *std.ArrayList(CFStmtId),
            fn visit(ctx: @This(), succ: CFStmtId) Allocator.Error!void {
                try ctx.wl.append(ctx.alloc, succ);
            }
        };
        try BodyClone.forEachFlowSuccessor(store, stmt, Ctx{ .alloc = allocator, .wl = &work }, Ctx.visit);
    }

    const target_idx = id_to_idx.get(@backingInt(target_stmt)) orelse return false;
    const root_idx = id_to_idx.get(@backingInt(proc_root)) orelse return false;
    const n = nodes.items.len;

    const succs = try allocator.alloc(std.ArrayList(usize), n);
    defer {
        for (succs) |*s| s.deinit(allocator);
        allocator.free(succs);
    }
    const preds = try allocator.alloc(std.ArrayList(usize), n);
    defer {
        for (preds) |*p| p.deinit(allocator);
        allocator.free(preds);
    }
    for (0..n) |i| {
        succs[i] = .empty;
        preds[i] = .empty;
    }

    for (nodes.items, 0..) |sid, u| {
        const stmt = store.getCFStmt(sid);
        if (stmt == .jump) {
            if (join_body_map.get(@backingInt(stmt.jump.target))) |jb| {
                if (id_to_idx.get(@backingInt(jb))) |v| {
                    try succs[u].append(allocator, v);
                    try preds[v].append(allocator, u);
                }
            }
        }
        const EdgeCtx = struct {
            alloc: Allocator,
            u_idx: usize,
            map: *const std.AutoHashMap(u32, usize),
            s_arr: []std.ArrayList(usize),
            p_arr: []std.ArrayList(usize),
            fn visit(ctx: @This(), succ_sid: CFStmtId) Allocator.Error!void {
                if (ctx.map.get(@backingInt(succ_sid))) |v| {
                    try ctx.s_arr[ctx.u_idx].append(ctx.alloc, v);
                    try ctx.p_arr[v].append(ctx.alloc, ctx.u_idx);
                }
            }
        };
        try BodyClone.forEachFlowSuccessor(
            store,
            stmt,
            EdgeCtx{ .alloc = allocator, .u_idx = u, .map = &id_to_idx, .s_arr = succs, .p_arr = preds },
            EdgeCtx.visit,
        );
    }

    const can_reach_target = try allocator.alloc(bool, n);
    defer allocator.free(can_reach_target);
    const reaches_without_d = try allocator.alloc(bool, n);
    defer allocator.free(reaches_without_d);
    @memset(can_reach_target, false);
    {
        var q: std.ArrayList(usize) = .empty;
        defer q.deinit(allocator);
        can_reach_target[target_idx] = true;
        try q.append(allocator, target_idx);
        var head: usize = 0;
        while (head < q.items.len) : (head += 1) {
            const cur = q.items[head];
            for (preds[cur].items) |p| {
                if (!can_reach_target[p]) {
                    can_reach_target[p] = true;
                    try q.append(allocator, p);
                }
            }
        }
    }

    const bfs_vis = try allocator.alloc(bool, n);
    defer allocator.free(bfs_vis);
    var bfs_q: std.ArrayList(usize) = .empty;
    defer bfs_q.deinit(allocator);

    for (nodes.items, 0..) |sid, d_idx| {
        if (d_idx == target_idx or !can_reach_target[d_idx]) continue;

        const stmt = store.getCFStmt(sid);
        const FactKind = enum { none, list_len, alias, int_lit };
        var fkind: FactKind = .none;
        var fkey: LocalId = @fromBackingInt(0);
        var fval_local: ?LocalId = null;
        var fval_int: i64 = 0;

        switch (stmt) {
            .assign_low_level => |ll| {
                const args = store.getLocalSpan(ll.args);
                if (ll.op == .list_len and args.len == 1) {
                    fkind = .list_len;
                    fkey = ll.target;
                    fval_local = GuardedList.at(args, 0);
                }
            },
            .assign_literal => |lit| {
                if (lit.value == .i64_literal) {
                    fkind = .int_lit;
                    fkey = lit.target;
                    fval_int = lit.value.i64_literal.value;
                }
            },
            .assign_ref => |ar| {
                if (ar.op.kind == .local) {
                    fkind = .alias;
                    fkey = ar.target;
                    fval_local = ar.op.source;
                }
            },
            .set_local => |sl| {
                fkind = .alias;
                fkey = sl.target;
                fval_local = sl.value;
            },
            .init_uninitialized,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .store_struct,
            .store_tag,
            .debug,
            .expect,
            .expect_err,
            .dyn,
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
            => {},
        }
        if (fkind == .none) continue;

        // 1) Prove strict dominance: removing `d_idx` disconnects `root_idx` from `target_idx`.
        @memset(bfs_vis, false);
        bfs_q.clearRetainingCapacity();
        if (root_idx != d_idx) {
            bfs_vis[root_idx] = true;
            try bfs_q.append(allocator, root_idx);
        }
        var dom_broken = false;
        var qh: usize = 0;
        while (qh < bfs_q.items.len) : (qh += 1) {
            const u = bfs_q.items[qh];
            if (u == target_idx) {
                dom_broken = true;
                break;
            }
            for (succs[u].items) |v| {
                if (v == d_idx or bfs_vis[v]) continue;
                bfs_vis[v] = true;
                try bfs_q.append(allocator, v);
            }
        }
        if (dom_broken) continue;

        // 2) Prove no intervening kill on ANY `d_idx`-free path from `succs[d_idx]` to `target_idx`
        //    over the FULL CFG (including outer-loop backedges past `target_idx`).
        @memset(reaches_without_d, false);
        bfs_q.clearRetainingCapacity();
        reaches_without_d[target_idx] = true;
        try bfs_q.append(allocator, target_idx);
        qh = 0;
        while (qh < bfs_q.items.len) : (qh += 1) {
            const cur = bfs_q.items[qh];
            for (preds[cur].items) |p| {
                if (p == d_idx or reaches_without_d[p]) continue;
                reaches_without_d[p] = true;
                try bfs_q.append(allocator, p);
            }
        }

        @memset(bfs_vis, false);
        bfs_q.clearRetainingCapacity();
        for (succs[d_idx].items) |v| {
            if (v != d_idx and reaches_without_d[v] and !bfs_vis[v]) {
                bfs_vis[v] = true;
                try bfs_q.append(allocator, v);
            }
        }
        var killed = false;
        qh = 0;
        while (qh < bfs_q.items.len and !killed) : (qh += 1) {
            const u = bfs_q.items[qh];
            if (u != target_idx) {
                const KillCheck = struct {
                    key_raw: u32,
                    val_raw: ?u32,
                    hit: *bool,
                    fn note(ctx: @This(), def_local: LocalId) void {
                        const r = @backingInt(def_local);
                        if (r == ctx.key_raw) {
                            ctx.hit.* = true;
                        } else if (ctx.val_raw) |vr| {
                            if (r == vr) ctx.hit.* = true;
                        }
                    }
                };
                BodyClone.forEachStmtDef(
                    store,
                    store.getCFStmt(nodes.items[u]),
                    KillCheck{
                        .key_raw = @backingInt(fkey),
                        .val_raw = if (fval_local) |vl| @backingInt(vl) else null,
                        .hit = &killed,
                    },
                    KillCheck.note,
                );
                if (killed) break;
            }
            for (succs[u].items) |v| {
                if (v != d_idx and reaches_without_d[v] and !bfs_vis[v]) {
                    bfs_vis[v] = true;
                    try bfs_q.append(allocator, v);
                }
            }
        }
        if (killed) continue;

        switch (fkind) {
            .list_len => try facts.len_of_list.put(@backingInt(fkey), fval_local.?),
            .alias => try facts.alias_of.put(@backingInt(fkey), fval_local.?),
            .int_lit => try facts.int_literals.put(@backingInt(fkey), fval_int),
            .none => unreachable, // guarded by `if (fkind == .none) continue` above
        }
    }

    return true;
}

/// Returns true if any statement reachable from `exit_head` (without re-entering
/// `loop_join_stmt` on an enclosing outer loop backedge) reads a local in `body_defs`.
fn exitRegionReadsAny(
    allocator: Allocator,
    store: *const LirStore,
    exit_head: CFStmtId,
    loop_join_stmt: CFStmtId,
    join_body_map: *const std.AutoHashMap(u32, CFStmtId),
    body_defs: *const std.AutoHashMap(u32, void),
) Allocator.Error!bool {
    var visited = std.AutoHashMap(u32, void).init(allocator);
    defer visited.deinit();
    var stack: std.ArrayList(CFStmtId) = .empty;
    defer stack.deinit(allocator);

    try stack.append(allocator, exit_head);
    while (stack.pop()) |sid| {
        if (@backingInt(sid) == @backingInt(loop_join_stmt)) continue;
        if ((try visited.getOrPut(@backingInt(sid))).found_existing) continue;
        const stmt = store.getCFStmt(sid);

        var hit = false;
        const ReadCheck = struct {
            defs: *const std.AutoHashMap(u32, void),
            found: *bool,
            fn note(ctx: @This(), local: LocalId) void {
                if (ctx.defs.contains(@backingInt(local))) {
                    ctx.found.* = true;
                }
            }
        };
        BodyClone.forEachStmtRead(store, stmt, ReadCheck{ .defs = body_defs, .found = &hit }, ReadCheck.note);
        if (hit) return true;

        if (stmt == .join) {
            try stack.append(allocator, stmt.join.body);
        }
        if (stmt == .jump) {
            if (join_body_map.get(@backingInt(stmt.jump.target))) |jb| {
                try stack.append(allocator, jb);
            }
        }
        const SuccCtx = struct {
            alloc: Allocator,
            st: *std.ArrayList(CFStmtId),
            fn visit(ctx: @This(), succ: CFStmtId) Allocator.Error!void {
                try ctx.st.append(ctx.alloc, succ);
            }
        };
        try BodyClone.forEachFlowSuccessor(store, stmt, SuccCtx{ .alloc = allocator, .st = &stack }, SuccCtx.visit);
    }
    return false;
}

fn isSupportedStepOp(op: LowLevel) bool {
    return op == .num_int_add_proven_cannot_overflow or
        op == .num_int_add_wrap or
        op == .num_int_add_crash_on_overflow;
}

fn isPureVectorBinaryOp(op: LowLevel, elem_kind: ElemKind) bool {
    if (elem_kind.isFloat()) {
        return op == .num_float_add or op == .num_float_sub or op == .num_float_mul or op == .num_div_by;
    }
    return op == .num_int_add_wrap or
        op == .num_int_add_proven_cannot_overflow or
        op == .num_int_add_crash_on_overflow or
        op == .num_int_sub_wrap or
        op == .num_int_sub_proven_cannot_overflow or
        op == .num_int_sub_crash_on_overflow or
        op == .num_int_mul_wrap or
        op == .num_int_mul_proven_cannot_overflow or
        op == .num_bitwise_and or
        op == .num_bitwise_or or
        op == .num_bitwise_xor;
}

fn isPureVectorUnaryOp(op: LowLevel, elem_kind: ElemKind) bool {
    if (elem_kind.isFloat()) {
        return op == .num_sqrt;
    }
    return op == .num_bitwise_not or op == .num_negate or op == .num_abs;
}

fn classifyReductionOp(op: LowLevel, elem_kind: ElemKind) ?ReductionOp {
    // Strictly forbid floating-point horizontal reductions (M7: breaks IEEE-754).
    if (elem_kind.isFloat()) return null;
    if (op == .num_int_add_wrap or op == .num_int_add_proven_cannot_overflow) return .add_wrap;
    if (op == .num_bitwise_xor) return .bit_xor;
    if (op == .num_bitwise_or) return .bit_or;
    if (op == .num_bitwise_and) return .bit_and;
    return null;
}

/// Map a scalar integer binary op to a 128-bit SIMD op supported identically by
/// LLVM, Dev (x86_64/AArch64), and Wasm for `elem_kind`.
fn mapScalarBinaryToSimd(op: LowLevel, elem_kind: ElemKind) ?LowLevel {
    if (elem_kind.isFloat()) return null;
    if (op == .num_int_add_wrap or op == .num_int_add_proven_cannot_overflow) return .simd_add_wrap;
    if (op == .num_int_sub_wrap or op == .num_int_sub_proven_cannot_overflow) return .simd_sub_wrap;
    if (op == .num_int_mul_wrap or op == .num_int_mul_proven_cannot_overflow) {
        return switch (elem_kind) {
            .u16, .i16, .u32, .i32 => .simd_mul_wrap,
            .u8, .i8, .u64, .i64, .f32, .f64 => null,
        };
    }
    if (op == .num_bitwise_and) return .simd_and;
    if (op == .num_bitwise_or) return .simd_or;
    if (op == .num_bitwise_xor) return .simd_xor;
    return null;
}

/// Map a scalar integer unary op to a 128-bit SIMD op supported identically by
/// LLVM, Dev (x86_64/AArch64), and Wasm for `elem_kind`.
fn mapScalarUnaryToSimd(op: LowLevel, elem_kind: ElemKind) ?LowLevel {
    if (elem_kind.isFloat()) return null;
    if (op == .num_bitwise_not) return .simd_not;
    if (op == .num_negate) {
        return if (elem_kind.isSignedInt()) .simd_neg_wrap else null;
    }
    if (op == .num_abs) {
        return switch (elem_kind) {
            .i8, .i16, .i32 => .simd_abs_wrap,
            .u8, .u16, .u32, .u64, .i64, .f32, .f64 => null,
        };
    }
    return null;
}

fn recognizeCountedLoop(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    proc_id: LirProcSpecId,
    proc_root: CFStmtId,
    join_stmt: CFStmtId,
    jump_counts: *const std.AutoHashMap(u32, u32),
    join_body_map: *const std.AutoHashMap(u32, CFStmtId),
) Allocator.Error!?VectorLoopCandidate {
    const jstmt = store.getCFStmt(join_stmt);
    if (jstmt != .join) return null;
    const j = jstmt.join;

    const total_jumps = jump_counts.get(@backingInt(j.id)) orelse return null;
    if (total_jumps != 2) return null;

    const params_span = store.getLocalSpan(j.params);
    if (params_span.len == 0) return null;

    var param_set = std.AutoHashMap(u32, u32).init(allocator);
    defer param_set.deinit();
    for (0..params_span.len) |idx| {
        const p = GuardedList.at(params_span, idx);
        const gop = try param_set.getOrPut(@backingInt(p));
        if (gop.found_existing) return null;
        gop.value_ptr.* = @intCast(idx);
    }

    var dom = DomFacts.init(allocator);
    defer dom.deinit();
    if (!try collectKillAwareDomFacts(allocator, store, proc_root, join_stmt, join_body_map, &dom)) {
        return null;
    }

    var param_inits = try allocator.alloc(?LocalId, params_span.len);
    defer allocator.free(param_inits);
    @memset(param_inits, null);

    var captured_inits = std.AutoHashMap(u32, void).init(allocator);
    defer captured_inits.deinit();

    var entry_jump: ?CFStmtId = null;
    {
        var cur = j.remainder;
        var steps: u32 = 0;
        while (steps < 256) : (steps += 1) {
            const s = store.getCFStmt(cur);
            switch (s) {
                .set_local => |sl| {
                    // Only join parameter initialization is permitted in `j.remainder`.
                    const pidx = param_set.get(@backingInt(sl.target)) orelse return null;
                    if (param_inits[pidx] != null) return null;
                    // Forbid setting a param from another join param that may already have been written.
                    if (param_set.contains(@backingInt(sl.value))) return null;
                    param_inits[pidx] = sl.value;
                    try captured_inits.put(@backingInt(sl.value), {});
                    try dom.killLocal(allocator, sl.target);
                    try dom.alias_of.put(@backingInt(sl.target), sl.value);
                    cur = sl.next;
                },
                .assign_literal => |lit| {
                    if (param_set.contains(@backingInt(lit.target)) or captured_inits.contains(@backingInt(lit.target))) {
                        return null;
                    }
                    try dom.killLocal(allocator, lit.target);
                    if (lit.value == .i64_literal) {
                        try dom.int_literals.put(@backingInt(lit.target), lit.value.i64_literal.value);
                    }
                    cur = lit.next;
                },
                .assign_low_level => |ll| {
                    if (param_set.contains(@backingInt(ll.target)) or captured_inits.contains(@backingInt(ll.target))) {
                        return null;
                    }
                    const args = store.getLocalSpan(ll.args);
                    try dom.killLocal(allocator, ll.target);
                    if (ll.op == .list_len and args.len == 1) {
                        try dom.len_of_list.put(@backingInt(ll.target), GuardedList.at(args, 0));
                    }
                    cur = ll.next;
                },
                .assign_ref => |ar| {
                    if (param_set.contains(@backingInt(ar.target)) or captured_inits.contains(@backingInt(ar.target))) {
                        return null;
                    }
                    try dom.killLocal(allocator, ar.target);
                    if (ar.op.kind == .local) {
                        try dom.alias_of.put(@backingInt(ar.target), ar.op.source);
                    }
                    cur = ar.next;
                },
                .jump => |jp| {
                    if (@backingInt(jp.target) != @backingInt(j.id)) return null;
                    entry_jump = cur;
                    break;
                },
                .init_uninitialized,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_list,
                .assign_struct,
                .assign_tag,
                .store_struct,
                .store_tag,
                .debug,
                .expect,
                .expect_err,
                .dyn,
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
                .ret,
                .crash,
                => return null,
            }
        }
    }
    const entry_jump_id = entry_jump orelse return null;

    var concrete_inits_owned: ?[]LocalId = try allocator.alloc(LocalId, params_span.len);
    defer if (concrete_inits_owned) |slice| allocator.free(slice);
    const concrete_inits = concrete_inits_owned.?;
    for (param_inits, 0..) |maybe_init, idx| {
        concrete_inits[idx] = maybe_init orelse return null;
    }

    const cond_stmt = j.body;
    const cond_cf = store.getCFStmt(cond_stmt);
    if (cond_cf != .assign_low_level) return null;
    const cond_ll = cond_cf.assign_low_level;
    if (cond_ll.op != .num_is_lt) return null;
    const cond_args = store.getLocalSpan(cond_ll.args);
    if (cond_args.len != 2) return null;
    const iv_local = GuardedList.at(cond_args, 0);
    const limit_local = GuardedList.at(cond_args, 1);

    const iv_idx = param_set.get(@backingInt(iv_local)) orelse return null;
    if (param_set.contains(@backingInt(limit_local))) return null;
    if (ElemKind.fromScalarLayout(layouts, store.getLocal(iv_local).layout_idx) != .u64) return null;
    if (ElemKind.fromScalarLayout(layouts, store.getLocal(limit_local).layout_idx) != .u64) return null;
    if (ElemKind.fromScalarLayout(layouts, store.getLocal(concrete_inits[iv_idx]).layout_idx) != .u64) return null;

    const header_switch_id = cond_ll.next;
    const header_switch_cf = store.getCFStmt(header_switch_id);
    if (header_switch_cf != .switch_stmt) return null;
    const sw = header_switch_cf.switch_stmt;
    if (@backingInt(sw.cond) != @backingInt(cond_ll.target)) return null;
    const branches = store.getCFSwitchBranches(sw.branches);
    if (branches.len != 1) return null;
    const br0 = GuardedList.at(branches, 0);

    var true_is_branch = false;
    var body_head: CFStmtId = undefined;
    var exit_head: CFStmtId = undefined;
    if (br0.value == 1) {
        true_is_branch = true;
        body_head = br0.body;
        exit_head = sw.default_branch;
    } else if (br0.value == 0) {
        true_is_branch = false;
        body_head = sw.default_branch;
        exit_head = br0.body;
    } else {
        return null;
    }

    // Collect straight-line body statements in execution order up to backedge jump.
    var body_stmts: std.ArrayList(CFStmtId) = .empty;
    defer body_stmts.deinit(allocator);

    var param_next = try allocator.alloc(?LocalId, params_span.len);
    defer allocator.free(param_next);
    @memset(param_next, null);

    var param_set_pos = try allocator.alloc(?usize, params_span.len);
    defer allocator.free(param_set_pos);
    @memset(param_set_pos, null);

    var all_body_defs = std.AutoHashMap(u32, usize).init(allocator);
    defer all_body_defs.deinit();

    var body_literals = std.AutoHashMap(u32, i64).init(allocator);
    defer body_literals.deinit();

    var init_set = std.AutoHashMap(u32, void).init(allocator);
    defer init_set.deinit();
    for (concrete_inits) |ci| {
        try init_set.put(@backingInt(ci), {});
    }

    var backedge_jump: ?CFStmtId = null;
    {
        var cur = body_head;
        var steps: u32 = 0;
        while (steps < 512) : (steps += 1) {
            const s = store.getCFStmt(cur);
            const pos = body_stmts.items.len;
            switch (s) {
                .assign_low_level => |ll| {
                    if (param_set.contains(@backingInt(ll.target)) or
                        @backingInt(ll.target) == @backingInt(limit_local) or
                        init_set.contains(@backingInt(ll.target)))
                    {
                        return null;
                    }
                    if ((try all_body_defs.getOrPut(@backingInt(ll.target))).found_existing) {
                        return null;
                    }
                    all_body_defs.putAssumeCapacity(@backingInt(ll.target), pos);
                    try body_stmts.append(allocator, cur);
                    cur = ll.next;
                },
                .assign_literal => |lit| {
                    if (param_set.contains(@backingInt(lit.target)) or
                        @backingInt(lit.target) == @backingInt(limit_local) or
                        init_set.contains(@backingInt(lit.target)))
                    {
                        return null;
                    }
                    if ((try all_body_defs.getOrPut(@backingInt(lit.target))).found_existing) {
                        return null;
                    }
                    all_body_defs.putAssumeCapacity(@backingInt(lit.target), pos);
                    if (lit.value == .i64_literal) {
                        try body_literals.put(@backingInt(lit.target), lit.value.i64_literal.value);
                    }
                    try body_stmts.append(allocator, cur);
                    cur = lit.next;
                },
                .assign_ref => |ar| {
                    if (ar.op.kind != .local) return null;
                    if (param_set.contains(@backingInt(ar.target)) or
                        @backingInt(ar.target) == @backingInt(limit_local) or
                        init_set.contains(@backingInt(ar.target)))
                    {
                        return null;
                    }
                    if ((try all_body_defs.getOrPut(@backingInt(ar.target))).found_existing) {
                        return null;
                    }
                    all_body_defs.putAssumeCapacity(@backingInt(ar.target), pos);
                    try body_stmts.append(allocator, cur);
                    cur = ar.next;
                },
                .set_local => |sl| {
                    const pidx = param_set.get(@backingInt(sl.target)) orelse return null;
                    if (param_next[pidx] != null) return null;
                    param_next[pidx] = sl.value;
                    param_set_pos[pidx] = pos;
                    try body_stmts.append(allocator, cur);
                    cur = sl.next;
                },
                .jump => |jp| {
                    if (@backingInt(jp.target) != @backingInt(j.id)) return null;
                    backedge_jump = cur;
                    break;
                },
                .init_uninitialized,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_list,
                .assign_struct,
                .assign_tag,
                .store_struct,
                .store_tag,
                .debug,
                .expect,
                .expect_err,
                .dyn,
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
                .ret,
                .crash,
                => return null,
            }
        }
    }
    const backedge_jump_id = backedge_jump orelse return null;

    for (param_next) |maybe_next| {
        if (maybe_next == null) return null;
    }
    const step_result_local = param_next[iv_idx].?;
    if (ElemKind.fromScalarLayout(layouts, store.getLocal(step_result_local).layout_idx) != .u64) {
        return null;
    }

    // Identify the unique induction step `step_result_local = iv_local + 1`.
    var step_stmt_id: ?CFStmtId = null;
    var step_stmt_pos: usize = 0;
    var step_one_local: ?LocalId = null;
    for (body_stmts.items, 0..) |sid, pos| {
        const s = store.getCFStmt(sid);
        if (s != .assign_low_level) continue;
        const ll = s.assign_low_level;
        if (@backingInt(ll.target) != @backingInt(step_result_local)) continue;
        if (!isSupportedStepOp(ll.op)) return null;
        const args = store.getLocalSpan(ll.args);
        if (args.len != 2) return null;
        const a0 = GuardedList.at(args, 0);
        const a1 = GuardedList.at(args, 1);
        const a0_is_iv = @backingInt(a0) == @backingInt(iv_local);
        const a1_is_iv = @backingInt(a1) == @backingInt(iv_local);
        const one_candidate = if (a0_is_iv and !a1_is_iv)
            a1
        else if (a1_is_iv and !a0_is_iv)
            a0
        else
            return null;

        // `one_candidate` must be literal `1`, defined strictly before `step_stmt` if in body,
        // or from an unkilled dominating literal if defined outside the loop.
        const lit_v = if (all_body_defs.get(@backingInt(one_candidate))) |def_pos| blk: {
            if (def_pos >= pos) return null;
            break :blk body_literals.get(@backingInt(one_candidate)) orelse return null;
        } else dom.int_literals.get(@backingInt(one_candidate)) orelse return null;

        if (lit_v != 1) return null;
        step_stmt_id = sid;
        step_stmt_pos = pos;
        step_one_local = one_candidate;
        break;
    }
    const valid_step_stmt = step_stmt_id orelse return null;

    // Check whether `step_one_local` (if defined inside the body) is read by any
    // statement other than `valid_step_stmt`. Only omit it from `body_ops` if unused elsewhere.
    var skip_step_one = false;
    if (step_one_local) |one_l| {
        if (all_body_defs.contains(@backingInt(one_l))) {
            var other_use = false;
            for (body_stmts.items) |sid| {
                if (@backingInt(sid) == @backingInt(valid_step_stmt)) continue;
                const s = store.getCFStmt(sid);
                const UseCtx = struct {
                    needle: u32,
                    hit: *bool,
                    fn note(ctx: @This(), local: LocalId) void {
                        if (@backingInt(local) == ctx.needle) ctx.hit.* = true;
                    }
                };
                BodyClone.forEachStmtRead(store, s, UseCtx{ .needle = @backingInt(one_l), .hit = &other_use }, UseCtx.note);
                if (other_use) break;
            }
            skip_step_one = !other_use;
        }
    }

    // Strict execution-order def-before-use and no-clobber-before-read verification.
    {
        var defined_so_far = std.AutoHashMap(u32, void).init(allocator);
        defer defined_so_far.deinit();
        const param_clobbered = try allocator.alloc(bool, params_span.len);
        defer allocator.free(param_clobbered);
        @memset(param_clobbered, false);

        for (body_stmts.items, 0..) |sid, pos| {
            const s = store.getCFStmt(sid);
            var order_bad = false;
            const OrderCtx = struct {
                defs_all: *const std.AutoHashMap(u32, usize),
                defs_now: *const std.AutoHashMap(u32, void),
                pset: *const std.AutoHashMap(u32, u32),
                clobbered: []const bool,
                step_res_raw: u32,
                is_set_local: bool,
                bad: *bool,
                fn note(ctx: @This(), local: LocalId) void {
                    const r = @backingInt(local);
                    if (ctx.pset.get(r)) |pidx| {
                        if (ctx.clobbered[pidx]) ctx.bad.* = true;
                    }
                    if (ctx.defs_all.contains(r) and !ctx.defs_now.contains(r)) {
                        ctx.bad.* = true;
                    }
                    if (!ctx.is_set_local and r == ctx.step_res_raw) {
                        ctx.bad.* = true;
                    }
                }
            };
            BodyClone.forEachStmtRead(
                store,
                s,
                OrderCtx{
                    .defs_all = &all_body_defs,
                    .defs_now = &defined_so_far,
                    .pset = &param_set,
                    .clobbered = param_clobbered,
                    .step_res_raw = @backingInt(step_result_local),
                    .is_set_local = (s == .set_local),
                    .bad = &order_bad,
                },
                OrderCtx.note,
            );
            if (order_bad) return null;

            switch (s) {
                .assign_low_level => |ll| try defined_so_far.put(@backingInt(ll.target), {}),
                .assign_literal => |lit| try defined_so_far.put(@backingInt(lit.target), {}),
                .assign_ref => |ar| try defined_so_far.put(@backingInt(ar.target), {}),
                .set_local => |sl| {
                    const pidx = param_set.get(@backingInt(sl.target)).?;
                    param_clobbered[pidx] = true;
                    // Forbid setting a join param directly to another join param.
                    if (param_set.contains(@backingInt(sl.value))) return null;
                },
                .init_uninitialized,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_list,
                .assign_struct,
                .assign_tag,
                .store_struct,
                .store_tag,
                .debug,
                .expect,
                .expect_err,
                .dyn,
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
                => return null,
            }
            _ = pos;
        }
        // `step_stmt` must happen strictly before backedge `set_local iv`.
        if (step_stmt_pos >= param_set_pos[iv_idx].?) return null;
    }

    // Reject if ANY body-defined local (including `step_result_local` and `step_one_local`)
    // is live-out and read anywhere reachable from `exit_head` (P0-5).
    {
        var body_def_keys = std.AutoHashMap(u32, void).init(allocator);
        defer body_def_keys.deinit();
        var dit = all_body_defs.keyIterator();
        while (dit.next()) |kp| try body_def_keys.put(kp.*, {});
        if (try exitRegionReadsAny(allocator, store, exit_head, join_stmt, join_body_map, &body_def_keys)) {
            return null;
        }
    }

    var uniform_elem: ?ElemKind = null;
    var overflow_mode: OverflowMode = .none;

    var loads: std.ArrayList(LoadSite) = .empty;
    defer loads.deinit(allocator);
    var stores: std.ArrayList(StoreSlot) = .empty;
    defer stores.deinit(allocator);
    var reductions: std.ArrayList(ReductionSlot) = .empty;
    defer reductions.deinit(allocator);
    var body_ops: std.ArrayList(BodyOp) = .empty;
    defer body_ops.deinit(allocator);

    var param_handled = try allocator.alloc(bool, params_span.len);
    defer allocator.free(param_handled);
    @memset(param_handled, false);
    param_handled[iv_idx] = true;

    var acc_param_set = std.AutoHashMap(u32, u32).init(allocator);
    defer acc_param_set.deinit();
    var dst_param_set = std.AutoHashMap(u32, u32).init(allocator);
    defer dst_param_set.deinit();

    for (0..params_span.len) |idx| {
        if (idx == iv_idx) continue;
        const p = GuardedList.at(params_span, idx);
        const p_lay = store.getLocal(p).layout_idx;
        if (ElemKind.fromListLayout(layouts, p_lay) != null) {
            try dst_param_set.put(@backingInt(p), @intCast(idx));
        } else if (ElemKind.fromScalarLayout(layouts, p_lay) != null) {
            try acc_param_set.put(@backingInt(p), @intCast(idx));
        } else {
            return null;
        }
    }

    var dst_written = std.AutoHashMap(u32, void).init(allocator);
    defer dst_written.deinit();
    var dst_read_before_write = std.AutoHashMap(u32, void).init(allocator);
    defer dst_read_before_write.deinit();
    var acc_use_count = std.AutoHashMap(u32, u32).init(allocator);
    defer acc_use_count.deinit();

    for (body_stmts.items) |sid| {
        if (@backingInt(sid) == @backingInt(valid_step_stmt)) continue;
        const s = store.getCFStmt(sid);
        switch (s) {
            .set_local => continue,
            .assign_literal => |lit| {
                if (skip_step_one) {
                    if (step_one_local) |one_l| {
                        if (@backingInt(lit.target) == @backingInt(one_l)) continue;
                    }
                }
                const target_ek = ElemKind.fromScalarLayout(layouts, store.getLocal(lit.target).layout_idx) orelse return null;
                if (uniform_elem) |ue| {
                    if (ue != target_ek) return null;
                } else {
                    uniform_elem = target_ek;
                }
                try body_ops.append(allocator, .{
                    .stmt = sid,
                    .kind = .literal,
                    .op = null,
                    .target = lit.target,
                    .arg0 = null,
                    .arg1 = null,
                    .literal_value = lit.value,
                });
            },
            .assign_ref => |ar| {
                const src = ar.op.source;
                if (acc_param_set.contains(@backingInt(src)) or dst_param_set.contains(@backingInt(src)) or
                    @backingInt(src) == @backingInt(iv_local))
                {
                    return null;
                }
                const target_ek = ElemKind.fromScalarLayout(layouts, store.getLocal(ar.target).layout_idx) orelse return null;
                const src_ek = ElemKind.fromScalarLayout(layouts, store.getLocal(src).layout_idx) orelse return null;
                if (target_ek != src_ek) return null;
                if (uniform_elem) |ue| {
                    if (ue != target_ek) return null;
                } else {
                    uniform_elem = target_ek;
                }
                try body_ops.append(allocator, .{
                    .stmt = sid,
                    .kind = .copy_local,
                    .op = null,
                    .target = ar.target,
                    .arg0 = src,
                    .arg1 = null,
                    .literal_value = null,
                });
            },
            .assign_low_level => |ll| {
                const args = store.getLocalSpan(ll.args);
                if (ll.op == .list_get_unsafe) {
                    if (args.len != 2) return null;
                    const list_local = GuardedList.at(args, 0);
                    const idx_local = GuardedList.at(args, 1);
                    if (@backingInt(idx_local) != @backingInt(iv_local)) return null;
                    if (dst_written.contains(@backingInt(list_local))) return null;
                    if (all_body_defs.contains(@backingInt(list_local))) return null;
                    if (dst_param_set.contains(@backingInt(list_local))) {
                        try dst_read_before_write.put(@backingInt(list_local), {});
                    }
                    const list_ek = ElemKind.fromListLayout(layouts, store.getLocal(list_local).layout_idx) orelse return null;
                    const target_ek = ElemKind.fromScalarLayout(layouts, store.getLocal(ll.target).layout_idx) orelse return null;
                    if (list_ek != target_ek) return null;
                    if (uniform_elem) |ue| {
                        if (ue != list_ek) return null;
                    } else {
                        uniform_elem = list_ek;
                    }
                    try loads.append(allocator, .{
                        .stmt = sid,
                        .target = ll.target,
                        .list_local = list_local,
                        .elem_kind = list_ek,
                    });
                    try body_ops.append(allocator, .{
                        .stmt = sid,
                        .kind = .load,
                        .op = .list_get_unsafe,
                        .target = ll.target,
                        .arg0 = list_local,
                        .arg1 = idx_local,
                        .literal_value = null,
                    });
                } else if (ll.op == .list_set_in_place_unsafe) {
                    if (args.len != 3) return null;
                    const dst_local = GuardedList.at(args, 0);
                    const idx_local = GuardedList.at(args, 1);
                    const val_local = GuardedList.at(args, 2);
                    if (@backingInt(idx_local) != @backingInt(iv_local)) return null;
                    if (acc_param_set.contains(@backingInt(val_local)) or
                        dst_param_set.contains(@backingInt(val_local)) or
                        @backingInt(val_local) == @backingInt(iv_local))
                    {
                        return null;
                    }
                    const pidx = dst_param_set.get(@backingInt(dst_local)) orelse return null;
                    if (param_handled[pidx] or @backingInt(param_next[pidx].?) != @backingInt(ll.target)) {
                        return null;
                    }
                    const dst_ek = ElemKind.fromListLayout(layouts, store.getLocal(dst_local).layout_idx) orelse return null;
                    const val_ek = ElemKind.fromScalarLayout(layouts, store.getLocal(val_local).layout_idx) orelse return null;
                    if (dst_ek != val_ek) return null;
                    if (uniform_elem) |ue| {
                        if (ue != dst_ek) return null;
                    } else {
                        uniform_elem = dst_ek;
                    }
                    param_handled[pidx] = true;
                    try dst_written.put(@backingInt(dst_local), {});
                    try stores.append(allocator, .{
                        .param_index = pidx,
                        .param_local = dst_local,
                        .store_stmt = sid,
                        .value_local = val_local,
                        .result_local = ll.target,
                        .elem_kind = dst_ek,
                        .same_index_inplace = dst_read_before_write.contains(@backingInt(dst_local)),
                    });
                    try body_ops.append(allocator, .{
                        .stmt = sid,
                        .kind = .store,
                        .op = .list_set_in_place_unsafe,
                        .target = ll.target,
                        .arg0 = dst_local,
                        .arg1 = val_local,
                        .literal_value = null,
                    });
                } else if (args.len == 2) {
                    const a0 = GuardedList.at(args, 0);
                    const a1 = GuardedList.at(args, 1);
                    const target_ek = ElemKind.fromScalarLayout(layouts, store.getLocal(ll.target).layout_idx) orelse return null;
                    const a0_ek = ElemKind.fromScalarLayout(layouts, store.getLocal(a0).layout_idx) orelse return null;
                    const a1_ek = ElemKind.fromScalarLayout(layouts, store.getLocal(a1).layout_idx) orelse return null;
                    if (target_ek != a0_ek or target_ek != a1_ek) return null;
                    if (uniform_elem) |ue| {
                        if (ue != target_ek) return null;
                    } else {
                        uniform_elem = target_ek;
                    }
                    if (@backingInt(a0) == @backingInt(iv_local) or @backingInt(a1) == @backingInt(iv_local)) {
                        return null;
                    }
                    const a0_acc = acc_param_set.get(@backingInt(a0));
                    const a1_acc = acc_param_set.get(@backingInt(a1));
                    if (a0_acc != null and a1_acc != null) return null;
                    if (a0_acc != null or a1_acc != null) {
                        const pidx = a0_acc orelse a1_acc.?;
                        const acc_local = if (a0_acc != null) a0 else a1;
                        const rhs_local = if (a0_acc != null) a1 else a0;
                        const gop = try acc_use_count.getOrPut(@backingInt(acc_local));
                        if (gop.found_existing) return null;
                        gop.value_ptr.* = 1;

                        if (@backingInt(param_next[pidx].?) != @backingInt(ll.target) or param_handled[pidx]) {
                            return null;
                        }
                        // Checked addition reduction is sound ONLY for unsigned integers (M10: signed
                        // checked addition reassociation can silently miss an intermediate trap).
                        const maybe_red: ?ReductionOp = if (ll.op == .num_int_add_crash_on_overflow and target_ek.isUnsignedInt()) blk: {
                            overflow_mode = mergeOverflowMode(overflow_mode, .checked_add);
                            break :blk .add_wrap;
                        } else classifyReductionOp(ll.op, target_ek);

                        const red_op = maybe_red orelse return null;
                        param_handled[pidx] = true;
                        try reductions.append(allocator, .{
                            .param_index = pidx,
                            .param_local = acc_local,
                            .op = red_op,
                            .elem_kind = target_ek,
                            .update_stmt = sid,
                            .rhs_local = rhs_local,
                            .result_local = ll.target,
                        });
                        try body_ops.append(allocator, .{
                            .stmt = sid,
                            .kind = .reduction_update,
                            .op = ll.op,
                            .target = ll.target,
                            .arg0 = acc_local,
                            .arg1 = rhs_local,
                            .literal_value = null,
                        });
                    } else {
                        if (!isPureVectorBinaryOp(ll.op, target_ek)) return null;
                        if (ll.op == .num_int_add_crash_on_overflow) {
                            overflow_mode = mergeOverflowMode(overflow_mode, .checked_add);
                        } else if (ll.op == .num_int_sub_crash_on_overflow) {
                            overflow_mode = mergeOverflowMode(overflow_mode, .checked_sub);
                        }
                        try body_ops.append(allocator, .{
                            .stmt = sid,
                            .kind = .binary,
                            .op = ll.op,
                            .target = ll.target,
                            .arg0 = a0,
                            .arg1 = a1,
                            .literal_value = null,
                        });
                    }
                } else if (args.len == 1) {
                    const a0 = GuardedList.at(args, 0);
                    if (acc_param_set.contains(@backingInt(a0)) or @backingInt(a0) == @backingInt(iv_local)) {
                        return null;
                    }
                    const target_ek = ElemKind.fromScalarLayout(layouts, store.getLocal(ll.target).layout_idx) orelse return null;
                    const a0_ek = ElemKind.fromScalarLayout(layouts, store.getLocal(a0).layout_idx) orelse return null;
                    if (target_ek != a0_ek) return null;
                    if (uniform_elem) |ue| {
                        if (ue != target_ek) return null;
                    } else {
                        uniform_elem = target_ek;
                    }
                    if (!isPureVectorUnaryOp(ll.op, target_ek)) return null;
                    try body_ops.append(allocator, .{
                        .stmt = sid,
                        .kind = .unary,
                        .op = ll.op,
                        .target = ll.target,
                        .arg0 = a0,
                        .arg1 = null,
                        .literal_value = null,
                    });
                } else {
                    return null;
                }
            },
            .init_uninitialized,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .store_struct,
            .store_tag,
            .debug,
            .expect,
            .expect_err,
            .dyn,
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
            => return null,
        }
    }

    for (param_handled) |ok| {
        if (!ok) return null;
    }
    const ek = uniform_elem orelse return null;
    if ((loads.items.len == 0 and stores.items.len == 0) or
        (stores.items.len == 0 and reductions.items.len == 0))
    {
        return null;
    }

    // Non-aliasing checks between destination lists and load/other-store lists.
    for (stores.items) |st_slot| {
        const dst_root = dom.resolveRoot(st_slot.param_local);
        for (loads.items) |ld| {
            if (@backingInt(ld.list_local) == @backingInt(st_slot.param_local)) continue;
            if (@backingInt(dom.resolveRoot(ld.list_local)) == @backingInt(dst_root)) {
                return null;
            }
        }
        for (stores.items) |other_st| {
            if (other_st.param_index == st_slot.param_index) continue;
            if (@backingInt(dom.resolveRoot(other_st.param_local)) == @backingInt(dst_root)) {
                return null;
            }
        }
    }

    // No body op may consume a reduction's updated result local.
    for (reductions.items) |red| {
        for (body_ops.items) |op| {
            if (op.arg0) |a| {
                if (@backingInt(a) == @backingInt(red.result_local)) return null;
            }
            if (op.arg1) |a| {
                if (@backingInt(a) == @backingInt(red.result_local)) return null;
            }
        }
    }

    // Prove bounds for every load list and every store list directly through
    // kill-aware dominator facts (respecting `dom.killLocal` on `j.remainder`).
    var proven_in_bounds = true;
    for (loads.items) |ld| {
        if (!dom.provesLimitForList(limit_local, ld.list_local)) {
            proven_in_bounds = false;
            break;
        }
    }
    if (proven_in_bounds) {
        for (stores.items) |st_slot| {
            if (!dom.provesLimitForList(limit_local, st_slot.param_local)) {
                proven_in_bounds = false;
                break;
            }
        }
    }
    if (!proven_in_bounds) return null;

    const loop_kind: LoopKind = if (ek.isFloat())
        .float_elemwise_map
    else if (overflow_mode != .none)
        .int_checked_guarded
    else if (stores.items.len > 0)
        .int_elemwise_map
    else
        .int_reduction;

    var can_rewrite_now = (loop_kind == .int_reduction or loop_kind == .int_elemwise_map) and
        ek.toVectorLayoutIdx() != null;
    if (can_rewrite_now and loads.items.len > 0 and !ek.canEmitSimdLoadNow()) {
        can_rewrite_now = false;
    }
    if (can_rewrite_now and stores.items.len > 0 and !ek.canEmitSimdStoreNow()) {
        can_rewrite_now = false;
    }
    if (can_rewrite_now) {
        for (body_ops.items) |op| {
            switch (op.kind) {
                .binary => {
                    if (mapScalarBinaryToSimd(op.op.?, ek) == null) can_rewrite_now = false;
                },
                .unary => {
                    if (mapScalarUnaryToSimd(op.op.?, ek) == null) can_rewrite_now = false;
                },
                .load, .store, .reduction_update, .copy_local, .literal => {},
            }
        }
    }

    const owned_loads = try loads.toOwnedSlice(allocator);
    errdefer allocator.free(owned_loads);
    const owned_stores = try stores.toOwnedSlice(allocator);
    errdefer allocator.free(owned_stores);
    const owned_reductions = try reductions.toOwnedSlice(allocator);
    errdefer allocator.free(owned_reductions);
    const owned_body_ops = try body_ops.toOwnedSlice(allocator);
    errdefer allocator.free(owned_body_ops);

    const owned_inits = concrete_inits_owned.?;
    concrete_inits_owned = null;

    return .{
        .proc = proc_id,
        .join_stmt = join_stmt,
        .join_id = j.id,
        .cond_stmt = cond_stmt,
        .header_switch = header_switch_id,
        .true_is_branch = true_is_branch,
        .iv_param_index = iv_idx,
        .iv_local = iv_local,
        .limit_local = limit_local,
        .start_local = owned_inits[iv_idx],
        .step_stmt = valid_step_stmt,
        .step_result_local = step_result_local,
        .body_head = body_head,
        .exit_head = exit_head,
        .backedge_jump = backedge_jump_id,
        .entry_jump = entry_jump_id,
        .loop_kind = loop_kind,
        .elem_kind = ek,
        .lanes = ek.lanes(),
        .overflow_mode = overflow_mode,
        .proven_in_bounds = proven_in_bounds,
        .can_rewrite_now = can_rewrite_now,
        .loads = owned_loads,
        .stores = owned_stores,
        .reductions = owned_reductions,
        .body_ops = owned_body_ops,
        .param_inits = owned_inits,
    };
}

fn mergeOverflowMode(a: OverflowMode, b: OverflowMode) OverflowMode {
    if (a == .none) return b;
    if (b == .none) return a;
    if (a == b) return a;
    return .checked_mixed;
}

/// Genuinely independent structural certifier for a `Plan`.
///
/// Re-verifies every candidate directly from `LirStore` and `layout.Store`
/// without calling any analysis helper from `analyzeProc` or `recognizeCountedLoop`.
/// Independently computes kill-aware dominator facts, re-derives every body op,
/// load, store, reduction, `param_inits`, exit-region liveness, bounds proof,
/// non-aliasing, overflow mode, loop kind, and rewrite eligibility, and asserts
/// exact field-by-field structural equality against `plan`.
pub fn verifyPlan(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    plan: *const Plan,
) (Allocator.Error || VerifyError)!void {
    var seen_joins = std.AutoHashMap(u64, void).init(allocator);
    defer seen_joins.deinit();
    var seen_entries = std.AutoHashMap(u64, void).init(allocator);
    defer seen_entries.deinit();

    for (plan.candidates) |cand| {
        const join_key = (@as(u64, @backingInt(cand.proc)) << 32) | @as(u64, @backingInt(cand.join_stmt));
        if ((try seen_joins.getOrPut(join_key)).found_existing) return error.DuplicateCandidate;
        const entry_key = (@as(u64, @backingInt(cand.proc)) << 32) | @as(u64, @backingInt(cand.entry_jump));
        if ((try seen_entries.getOrPut(entry_key)).found_existing) return error.DuplicateCandidate;

        try verifyCandidateIndependent(allocator, store, layouts, &cand);
    }
}

fn literalValueEqual(a: ?LIR.LiteralValue, b: ?LIR.LiteralValue) bool {
    if (a == null and b == null) return true;
    if (a == null or b == null) return false;
    const va = a.?;
    const vb = b.?;
    return switch (va) {
        .i64_literal => |la| vb == .i64_literal and
            la.value == vb.i64_literal.value and
            la.layout_idx == vb.i64_literal.layout_idx,
        .i128_literal => |la| vb == .i128_literal and
            @backingInt(la) == @backingInt(vb.i128_literal),
        .f32_literal => |la| vb == .f32_literal and
            @as(u32, @bitCast(la)) == @as(u32, @bitCast(vb.f32_literal)),
        .f64_literal => |la| vb == .f64_literal and
            @as(u64, @bitCast(la)) == @as(u64, @bitCast(vb.f64_literal)),
        .dec_literal => |la| vb == .dec_literal and la == vb.dec_literal,
        .str_literal => |la| vb == .str_literal and std.meta.eql(la, vb.str_literal),
        .static_data => |la| vb == .static_data and std.meta.eql(la, vb.static_data),
        .bytes_literal => |la| vb == .bytes_literal and std.meta.eql(la, vb.bytes_literal),
        .proc_ref => |la| vb == .proc_ref and @backingInt(la) == @backingInt(vb.proc_ref),
    };
}

fn optLocalEqual(a: ?LocalId, b: ?LocalId) bool {
    if (a == null and b == null) return true;
    if (a == null or b == null) return false;
    return @backingInt(a.?) == @backingInt(b.?);
}

fn verifyCandidateIndependent(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    cand: *const VectorLoopCandidate,
) (Allocator.Error || VerifyError)!void {
    if (@backingInt(cand.proc) >= store.getProcSpecs().len) return error.InvalidProcBody;
    const stmt_count = store.cfStmtCount();
    const local_count = store.getLocals().len;
    if (@backingInt(cand.join_stmt) >= stmt_count or
        @backingInt(cand.cond_stmt) >= stmt_count or
        @backingInt(cand.header_switch) >= stmt_count or
        @backingInt(cand.step_stmt) >= stmt_count or
        @backingInt(cand.body_head) >= stmt_count or
        @backingInt(cand.exit_head) >= stmt_count or
        @backingInt(cand.backedge_jump) >= stmt_count or
        @backingInt(cand.entry_jump) >= stmt_count)
    {
        return error.InvalidJoinStmt;
    }
    if (@backingInt(cand.iv_local) >= local_count or
        @backingInt(cand.limit_local) >= local_count or
        @backingInt(cand.start_local) >= local_count or
        @backingInt(cand.step_result_local) >= local_count)
    {
        return error.InvalidIvParam;
    }
    const spec = store.getProcSpec(cand.proc);
    if (spec.body == .none or
        spec.hosted.get() != null or
        spec.external or
        spec.abi != .roc or
        spec.is_static_initializer or
        spec.erased_reuse_arg != .none or
        spec.erased_capture_arg != .none or
        spec.dyn_result != .none)
    {
        return error.InvalidProcBody;
    }
    const root = spec.body.get() orelse return error.InvalidProcBody;

    const j_cf = store.getCFStmt(cand.join_stmt);
    if (j_cf != .join) return error.InvalidJoinStmt;
    const j = j_cf.join;
    if (@backingInt(j.id) != @backingInt(cand.join_id)) return error.InvalidJoinStmt;

    const params = store.getLocalSpan(j.params);
    if (params.len == 0 or cand.param_inits.len != params.len) return error.InvalidJoinStmt;
    if (cand.iv_param_index >= params.len) return error.InvalidIvParam;
    if (@backingInt(GuardedList.at(params, cand.iv_param_index)) != @backingInt(cand.iv_local)) {
        return error.InvalidIvParam;
    }

    var p_idx_map = std.AutoHashMap(u32, u32).init(allocator);
    defer p_idx_map.deinit();
    for (0..params.len) |i| {
        const p = GuardedList.at(params, i);
        if ((try p_idx_map.getOrPut(@backingInt(p))).found_existing) return error.InvalidJoinStmt;
        p_idx_map.putAssumeCapacity(@backingInt(p), @intCast(i));
    }

    if (p_idx_map.contains(@backingInt(cand.limit_local))) return error.InvalidConditionStmt;

    const isU64 = struct {
        fn check(ls: *const layout_mod.Store, l: LocalId, st: *const LirStore) bool {
            const lay = ls.getLayout(st.getLocal(l).layout_idx);
            return lay.tag == .scalar and lay.getScalar().tag == .int and lay.getScalar().getInt() == .u64;
        }
    }.check;

    if (!isU64(layouts, cand.iv_local, store)) return error.InvalidIvParam;
    if (!isU64(layouts, cand.limit_local, store)) return error.InvalidConditionStmt;
    if (!isU64(layouts, cand.start_local, store)) return error.InvalidIvParam;
    if (!isU64(layouts, cand.step_result_local, store)) return error.InvalidInductionStep;
    if (@backingInt(cand.param_inits[cand.iv_param_index]) != @backingInt(cand.start_local)) {
        return error.PlanMetadataMismatch;
    }
    if (cand.lanes != cand.elem_kind.lanes()) return error.ElemKindOrLaneMismatch;

    // 1) Independent procedure CFG walk: verify reachability, join map, and exact 2 jumps to `j.id`.
    var proc_join_bodies = std.AutoHashMap(u32, CFStmtId).init(allocator);
    defer proc_join_bodies.deinit();
    var seen_proc = std.AutoHashMap(u32, void).init(allocator);
    defer seen_proc.deinit();
    var pstack: std.ArrayList(CFStmtId) = .empty;
    defer pstack.deinit(allocator);
    try pstack.append(allocator, root);
    var target_jumps: u32 = 0;
    var found_join_stmt = false;
    while (pstack.pop()) |sid| {
        if ((try seen_proc.getOrPut(@backingInt(sid))).found_existing) continue;
        if (@backingInt(sid) == @backingInt(cand.join_stmt)) found_join_stmt = true;
        const cf = store.getCFStmt(sid);
        if (cf == .join) {
            try proc_join_bodies.put(@backingInt(cf.join.id), cf.join.body);
            try pstack.append(allocator, cf.join.body);
        }
        if (cf == .jump and @backingInt(cf.jump.target) == @backingInt(j.id)) {
            target_jumps += 1;
        }
        const Visit = struct {
            alloc: Allocator,
            st: *std.ArrayList(CFStmtId),
            fn visit(ctx: @This(), succ: CFStmtId) Allocator.Error!void {
                try ctx.st.append(ctx.alloc, succ);
            }
        };
        try BodyClone.forEachFlowSuccessor(store, cf, Visit{ .alloc = allocator, .st = &pstack }, Visit.visit);
    }
    if (!found_join_stmt) return error.InvalidJoinStmt;
    if (target_jumps != 2) return error.NonSingleEntryOrBackedge;

    // 2) Verify header condition and switch structure.
    if (@backingInt(j.body) != @backingInt(cand.cond_stmt)) return error.InvalidConditionStmt;
    const c_cf = store.getCFStmt(cand.cond_stmt);
    if (c_cf != .assign_low_level or c_cf.assign_low_level.op != .num_is_lt) return error.InvalidConditionStmt;
    const c_args = store.getLocalSpan(c_cf.assign_low_level.args);
    if (c_args.len != 2 or
        @backingInt(GuardedList.at(c_args, 0)) != @backingInt(cand.iv_local) or
        @backingInt(GuardedList.at(c_args, 1)) != @backingInt(cand.limit_local))
    {
        return error.InvalidConditionStmt;
    }
    if (@backingInt(c_cf.assign_low_level.next) != @backingInt(cand.header_switch)) return error.InvalidHeaderSwitch;
    const sw_cf = store.getCFStmt(cand.header_switch);
    if (sw_cf != .switch_stmt) return error.InvalidHeaderSwitch;
    const sw = sw_cf.switch_stmt;
    if (@backingInt(sw.cond) != @backingInt(c_cf.assign_low_level.target)) return error.InvalidHeaderSwitch;
    const brs = store.getCFSwitchBranches(sw.branches);
    if (brs.len != 1) return error.InvalidHeaderSwitch;
    const br0 = GuardedList.at(brs, 0);
    if (cand.true_is_branch) {
        if (br0.value != 1 or
            @backingInt(br0.body) != @backingInt(cand.body_head) or
            @backingInt(sw.default_branch) != @backingInt(cand.exit_head))
        {
            return error.InvalidHeaderSwitch;
        }
    } else {
        if (br0.value != 0 or
            @backingInt(sw.default_branch) != @backingInt(cand.body_head) or
            @backingInt(br0.body) != @backingInt(cand.exit_head))
        {
            return error.InvalidHeaderSwitch;
        }
    }

    // 3) Independent kill-aware dominator facts to `cand.join_stmt` via iterative
    //    dominator-set fixpoint over the pre-join subgraph (distinct algorithm from `analyzeProc`).
    var len_map = std.AutoHashMap(u32, LocalId).init(allocator);
    defer len_map.deinit();
    var alias_map = std.AutoHashMap(u32, LocalId).init(allocator);
    defer alias_map.deinit();
    var lit_map = std.AutoHashMap(u32, i64).init(allocator);
    defer lit_map.deinit();

    {
        var pre_nodes: std.ArrayList(CFStmtId) = .empty;
        defer pre_nodes.deinit(allocator);
        var pre_idx = std.AutoHashMap(u32, usize).init(allocator);
        defer pre_idx.deinit();
        var wl: std.ArrayList(CFStmtId) = .empty;
        defer wl.deinit(allocator);
        try wl.append(allocator, root);
        while (wl.pop()) |sid| {
            const gop = try pre_idx.getOrPut(@backingInt(sid));
            if (gop.found_existing) continue;
            gop.value_ptr.* = pre_nodes.items.len;
            try pre_nodes.append(allocator, sid);
            const cf = store.getCFStmt(sid);
            if (cf == .join) {
                try wl.append(allocator, cf.join.body);
            }
            if (cf == .jump) {
                if (proc_join_bodies.get(@backingInt(cf.jump.target))) |jb| {
                    try wl.append(allocator, jb);
                }
            }
            const S = struct {
                alloc: Allocator,
                q: *std.ArrayList(CFStmtId),
                fn visit(ctx: @This(), s: CFStmtId) Allocator.Error!void {
                    try ctx.q.append(ctx.alloc, s);
                }
            };
            try BodyClone.forEachFlowSuccessor(store, cf, S{ .alloc = allocator, .q = &wl }, S.visit);
        }
        const t_i = pre_idx.get(@backingInt(cand.join_stmt)) orelse return error.InvalidJoinStmt;
        const r_i = pre_idx.get(@backingInt(root)) orelse return error.InvalidProcBody;
        const n = pre_nodes.items.len;

        const adj = try allocator.alloc(std.ArrayList(usize), n);
        defer {
            for (adj) |*a| a.deinit(allocator);
            allocator.free(adj);
        }
        const radj = try allocator.alloc(std.ArrayList(usize), n);
        defer {
            for (radj) |*a| a.deinit(allocator);
            allocator.free(radj);
        }
        for (0..n) |i| {
            adj[i] = .empty;
            radj[i] = .empty;
        }
        for (pre_nodes.items, 0..) |sid, u| {
            const cf = store.getCFStmt(sid);
            if (cf == .jump) {
                if (proc_join_bodies.get(@backingInt(cf.jump.target))) |jb| {
                    if (pre_idx.get(@backingInt(jb))) |v| {
                        try adj[u].append(allocator, v);
                        try radj[v].append(allocator, u);
                    }
                }
            }
            const E = struct {
                alloc: Allocator,
                u: usize,
                m: *const std.AutoHashMap(u32, usize),
                a: []std.ArrayList(usize),
                ra: []std.ArrayList(usize),
                fn visit(ctx: @This(), s: CFStmtId) Allocator.Error!void {
                    if (ctx.m.get(@backingInt(s))) |v| {
                        try ctx.a[ctx.u].append(ctx.alloc, v);
                        try ctx.ra[v].append(ctx.alloc, ctx.u);
                    }
                }
            };
            try BodyClone.forEachFlowSuccessor(
                store,
                cf,
                E{ .alloc = allocator, .u = u, .m = &pre_idx, .a = adj, .ra = radj },
                E.visit,
            );
        }

        // Iterative bitset dominator fixpoint: dom[r_i] = {r_i}, dom[u] = {u} U (inter_{p in radj[u]} dom[p]).
        const words = (n + 63) / 64;
        const dom_bits = try allocator.alloc(u64, n * words);
        defer allocator.free(dom_bits);
        @memset(dom_bits, ~@as(u64, 0));
        // Clear root row, set only r_i.
        @memset(dom_bits[r_i * words .. (r_i + 1) * words], 0);
        dom_bits[r_i * words + (r_i / 64)] = @as(u64, 1) << @intCast(r_i % 64);

        const tmp_row = try allocator.alloc(u64, words);
        defer allocator.free(tmp_row);

        var changed = true;
        while (changed) {
            changed = false;
            for (0..n) |u| {
                if (u == r_i) continue;
                if (radj[u].items.len == 0) continue;
                @memset(tmp_row, ~@as(u64, 0));
                for (radj[u].items) |p| {
                    const p_off = p * words;
                    for (0..words) |w| {
                        tmp_row[w] &= dom_bits[p_off + w];
                    }
                }
                tmp_row[u / 64] |= @as(u64, 1) << @intCast(u % 64);
                const u_off = u * words;
                for (0..words) |w| {
                    if (dom_bits[u_off + w] != tmp_row[w]) {
                        dom_bits[u_off + w] = tmp_row[w];
                        changed = true;
                    }
                }
            }
        }

        // Compute `reaches_t` via reverse DFS from `t_i`.
        const reaches_t = try allocator.alloc(bool, n);
        defer allocator.free(reaches_t);
        @memset(reaches_t, false);
        var stk: std.ArrayList(usize) = .empty;
        defer stk.deinit(allocator);
        reaches_t[t_i] = true;
        try stk.append(allocator, t_i);
        while (stk.pop()) |u| {
            for (radj[u].items) |p| {
                if (!reaches_t[p]) {
                    reaches_t[p] = true;
                    try stk.append(allocator, p);
                }
            }
        }

        const kvis = try allocator.alloc(bool, n);
        defer allocator.free(kvis);

        // Extract unkilled facts from strict dominators of `t_i`.
        for (0..n) |d| {
            if (d == t_i) continue;
            if ((dom_bits[t_i * words + (d / 64)] & (@as(u64, 1) << @intCast(d % 64))) == 0) continue;

            const cf = store.getCFStmt(pre_nodes.items[d]);
            const FK = enum { none, len, alias, lit };
            var fk: FK = .none;
            var fk_key: LocalId = @fromBackingInt(0);
            var fk_val: ?LocalId = null;
            var fk_lit: i64 = 0;
            switch (cf) {
                .assign_low_level => |ll| {
                    const args = store.getLocalSpan(ll.args);
                    if (ll.op == .list_len and args.len == 1) {
                        fk = .len;
                        fk_key = ll.target;
                        fk_val = GuardedList.at(args, 0);
                    }
                },
                .assign_literal => |lit| {
                    if (lit.value == .i64_literal) {
                        fk = .lit;
                        fk_key = lit.target;
                        fk_lit = lit.value.i64_literal.value;
                    }
                },
                .assign_ref => |ar| {
                    if (ar.op.kind == .local) {
                        fk = .alias;
                        fk_key = ar.target;
                        fk_val = ar.op.source;
                    }
                },
                .set_local => |sl| {
                    fk = .alias;
                    fk_key = sl.target;
                    fk_val = sl.value;
                },
                .init_uninitialized,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_list,
                .assign_struct,
                .assign_tag,
                .store_struct,
                .store_tag,
                .debug,
                .expect,
                .expect_err,
                .dyn,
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
                => {},
            }
            if (fk == .none) continue;

            // Kill check along every `d`-free path from `adj[d]` to `t_i` over the FULL CFG.
            @memset(reaches_t, false);
            stk.clearRetainingCapacity();
            reaches_t[t_i] = true;
            try stk.append(allocator, t_i);
            while (stk.pop()) |u| {
                for (radj[u].items) |p| {
                    if (p == d or reaches_t[p]) continue;
                    reaches_t[p] = true;
                    try stk.append(allocator, p);
                }
            }

            @memset(kvis, false);
            stk.clearRetainingCapacity();
            for (adj[d].items) |v| {
                if (v != d and reaches_t[v] and !kvis[v]) {
                    kvis[v] = true;
                    try stk.append(allocator, v);
                }
            }
            var killed = false;
            while (stk.pop()) |u| {
                if (u != t_i) {
                    const KC = struct {
                        k: u32,
                        v: ?u32,
                        hit: *bool,
                        fn note(ctx: @This(), dl: LocalId) void {
                            const r = @backingInt(dl);
                            if (r == ctx.k) ctx.hit.* = true;
                            if (ctx.v) |vr| {
                                if (r == vr) ctx.hit.* = true;
                            }
                        }
                    };
                    BodyClone.forEachStmtDef(
                        store,
                        store.getCFStmt(pre_nodes.items[u]),
                        KC{ .k = @backingInt(fk_key), .v = if (fk_val) |vl| @backingInt(vl) else null, .hit = &killed },
                        KC.note,
                    );
                    if (killed) break;
                }
                for (adj[u].items) |v| {
                    if (v != d and reaches_t[v] and !kvis[v]) {
                        kvis[v] = true;
                        try stk.append(allocator, v);
                    }
                }
            }
            if (killed) continue;

            switch (fk) {
                .len => try len_map.put(@backingInt(fk_key), fk_val.?),
                .alias => try alias_map.put(@backingInt(fk_key), fk_val.?),
                .lit => try lit_map.put(@backingInt(fk_key), fk_lit),
                .none => unreachable, // guarded by `if (fk == .none) continue` above
            }
        }
    }

    const killMapLocal = struct {
        fn kill(
            alloc: Allocator,
            lm: *std.AutoHashMap(u32, LocalId),
            am: *std.AutoHashMap(u32, LocalId),
            ltm: *std.AutoHashMap(u32, i64),
            l: LocalId,
        ) Allocator.Error!void {
            const raw = @backingInt(l);
            _ = lm.remove(raw);
            _ = am.remove(raw);
            _ = ltm.remove(raw);
            var dead: std.ArrayList(u32) = .empty;
            defer dead.deinit(alloc);
            var it1 = lm.iterator();
            while (it1.next()) |e| {
                if (@backingInt(e.value_ptr.*) == raw) try dead.append(alloc, e.key_ptr.*);
            }
            for (dead.items) |k| _ = lm.remove(k);
            dead.clearRetainingCapacity();
            var it2 = am.iterator();
            while (it2.next()) |e| {
                if (@backingInt(e.value_ptr.*) == raw) try dead.append(alloc, e.key_ptr.*);
            }
            for (dead.items) |k| _ = am.remove(k);
        }
    }.kill;

    // 4) Independently walk `j.remainder` to `cand.entry_jump`, verifying `param_inits` & kills.
    const derived_inits = try allocator.alloc(?LocalId, params.len);
    defer allocator.free(derived_inits);
    @memset(derived_inits, null);
    var v_captured_inits = std.AutoHashMap(u32, void).init(allocator);
    defer v_captured_inits.deinit();
    {
        var cur = j.remainder;
        var found_entry = false;
        var step: u32 = 0;
        while (step < 256) : (step += 1) {
            const cf = store.getCFStmt(cur);
            switch (cf) {
                .set_local => |sl| {
                    const pidx = p_idx_map.get(@backingInt(sl.target)) orelse return error.NonSingleEntryOrBackedge;
                    if (derived_inits[pidx] != null) return error.NonSingleEntryOrBackedge;
                    if (p_idx_map.contains(@backingInt(sl.value))) return error.NonSingleEntryOrBackedge;
                    derived_inits[pidx] = sl.value;
                    try v_captured_inits.put(@backingInt(sl.value), {});
                    try killMapLocal(allocator, &len_map, &alias_map, &lit_map, sl.target);
                    try alias_map.put(@backingInt(sl.target), sl.value);
                    cur = sl.next;
                },
                .assign_literal => |lit| {
                    if (p_idx_map.contains(@backingInt(lit.target)) or v_captured_inits.contains(@backingInt(lit.target))) {
                        return error.NonSingleEntryOrBackedge;
                    }
                    try killMapLocal(allocator, &len_map, &alias_map, &lit_map, lit.target);
                    if (lit.value == .i64_literal) {
                        try lit_map.put(@backingInt(lit.target), lit.value.i64_literal.value);
                    }
                    cur = lit.next;
                },
                .assign_low_level => |ll| {
                    if (p_idx_map.contains(@backingInt(ll.target)) or v_captured_inits.contains(@backingInt(ll.target))) {
                        return error.NonSingleEntryOrBackedge;
                    }
                    const args = store.getLocalSpan(ll.args);
                    try killMapLocal(allocator, &len_map, &alias_map, &lit_map, ll.target);
                    if (ll.op == .list_len and args.len == 1) {
                        try len_map.put(@backingInt(ll.target), GuardedList.at(args, 0));
                    }
                    cur = ll.next;
                },
                .assign_ref => |ar| {
                    if (p_idx_map.contains(@backingInt(ar.target)) or v_captured_inits.contains(@backingInt(ar.target))) {
                        return error.NonSingleEntryOrBackedge;
                    }
                    try killMapLocal(allocator, &len_map, &alias_map, &lit_map, ar.target);
                    if (ar.op.kind == .local) try alias_map.put(@backingInt(ar.target), ar.op.source);
                    cur = ar.next;
                },
                .jump => |jp| {
                    if (@backingInt(jp.target) != @backingInt(j.id) or
                        @backingInt(cur) != @backingInt(cand.entry_jump))
                    {
                        return error.NonSingleEntryOrBackedge;
                    }
                    found_entry = true;
                    break;
                },
                .init_uninitialized,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_list,
                .assign_struct,
                .assign_tag,
                .store_struct,
                .store_tag,
                .debug,
                .expect,
                .expect_err,
                .dyn,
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
                .ret,
                .crash,
                => return error.NonSingleEntryOrBackedge,
            }
        }
        if (!found_entry) return error.NonSingleEntryOrBackedge;
    }

    var init_set = std.AutoHashMap(u32, void).init(allocator);
    defer init_set.deinit();
    for (derived_inits, 0..) |maybe_init, idx| {
        const di = maybe_init orelse return error.NonSingleEntryOrBackedge;
        if (@backingInt(di) != @backingInt(cand.param_inits[idx])) return error.PlanMetadataMismatch;
        try init_set.put(@backingInt(di), {});
    }

    // 5) Independently walk straight-line body statements, verifying every `set_local`,
    //    def-before-use, no clobber, step stmt, and exit-region liveness.
    var body_stmts: std.ArrayList(CFStmtId) = .empty;
    defer body_stmts.deinit(allocator);
    const param_next = try allocator.alloc(?LocalId, params.len);
    defer allocator.free(param_next);
    @memset(param_next, null);
    const param_set_pos = try allocator.alloc(?usize, params.len);
    defer allocator.free(param_set_pos);
    @memset(param_set_pos, null);
    var body_def_pos = std.AutoHashMap(u32, usize).init(allocator);
    defer body_def_pos.deinit();
    var body_lit_map = std.AutoHashMap(u32, i64).init(allocator);
    defer body_lit_map.deinit();

    var found_backedge = false;
    {
        var cur = cand.body_head;
        var steps: u32 = 0;
        while (steps < 512) : (steps += 1) {
            const cf = store.getCFStmt(cur);
            const pos = body_stmts.items.len;
            switch (cf) {
                .assign_low_level => |ll| {
                    if (p_idx_map.contains(@backingInt(ll.target)) or
                        @backingInt(ll.target) == @backingInt(cand.limit_local) or
                        init_set.contains(@backingInt(ll.target)))
                    {
                        return error.InvalidBodyStatement;
                    }
                    if ((try body_def_pos.getOrPut(@backingInt(ll.target))).found_existing) {
                        return error.InvalidBodyStatement;
                    }
                    body_def_pos.putAssumeCapacity(@backingInt(ll.target), pos);
                    try body_stmts.append(allocator, cur);
                    cur = ll.next;
                },
                .assign_literal => |lit| {
                    if (p_idx_map.contains(@backingInt(lit.target)) or
                        @backingInt(lit.target) == @backingInt(cand.limit_local) or
                        init_set.contains(@backingInt(lit.target)))
                    {
                        return error.InvalidBodyStatement;
                    }
                    if ((try body_def_pos.getOrPut(@backingInt(lit.target))).found_existing) {
                        return error.InvalidBodyStatement;
                    }
                    body_def_pos.putAssumeCapacity(@backingInt(lit.target), pos);
                    if (lit.value == .i64_literal) {
                        try body_lit_map.put(@backingInt(lit.target), lit.value.i64_literal.value);
                    }
                    try body_stmts.append(allocator, cur);
                    cur = lit.next;
                },
                .assign_ref => |ar| {
                    if (ar.op.kind != .local) return error.InvalidBodyStatement;
                    if (p_idx_map.contains(@backingInt(ar.target)) or
                        @backingInt(ar.target) == @backingInt(cand.limit_local) or
                        init_set.contains(@backingInt(ar.target)))
                    {
                        return error.InvalidBodyStatement;
                    }
                    if ((try body_def_pos.getOrPut(@backingInt(ar.target))).found_existing) {
                        return error.InvalidBodyStatement;
                    }
                    body_def_pos.putAssumeCapacity(@backingInt(ar.target), pos);
                    try body_stmts.append(allocator, cur);
                    cur = ar.next;
                },
                .set_local => |sl| {
                    const pidx = p_idx_map.get(@backingInt(sl.target)) orelse return error.InvalidBodyStatement;
                    if (param_next[pidx] != null) return error.InvalidBodyStatement;
                    if (p_idx_map.contains(@backingInt(sl.value))) return error.InvalidBodyStatement;
                    param_next[pidx] = sl.value;
                    param_set_pos[pidx] = pos;
                    try body_stmts.append(allocator, cur);
                    cur = sl.next;
                },
                .jump => |jp| {
                    if (@backingInt(jp.target) != @backingInt(j.id) or
                        @backingInt(cur) != @backingInt(cand.backedge_jump))
                    {
                        return error.NonSingleEntryOrBackedge;
                    }
                    found_backedge = true;
                    break;
                },
                .init_uninitialized,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_list,
                .assign_struct,
                .assign_tag,
                .store_struct,
                .store_tag,
                .debug,
                .expect,
                .expect_err,
                .dyn,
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
                .ret,
                .crash,
                => return error.InvalidBodyStatement,
            }
        }
    }
    if (!found_backedge) return error.NonSingleEntryOrBackedge;
    for (param_next) |pn| {
        if (pn == null) return error.InvalidBodyStatement;
    }
    if (@backingInt(param_next[cand.iv_param_index].?) != @backingInt(cand.step_result_local)) {
        return error.InvalidInductionStep;
    }

    // Verify step statement and its literal `1`.
    var step_pos: ?usize = null;
    var step_one_local: ?LocalId = null;
    for (body_stmts.items, 0..) |sid, pos| {
        if (@backingInt(sid) != @backingInt(cand.step_stmt)) continue;
        const cf = store.getCFStmt(sid);
        if (cf != .assign_low_level) return error.InvalidInductionStep;
        const ll = cf.assign_low_level;
        if (@backingInt(ll.target) != @backingInt(cand.step_result_local)) return error.InvalidInductionStep;
        if (!(ll.op == .num_int_add_proven_cannot_overflow or
            ll.op == .num_int_add_wrap or
            ll.op == .num_int_add_crash_on_overflow))
        {
            return error.InvalidInductionStep;
        }
        const args = store.getLocalSpan(ll.args);
        if (args.len != 2) return error.InvalidInductionStep;
        const a0 = GuardedList.at(args, 0);
        const a1 = GuardedList.at(args, 1);
        const other = if (@backingInt(a0) == @backingInt(cand.iv_local) and @backingInt(a1) != @backingInt(cand.iv_local))
            a1
        else if (@backingInt(a1) == @backingInt(cand.iv_local) and @backingInt(a0) != @backingInt(cand.iv_local))
            a0
        else
            return error.InvalidInductionStep;

        const lv = if (body_def_pos.get(@backingInt(other))) |dp| blk: {
            if (dp >= pos) return error.InvalidInductionStep;
            break :blk body_lit_map.get(@backingInt(other)) orelse return error.InvalidInductionStep;
        } else lit_map.get(@backingInt(other)) orelse return error.InvalidInductionStep;
        if (lv != 1) return error.InvalidInductionStep;
        step_pos = pos;
        step_one_local = other;
        break;
    }
    const valid_step_pos = step_pos orelse return error.InvalidInductionStep;
    if (valid_step_pos >= param_set_pos[cand.iv_param_index].?) return error.InvalidInductionStep;

    // Determine whether `step_one_local` is exclusively used by `step_stmt`.
    var skip_step_one = false;
    if (step_one_local) |ol| {
        if (body_def_pos.contains(@backingInt(ol))) {
            var used_elsewhere = false;
            for (body_stmts.items) |sid| {
                if (@backingInt(sid) == @backingInt(cand.step_stmt)) continue;
                const C = struct {
                    n: u32,
                    h: *bool,
                    fn note(ctx: @This(), l: LocalId) void {
                        if (@backingInt(l) == ctx.n) ctx.h.* = true;
                    }
                };
                BodyClone.forEachStmtRead(store, store.getCFStmt(sid), C{ .n = @backingInt(ol), .h = &used_elsewhere }, C.note);
                if (used_elsewhere) break;
            }
            skip_step_one = !used_elsewhere;
        }
    }

    // Execution-order def-before-use + no-clobber-before-read + no use of `step_result_local` in body ops.
    {
        var seen_def = std.AutoHashMap(u32, void).init(allocator);
        defer seen_def.deinit();
        const clob = try allocator.alloc(bool, params.len);
        defer allocator.free(clob);
        @memset(clob, false);
        for (body_stmts.items) |sid| {
            const cf = store.getCFStmt(sid);
            var bad = false;
            const OC = struct {
                all: *const std.AutoHashMap(u32, usize),
                now: *const std.AutoHashMap(u32, void),
                pm: *const std.AutoHashMap(u32, u32),
                cl: []const bool,
                sr: u32,
                is_sl: bool,
                b: *bool,
                fn note(ctx: @This(), l: LocalId) void {
                    const r = @backingInt(l);
                    if (ctx.pm.get(r)) |pi| {
                        if (ctx.cl[pi]) ctx.b.* = true;
                    }
                    if (ctx.all.contains(r) and !ctx.now.contains(r)) ctx.b.* = true;
                    if (!ctx.is_sl and r == ctx.sr) ctx.b.* = true;
                }
            };
            BodyClone.forEachStmtRead(
                store,
                cf,
                OC{
                    .all = &body_def_pos,
                    .now = &seen_def,
                    .pm = &p_idx_map,
                    .cl = clob,
                    .sr = @backingInt(cand.step_result_local),
                    .is_sl = (cf == .set_local),
                    .b = &bad,
                },
                OC.note,
            );
            if (bad) return error.AliasingOrHazardViolation;
            switch (cf) {
                .assign_low_level => |ll| try seen_def.put(@backingInt(ll.target), {}),
                .assign_literal => |lit| try seen_def.put(@backingInt(lit.target), {}),
                .assign_ref => |ar| try seen_def.put(@backingInt(ar.target), {}),
                .set_local => |sl| clob[p_idx_map.get(@backingInt(sl.target)).?] = true,
                .init_uninitialized,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_list,
                .assign_struct,
                .assign_tag,
                .store_struct,
                .store_tag,
                .debug,
                .expect,
                .expect_err,
                .dyn,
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
                => return error.InvalidBodyStatement,
            }
        }
    }

    // Independent exit-region liveness check (P0-5).
    {
        var exit_vis = std.AutoHashMap(u32, void).init(allocator);
        defer exit_vis.deinit();
        var exit_stk: std.ArrayList(CFStmtId) = .empty;
        defer exit_stk.deinit(allocator);
        try exit_stk.append(allocator, cand.exit_head);
        while (exit_stk.pop()) |sid| {
            if (@backingInt(sid) == @backingInt(cand.join_stmt)) continue;
            if ((try exit_vis.getOrPut(@backingInt(sid))).found_existing) continue;
            const cf = store.getCFStmt(sid);
            var leaked_def = false;
            const EC = struct {
                defs: *const std.AutoHashMap(u32, usize),
                hit: *bool,
                fn note(ctx: @This(), l: LocalId) void {
                    if (ctx.defs.contains(@backingInt(l))) ctx.hit.* = true;
                }
            };
            BodyClone.forEachStmtRead(store, cf, EC{ .defs = &body_def_pos, .hit = &leaked_def }, EC.note);
            if (leaked_def) return error.LiveOutBodyLocal;
            if (cf == .join) try exit_stk.append(allocator, cf.join.body);
            if (cf == .jump) {
                if (proc_join_bodies.get(@backingInt(cf.jump.target))) |jb| {
                    try exit_stk.append(allocator, jb);
                }
            }
            const ES = struct {
                alloc: Allocator,
                s: *std.ArrayList(CFStmtId),
                fn visit(ctx: @This(), succ: CFStmtId) Allocator.Error!void {
                    try ctx.s.append(ctx.alloc, succ);
                }
            };
            try BodyClone.forEachFlowSuccessor(store, cf, ES{ .alloc = allocator, .s = &exit_stk }, ES.visit);
        }
    }

    // 6) Independently re-derive loads, stores, reductions, body_ops, overflow_mode,
    //    loop_kind, and can_rewrite_now, then assert exact equality with `cand`.
    var acc_params = std.AutoHashMap(u32, u32).init(allocator);
    defer acc_params.deinit();
    var dst_params = std.AutoHashMap(u32, u32).init(allocator);
    defer dst_params.deinit();
    for (0..params.len) |i| {
        if (i == cand.iv_param_index) continue;
        const p = GuardedList.at(params, i);
        const pl = store.getLocal(p).layout_idx;
        if (ElemKind.fromListLayout(layouts, pl) != null) {
            try dst_params.put(@backingInt(p), @intCast(i));
        } else if (ElemKind.fromScalarLayout(layouts, pl) != null) {
            try acc_params.put(@backingInt(p), @intCast(i));
        } else {
            return error.ElemKindOrLaneMismatch;
        }
    }

    var d_loads: std.ArrayList(LoadSite) = .empty;
    defer d_loads.deinit(allocator);
    var d_stores: std.ArrayList(StoreSlot) = .empty;
    defer d_stores.deinit(allocator);
    var d_reds: std.ArrayList(ReductionSlot) = .empty;
    defer d_reds.deinit(allocator);
    var d_ops: std.ArrayList(BodyOp) = .empty;
    defer d_ops.deinit(allocator);

    var d_dst_written = std.AutoHashMap(u32, void).init(allocator);
    defer d_dst_written.deinit();
    var d_dst_rbw = std.AutoHashMap(u32, void).init(allocator);
    defer d_dst_rbw.deinit();
    var d_acc_used = std.AutoHashMap(u32, void).init(allocator);
    defer d_acc_used.deinit();
    const d_handled = try allocator.alloc(bool, params.len);
    defer allocator.free(d_handled);
    @memset(d_handled, false);
    d_handled[cand.iv_param_index] = true;

    var d_overflow: OverflowMode = .none;

    for (body_stmts.items) |sid| {
        if (@backingInt(sid) == @backingInt(cand.step_stmt)) continue;
        const cf = store.getCFStmt(sid);
        switch (cf) {
            .set_local => continue,
            .assign_literal => |lit| {
                if (skip_step_one) {
                    if (step_one_local) |ol| {
                        if (@backingInt(lit.target) == @backingInt(ol)) continue;
                    }
                }
                const tek = ElemKind.fromScalarLayout(layouts, store.getLocal(lit.target).layout_idx) orelse
                    return error.ElemKindOrLaneMismatch;
                if (tek != cand.elem_kind) return error.ElemKindOrLaneMismatch;
                try d_ops.append(allocator, .{
                    .stmt = sid,
                    .kind = .literal,
                    .op = null,
                    .target = lit.target,
                    .arg0 = null,
                    .arg1 = null,
                    .literal_value = lit.value,
                });
            },
            .assign_ref => |ar| {
                const src = ar.op.source;
                if (acc_params.contains(@backingInt(src)) or dst_params.contains(@backingInt(src)) or
                    @backingInt(src) == @backingInt(cand.iv_local))
                {
                    return error.InvalidBodyStatement;
                }
                const tek = ElemKind.fromScalarLayout(layouts, store.getLocal(ar.target).layout_idx) orelse
                    return error.ElemKindOrLaneMismatch;
                const sek = ElemKind.fromScalarLayout(layouts, store.getLocal(src).layout_idx) orelse
                    return error.ElemKindOrLaneMismatch;
                if (tek != cand.elem_kind or sek != cand.elem_kind) return error.ElemKindOrLaneMismatch;
                try d_ops.append(allocator, .{
                    .stmt = sid,
                    .kind = .copy_local,
                    .op = null,
                    .target = ar.target,
                    .arg0 = src,
                    .arg1 = null,
                    .literal_value = null,
                });
            },
            .assign_low_level => |ll| {
                const args = store.getLocalSpan(ll.args);
                if (ll.op == .list_get_unsafe) {
                    if (args.len != 2 or @backingInt(GuardedList.at(args, 1)) != @backingInt(cand.iv_local)) {
                        return error.NonContiguousAccess;
                    }
                    const lst = GuardedList.at(args, 0);
                    if (d_dst_written.contains(@backingInt(lst)) or body_def_pos.contains(@backingInt(lst))) {
                        return error.AliasingOrHazardViolation;
                    }
                    if (dst_params.contains(@backingInt(lst))) try d_dst_rbw.put(@backingInt(lst), {});
                    const lek = ElemKind.fromListLayout(layouts, store.getLocal(lst).layout_idx) orelse
                        return error.ElemKindOrLaneMismatch;
                    const tek = ElemKind.fromScalarLayout(layouts, store.getLocal(ll.target).layout_idx) orelse
                        return error.ElemKindOrLaneMismatch;
                    if (lek != cand.elem_kind or tek != cand.elem_kind) return error.ElemKindOrLaneMismatch;
                    try d_loads.append(allocator, .{
                        .stmt = sid,
                        .target = ll.target,
                        .list_local = lst,
                        .elem_kind = lek,
                    });
                    try d_ops.append(allocator, .{
                        .stmt = sid,
                        .kind = .load,
                        .op = .list_get_unsafe,
                        .target = ll.target,
                        .arg0 = lst,
                        .arg1 = cand.iv_local,
                        .literal_value = null,
                    });
                } else if (ll.op == .list_set_in_place_unsafe) {
                    if (args.len != 3 or @backingInt(GuardedList.at(args, 1)) != @backingInt(cand.iv_local)) {
                        return error.NonContiguousAccess;
                    }
                    const dst = GuardedList.at(args, 0);
                    const val = GuardedList.at(args, 2);
                    if (acc_params.contains(@backingInt(val)) or dst_params.contains(@backingInt(val)) or
                        @backingInt(val) == @backingInt(cand.iv_local))
                    {
                        return error.InvalidBodyStatement;
                    }
                    const pidx = dst_params.get(@backingInt(dst)) orelse return error.InvalidBodyStatement;
                    if (d_handled[pidx] or @backingInt(param_next[pidx].?) != @backingInt(ll.target)) {
                        return error.InvalidBodyStatement;
                    }
                    const dek = ElemKind.fromListLayout(layouts, store.getLocal(dst).layout_idx) orelse
                        return error.ElemKindOrLaneMismatch;
                    const vek = ElemKind.fromScalarLayout(layouts, store.getLocal(val).layout_idx) orelse
                        return error.ElemKindOrLaneMismatch;
                    if (dek != cand.elem_kind or vek != cand.elem_kind) return error.ElemKindOrLaneMismatch;
                    d_handled[pidx] = true;
                    try d_dst_written.put(@backingInt(dst), {});
                    try d_stores.append(allocator, .{
                        .param_index = pidx,
                        .param_local = dst,
                        .store_stmt = sid,
                        .value_local = val,
                        .result_local = ll.target,
                        .elem_kind = dek,
                        .same_index_inplace = d_dst_rbw.contains(@backingInt(dst)),
                    });
                    try d_ops.append(allocator, .{
                        .stmt = sid,
                        .kind = .store,
                        .op = .list_set_in_place_unsafe,
                        .target = ll.target,
                        .arg0 = dst,
                        .arg1 = val,
                        .literal_value = null,
                    });
                } else if (args.len == 2) {
                    const a0 = GuardedList.at(args, 0);
                    const a1 = GuardedList.at(args, 1);
                    if (@backingInt(a0) == @backingInt(cand.iv_local) or @backingInt(a1) == @backingInt(cand.iv_local)) {
                        return error.InvalidBodyStatement;
                    }
                    const tek = ElemKind.fromScalarLayout(layouts, store.getLocal(ll.target).layout_idx) orelse
                        return error.ElemKindOrLaneMismatch;
                    const e0 = ElemKind.fromScalarLayout(layouts, store.getLocal(a0).layout_idx) orelse
                        return error.ElemKindOrLaneMismatch;
                    const e1 = ElemKind.fromScalarLayout(layouts, store.getLocal(a1).layout_idx) orelse
                        return error.ElemKindOrLaneMismatch;
                    if (tek != cand.elem_kind or e0 != cand.elem_kind or e1 != cand.elem_kind) {
                        return error.ElemKindOrLaneMismatch;
                    }
                    const a0_acc = acc_params.get(@backingInt(a0));
                    const a1_acc = acc_params.get(@backingInt(a1));
                    if (a0_acc != null and a1_acc != null) return error.InvalidReductionOp;
                    if (a0_acc != null or a1_acc != null) {
                        if (cand.elem_kind.isFloat()) return error.FloatReductionForbidden;
                        const pidx = a0_acc orelse a1_acc.?;
                        const acc_l = if (a0_acc != null) a0 else a1;
                        const rhs_l = if (a0_acc != null) a1 else a0;
                        if ((try d_acc_used.getOrPut(@backingInt(acc_l))).found_existing) return error.InvalidReductionOp;
                        if (d_handled[pidx] or @backingInt(param_next[pidx].?) != @backingInt(ll.target)) {
                            return error.InvalidReductionOp;
                        }
                        if (ll.op == .num_int_add_crash_on_overflow and cand.elem_kind.isSignedInt()) {
                            return error.SignedCheckedReductionForbidden;
                        }
                        const rop: ReductionOp = if (ll.op == .num_int_add_crash_on_overflow and cand.elem_kind.isUnsignedInt()) blk: {
                            d_overflow = if (d_overflow == .none or d_overflow == .checked_add) .checked_add else .checked_mixed;
                            break :blk .add_wrap;
                        } else if (ll.op == .num_int_add_wrap or ll.op == .num_int_add_proven_cannot_overflow)
                            .add_wrap
                        else if (ll.op == .num_bitwise_xor)
                            .bit_xor
                        else if (ll.op == .num_bitwise_or)
                            .bit_or
                        else if (ll.op == .num_bitwise_and)
                            .bit_and
                        else
                            return error.InvalidReductionOp;

                        d_handled[pidx] = true;
                        try d_reds.append(allocator, .{
                            .param_index = pidx,
                            .param_local = acc_l,
                            .op = rop,
                            .elem_kind = tek,
                            .update_stmt = sid,
                            .rhs_local = rhs_l,
                            .result_local = ll.target,
                        });
                        try d_ops.append(allocator, .{
                            .stmt = sid,
                            .kind = .reduction_update,
                            .op = ll.op,
                            .target = ll.target,
                            .arg0 = acc_l,
                            .arg1 = rhs_l,
                            .literal_value = null,
                        });
                    } else {
                        const bin_ok = if (cand.elem_kind.isFloat())
                            (ll.op == .num_float_add or ll.op == .num_float_sub or ll.op == .num_float_mul or ll.op == .num_div_by)
                        else
                            (ll.op == .num_int_add_wrap or
                                ll.op == .num_int_add_proven_cannot_overflow or
                                ll.op == .num_int_add_crash_on_overflow or
                                ll.op == .num_int_sub_wrap or
                                ll.op == .num_int_sub_proven_cannot_overflow or
                                ll.op == .num_int_sub_crash_on_overflow or
                                ll.op == .num_int_mul_wrap or
                                ll.op == .num_int_mul_proven_cannot_overflow or
                                ll.op == .num_bitwise_and or
                                ll.op == .num_bitwise_or or
                                ll.op == .num_bitwise_xor);
                        if (!bin_ok) return error.InvalidBodyStatement;
                        if (ll.op == .num_int_add_crash_on_overflow) {
                            d_overflow = if (d_overflow == .none or d_overflow == .checked_add) .checked_add else .checked_mixed;
                        } else if (ll.op == .num_int_sub_crash_on_overflow) {
                            d_overflow = if (d_overflow == .none or d_overflow == .checked_sub) .checked_sub else .checked_mixed;
                        }
                        try d_ops.append(allocator, .{
                            .stmt = sid,
                            .kind = .binary,
                            .op = ll.op,
                            .target = ll.target,
                            .arg0 = a0,
                            .arg1 = a1,
                            .literal_value = null,
                        });
                    }
                } else if (args.len == 1) {
                    const a0 = GuardedList.at(args, 0);
                    if (acc_params.contains(@backingInt(a0)) or @backingInt(a0) == @backingInt(cand.iv_local)) {
                        return error.InvalidBodyStatement;
                    }
                    const tek = ElemKind.fromScalarLayout(layouts, store.getLocal(ll.target).layout_idx) orelse
                        return error.ElemKindOrLaneMismatch;
                    const e0 = ElemKind.fromScalarLayout(layouts, store.getLocal(a0).layout_idx) orelse
                        return error.ElemKindOrLaneMismatch;
                    if (tek != cand.elem_kind or e0 != cand.elem_kind) return error.ElemKindOrLaneMismatch;
                    const un_ok = if (cand.elem_kind.isFloat())
                        (ll.op == .num_sqrt)
                    else
                        (ll.op == .num_bitwise_not or ll.op == .num_negate or ll.op == .num_abs);
                    if (!un_ok) return error.InvalidBodyStatement;
                    try d_ops.append(allocator, .{
                        .stmt = sid,
                        .kind = .unary,
                        .op = ll.op,
                        .target = ll.target,
                        .arg0 = a0,
                        .arg1 = null,
                        .literal_value = null,
                    });
                } else {
                    return error.InvalidBodyStatement;
                }
            },
            .init_uninitialized,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .store_struct,
            .store_tag,
            .debug,
            .expect,
            .expect_err,
            .dyn,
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
            => return error.InvalidBodyStatement,
        }
    }

    for (d_handled) |ok| {
        if (!ok) return error.InvalidBodyStatement;
    }
    if ((d_loads.items.len == 0 and d_stores.items.len == 0) or
        (d_stores.items.len == 0 and d_reds.items.len == 0))
    {
        return error.InvalidBodyStatement;
    }

    // No body op may consume a reduction result local.
    for (d_reds.items) |r| {
        for (d_ops.items) |op| {
            if (op.arg0) |a| {
                if (@backingInt(a) == @backingInt(r.result_local)) return error.AliasingOrHazardViolation;
            }
            if (op.arg1) |a| {
                if (@backingInt(a) == @backingInt(r.result_local)) return error.AliasingOrHazardViolation;
            }
        }
    }

    // Independent bounds & non-aliasing checks over re-derived `d_loads` and `d_stores`.
    const resolve = struct {
        fn rootOf(map: *const std.AutoHashMap(u32, LocalId), l: LocalId) LocalId {
            var c = l;
            var k: u32 = 0;
            while (k < 32) : (k += 1) {
                const n = map.get(@backingInt(c)) orelse break;
                if (@backingInt(n) == @backingInt(c)) break;
                c = n;
            }
            return c;
        }
        fn provesBound(
            lm: *const std.AutoHashMap(u32, LocalId),
            am: *const std.AutoHashMap(u32, LocalId),
            lim: LocalId,
            lst: LocalId,
        ) bool {
            const lr = rootOf(am, lst);
            var c = lim;
            var k: u32 = 0;
            while (k < 32) : (k += 1) {
                if (lm.get(@backingInt(c))) |m| {
                    if (@backingInt(rootOf(am, m)) == @backingInt(lr)) return true;
                }
                const n = am.get(@backingInt(c)) orelse break;
                if (@backingInt(n) == @backingInt(c)) break;
                c = n;
            }
            return false;
        }
    };

    for (d_stores.items) |st| {
        const dst_root = resolve.rootOf(&alias_map, st.param_local);
        for (d_loads.items) |ld| {
            if (@backingInt(ld.list_local) == @backingInt(st.param_local)) continue;
            if (@backingInt(resolve.rootOf(&alias_map, ld.list_local)) == @backingInt(dst_root)) {
                return error.AliasingOrHazardViolation;
            }
        }
        for (d_stores.items) |ost| {
            if (ost.param_index == st.param_index) continue;
            if (@backingInt(resolve.rootOf(&alias_map, ost.param_local)) == @backingInt(dst_root)) {
                return error.AliasingOrHazardViolation;
            }
        }
        if (!resolve.provesBound(&len_map, &alias_map, cand.limit_local, st.param_local)) {
            return error.UnprovenBounds;
        }
    }
    for (d_loads.items) |ld| {
        if (!resolve.provesBound(&len_map, &alias_map, cand.limit_local, ld.list_local)) {
            return error.UnprovenBounds;
        }
    }

    // Re-derive `loop_kind` and `can_rewrite_now` independently.
    const d_loop_kind: LoopKind = if (cand.elem_kind.isFloat())
        .float_elemwise_map
    else if (d_overflow != .none)
        .int_checked_guarded
    else if (d_stores.items.len > 0)
        .int_elemwise_map
    else
        .int_reduction;

    var d_can_rewrite = (d_loop_kind == .int_reduction or d_loop_kind == .int_elemwise_map) and
        cand.elem_kind.toVectorLayoutIdx() != null;
    if (d_can_rewrite and d_loads.items.len > 0 and !cand.elem_kind.canEmitSimdLoadNow()) d_can_rewrite = false;
    if (d_can_rewrite and d_stores.items.len > 0 and !cand.elem_kind.canEmitSimdStoreNow()) d_can_rewrite = false;
    if (d_can_rewrite) {
        for (d_ops.items) |op| {
            switch (op.kind) {
                .binary => {
                    if (mapScalarBinaryToSimd(op.op.?, cand.elem_kind) == null) d_can_rewrite = false;
                },
                .unary => {
                    if (mapScalarUnaryToSimd(op.op.?, cand.elem_kind) == null) d_can_rewrite = false;
                },
                .load, .store, .reduction_update, .copy_local, .literal => {},
            }
        }
    }

    // 7) Exact structural equality check between independently re-derived plan and `cand`.
    if (!cand.proven_in_bounds) return error.UnprovenBounds;
    if (cand.overflow_mode != d_overflow) return error.PlanMetadataMismatch;
    if (cand.loop_kind != d_loop_kind) return error.PlanMetadataMismatch;
    if (cand.can_rewrite_now != d_can_rewrite) return error.InvalidRewriteEligibility;

    if (cand.loads.len != d_loads.items.len) return error.PlanMetadataMismatch;
    for (cand.loads, d_loads.items) |a, b| {
        if (@backingInt(a.stmt) != @backingInt(b.stmt) or
            @backingInt(a.target) != @backingInt(b.target) or
            @backingInt(a.list_local) != @backingInt(b.list_local) or
            a.elem_kind != b.elem_kind)
        {
            return error.PlanMetadataMismatch;
        }
    }

    if (cand.stores.len != d_stores.items.len) return error.PlanMetadataMismatch;
    for (cand.stores, d_stores.items) |a, b| {
        if (a.param_index != b.param_index or
            @backingInt(a.param_local) != @backingInt(b.param_local) or
            @backingInt(a.store_stmt) != @backingInt(b.store_stmt) or
            @backingInt(a.value_local) != @backingInt(b.value_local) or
            @backingInt(a.result_local) != @backingInt(b.result_local) or
            a.elem_kind != b.elem_kind or
            a.same_index_inplace != b.same_index_inplace)
        {
            return error.PlanMetadataMismatch;
        }
    }

    if (cand.reductions.len != d_reds.items.len) return error.PlanMetadataMismatch;
    for (cand.reductions, d_reds.items) |a, b| {
        if (a.param_index != b.param_index or
            @backingInt(a.param_local) != @backingInt(b.param_local) or
            a.op != b.op or
            a.elem_kind != b.elem_kind or
            @backingInt(a.update_stmt) != @backingInt(b.update_stmt) or
            @backingInt(a.rhs_local) != @backingInt(b.rhs_local) or
            @backingInt(a.result_local) != @backingInt(b.result_local))
        {
            return error.PlanMetadataMismatch;
        }
    }

    if (cand.body_ops.len != d_ops.items.len) return error.PlanMetadataMismatch;
    for (cand.body_ops, d_ops.items) |a, b| {
        if (@backingInt(a.stmt) != @backingInt(b.stmt) or
            a.kind != b.kind or
            a.op != b.op or
            @backingInt(a.target) != @backingInt(b.target) or
            !optLocalEqual(a.arg0, b.arg0) or
            !optLocalEqual(a.arg1, b.arg1) or
            !literalValueEqual(a.literal_value, b.literal_value))
        {
            return error.PlanMetadataMismatch;
        }
    }
}

/// Rewrite all immediately vectorizable integer loops in `plan` directly inside `store`,
/// emitting a 128-bit SIMD main loop (`LowLevel.simd_*`) and preserving the original scalar
/// loop verbatim as the `< W`-element epilogue.
pub fn rewritePlan(
    allocator: Allocator,
    store: *LirStore,
    plan: *const Plan,
) Allocator.Error!usize {
    var rewritten: usize = 0;
    for (plan.candidates) |cand| {
        if (!cand.can_rewrite_now) continue;
        try rewriteIntegerLoop(allocator, store, &cand);
        rewritten += 1;
    }
    return rewritten;
}

fn findMaxJoinId(allocator: Allocator, store: *const LirStore, proc_id: LirProcSpecId) Allocator.Error!u32 {
    const spec = store.getProcSpec(proc_id);
    const root = spec.body.get() orelse return 0;
    var max_id: u32 = 0;
    var seen = std.AutoHashMap(u32, void).init(allocator);
    defer seen.deinit();
    var stack: std.ArrayList(CFStmtId) = .empty;
    defer stack.deinit(allocator);
    try stack.append(allocator, root);
    while (stack.pop()) |sid| {
        if ((try seen.getOrPut(@backingInt(sid))).found_existing) continue;
        const cf = store.getCFStmt(sid);
        if (cf == .join) {
            const raw = @backingInt(cf.join.id);
            if (raw > max_id) max_id = raw;
            try stack.append(allocator, cf.join.body);
        }
        const Visit = struct {
            alloc: Allocator,
            st: *std.ArrayList(CFStmtId),
            fn visit(ctx: @This(), succ: CFStmtId) Allocator.Error!void {
                try ctx.st.append(ctx.alloc, succ);
            }
        };
        try BodyClone.forEachFlowSuccessor(store, cf, Visit{ .alloc = allocator, .st = &stack }, Visit.visit);
    }
    return max_id;
}

fn rewriteIntegerLoop(
    allocator: Allocator,
    store: *LirStore,
    cand: *const VectorLoopCandidate,
) Allocator.Error!void {
    const vec_layout = cand.elem_kind.toVectorLayoutIdx() orelse return;
    const scalar_layout = cand.elem_kind.toScalarLayoutIdx();
    const lanes: u64 = cand.lanes;
    const elem_bytes: u64 = cand.elem_kind.elemBytes();
    const origin: StmtOrigin = store.stmtOrigin(cand.join_stmt);
    const first_new_local = store.getLocals().len;

    const max_join = try findMaxJoinId(allocator, store, cand.proc);
    const vec_join_id: JoinPointId = @fromBackingInt(max_join + 1);

    const iv_vec = try store.addLocal(.{ .layout_idx = .u64 });
    var vec_params: std.ArrayList(LocalId) = .empty;
    defer vec_params.deinit(allocator);
    try vec_params.append(allocator, iv_vec);

    const red_vec_params = try allocator.alloc(LocalId, cand.reductions.len);
    defer allocator.free(red_vec_params);
    for (0..cand.reductions.len) |ri| {
        red_vec_params[ri] = try store.addLocal(.{ .layout_idx = vec_layout });
        try vec_params.append(allocator, red_vec_params[ri]);
    }

    const dst_vec_params = try allocator.alloc(LocalId, cand.stores.len);
    defer allocator.free(dst_vec_params);
    for (cand.stores, 0..) |st, si| {
        const list_lay = store.getLocal(st.param_local).layout_idx;
        dst_vec_params[si] = try store.addLocal(.{ .layout_idx = list_lay });
        try vec_params.append(allocator, dst_vec_params[si]);
    }

    var body_def_set = std.AutoHashMap(u32, void).init(allocator);
    defer body_def_set.deinit();
    for (cand.body_ops) |op| {
        try body_def_set.put(@backingInt(op.target), {});
    }
    var inv_splats = std.AutoHashMap(u32, LocalId).init(allocator);
    defer inv_splats.deinit();
    var inv_order: std.ArrayList(LocalId) = .empty;
    defer inv_order.deinit(allocator);

    for (cand.body_ops) |op| {
        switch (op.kind) {
            .unary, .binary, .copy_local => {
                for ([_]?LocalId{ op.arg0, op.arg1 }) |maybe_arg| {
                    const a = maybe_arg orelse continue;
                    if (!body_def_set.contains(@backingInt(a))) {
                        const gop = try inv_splats.getOrPut(@backingInt(a));
                        if (!gop.found_existing) {
                            gop.value_ptr.* = try store.addLocal(.{ .layout_idx = vec_layout });
                            try inv_order.append(allocator, a);
                        }
                    }
                }
            },
            .reduction_update => {
                const rhs = op.arg1.?;
                if (!body_def_set.contains(@backingInt(rhs))) {
                    const gop = try inv_splats.getOrPut(@backingInt(rhs));
                    if (!gop.found_existing) {
                        gop.value_ptr.* = try store.addLocal(.{ .layout_idx = vec_layout });
                        try inv_order.append(allocator, rhs);
                    }
                }
            },
            .store => {
                const v = op.arg1.?;
                if (!body_def_set.contains(@backingInt(v))) {
                    const gop = try inv_splats.getOrPut(@backingInt(v));
                    if (!gop.found_existing) {
                        gop.value_ptr.* = try store.addLocal(.{ .layout_idx = vec_layout });
                        try inv_order.append(allocator, v);
                    }
                }
            },
            .load, .literal => {},
        }
    }

    // Build SIMD exit tail: combine vector accumulators into join params, move
    // destination lists back into join params, update `iv_local`, and jump to
    // the original scalar epilogue `cand.join_id`.
    var exit_tail: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = cand.join_id } }, origin);

    for (cand.stores, 0..) |st, si| {
        exit_tail = try store.addCFStmt(.{ .set_local = .{
            .target = st.param_local,
            .value = dst_vec_params[si],
            .mode = .initialize_join_param,
            .next = exit_tail,
        } }, origin);
    }

    exit_tail = try store.addCFStmt(.{ .set_local = .{
        .target = cand.iv_local,
        .value = iv_vec,
        .mode = .initialize_join_param,
        .next = exit_tail,
    } }, origin);

    for (cand.reductions, 0..) |red, ri| {
        // Read `red.param_local` directly (already initialized by `j.remainder` before
        // `entry_jump` and untouched during `vec_join`), never re-reading `param_inits`.
        const init_acc = red.param_local;
        const combined = try store.addLocal(.{ .layout_idx = scalar_layout });
        exit_tail = try store.addCFStmt(.{ .set_local = .{
            .target = red.param_local,
            .value = combined,
            .mode = .initialize_join_param,
            .next = exit_tail,
        } }, origin);

        // `simd_sum_lanes_wrap` is defined strictly for 64-bit lanes (`u64x2`/`i64x2`);
        // narrower widths and non-add ops use explicit `simd_get_lane_unchecked` folds.
        if (red.op == .add_wrap and (cand.elem_kind == .u64 or cand.elem_kind == .i64)) {
            const hsum = try store.addLocal(.{ .layout_idx = scalar_layout });
            exit_tail = try store.addLowLevelStmt(
                combined,
                .num_int_add_wrap,
                &.{ init_acc, hsum },
                exit_tail,
                origin,
            );
            exit_tail = try store.addLowLevelStmt(
                hsum,
                .simd_sum_lanes_wrap,
                &.{red_vec_params[ri]},
                exit_tail,
                origin,
            );
        } else {
            const lane_accs = try allocator.alloc(LocalId, lanes);
            defer allocator.free(lane_accs);
            for (0..lanes) |li| {
                lane_accs[li] = if (li + 1 == lanes) combined else try store.addLocal(.{ .layout_idx = scalar_layout });
            }
            var li: usize = lanes;
            while (li > 0) {
                li -= 1;
                const lane_idx_local = try store.addLocal(.{ .layout_idx = .u8 });
                const lane_val_local = try store.addLocal(.{ .layout_idx = scalar_layout });
                const prev_acc = if (li == 0) init_acc else lane_accs[li - 1];
                exit_tail = try store.addLowLevelStmt(
                    lane_accs[li],
                    red.op.toScalarOp(),
                    &.{ prev_acc, lane_val_local },
                    exit_tail,
                    origin,
                );
                exit_tail = try store.addLowLevelStmt(
                    lane_val_local,
                    .simd_get_lane_unchecked,
                    &.{ red_vec_params[ri], lane_idx_local },
                    exit_tail,
                    origin,
                );
                exit_tail = try store.addCFStmt(.{ .assign_literal = .{
                    .target = lane_idx_local,
                    .value = .{ .i64_literal = .{ .value = @intCast(li), .layout_idx = .u8 } },
                    .next = exit_tail,
                } }, origin);
            }
        }
    }

    var vec_map = std.AutoHashMap(u32, LocalId).init(allocator);
    defer vec_map.deinit();

    const red_next_locals = try allocator.alloc(LocalId, cand.reductions.len);
    defer allocator.free(red_next_locals);
    const dst_next_locals = try allocator.alloc(LocalId, cand.stores.len);
    defer allocator.free(dst_next_locals);

    const iv_vec_step = try store.addLocal(.{ .layout_idx = .u64 });
    const iv_vec_next = try store.addLocal(.{ .layout_idx = .u64 });

    const VecEmitted = struct {
        kind: enum {
            load,
            store,
            unary,
            binary,
            reduction,
            copy,
            literal_splat,
        },
        op: LowLevel,
        target: LocalId,
        a0: LocalId,
        a1: ?LocalId,
        lit_val: ?LIR.LiteralValue,
    };
    var emitted: std.ArrayList(VecEmitted) = .empty;
    defer emitted.deinit(allocator);

    for (cand.body_ops) |op| {
        switch (op.kind) {
            .load => {
                const v_dst = try store.addLocal(.{ .layout_idx = vec_layout });
                try vec_map.put(@backingInt(op.target), v_dst);
                var list_src = op.arg0.?;
                for (cand.stores, 0..) |st, si| {
                    if (@backingInt(list_src) == @backingInt(st.param_local)) {
                        list_src = dst_vec_params[si];
                        break;
                    }
                }
                try emitted.append(allocator, .{
                    .kind = .load,
                    .op = .simd_load_16_unchecked,
                    .target = v_dst,
                    .a0 = list_src,
                    .a1 = iv_vec,
                    .lit_val = null,
                });
            },
            .literal => {
                const v_dst = try store.addLocal(.{ .layout_idx = vec_layout });
                try vec_map.put(@backingInt(op.target), v_dst);
                try emitted.append(allocator, .{
                    .kind = .literal_splat,
                    .op = .simd_splat,
                    .target = v_dst,
                    .a0 = op.target,
                    .a1 = null,
                    .lit_val = op.literal_value,
                });
            },
            .copy_local => {
                const v_src = vec_map.get(@backingInt(op.arg0.?)) orelse inv_splats.get(@backingInt(op.arg0.?)).?;
                const v_dst = try store.addLocal(.{ .layout_idx = vec_layout });
                try vec_map.put(@backingInt(op.target), v_dst);
                try emitted.append(allocator, .{
                    .kind = .copy,
                    .op = .simd_splat,
                    .target = v_dst,
                    .a0 = v_src,
                    .a1 = null,
                    .lit_val = null,
                });
            },
            .unary => {
                const v_src = vec_map.get(@backingInt(op.arg0.?)) orelse inv_splats.get(@backingInt(op.arg0.?)).?;
                const v_dst = try store.addLocal(.{ .layout_idx = vec_layout });
                try vec_map.put(@backingInt(op.target), v_dst);
                try emitted.append(allocator, .{
                    .kind = .unary,
                    .op = mapScalarUnaryToSimd(op.op.?, cand.elem_kind).?,
                    .target = v_dst,
                    .a0 = v_src,
                    .a1 = null,
                    .lit_val = null,
                });
            },
            .binary => {
                const va0 = vec_map.get(@backingInt(op.arg0.?)) orelse inv_splats.get(@backingInt(op.arg0.?)).?;
                const va1 = vec_map.get(@backingInt(op.arg1.?)) orelse inv_splats.get(@backingInt(op.arg1.?)).?;
                const v_dst = try store.addLocal(.{ .layout_idx = vec_layout });
                try vec_map.put(@backingInt(op.target), v_dst);
                try emitted.append(allocator, .{
                    .kind = .binary,
                    .op = mapScalarBinaryToSimd(op.op.?, cand.elem_kind).?,
                    .target = v_dst,
                    .a0 = va0,
                    .a1 = va1,
                    .lit_val = null,
                });
            },
            .reduction_update => {
                var r_idx: usize = 0;
                for (cand.reductions, 0..) |r, idx| {
                    if (@backingInt(r.update_stmt) == @backingInt(op.stmt)) {
                        r_idx = idx;
                        break;
                    }
                }
                const v_rhs = vec_map.get(@backingInt(op.arg1.?)) orelse inv_splats.get(@backingInt(op.arg1.?)).?;
                const v_next = try store.addLocal(.{ .layout_idx = vec_layout });
                red_next_locals[r_idx] = v_next;
                try emitted.append(allocator, .{
                    .kind = .reduction,
                    .op = cand.reductions[r_idx].op.toSimdOp(),
                    .target = v_next,
                    .a0 = red_vec_params[r_idx],
                    .a1 = v_rhs,
                    .lit_val = null,
                });
            },
            .store => {
                var s_idx: usize = 0;
                for (cand.stores, 0..) |st, idx| {
                    if (@backingInt(st.store_stmt) == @backingInt(op.stmt)) {
                        s_idx = idx;
                        break;
                    }
                }
                const v_val = vec_map.get(@backingInt(op.arg1.?)) orelse inv_splats.get(@backingInt(op.arg1.?)).?;
                const list_lay = store.getLocal(cand.stores[s_idx].param_local).layout_idx;
                const dst_next = try store.addLocal(.{ .layout_idx = list_lay });
                dst_next_locals[s_idx] = dst_next;
                try emitted.append(allocator, .{
                    .kind = .store,
                    .op = .simd_store_16_unchecked,
                    .target = dst_next,
                    .a0 = v_val,
                    .a1 = dst_vec_params[s_idx],
                    .lit_val = null,
                });
            },
        }
    }

    var vbody: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = vec_join_id } }, origin);

    for (0..cand.stores.len) |si| {
        vbody = try store.addCFStmt(.{ .set_local = .{
            .target = dst_vec_params[si],
            .value = dst_next_locals[si],
            .mode = .initialize_join_param,
            .next = vbody,
        } }, origin);
    }
    for (0..cand.reductions.len) |ri| {
        vbody = try store.addCFStmt(.{ .set_local = .{
            .target = red_vec_params[ri],
            .value = red_next_locals[ri],
            .mode = .initialize_join_param,
            .next = vbody,
        } }, origin);
    }
    vbody = try store.addCFStmt(.{ .set_local = .{
        .target = iv_vec,
        .value = iv_vec_next,
        .mode = .initialize_join_param,
        .next = vbody,
    } }, origin);
    vbody = try store.addLowLevelStmt(
        iv_vec_next,
        .num_int_add_proven_cannot_overflow,
        &.{ iv_vec, iv_vec_step },
        vbody,
        origin,
    );
    vbody = try store.addCFStmt(.{ .assign_literal = .{
        .target = iv_vec_step,
        .value = .{ .i64_literal = .{ .value = @intCast(lanes), .layout_idx = .u64 } },
        .next = vbody,
    } }, origin);

    var ei: usize = emitted.items.len;
    while (ei > 0) {
        ei -= 1;
        const em = emitted.items[ei];
        switch (em.kind) {
            .load, .binary, .reduction => {
                vbody = try store.addLowLevelStmt(em.target, em.op, &.{ em.a0, em.a1.? }, vbody, origin);
            },
            .unary => {
                vbody = try store.addLowLevelStmt(em.target, em.op, &.{em.a0}, vbody, origin);
            },
            .copy => {
                vbody = try store.addCFStmt(.{ .assign_ref = .{
                    .target = em.target,
                    .op = .{ .kind = .local, .source = em.a0 },
                    .next = vbody,
                } }, origin);
            },
            .literal_splat => {
                const tmp_scalar = try store.addLocal(.{ .layout_idx = scalar_layout });
                vbody = try store.addLowLevelStmt(em.target, .simd_splat, &.{tmp_scalar}, vbody, origin);
                vbody = try store.addCFStmt(.{ .assign_literal = .{
                    .target = tmp_scalar,
                    .value = em.lit_val.?,
                    .next = vbody,
                } }, origin);
            },
            .store => {
                // Leave `extra = .none` so ARC insertion computes uniqueness cleanly and
                // `ArcCertify` never sees a forged unique-birth claim (P0-1).
                std.debug.assert(elem_bytes == 1);
                vbody = try store.addLowLevelStmt(
                    em.target,
                    .simd_store_16_unchecked,
                    &.{ em.a0, em.a1.?, iv_vec },
                    vbody,
                    origin,
                );
            },
        }
    }

    const vec_end = try store.addLocal(.{ .layout_idx = .u64 });
    const vcond = try store.addLocal(.{ .layout_idx = .bool });
    const vswitch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = vcond,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = vbody }}),
        .default_branch = exit_tail,
    } }, origin);
    const vheader = try store.addLowLevelStmt(vcond, .num_is_lt, &.{ iv_vec, vec_end }, vswitch, origin);

    // Move `st.param_local` (NOT `param_inits`) into `dst_vec_params[si]` so the list
    // has a single linear owner across `j.remainder -> vec_join -> scalar epilogue` (P0-1).
    var enter_vec: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = vec_join_id } }, origin);
    for (cand.stores, 0..) |st, si| {
        enter_vec = try store.addCFStmt(.{ .set_local = .{
            .target = dst_vec_params[si],
            .value = st.param_local,
            .mode = .initialize_join_param,
            .next = enter_vec,
        } }, origin);
    }
    for (cand.reductions, 0..) |red, ri| {
        const id_scalar = try store.addLocal(.{ .layout_idx = scalar_layout });
        const id_vec = try store.addLocal(.{ .layout_idx = vec_layout });
        enter_vec = try store.addCFStmt(.{ .set_local = .{
            .target = red_vec_params[ri],
            .value = id_vec,
            .mode = .initialize_join_param,
            .next = enter_vec,
        } }, origin);
        enter_vec = try store.addLowLevelStmt(id_vec, .simd_splat, &.{id_scalar}, enter_vec, origin);
        enter_vec = try store.addCFStmt(.{ .assign_literal = .{
            .target = id_scalar,
            .value = .{ .i64_literal = .{ .value = red.op.identityBits(cand.elem_kind), .layout_idx = scalar_layout } },
            .next = enter_vec,
        } }, origin);
    }
    enter_vec = try store.addCFStmt(.{ .set_local = .{
        .target = iv_vec,
        .value = cand.iv_local,
        .mode = .initialize_join_param,
        .next = enter_vec,
    } }, origin);

    var ii: usize = inv_order.items.len;
    while (ii > 0) {
        ii -= 1;
        const inv_local = inv_order.items[ii];
        const v_inv = inv_splats.get(@backingInt(inv_local)).?;
        enter_vec = try store.addLowLevelStmt(v_inv, .simd_splat, &.{inv_local}, enter_vec, origin);
    }

    const count_local = try store.addLocal(.{ .layout_idx = .u64 });
    const mask_local = try store.addLocal(.{ .layout_idx = .u64 });
    const rem_local = try store.addLocal(.{ .layout_idx = .u64 });
    enter_vec = try store.addLowLevelStmt(vec_end, .num_int_sub_wrap, &.{ cand.limit_local, rem_local }, enter_vec, origin);
    enter_vec = try store.addLowLevelStmt(rem_local, .num_bitwise_and, &.{ count_local, mask_local }, enter_vec, origin);
    enter_vec = try store.addCFStmt(.{ .assign_literal = .{
        .target = mask_local,
        .value = .{ .i64_literal = .{ .value = @intCast(lanes - 1), .layout_idx = .u64 } },
        .next = enter_vec,
    } }, origin);
    enter_vec = try store.addLowLevelStmt(count_local, .num_int_sub_wrap, &.{ cand.limit_local, cand.iv_local }, enter_vec, origin);

    const vec_join_node = try store.addCFStmt(.{ .join = .{
        .id = vec_join_id,
        .params = try store.addLocalSpan(vec_params.items),
        .body = vheader,
        .remainder = enter_vec,
    } }, origin);

    const direct_scalar_jump = try store.addCFStmt(.{ .jump = .{ .target = cand.join_id } }, origin);
    const has_iters = try store.addLocal(.{ .layout_idx = .bool });
    const guard_switch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = has_iters,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = vec_join_node }}),
        .default_branch = direct_scalar_jump,
    } }, origin);

    try store.replaceCFStmt(cand.entry_jump, .{ .assign_low_level = .{
        .target = has_iters,
        .op = .num_is_lt,
        .rc_effect = try store.addRcEffect(LowLevel.num_is_lt.rcEffect()),
        .args = try store.addLocalSpan(&.{ cand.iv_local, cand.limit_local }),
        .next = guard_switch,
    } }, origin);

    // Keep `proc.frame_locals` complete, unique, and sorted ascending for ARC.
    const total_locals_after = store.getLocals().len;
    if (total_locals_after > first_new_local) {
        const spec = store.getProcSpec(cand.proc);
        const existing_frame = store.getLocalSpan(spec.frame_locals);
        var combined: std.ArrayList(LocalId) = .empty;
        defer combined.deinit(allocator);
        try combined.ensureTotalCapacity(allocator, existing_frame.len + (total_locals_after - first_new_local));
        for (0..existing_frame.len) |i| {
            combined.appendAssumeCapacity(GuardedList.at(existing_frame, i));
        }
        for (first_new_local..total_locals_after) |li| {
            combined.appendAssumeCapacity(@fromBackingInt(@intCast(li)));
        }
        const new_frame_span = try store.addLocalSpan(combined.items);
        store.getProcSpecPtr(cand.proc).frame_locals = new_frame_span;
    }
}

const testing = std.testing;
const Arc = @import("arc.zig");

const TestEnv = struct {
    store: LirStore,
    layouts: layout_mod.Store,
};

fn initTestEnv(allocator: Allocator) Allocator.Error!TestEnv {
    const store = LirStore.init(allocator);
    const layouts = try layout_mod.Store.init(allocator, .u64);
    return .{ .store = store, .layouts = layouts };
}

fn addTestProc(
    store: *LirStore,
    params: []const LocalId,
    ret_layout: layout_mod.Idx,
    body: CFStmtId,
) Allocator.Error!LirProcSpecId {
    const n_locals = store.getLocals().len;
    var all_locals: std.ArrayList(LocalId) = .empty;
    defer all_locals.deinit(store.allocator);
    try all_locals.ensureTotalCapacity(store.allocator, n_locals);
    for (0..n_locals) |i| {
        all_locals.appendAssumeCapacity(@fromBackingInt(@intCast(i)));
    }
    return store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = .{ .bytes = @splat(0) },
        .args = try store.addLocalSpan(params),
        .frame_locals = try store.addLocalSpan(all_locals.items),
        .ret_layout = ret_layout,
        .body = .some(body),
    }, .none);
}

fn makeListLayout(layouts: *layout_mod.Store, elem: layout_mod.Idx) Allocator.Error!layout_mod.Idx {
    return layouts.insertLayout(layout_mod.Layout.list(elem));
}

test "recognizes, certifies, rewrites, and ARC-certifies u32 sum reduction loop" {
    const allocator = testing.allocator;
    var env = try initTestEnv(allocator);
    defer env.store.deinit();
    defer env.layouts.deinit();

    const list_u32 = try makeListLayout(&env.layouts, .u32);
    const xs = try env.store.addLocal(.{ .layout_idx = list_u32 });
    const limit = try env.store.addLocal(.{ .layout_idx = .u64 });
    const zero_iv = try env.store.addLocal(.{ .layout_idx = .u64 });
    const zero_acc = try env.store.addLocal(.{ .layout_idx = .u32 });
    const iv = try env.store.addLocal(.{ .layout_idx = .u64 });
    const acc = try env.store.addLocal(.{ .layout_idx = .u32 });
    const cond = try env.store.addLocal(.{ .layout_idx = .bool });
    const elem = try env.store.addLocal(.{ .layout_idx = .u32 });
    const acc_next = try env.store.addLocal(.{ .layout_idx = .u32 });
    const one = try env.store.addLocal(.{ .layout_idx = .u64 });
    const iv_next = try env.store.addLocal(.{ .layout_idx = .u64 });

    const join_id: JoinPointId = @fromBackingInt(1);
    const origin: StmtOrigin = .test_fixture;

    const backedge = try env.store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
    const set_acc_b = try env.store.addCFStmt(.{ .set_local = .{ .target = acc, .value = acc_next, .mode = .initialize_join_param, .next = backedge } }, origin);
    const set_iv_b = try env.store.addCFStmt(.{ .set_local = .{ .target = iv, .value = iv_next, .mode = .initialize_join_param, .next = set_acc_b } }, origin);
    const step_stmt = try env.store.addLowLevelStmt(iv_next, .num_int_add_proven_cannot_overflow, &.{ iv, one }, set_iv_b, origin);
    const lit_one = try env.store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = step_stmt } }, origin);
    const add_stmt = try env.store.addLowLevelStmt(acc_next, .num_int_add_wrap, &.{ acc, elem }, lit_one, origin);
    const load_stmt = try env.store.addLowLevelStmt(elem, .list_get_unsafe, &.{ xs, iv }, add_stmt, origin);

    const exit_ret = try env.store.addCFStmt(.{ .ret = .{ .value = acc } }, origin);
    const hdr_sw = try env.store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try env.store.addCFSwitchBranches(&.{.{ .value = 1, .body = load_stmt }}),
        .default_branch = exit_ret,
    } }, origin);
    const cond_stmt = try env.store.addLowLevelStmt(cond, .num_is_lt, &.{ iv, limit }, hdr_sw, origin);

    const entry_jump = try env.store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
    const set_acc_0 = try env.store.addCFStmt(.{ .set_local = .{ .target = acc, .value = zero_acc, .mode = .initialize_join_param, .next = entry_jump } }, origin);
    const set_iv_0 = try env.store.addCFStmt(.{ .set_local = .{ .target = iv, .value = zero_iv, .mode = .initialize_join_param, .next = set_acc_0 } }, origin);
    const join_stmt = try env.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try env.store.addLocalSpan(&.{ iv, acc }),
        .body = cond_stmt,
        .remainder = set_iv_0,
    } }, origin);
    const init_acc_stmt = try env.store.addCFStmt(.{ .assign_literal = .{ .target = zero_acc, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u32 } }, .next = join_stmt } }, origin);
    const init_iv_stmt = try env.store.addCFStmt(.{ .assign_literal = .{ .target = zero_iv, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = init_acc_stmt } }, origin);
    const len_stmt = try env.store.addLowLevelStmt(limit, .list_len, &.{xs}, init_iv_stmt, origin);

    const proc_id = try addTestProc(&env.store, &.{xs}, .u32, len_stmt);

    var plan = try analyzeProc(allocator, &env.store, &env.layouts, proc_id);
    defer plan.deinit(allocator);

    try testing.expectEqual(@as(usize, 1), plan.candidates.len);
    try testing.expectEqual(LoopKind.int_reduction, plan.candidates[0].loop_kind);
    try testing.expectEqual(ElemKind.u32, plan.candidates[0].elem_kind);
    try testing.expectEqual(@as(u8, 4), plan.candidates[0].lanes);
    try testing.expect(plan.candidates[0].can_rewrite_now);

    try verifyPlan(allocator, &env.store, &env.layouts, &plan);

    const rewritten = try rewritePlan(allocator, &env.store, &plan);
    try testing.expectEqual(@as(usize, 1), rewritten);

    // Run real ARC insertion + ArcCertify on the rewritten SIMD LIR.
    _ = try Arc.insert(&env.store, &env.layouts, .{ .roots = &.{proc_id}, .prove_uniqueness = true });
}

test "recognizes, rewrites, and ARC-certifies u8 in-place map behind dominating switch_stmt (P0-1 & P2)" {
    const allocator = testing.allocator;
    var env = try initTestEnv(allocator);
    defer env.store.deinit();
    defer env.layouts.deinit();

    const list_u8 = try makeListLayout(&env.layouts, .u8);
    const dst_in = try env.store.addLocal(.{ .layout_idx = list_u8 });
    const is_uniq = try env.store.addLocal(.{ .layout_idx = .bool });
    const limit = try env.store.addLocal(.{ .layout_idx = .u64 });
    const zero_iv = try env.store.addLocal(.{ .layout_idx = .u64 });
    const iv = try env.store.addLocal(.{ .layout_idx = .u64 });
    const dst = try env.store.addLocal(.{ .layout_idx = list_u8 });
    const cond = try env.store.addLocal(.{ .layout_idx = .bool });
    const elem = try env.store.addLocal(.{ .layout_idx = .u8 });
    const c1 = try env.store.addLocal(.{ .layout_idx = .u8 });
    const sum = try env.store.addLocal(.{ .layout_idx = .u8 });
    const dst_next = try env.store.addLocal(.{ .layout_idx = list_u8 });
    const one = try env.store.addLocal(.{ .layout_idx = .u64 });
    const iv_next = try env.store.addLocal(.{ .layout_idx = .u64 });

    const join_id: JoinPointId = @fromBackingInt(1);
    const origin: StmtOrigin = .test_fixture;

    const backedge = try env.store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
    const set_dst_b = try env.store.addCFStmt(.{ .set_local = .{ .target = dst, .value = dst_next, .mode = .initialize_join_param, .next = backedge } }, origin);
    const set_iv_b = try env.store.addCFStmt(.{ .set_local = .{ .target = iv, .value = iv_next, .mode = .initialize_join_param, .next = set_dst_b } }, origin);
    const step_stmt = try env.store.addLowLevelStmt(iv_next, .num_int_add_proven_cannot_overflow, &.{ iv, one }, set_iv_b, origin);
    const lit_one = try env.store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = step_stmt } }, origin);
    const store_stmt = try env.store.addLowLevelStmt(dst_next, .list_set_in_place_unsafe, &.{ dst, iv, sum }, lit_one, origin);
    const add_stmt = try env.store.addLowLevelStmt(sum, .num_int_add_wrap, &.{ elem, c1 }, store_stmt, origin);
    const lit_c1 = try env.store.addCFStmt(.{ .assign_literal = .{ .target = c1, .value = .{ .i64_literal = .{ .value = 7, .layout_idx = .u8 } }, .next = add_stmt } }, origin);
    const load_stmt = try env.store.addLowLevelStmt(elem, .list_get_unsafe, &.{ dst, iv }, lit_c1, origin);

    const exit_ret = try env.store.addCFStmt(.{ .ret = .{ .value = dst } }, origin);
    const hdr_sw = try env.store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try env.store.addCFSwitchBranches(&.{.{ .value = 1, .body = load_stmt }}),
        .default_branch = exit_ret,
    } }, origin);
    const cond_stmt = try env.store.addLowLevelStmt(cond, .num_is_lt, &.{ iv, limit }, hdr_sw, origin);

    const entry_jump = try env.store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
    const set_dst_0 = try env.store.addCFStmt(.{ .set_local = .{ .target = dst, .value = dst_in, .mode = .initialize_join_param, .next = entry_jump } }, origin);
    const set_iv_0 = try env.store.addCFStmt(.{ .set_local = .{ .target = iv, .value = zero_iv, .mode = .initialize_join_param, .next = set_dst_0 } }, origin);
    const join_stmt = try env.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try env.store.addLocalSpan(&.{ iv, dst }),
        .body = cond_stmt,
        .remainder = set_iv_0,
    } }, origin);
    const init_iv_stmt = try env.store.addCFStmt(.{ .assign_literal = .{ .target = zero_iv, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = join_stmt } }, origin);
    const fallback_ret = try env.store.addCFStmt(.{ .ret = .{ .value = dst_in } }, origin);
    const guard_sw = try env.store.addCFStmt(.{ .switch_stmt = .{
        .cond = is_uniq,
        .branches = try env.store.addCFSwitchBranches(&.{.{ .value = 1, .body = init_iv_stmt }}),
        .default_branch = fallback_ret,
    } }, origin);
    const len_stmt = try env.store.addLowLevelStmt(limit, .list_len, &.{dst_in}, guard_sw, origin);

    const proc_id = try addTestProc(&env.store, &.{ dst_in, is_uniq }, list_u8, len_stmt);

    var plan = try analyzeProc(allocator, &env.store, &env.layouts, proc_id);
    defer plan.deinit(allocator);

    try testing.expectEqual(@as(usize, 1), plan.candidates.len);
    try testing.expectEqual(LoopKind.int_elemwise_map, plan.candidates[0].loop_kind);
    try testing.expectEqual(ElemKind.u8, plan.candidates[0].elem_kind);
    try testing.expect(plan.candidates[0].can_rewrite_now);
    try testing.expect(plan.candidates[0].stores[0].same_index_inplace);

    try verifyPlan(allocator, &env.store, &env.layouts, &plan);
    const rewritten = try rewritePlan(allocator, &env.store, &plan);
    try testing.expectEqual(@as(usize, 1), rewritten);

    // Must pass real ARC insertion and ArcCertify with zero errors!
    _ = try Arc.insert(&env.store, &env.layouts, .{ .roots = &.{proc_id}, .prove_uniqueness = true });
}

test "gates u64 sum reduction to Stage 2B plan (can_rewrite_now == false, P0-2)" {
    const allocator = testing.allocator;
    var env = try initTestEnv(allocator);
    defer env.store.deinit();
    defer env.layouts.deinit();

    const list_u64 = try makeListLayout(&env.layouts, .u64);
    const xs = try env.store.addLocal(.{ .layout_idx = list_u64 });
    const limit = try env.store.addLocal(.{ .layout_idx = .u64 });
    const zero_iv = try env.store.addLocal(.{ .layout_idx = .u64 });
    const zero_acc = try env.store.addLocal(.{ .layout_idx = .u64 });
    const iv = try env.store.addLocal(.{ .layout_idx = .u64 });
    const acc = try env.store.addLocal(.{ .layout_idx = .u64 });
    const cond = try env.store.addLocal(.{ .layout_idx = .bool });
    const elem = try env.store.addLocal(.{ .layout_idx = .u64 });
    const acc_next = try env.store.addLocal(.{ .layout_idx = .u64 });
    const one = try env.store.addLocal(.{ .layout_idx = .u64 });
    const iv_next = try env.store.addLocal(.{ .layout_idx = .u64 });

    const join_id: JoinPointId = @fromBackingInt(1);
    const origin: StmtOrigin = .test_fixture;

    const backedge = try env.store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
    const set_acc_b = try env.store.addCFStmt(.{ .set_local = .{ .target = acc, .value = acc_next, .mode = .initialize_join_param, .next = backedge } }, origin);
    const set_iv_b = try env.store.addCFStmt(.{ .set_local = .{ .target = iv, .value = iv_next, .mode = .initialize_join_param, .next = set_acc_b } }, origin);
    const step_stmt = try env.store.addLowLevelStmt(iv_next, .num_int_add_proven_cannot_overflow, &.{ iv, one }, set_iv_b, origin);
    const lit_one = try env.store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = step_stmt } }, origin);
    const add_stmt = try env.store.addLowLevelStmt(acc_next, .num_int_add_wrap, &.{ acc, elem }, lit_one, origin);
    const load_stmt = try env.store.addLowLevelStmt(elem, .list_get_unsafe, &.{ xs, iv }, add_stmt, origin);

    const exit_ret = try env.store.addCFStmt(.{ .ret = .{ .value = acc } }, origin);
    const hdr_sw = try env.store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try env.store.addCFSwitchBranches(&.{.{ .value = 1, .body = load_stmt }}),
        .default_branch = exit_ret,
    } }, origin);
    const cond_stmt = try env.store.addLowLevelStmt(cond, .num_is_lt, &.{ iv, limit }, hdr_sw, origin);

    const entry_jump = try env.store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
    const set_acc_0 = try env.store.addCFStmt(.{ .set_local = .{ .target = acc, .value = zero_acc, .mode = .initialize_join_param, .next = entry_jump } }, origin);
    const set_iv_0 = try env.store.addCFStmt(.{ .set_local = .{ .target = iv, .value = zero_iv, .mode = .initialize_join_param, .next = set_acc_0 } }, origin);
    const join_stmt = try env.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try env.store.addLocalSpan(&.{ iv, acc }),
        .body = cond_stmt,
        .remainder = set_iv_0,
    } }, origin);
    const init_acc_stmt = try env.store.addCFStmt(.{ .assign_literal = .{ .target = zero_acc, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = join_stmt } }, origin);
    const init_iv_stmt = try env.store.addCFStmt(.{ .assign_literal = .{ .target = zero_iv, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = init_acc_stmt } }, origin);
    const len_stmt = try env.store.addLowLevelStmt(limit, .list_len, &.{xs}, init_iv_stmt, origin);

    const proc_id = try addTestProc(&env.store, &.{xs}, .u64, len_stmt);
    var plan = try analyzeProc(allocator, &env.store, &env.layouts, proc_id);
    defer plan.deinit(allocator);

    try testing.expectEqual(@as(usize, 1), plan.candidates.len);
    try testing.expectEqual(ElemKind.u64, plan.candidates[0].elem_kind);
    try testing.expect(!plan.candidates[0].can_rewrite_now);
    try verifyPlan(allocator, &env.store, &env.layouts, &plan);
    try testing.expectEqual(@as(usize, 0), try rewritePlan(allocator, &env.store, &plan));
}

test "rejects floating-point horizontal reduction (strict IEEE-754)" {
    const allocator = testing.allocator;
    var env = try initTestEnv(allocator);
    defer env.store.deinit();
    defer env.layouts.deinit();

    const list_f64 = try makeListLayout(&env.layouts, .f64);
    const xs = try env.store.addLocal(.{ .layout_idx = list_f64 });
    const limit = try env.store.addLocal(.{ .layout_idx = .u64 });
    const zero_iv = try env.store.addLocal(.{ .layout_idx = .u64 });
    const zero_acc = try env.store.addLocal(.{ .layout_idx = .f64 });
    const iv = try env.store.addLocal(.{ .layout_idx = .u64 });
    const acc = try env.store.addLocal(.{ .layout_idx = .f64 });
    const cond = try env.store.addLocal(.{ .layout_idx = .bool });
    const elem = try env.store.addLocal(.{ .layout_idx = .f64 });
    const acc_next = try env.store.addLocal(.{ .layout_idx = .f64 });
    const one = try env.store.addLocal(.{ .layout_idx = .u64 });
    const iv_next = try env.store.addLocal(.{ .layout_idx = .u64 });

    const join_id: JoinPointId = @fromBackingInt(1);
    const origin: StmtOrigin = .test_fixture;

    const backedge = try env.store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
    const set_acc_b = try env.store.addCFStmt(.{ .set_local = .{ .target = acc, .value = acc_next, .mode = .initialize_join_param, .next = backedge } }, origin);
    const set_iv_b = try env.store.addCFStmt(.{ .set_local = .{ .target = iv, .value = iv_next, .mode = .initialize_join_param, .next = set_acc_b } }, origin);
    const step_stmt = try env.store.addLowLevelStmt(iv_next, .num_int_add_proven_cannot_overflow, &.{ iv, one }, set_iv_b, origin);
    const lit_one = try env.store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = step_stmt } }, origin);
    const add_stmt = try env.store.addLowLevelStmt(acc_next, .num_float_add, &.{ acc, elem }, lit_one, origin);
    const load_stmt = try env.store.addLowLevelStmt(elem, .list_get_unsafe, &.{ xs, iv }, add_stmt, origin);

    const exit_ret = try env.store.addCFStmt(.{ .ret = .{ .value = acc } }, origin);
    const hdr_sw = try env.store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try env.store.addCFSwitchBranches(&.{.{ .value = 1, .body = load_stmt }}),
        .default_branch = exit_ret,
    } }, origin);
    const cond_stmt = try env.store.addLowLevelStmt(cond, .num_is_lt, &.{ iv, limit }, hdr_sw, origin);

    const entry_jump = try env.store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
    const set_acc_0 = try env.store.addCFStmt(.{ .set_local = .{ .target = acc, .value = zero_acc, .mode = .initialize_join_param, .next = entry_jump } }, origin);
    const set_iv_0 = try env.store.addCFStmt(.{ .set_local = .{ .target = iv, .value = zero_iv, .mode = .initialize_join_param, .next = set_acc_0 } }, origin);
    const join_stmt = try env.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try env.store.addLocalSpan(&.{ iv, acc }),
        .body = cond_stmt,
        .remainder = set_iv_0,
    } }, origin);
    const init_acc_stmt = try env.store.addCFStmt(.{ .assign_literal = .{ .target = zero_acc, .value = .{ .f64_literal = 0.0 }, .next = join_stmt } }, origin);
    const init_iv_stmt = try env.store.addCFStmt(.{ .assign_literal = .{ .target = zero_iv, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = init_acc_stmt } }, origin);
    const len_stmt = try env.store.addLowLevelStmt(limit, .list_len, &.{xs}, init_iv_stmt, origin);

    const proc_id = try addTestProc(&env.store, &.{xs}, .f64, len_stmt);
    var plan = try analyzeProc(allocator, &env.store, &env.layouts, proc_id);
    defer plan.deinit(allocator);

    try testing.expectEqual(@as(usize, 0), plan.candidates.len);
}

test "rejects unproven destination bounds on multi-list f64 map" {
    const allocator = testing.allocator;
    var env = try initTestEnv(allocator);
    defer env.store.deinit();
    defer env.layouts.deinit();

    const list_f64 = try makeListLayout(&env.layouts, .f64);
    const src = try env.store.addLocal(.{ .layout_idx = list_f64 });
    const dst_init = try env.store.addLocal(.{ .layout_idx = list_f64 });
    const limit = try env.store.addLocal(.{ .layout_idx = .u64 });
    const zero_iv = try env.store.addLocal(.{ .layout_idx = .u64 });
    const iv = try env.store.addLocal(.{ .layout_idx = .u64 });
    const dst = try env.store.addLocal(.{ .layout_idx = list_f64 });
    const cond = try env.store.addLocal(.{ .layout_idx = .bool });
    const elem = try env.store.addLocal(.{ .layout_idx = .f64 });
    const scaled = try env.store.addLocal(.{ .layout_idx = .f64 });
    const k = try env.store.addLocal(.{ .layout_idx = .f64 });
    const dst_next = try env.store.addLocal(.{ .layout_idx = list_f64 });
    const one = try env.store.addLocal(.{ .layout_idx = .u64 });
    const iv_next = try env.store.addLocal(.{ .layout_idx = .u64 });

    const join_id: JoinPointId = @fromBackingInt(1);
    const origin: StmtOrigin = .test_fixture;

    const backedge = try env.store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
    const set_dst_b = try env.store.addCFStmt(.{ .set_local = .{ .target = dst, .value = dst_next, .mode = .initialize_join_param, .next = backedge } }, origin);
    const set_iv_b = try env.store.addCFStmt(.{ .set_local = .{ .target = iv, .value = iv_next, .mode = .initialize_join_param, .next = set_dst_b } }, origin);
    const step_stmt = try env.store.addLowLevelStmt(iv_next, .num_int_add_proven_cannot_overflow, &.{ iv, one }, set_iv_b, origin);
    const lit_one = try env.store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = step_stmt } }, origin);
    const store_stmt = try env.store.addLowLevelStmt(dst_next, .list_set_in_place_unsafe, &.{ dst, iv, scaled }, lit_one, origin);
    const mul_stmt = try env.store.addLowLevelStmt(scaled, .num_float_mul, &.{ elem, k }, store_stmt, origin);
    const load_stmt = try env.store.addLowLevelStmt(elem, .list_get_unsafe, &.{ src, iv }, mul_stmt, origin);

    const exit_ret = try env.store.addCFStmt(.{ .ret = .{ .value = dst } }, origin);
    const hdr_sw = try env.store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try env.store.addCFSwitchBranches(&.{.{ .value = 1, .body = load_stmt }}),
        .default_branch = exit_ret,
    } }, origin);
    const cond_stmt = try env.store.addLowLevelStmt(cond, .num_is_lt, &.{ iv, limit }, hdr_sw, origin);

    const entry_jump = try env.store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
    const set_dst_0 = try env.store.addCFStmt(.{ .set_local = .{ .target = dst, .value = dst_init, .mode = .initialize_join_param, .next = entry_jump } }, origin);
    const set_iv_0 = try env.store.addCFStmt(.{ .set_local = .{ .target = iv, .value = zero_iv, .mode = .initialize_join_param, .next = set_dst_0 } }, origin);
    const join_stmt = try env.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try env.store.addLocalSpan(&.{ iv, dst }),
        .body = cond_stmt,
        .remainder = set_iv_0,
    } }, origin);
    const init_iv_stmt = try env.store.addCFStmt(.{ .assign_literal = .{ .target = zero_iv, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = join_stmt } }, origin);
    const len_stmt = try env.store.addLowLevelStmt(limit, .list_len, &.{src}, init_iv_stmt, origin);

    const proc_id = try addTestProc(&env.store, &.{ src, dst_init, k }, list_f64, len_stmt);
    var plan = try analyzeProc(allocator, &env.store, &env.layouts, proc_id);
    defer plan.deinit(allocator);

    try testing.expectEqual(@as(usize, 0), plan.candidates.len);
}

test "plans f64x2 in-place map and certifier rejects every corrupted plan field (P0-11..P0-14)" {
    const allocator = testing.allocator;
    var env = try initTestEnv(allocator);
    defer env.store.deinit();
    defer env.layouts.deinit();

    const list_f64 = try makeListLayout(&env.layouts, .f64);
    const xs = try env.store.addLocal(.{ .layout_idx = list_f64 });
    const k = try env.store.addLocal(.{ .layout_idx = .f64 });
    const limit = try env.store.addLocal(.{ .layout_idx = .u64 });
    const zero_iv = try env.store.addLocal(.{ .layout_idx = .u64 });
    const iv = try env.store.addLocal(.{ .layout_idx = .u64 });
    const dst = try env.store.addLocal(.{ .layout_idx = list_f64 });
    const cond = try env.store.addLocal(.{ .layout_idx = .bool });
    const elem = try env.store.addLocal(.{ .layout_idx = .f64 });
    const scaled = try env.store.addLocal(.{ .layout_idx = .f64 });
    const dst_next = try env.store.addLocal(.{ .layout_idx = list_f64 });
    const one = try env.store.addLocal(.{ .layout_idx = .u64 });
    const iv_next = try env.store.addLocal(.{ .layout_idx = .u64 });

    const join_id: JoinPointId = @fromBackingInt(1);
    const origin: StmtOrigin = .test_fixture;

    const backedge = try env.store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
    const set_dst_b = try env.store.addCFStmt(.{ .set_local = .{ .target = dst, .value = dst_next, .mode = .initialize_join_param, .next = backedge } }, origin);
    const set_iv_b = try env.store.addCFStmt(.{ .set_local = .{ .target = iv, .value = iv_next, .mode = .initialize_join_param, .next = set_dst_b } }, origin);
    const step_stmt = try env.store.addLowLevelStmt(iv_next, .num_int_add_proven_cannot_overflow, &.{ iv, one }, set_iv_b, origin);
    const lit_one = try env.store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = step_stmt } }, origin);
    const store_stmt = try env.store.addLowLevelStmt(dst_next, .list_set_in_place_unsafe, &.{ dst, iv, scaled }, lit_one, origin);
    const mul_stmt = try env.store.addLowLevelStmt(scaled, .num_float_mul, &.{ elem, k }, store_stmt, origin);
    const load_stmt = try env.store.addLowLevelStmt(elem, .list_get_unsafe, &.{ dst, iv }, mul_stmt, origin);

    const exit_ret = try env.store.addCFStmt(.{ .ret = .{ .value = dst } }, origin);
    const hdr_sw = try env.store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try env.store.addCFSwitchBranches(&.{.{ .value = 1, .body = load_stmt }}),
        .default_branch = exit_ret,
    } }, origin);
    const cond_stmt = try env.store.addLowLevelStmt(cond, .num_is_lt, &.{ iv, limit }, hdr_sw, origin);

    const entry_jump = try env.store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
    const set_dst_0 = try env.store.addCFStmt(.{ .set_local = .{ .target = dst, .value = xs, .mode = .initialize_join_param, .next = entry_jump } }, origin);
    const set_iv_0 = try env.store.addCFStmt(.{ .set_local = .{ .target = iv, .value = zero_iv, .mode = .initialize_join_param, .next = set_dst_0 } }, origin);
    const join_stmt = try env.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try env.store.addLocalSpan(&.{ iv, dst }),
        .body = cond_stmt,
        .remainder = set_iv_0,
    } }, origin);
    const init_iv_stmt = try env.store.addCFStmt(.{ .assign_literal = .{ .target = zero_iv, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = join_stmt } }, origin);
    const len_stmt = try env.store.addLowLevelStmt(limit, .list_len, &.{xs}, init_iv_stmt, origin);

    const proc_id = try addTestProc(&env.store, &.{ xs, k }, list_f64, len_stmt);
    var plan = try analyzeProc(allocator, &env.store, &env.layouts, proc_id);
    defer plan.deinit(allocator);

    try testing.expectEqual(@as(usize, 1), plan.candidates.len);
    try testing.expectEqual(LoopKind.float_elemwise_map, plan.candidates[0].loop_kind);
    try testing.expect(!plan.candidates[0].can_rewrite_now);
    try verifyPlan(allocator, &env.store, &env.layouts, &plan);

    // Mutation 1: Claiming float loop can_rewrite_now.
    plan.candidates[0].can_rewrite_now = true;
    try testing.expectError(error.InvalidRewriteEligibility, verifyPlan(allocator, &env.store, &env.layouts, &plan));
    plan.candidates[0].can_rewrite_now = false;

    // Mutation 2: Emptying loads (P0-12).
    const saved_loads = plan.candidates[0].loads;
    plan.candidates[0].loads = &.{};
    try testing.expectError(error.PlanMetadataMismatch, verifyPlan(allocator, &env.store, &env.layouts, &plan));
    plan.candidates[0].loads = saved_loads;

    // Mutation 3: Emptying stores (P0-12).
    const saved_stores = plan.candidates[0].stores;
    plan.candidates[0].stores = &.{};
    try testing.expectError(error.PlanMetadataMismatch, verifyPlan(allocator, &env.store, &env.layouts, &plan));
    plan.candidates[0].stores = saved_stores;

    // Mutation 4: Tampering body_ops opcode (P0-11).
    const saved_op = plan.candidates[0].body_ops[1].op;
    plan.candidates[0].body_ops[1].op = .num_float_add;
    try testing.expectError(error.PlanMetadataMismatch, verifyPlan(allocator, &env.store, &env.layouts, &plan));
    plan.candidates[0].body_ops[1].op = saved_op;

    // Mutation 5: Duplicate candidate in plan (P0-14).
    var dup_cands = [_]VectorLoopCandidate{ plan.candidates[0], plan.candidates[0] };
    const dup_plan = Plan{ .candidates = &dup_cands };
    try testing.expectError(error.DuplicateCandidate, verifyPlan(allocator, &env.store, &env.layouts, &dup_plan));
}

test "rejects non-associative subtraction and signed checked addition reductions (P0-10)" {
    const allocator = testing.allocator;
    inline for ([_]struct { elem: layout_mod.Idx, op: LowLevel }{
        .{ .elem = .i32, .op = .num_int_sub_wrap },
        .{ .elem = .i8, .op = .num_int_add_crash_on_overflow },
    }) |tc| {
        var env = try initTestEnv(allocator);
        defer env.store.deinit();
        defer env.layouts.deinit();

        const list_t = try makeListLayout(&env.layouts, tc.elem);
        const xs = try env.store.addLocal(.{ .layout_idx = list_t });
        const limit = try env.store.addLocal(.{ .layout_idx = .u64 });
        const zero_iv = try env.store.addLocal(.{ .layout_idx = .u64 });
        const zero_acc = try env.store.addLocal(.{ .layout_idx = tc.elem });
        const iv = try env.store.addLocal(.{ .layout_idx = .u64 });
        const acc = try env.store.addLocal(.{ .layout_idx = tc.elem });
        const cond = try env.store.addLocal(.{ .layout_idx = .bool });
        const elem = try env.store.addLocal(.{ .layout_idx = tc.elem });
        const acc_next = try env.store.addLocal(.{ .layout_idx = tc.elem });
        const one = try env.store.addLocal(.{ .layout_idx = .u64 });
        const iv_next = try env.store.addLocal(.{ .layout_idx = .u64 });

        const join_id: JoinPointId = @fromBackingInt(1);
        const origin: StmtOrigin = .test_fixture;

        const backedge = try env.store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
        const set_acc_b = try env.store.addCFStmt(.{ .set_local = .{ .target = acc, .value = acc_next, .mode = .initialize_join_param, .next = backedge } }, origin);
        const set_iv_b = try env.store.addCFStmt(.{ .set_local = .{ .target = iv, .value = iv_next, .mode = .initialize_join_param, .next = set_acc_b } }, origin);
        const step_stmt = try env.store.addLowLevelStmt(iv_next, .num_int_add_proven_cannot_overflow, &.{ iv, one }, set_iv_b, origin);
        const lit_one = try env.store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = step_stmt } }, origin);
        const red_stmt = try env.store.addLowLevelStmt(acc_next, tc.op, &.{ acc, elem }, lit_one, origin);
        const load_stmt = try env.store.addLowLevelStmt(elem, .list_get_unsafe, &.{ xs, iv }, red_stmt, origin);

        const exit_ret = try env.store.addCFStmt(.{ .ret = .{ .value = acc } }, origin);
        const hdr_sw = try env.store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = try env.store.addCFSwitchBranches(&.{.{ .value = 1, .body = load_stmt }}),
            .default_branch = exit_ret,
        } }, origin);
        const cond_stmt = try env.store.addLowLevelStmt(cond, .num_is_lt, &.{ iv, limit }, hdr_sw, origin);

        const entry_jump = try env.store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
        const set_acc_0 = try env.store.addCFStmt(.{ .set_local = .{ .target = acc, .value = zero_acc, .mode = .initialize_join_param, .next = entry_jump } }, origin);
        const set_iv_0 = try env.store.addCFStmt(.{ .set_local = .{ .target = iv, .value = zero_iv, .mode = .initialize_join_param, .next = set_acc_0 } }, origin);
        const join_stmt = try env.store.addCFStmt(.{ .join = .{
            .id = join_id,
            .params = try env.store.addLocalSpan(&.{ iv, acc }),
            .body = cond_stmt,
            .remainder = set_iv_0,
        } }, origin);
        const init_acc_stmt = try env.store.addCFStmt(.{ .assign_literal = .{ .target = zero_acc, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = tc.elem } }, .next = join_stmt } }, origin);
        const init_iv_stmt = try env.store.addCFStmt(.{ .assign_literal = .{ .target = zero_iv, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = init_acc_stmt } }, origin);
        const len_stmt = try env.store.addLowLevelStmt(limit, .list_len, &.{xs}, init_iv_stmt, origin);

        const proc_id = try addTestProc(&env.store, &.{xs}, tc.elem, len_stmt);
        var plan = try analyzeProc(allocator, &env.store, &env.layouts, proc_id);
        defer plan.deinit(allocator);

        try testing.expectEqual(@as(usize, 0), plan.candidates.len);
    }
}
