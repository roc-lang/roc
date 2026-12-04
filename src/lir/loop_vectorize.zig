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
//! - Pairs analysis (`analyzeProc`) with a structural certifier (`verifyPlan`)
//!   that re-derives every loop invariant and field of `VectorLoopCandidate`
//!   directly from `LirStore` and `layout.Store`. The two share the
//!   per-procedure graph construction (`ProcGraph`), the definition of a fact
//!   (`stmtFact`) and the overlay of what a join's remainder kills and
//!   establishes (`FactView`). They decide the three procedure-wide questions
//!   with different algorithms: dominance (reverse-postorder intersection vs
//!   Semi-NCA), whether a dominating fact survives to the loop (marking against
//!   definition lists vs a backward statement scan), and whether a body-defined
//!   local is read after the loop exits (forward from the exit vs backward from
//!   the readers). The certifier checks a plan against the scalar LIR; it does
//!   not inspect the SIMD LIR `rewritePlan` emits.
//! - Cost: a procedure whose recorded shapes rule out a counted loop is skipped
//!   without opening its body. Otherwise one statement walk per procedure finds
//!   the joins, a join whose header does not match is rejected from its own
//!   statements, and edges, dominators and definition/read indexes are built at
//!   most once per procedure, when the first loop needs them. Two per-loop
//!   scans remain linear in the procedure and only run off the common path:
//!   the redefinition check for a fact whose key or source local has another
//!   definition, and the forward exit scan for a loop whose statements can be
//!   entered other than through its join or whose body-defined locals are read
//!   outside the loop.

const std = @import("std");
const builtin = @import("builtin");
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

    /// True if all current Roc backends (LLVM, Dev, Native, Wasm) support `simd_load_16_unchecked`
    /// for lists of this element kind.
    pub fn canEmitSimdLoadNow(self: ElemKind) bool {
        return switch (self) {
            .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .f32, .f64 => true,
        };
    }

    /// True if all current Roc backends and ARC support `simd_store_16_in_place_unchecked`
    /// for lists of this element kind.
    pub fn canEmitSimdStoreNow(self: ElemKind) bool {
        return switch (self) {
            .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .f32, .f64 => true,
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

    /// Corresponding 128-bit SIMD `layout.Idx`.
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
            .f32 => .f32x4,
            .f64 => .f64x2,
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
    base_local: ?LocalId = null,
    elem_kind: ElemKind,
};

/// One contiguous stride-1 in-place destination store tracked by a join parameter.
pub const StoreSlot = struct {
    param_index: u32,
    param_local: LocalId,
    store_stmt: CFStmtId,
    value_local: LocalId,
    result_local: LocalId,
    base_local: ?LocalId = null,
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
    affine_index,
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

    /// Multi-accumulator SIMD unroll factor emitted for this candidate (1, 2, or 4).
    pub fn unrollFactor(self: *const VectorLoopCandidate) u8 {
        if (self.stores.len == 0 and self.reductions.len == 1 and self.body_ops.len <= 12) {
            return if (self.lanes <= 4) 4 else 2;
        }
        if (self.stores.len == 0 and self.reductions.len == 2 and self.body_ops.len <= 12) {
            return 2;
        }
        return 1;
    }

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

/// Reusable zero-hashing pre-scan buffer shared across all procedures in `analyzeProgram`.
const ScanScratch = struct {
    stamp: []u32,
    gen: u32 = 0,
    worklist: std.ArrayList(CFStmtId) = .empty,

    fn init(allocator: Allocator, stmt_count: usize) Allocator.Error!ScanScratch {
        const stamp = try allocator.alloc(u32, stmt_count);
        @memset(stamp, 0);
        return .{ .stamp = stamp };
    }

    fn deinit(self: *ScanScratch, allocator: Allocator) void {
        allocator.free(self.stamp);
        self.worklist.deinit(allocator);
    }

    fn nextGen(self: *ScanScratch) u32 {
        self.gen +%= 1;
        if (self.gen == 0) {
            @memset(self.stamp, 0);
            self.gen = 1;
        }
        return self.gen;
    }

    /// Sound linear pre-filter: a vectorizable counted loop requires at least one
    /// parameterized `.join` AND at least one `.list_get_unsafe` or `.list_set_in_place_unsafe`
    /// statement reachable from `root`. Early-exits as soon as both witnesses are seen.
    fn procMayContainVectorLoop(self: *ScanScratch, allocator: Allocator, store: *const LirStore, root: CFStmtId) Allocator.Error!bool {
        const g = self.nextGen();
        self.worklist.clearRetainingCapacity();
        try self.worklist.append(allocator, root);
        var has_param_join = false;
        var has_list_access = false;
        while (self.worklist.pop()) |sid| {
            const raw = @backingInt(sid);
            std.debug.assert(raw < self.stamp.len);
            if (self.stamp[raw] == g) continue;
            self.stamp[raw] = g;
            const stmt = store.getCFStmt(sid);
            switch (stmt) {
                .join => |j| {
                    if (j.params.len > 0) {
                        has_param_join = true;
                        if (has_list_access) return true;
                    }
                    try self.worklist.append(allocator, j.body);
                },
                .assign_low_level => |ll| {
                    if (ll.op == .list_get_unsafe or ll.op == .list_set_in_place_unsafe) {
                        has_list_access = true;
                        if (has_param_join) return true;
                    }
                },
                .assign_literal,
                .assign_ref,
                .init_uninitialized,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_list,
                .assign_struct,
                .assign_tag,
                .store_struct,
                .store_tag,
                .set_local,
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
                .jump,
                .ret,
                .crash,
                => {},
            }
            const Ctx = struct {
                alloc: Allocator,
                wl: *std.ArrayList(CFStmtId),
                fn visit(ctx: @This(), succ: CFStmtId) Allocator.Error!void {
                    try ctx.wl.append(ctx.alloc, succ);
                }
            };
            try BodyClone.forEachFlowSuccessor(store, stmt, Ctx{ .alloc = allocator, .wl = &self.worklist }, Ctx.visit);
        }
        return false;
    }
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
    if (proc_count == 0) return .{ .candidates = try all.toOwnedSlice(allocator) };

    var scratch = try ScanScratch.init(allocator, store.cfStmtCount());
    defer scratch.deinit(allocator);

    for (0..proc_count) |p_idx| {
        const proc_id: LirProcSpecId = @fromBackingInt(@intCast(p_idx));
        const spec = store.getProcSpec(proc_id);
        if (!procEligibleForVectorize(spec)) continue;
        const root = spec.body.get() orelse continue;
        if (!shapesAdmitCountedLoop(spec.shapes.merged(store.shapes))) {
            if (builtin.mode == .debug) {
                var excluded = try planProcBody(allocator, store, layouts, proc_id, root);
                defer excluded.deinit(allocator);
                if (excluded.candidates.len != 0) {
                    base.invariant("LoopVectorize planned {d} loop(s) in procedure {d} whose shapes exclude a counted loop", .{ excluded.candidates.len, @backingInt(proc_id) });
                }
            }
            continue;
        }
        if (!try scratch.procMayContainVectorLoop(allocator, store, root)) {
            if (builtin.mode == .debug) {
                var excluded = try planProcBody(allocator, store, layouts, proc_id, root);
                defer excluded.deinit(allocator);
                if (excluded.candidates.len != 0) {
                    base.invariant("LoopVectorize pre-scan skipped procedure {d} with {d} vectorizable loop(s)", .{ @backingInt(proc_id), excluded.candidates.len });
                }
            }
            continue;
        }
        const proc_plan = try planProcBody(allocator, store, layouts, proc_id, root);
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

    // O(1) rejection from the recorded procedure shapes: a counted loop needs a
    // join with parameters and a header switch. `store.shapes` covers statements
    // appended since the procedure's own shapes were last recorded.
    const shapes = spec.shapes.merged(store.shapes);
    if (!shapesAdmitCountedLoop(shapes)) {
        // Shapes are a superset by contract. Debug builds check that by planning
        // the excluded procedure anyway, as the procedure passes do.
        if (builtin.mode == .debug) {
            var excluded = try planProcBody(allocator, store, layouts, proc_id, root);
            defer excluded.deinit(allocator);
            if (excluded.candidates.len != 0) {
                base.invariant("LoopVectorize planned {d} loop(s) in procedure {d} whose shapes {any} exclude a counted loop", .{ excluded.candidates.len, @backingInt(proc_id), shapes });
            }
        }
        return .{ .candidates = try allocator.alloc(VectorLoopCandidate, 0) };
    }
    return planProcBody(allocator, store, layouts, proc_id, root);
}

fn planProcBody(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    proc_id: LirProcSpecId,
    root: CFStmtId,
) Allocator.Error!Plan {
    // One statement walk per procedure. Everything else (edges, dominators,
    // definition and read indexes) is built lazily, at most once, and only when
    // some join survives the cheap local shape checks.
    var ctx = try PlanProc.init(allocator, store, root);
    defer ctx.deinit();

    var candidates: std.ArrayList(VectorLoopCandidate) = .empty;
    errdefer {
        for (candidates.items) |*c| c.deinit(allocator);
        candidates.deinit(allocator);
    }

    for (ctx.graph.joins.items) |join_stmt| {
        if (try recognizeCountedLoop(allocator, store, layouts, proc_id, &ctx, join_stmt)) |cand| {
            try candidates.append(allocator, cand);
        }
    }

    return .{ .candidates = try candidates.toOwnedSlice(allocator) };
}

/// Whether a procedure with these shapes can contain a counted loop at all.
///
/// Only the statement-level shapes are consulted. `ProcShapes.loop` is not
/// usable here: it is set by the lowering producers, not by `LirStore` as
/// statements are appended, so a body assembled directly from statements never
/// carries it even when it loops.
fn shapesAdmitCountedLoop(shapes: LIR.ProcShapes) bool {
    return shapes.join_param and shapes.switch_stmt;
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

const none_idx: u32 = std.math.maxInt(u32);

/// Compressed adjacency lists over dense node indices.
const Csr = struct {
    off: []u32 = &.{},
    items: []u32 = &.{},

    /// Groups `edges` by endpoint `key_end` (0 = source, 1 = destination) and stores the other endpoint.
    fn fromEdges(allocator: Allocator, n: usize, edges: []const [2]u32, key_end: u1) Allocator.Error!Csr {
        const off = try allocator.alloc(u32, n + 1);
        errdefer allocator.free(off);
        @memset(off, 0);
        for (edges) |e| off[e[key_end] + 1] += 1;
        for (0..n) |i| off[i + 1] += off[i];
        const items = try allocator.alloc(u32, edges.len);
        errdefer allocator.free(items);
        const cursor = try allocator.dupe(u32, off[0..n]);
        defer allocator.free(cursor);
        for (edges) |e| {
            const k = e[key_end];
            items[cursor[k]] = e[1 - key_end];
            cursor[k] += 1;
        }
        return .{ .off = off, .items = items };
    }

    fn deinit(self: *Csr, allocator: Allocator) void {
        allocator.free(self.off);
        allocator.free(self.items);
        self.* = .{};
    }

    fn of(self: *const Csr, i: u32) []const u32 {
        return self.items[self.off[i]..self.off[i + 1]];
    }
};

/// One procedure's statement-level control-flow graph, built once and shared by
/// every loop of the procedure.
///
/// `init` only discovers statements (the joins, the join bodies and the jump
/// counts a cheap shape rejection needs). Edges, predecessor lists and
/// reachability are built by `ensureEdges` the first time a loop survives the
/// cheap checks, so a procedure with no matching loop pays one statement walk.
///
/// Nodes are every statement reached from the procedure root through flow
/// successors and join bodies. Edges are flow successors plus `jump -> join.body`;
/// a `join` statement has no edge to its own body.
const ProcGraph = struct {
    nodes: std.ArrayList(CFStmtId) = .empty,
    index_of: std.AutoHashMap(u32, u32),
    /// Join statements in discovery order (the order candidates are reported in).
    joins: std.ArrayList(CFStmtId) = .empty,
    join_bodies: std.AutoHashMap(u32, CFStmtId),
    jump_counts: std.AutoHashMap(u32, u32),
    has_edges: bool = false,
    succ: Csr = .{},
    pred: Csr = .{},
    /// For a node that is some join's `body`: the join statements owning it.
    join_owner: Csr = .{},
    /// Reachable from the root (node 0) along edges.
    live: []bool = &.{},

    fn init(allocator: Allocator, store: *const LirStore, root: CFStmtId) Allocator.Error!ProcGraph {
        var g: ProcGraph = .{
            .index_of = std.AutoHashMap(u32, u32).init(allocator),
            .join_bodies = std.AutoHashMap(u32, CFStmtId).init(allocator),
            .jump_counts = std.AutoHashMap(u32, u32).init(allocator),
        };
        errdefer g.deinit(allocator);

        var worklist: std.ArrayList(CFStmtId) = .empty;
        defer worklist.deinit(allocator);
        try worklist.append(allocator, root);
        while (worklist.pop()) |stmt_id| {
            const gop = try g.index_of.getOrPut(@backingInt(stmt_id));
            if (gop.found_existing) continue;
            gop.value_ptr.* = @intCast(g.nodes.items.len);
            try g.nodes.append(allocator, stmt_id);

            const stmt = store.getCFStmt(stmt_id);
            if (stmt == .join) {
                try g.joins.append(allocator, stmt_id);
                try g.join_bodies.put(@backingInt(stmt.join.id), stmt.join.body);
                try worklist.append(allocator, stmt.join.body);
            }
            if (stmt == .jump) {
                const count = try g.jump_counts.getOrPut(@backingInt(stmt.jump.target));
                if (count.found_existing) {
                    count.value_ptr.* += 1;
                } else {
                    count.value_ptr.* = 1;
                }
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
        return g;
    }

    fn deinit(self: *ProcGraph, allocator: Allocator) void {
        self.nodes.deinit(allocator);
        self.index_of.deinit();
        self.joins.deinit(allocator);
        self.join_bodies.deinit();
        self.jump_counts.deinit();
        self.succ.deinit(allocator);
        self.pred.deinit(allocator);
        self.join_owner.deinit(allocator);
        allocator.free(self.live);
        self.live = &.{};
    }

    fn indexOf(self: *const ProcGraph, stmt: CFStmtId) ?u32 {
        return self.index_of.get(@backingInt(stmt));
    }

    fn ensureEdges(self: *ProcGraph, allocator: Allocator, store: *const LirStore) Allocator.Error!void {
        if (self.has_edges) return;
        const n = self.nodes.items.len;

        var edges: std.ArrayList([2]u32) = .empty;
        defer edges.deinit(allocator);
        var owners: std.ArrayList([2]u32) = .empty;
        defer owners.deinit(allocator);

        for (self.nodes.items, 0..) |sid, u_usize| {
            const u: u32 = @intCast(u_usize);
            const stmt = store.getCFStmt(sid);
            if (stmt == .join) {
                if (self.indexOf(stmt.join.body)) |body_idx| try owners.append(allocator, .{ u, body_idx });
            }
            if (stmt == .jump) {
                if (self.join_bodies.get(@backingInt(stmt.jump.target))) |jb| {
                    if (self.indexOf(jb)) |v| try edges.append(allocator, .{ u, v });
                }
            }
            const EdgeCtx = struct {
                alloc: Allocator,
                graph: *const ProcGraph,
                from: u32,
                out: *std.ArrayList([2]u32),
                fn visit(ctx: @This(), succ: CFStmtId) Allocator.Error!void {
                    if (ctx.graph.indexOf(succ)) |v| try ctx.out.append(ctx.alloc, .{ ctx.from, v });
                }
            };
            try BodyClone.forEachFlowSuccessor(
                store,
                stmt,
                EdgeCtx{ .alloc = allocator, .graph = self, .from = u, .out = &edges },
                EdgeCtx.visit,
            );
        }

        var succ = try Csr.fromEdges(allocator, n, edges.items, 0);
        errdefer succ.deinit(allocator);
        var pred = try Csr.fromEdges(allocator, n, edges.items, 1);
        errdefer pred.deinit(allocator);
        var join_owner = try Csr.fromEdges(allocator, n, owners.items, 1);
        errdefer join_owner.deinit(allocator);

        const live = try allocator.alloc(bool, n);
        errdefer allocator.free(live);
        @memset(live, false);
        var stack: std.ArrayList(u32) = .empty;
        defer stack.deinit(allocator);
        live[0] = true;
        try stack.append(allocator, 0);
        while (stack.pop()) |u| {
            for (succ.of(u)) |v| {
                if (live[v]) continue;
                live[v] = true;
                try stack.append(allocator, v);
            }
        }

        self.succ = succ;
        self.pred = pred;
        self.join_owner = join_owner;
        self.live = live;
        self.has_edges = true;
    }
};

/// Immediate dominators of the graph rooted at node 0, by the Cooper-Harvey-Kennedy
/// reverse-postorder intersection. Unreachable nodes get `none_idx`; the root is its
/// own immediate dominator. This is the planner's dominator algorithm.
fn idomByRpoIntersection(allocator: Allocator, n: usize, succ: *const Csr, pred: *const Csr) Allocator.Error![]u32 {
    const idom = try allocator.alloc(u32, n);
    errdefer allocator.free(idom);
    @memset(idom, none_idx);

    const po_num = try allocator.alloc(u32, n);
    defer allocator.free(po_num);
    @memset(po_num, none_idx);
    const seen = try allocator.alloc(bool, n);
    defer allocator.free(seen);
    @memset(seen, false);
    var postorder: std.ArrayList(u32) = .empty;
    defer postorder.deinit(allocator);

    const Frame = struct { node: u32, next: u32 };
    var stack: std.ArrayList(Frame) = .empty;
    defer stack.deinit(allocator);
    seen[0] = true;
    try stack.append(allocator, .{ .node = 0, .next = succ.off[0] });
    while (stack.items.len > 0) {
        const top = stack.items.len - 1;
        const node = stack.items[top].node;
        const next = stack.items[top].next;
        if (next < succ.off[node + 1]) {
            stack.items[top].next = next + 1;
            const v = succ.items[next];
            if (!seen[v]) {
                seen[v] = true;
                try stack.append(allocator, .{ .node = v, .next = succ.off[v] });
            }
        } else {
            po_num[node] = @intCast(postorder.items.len);
            try postorder.append(allocator, node);
            _ = stack.pop();
        }
    }

    idom[0] = 0;
    var changed = true;
    while (changed) {
        changed = false;
        var i = postorder.items.len;
        while (i > 0) {
            i -= 1;
            const b = postorder.items[i];
            if (b == 0) continue;
            var new_idom: u32 = none_idx;
            for (pred.of(b)) |p| {
                if (idom[p] == none_idx) continue;
                if (new_idom == none_idx) {
                    new_idom = p;
                    continue;
                }
                var x = p;
                var y = new_idom;
                while (x != y) {
                    while (po_num[x] < po_num[y]) x = idom[x];
                    while (po_num[y] < po_num[x]) y = idom[y];
                }
                new_idom = x;
            }
            if (new_idom != none_idx and idom[b] != new_idom) {
                idom[b] = new_idom;
                changed = true;
            }
        }
    }
    return idom;
}

/// Immediate dominators of the graph rooted at node 0, by the Semi-NCA variant of
/// Lengauer-Tarjan. Unreachable nodes get `none_idx`; the root is its own immediate
/// dominator. This is the certifier's dominator algorithm, deliberately a different
/// one from `idomByRpoIntersection`.
fn idomBySemiNca(allocator: Allocator, n: usize, succ: *const Csr, pred: *const Csr) Allocator.Error![]u32 {
    const idom = try allocator.alloc(u32, n);
    errdefer allocator.free(idom);
    @memset(idom, none_idx);

    const scratch = try allocator.alloc(u32, n * 6);
    defer allocator.free(scratch);
    const dfnum = scratch[0..n];
    const vertex = scratch[n .. 2 * n];
    const parent = scratch[2 * n .. 3 * n];
    const semi = scratch[3 * n .. 4 * n];
    const label = scratch[4 * n .. 5 * n];
    const ancestor = scratch[5 * n .. 6 * n];
    @memset(dfnum, none_idx);
    @memset(ancestor, none_idx);

    const Frame = struct { node: u32, next: u32 };
    var stack: std.ArrayList(Frame) = .empty;
    defer stack.deinit(allocator);
    var count: u32 = 1;
    dfnum[0] = 0;
    vertex[0] = 0;
    parent[0] = 0;
    try stack.append(allocator, .{ .node = 0, .next = succ.off[0] });
    while (stack.items.len > 0) {
        const top = stack.items.len - 1;
        const node = stack.items[top].node;
        const next = stack.items[top].next;
        if (next < succ.off[node + 1]) {
            stack.items[top].next = next + 1;
            const v = succ.items[next];
            if (dfnum[v] == none_idx) {
                dfnum[v] = count;
                vertex[count] = v;
                parent[v] = node;
                count += 1;
                try stack.append(allocator, .{ .node = v, .next = succ.off[v] });
            }
        } else {
            _ = stack.pop();
        }
    }

    for (0..count) |i| {
        const w = vertex[i];
        semi[w] = @intCast(i);
        label[w] = w;
    }

    var path: std.ArrayList(u32) = .empty;
    defer path.deinit(allocator);

    var i: u32 = count;
    while (i > 1) {
        i -= 1;
        const w = vertex[i];
        for (pred.of(w)) |p| {
            if (dfnum[p] == none_idx) continue;
            var u = p;
            if (ancestor[p] != none_idx) {
                // Path compression toward the forest root, keeping the minimum-semi label.
                path.clearRetainingCapacity();
                var x = p;
                while (ancestor[ancestor[x]] != none_idx) {
                    try path.append(allocator, x);
                    x = ancestor[x];
                }
                var k = path.items.len;
                while (k > 0) {
                    k -= 1;
                    const y = path.items[k];
                    const a = ancestor[y];
                    if (semi[label[a]] < semi[label[y]]) label[y] = label[a];
                    ancestor[y] = ancestor[a];
                }
                u = label[p];
            }
            if (semi[u] < semi[w]) semi[w] = semi[u];
        }
        ancestor[w] = parent[w];
    }

    idom[0] = 0;
    for (1..count) |k| {
        const w = vertex[k];
        var x = parent[w];
        while (dfnum[x] > semi[w]) x = idom[x];
        idom[w] = x;
    }
    return idom;
}

/// Dominator tree in entry/exit numbering, answering dominance queries in O(1).
const DomTree = struct {
    pre: []u32 = &.{},
    post: []u32 = &.{},

    fn fromIdom(allocator: Allocator, idom: []const u32) Allocator.Error!DomTree {
        const n = idom.len;
        var edges: std.ArrayList([2]u32) = .empty;
        defer edges.deinit(allocator);
        for (1..n) |v| {
            if (idom[v] != none_idx) try edges.append(allocator, .{ idom[v], @intCast(v) });
        }
        var children = try Csr.fromEdges(allocator, n, edges.items, 0);
        defer children.deinit(allocator);

        const pre = try allocator.alloc(u32, n);
        errdefer allocator.free(pre);
        const post = try allocator.alloc(u32, n);
        errdefer allocator.free(post);
        @memset(pre, none_idx);
        @memset(post, none_idx);

        const Frame = struct { node: u32, next: u32 };
        var stack: std.ArrayList(Frame) = .empty;
        defer stack.deinit(allocator);
        var clock: u32 = 0;
        pre[0] = clock;
        clock += 1;
        try stack.append(allocator, .{ .node = 0, .next = children.off[0] });
        while (stack.items.len > 0) {
            const top = stack.items.len - 1;
            const node = stack.items[top].node;
            const next = stack.items[top].next;
            if (next < children.off[node + 1]) {
                stack.items[top].next = next + 1;
                const v = children.items[next];
                pre[v] = clock;
                clock += 1;
                try stack.append(allocator, .{ .node = v, .next = children.off[v] });
            } else {
                post[node] = clock;
                clock += 1;
                _ = stack.pop();
            }
        }
        return .{ .pre = pre, .post = post };
    }

    fn deinit(self: *DomTree, allocator: Allocator) void {
        allocator.free(self.pre);
        allocator.free(self.post);
        self.* = .{};
    }

    fn strictlyDominates(self: *const DomTree, a: u32, b: u32) bool {
        if (a == b) return false;
        if (self.pre[a] == none_idx or self.pre[b] == none_idx) return false;
        return self.pre[a] < self.pre[b] and self.post[b] < self.post[a];
    }

    fn dominates(self: *const DomTree, a: u32, b: u32) bool {
        return a == b or self.strictlyDominates(a, b);
    }
};

/// Per-node mark set that is cleared in O(1) by bumping an epoch.
const NodeMarks = struct {
    stamp: []u32 = &.{},
    epoch: u32 = 0,

    /// Start a fresh, empty mark set over `n` nodes.
    fn begin(self: *NodeMarks, allocator: Allocator, n: usize) Allocator.Error!void {
        if (self.stamp.len != n) {
            allocator.free(self.stamp);
            self.stamp = &.{};
            self.stamp = try allocator.alloc(u32, n);
            @memset(self.stamp, 0);
            self.epoch = 0;
        }
        if (self.epoch == std.math.maxInt(u32)) {
            @memset(self.stamp, 0);
            self.epoch = 0;
        }
        self.epoch += 1;
    }

    fn deinit(self: *NodeMarks, allocator: Allocator) void {
        allocator.free(self.stamp);
        self.* = .{};
    }

    fn has(self: *const NodeMarks, i: u32) bool {
        return self.stamp[i] == self.epoch;
    }

    fn set(self: *NodeMarks, i: u32) void {
        self.stamp[i] = self.epoch;
    }
};

/// Per-procedure index from a local to the graph nodes that define it, or read it.
const LocalIndex = struct {
    pairs: []Pair = &.{},
    ranges: std.AutoHashMap(u32, [2]u32),

    const Pair = struct { local: u32, node: u32 };
    const Kind = enum { defs, reads };

    fn build(allocator: Allocator, store: *const LirStore, nodes: []const CFStmtId, kind: Kind) Allocator.Error!LocalIndex {
        var list: std.ArrayList(Pair) = .empty;
        defer list.deinit(allocator);
        var failed = false;
        const Collector = struct {
            alloc: Allocator,
            out: *std.ArrayList(Pair),
            node: u32,
            failed: *bool,
            fn note(ctx: @This(), local: LocalId) void {
                ctx.out.append(ctx.alloc, .{ .local = @backingInt(local), .node = ctx.node }) catch {
                    ctx.failed.* = true;
                };
            }
        };
        for (nodes, 0..) |sid, i| {
            const ctx = Collector{ .alloc = allocator, .out = &list, .node = @intCast(i), .failed = &failed };
            switch (kind) {
                .defs => BodyClone.forEachStmtDef(store, store.getCFStmt(sid), ctx, Collector.note),
                .reads => BodyClone.forEachStmtRead(store, store.getCFStmt(sid), ctx, Collector.note),
            }
        }
        if (failed) return error.OutOfMemory;

        const lessThan = struct {
            fn lt(_: void, a: Pair, b: Pair) bool {
                if (a.local != b.local) return a.local < b.local;
                return a.node < b.node;
            }
        }.lt;
        std.mem.sort(Pair, list.items, {}, lessThan);

        var ranges = std.AutoHashMap(u32, [2]u32).init(allocator);
        errdefer ranges.deinit();
        var start: usize = 0;
        while (start < list.items.len) {
            var end = start + 1;
            while (end < list.items.len and list.items[end].local == list.items[start].local) end += 1;
            try ranges.put(list.items[start].local, .{ @intCast(start), @intCast(end) });
            start = end;
        }
        return .{ .pairs = try list.toOwnedSlice(allocator), .ranges = ranges };
    }

    fn deinit(self: *LocalIndex, allocator: Allocator) void {
        allocator.free(self.pairs);
        self.ranges.deinit();
    }

    fn nodesOf(self: *const LocalIndex, local: LocalId) []const Pair {
        const range = self.ranges.get(@backingInt(local)) orelse return &.{};
        return self.pairs[range[0]..range[1]];
    }
};

/// Two `u64` factors of a non-overflowing multiplication (`lhs * rhs < 2^64`).
const BinPair = struct {
    lhs: LocalId,
    rhs: LocalId,
};

/// What one statement establishes about the local it assigns.
const FactValue = union(enum) {
    /// The local is `list_len` of this list local.
    len: LocalId,
    /// The local is a copy of this local.
    alias: LocalId,
    /// The local is a list with the exact same length (and potentially same buffer)
    /// as this list local (`list_map_prepare_reuse`, `list_set`, `list_set_in_place_unsafe`, etc.).
    same_len_list: LocalId,
    /// The local is `lhs * rhs` (non-overflowing unsigned `u64` product).
    mul_no_ovf: BinPair,
    /// The local is `lhs + rhs` (non-overflowing unsigned `u64` sum).
    add_no_ovf: BinPair,
    /// The local is this integer literal.
    lit: i64,

    fn locals(self: FactValue) [2]?LocalId {
        return switch (self) {
            .len => |l| .{ l, null },
            .alias => |l| .{ l, null },
            .same_len_list => |l| .{ l, null },
            .mul_no_ovf => |m| .{ m.lhs, m.rhs },
            .add_no_ovf => |a| .{ a.lhs, a.rhs },
            .lit => .{ null, null },
        };
    }
};

fn sameOptLocal(a: ?LocalId, b: ?LocalId) bool {
    if (a == null and b == null) return true;
    if (a == null or b == null) return false;
    return @backingInt(a.?) == @backingInt(b.?);
}

fn isLengthPreservingListOp(op: LowLevel) bool {
    return op == .list_map_prepare_reuse or
        op == .list_set or
        op == .list_set_in_place_unsafe or
        op == .list_map_write_unsafe or
        op == .list_map_cast_unsafe or
        op == .list_reserve or
        op == .list_reserve_for_append or
        op == .list_reverse or
        op == .list_swap or
        op == .list_copy_range_within or
        op == .list_release_excess_capacity;
}

fn isNoOverflowU64Mul(store: *const LirStore, ll: anytype, args: anytype) bool {
    if (args.len != 2) return false;
    if (ll.op != .num_int_mul_proven_cannot_overflow and ll.op != .num_int_mul_crash_on_overflow) return false;
    const a0 = GuardedList.at(args, 0);
    const a1 = GuardedList.at(args, 1);
    if (@backingInt(ll.target) == @backingInt(a0) or @backingInt(ll.target) == @backingInt(a1)) return false;
    return store.getLocal(ll.target).layout_idx == .u64 and
        store.getLocal(a0).layout_idx == .u64 and
        store.getLocal(a1).layout_idx == .u64;
}

fn isNoOverflowU64Add(store: *const LirStore, ll: anytype, args: anytype) bool {
    if (args.len != 2) return false;
    if (ll.op != .num_int_add_proven_cannot_overflow and ll.op != .num_int_add_crash_on_overflow) return false;
    const a0 = GuardedList.at(args, 0);
    const a1 = GuardedList.at(args, 1);
    if (@backingInt(ll.target) == @backingInt(a0) or @backingInt(ll.target) == @backingInt(a1)) return false;
    return store.getLocal(ll.target).layout_idx == .u64 and
        store.getLocal(a0).layout_idx == .u64 and
        store.getLocal(a1).layout_idx == .u64;
}

/// Match a `u64` comparison `ll_op(a0, a1)` proving `lhs <op> rhs` (including
/// exact algebraic mirrors: `num_is_gt(rhs, lhs)` for `<`, `num_is_gte(rhs, lhs)`
/// for `<=`, and reversed operands for `==`), returning `rhs` when matched.
fn matchCmpUpperRhs(cmp_op: LowLevel, ll_op: LowLevel, a0: LocalId, a1: LocalId, lhs: LocalId) ?LocalId {
    if (ll_op == cmp_op and @backingInt(a0) == @backingInt(lhs)) return a1;
    if (cmp_op == .num_is_lt and ll_op == .num_is_gt and @backingInt(a1) == @backingInt(lhs)) return a0;
    if (cmp_op == .num_is_lte and ll_op == .num_is_gte and @backingInt(a1) == @backingInt(lhs)) return a0;
    if (cmp_op == .num_is_eq and ll_op == .num_is_eq and @backingInt(a1) == @backingInt(lhs)) return a0;
    return null;
}

const StmtFact = struct {
    key: LocalId,
    value: FactValue,
};

const LenPreservingEdge = struct {
    target: LocalId,
    source: LocalId,
};

/// If `stmt` produces a list (or local copy) whose length is guaranteed identical
/// to `source`, returns `{ target, source }`. Every matching statement defines
/// strictly one local (`target`).
fn lengthPreservingSource(store: *const LirStore, stmt: LIR.CFStmt) ?LenPreservingEdge {
    return switch (stmt) {
        .set_local => |sl| .{ .target = sl.target, .source = sl.value },
        .assign_ref => |ar| if (ar.op.kind == .local) .{ .target = ar.target, .source = ar.op.source } else null,
        .assign_low_level => |ll| {
            const args = store.getLocalSpan(ll.args);
            if (isLengthPreservingListOp(ll.op) and args.len >= 1) {
                return .{ .target = ll.target, .source = GuardedList.at(args, 0) };
            }
            if (ll.op == .simd_store_16_in_place_unchecked and args.len == 3) {
                return .{ .target = ll.target, .source = GuardedList.at(args, 1) };
            }
            return null;
        },
        .init_uninitialized,
        .assign_literal,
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
        => null,
    };
}

/// Extract a signed 64-bit integer value from either an inline `.i64_literal`
/// or an out-of-line `.i128_literal` (which Roc emits for integer literals
/// lowered via comptime/numeral paths) when the value fits in `i64`.
fn literalAsI64(store: *const LirStore, val: LIR.LiteralValue) ?i64 {
    return switch (val) {
        .i64_literal => |lit| lit.value,
        .i128_literal => |row_id| blk: {
            const row = store.stmtRow(row_id);
            if (row.value >= std.math.minInt(i64) and row.value <= std.math.maxInt(i64)) {
                break :blk @intCast(row.value);
            }
            break :blk null;
        },
        .f64_literal,
        .f32_literal,
        .dec_literal,
        .str_literal,
        .static_data,
        .bytes_literal,
        .proc_ref,
        => null,
    };
}

/// The fact a statement establishes, if it is one of the fact-producing forms.
/// This is the definition of the fact language, shared by planner and certifier;
/// which facts hold at a loop is decided by each of them with its own analysis.
fn stmtFact(store: *const LirStore, stmt: LIR.CFStmt) ?StmtFact {
    switch (stmt) {
        .assign_low_level => |ll| {
            const args = store.getLocalSpan(ll.args);
            if (ll.op == .list_len and args.len == 1) {
                return .{ .key = ll.target, .value = .{ .len = GuardedList.at(args, 0) } };
            }
            if (isLengthPreservingListOp(ll.op) and args.len >= 1) {
                return .{ .key = ll.target, .value = .{ .same_len_list = GuardedList.at(args, 0) } };
            }
            if (ll.op == .simd_store_16_in_place_unchecked and args.len == 3) {
                return .{ .key = ll.target, .value = .{ .same_len_list = GuardedList.at(args, 1) } };
            }
            if (isNoOverflowU64Mul(store, ll, args)) {
                return .{ .key = ll.target, .value = .{ .mul_no_ovf = .{
                    .lhs = GuardedList.at(args, 0),
                    .rhs = GuardedList.at(args, 1),
                } } };
            }
            if (isNoOverflowU64Add(store, ll, args)) {
                return .{ .key = ll.target, .value = .{ .add_no_ovf = .{
                    .lhs = GuardedList.at(args, 0),
                    .rhs = GuardedList.at(args, 1),
                } } };
            }
            return null;
        },
        .assign_literal => |lit| {
            if (literalAsI64(store, lit.value)) |v| {
                return .{ .key = lit.target, .value = .{ .lit = v } };
            }
            return null;
        },
        .assign_ref => |ar| {
            if (ar.op.kind == .local) {
                return .{ .key = ar.target, .value = .{ .alias = ar.op.source } };
            }
            return null;
        },
        .set_local => |sl| return .{ .key = sl.target, .value = .{ .alias = sl.value } },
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

/// The statements of one candidate loop, in the graph's node numbering.
const LoopRegion = struct {
    join_node: u32,
    cond_stmt: CFStmtId,
    header_switch: CFStmtId,
    exit_head: CFStmtId,
    /// Body statements in execution order, without the backedge jump.
    body_stmts: []const CFStmtId,
    backedge_jump: CFStmtId,
    /// `join.remainder` up to and including the entry jump.
    remainder_stmts: []const CFStmtId,
};

/// Planner-side per-procedure analysis state: the shared graph plus the
/// dominator tree and the def/read indexes, each built lazily at most once.
const PlanProc = struct {
    allocator: Allocator,
    store: *const LirStore,
    graph: ProcGraph,
    dom: ?DomTree = null,
    defs: ?LocalIndex = null,
    reads: ?LocalIndex = null,
    mark_back: NodeMarks = .{},
    mark_fwd: NodeMarks = .{},
    queue: std.ArrayList(u32) = .empty,

    fn init(allocator: Allocator, store: *const LirStore, root: CFStmtId) Allocator.Error!PlanProc {
        return .{ .allocator = allocator, .store = store, .graph = try ProcGraph.init(allocator, store, root) };
    }

    fn deinit(self: *PlanProc) void {
        if (self.dom) |*d| d.deinit(self.allocator);
        if (self.defs) |*d| d.deinit(self.allocator);
        if (self.reads) |*r| r.deinit(self.allocator);
        self.mark_back.deinit(self.allocator);
        self.mark_fwd.deinit(self.allocator);
        self.queue.deinit(self.allocator);
        self.graph.deinit(self.allocator);
    }

    fn ensureEdges(self: *PlanProc) Allocator.Error!void {
        try self.graph.ensureEdges(self.allocator, self.store);
    }

    fn domTree(self: *PlanProc) Allocator.Error!*const DomTree {
        if (self.dom == null) {
            try self.ensureEdges();
            const idom = try idomByRpoIntersection(self.allocator, self.graph.nodes.items.len, &self.graph.succ, &self.graph.pred);
            defer self.allocator.free(idom);
            self.dom = try DomTree.fromIdom(self.allocator, idom);
        }
        return &self.dom.?;
    }

    fn defIndex(self: *PlanProc) Allocator.Error!*const LocalIndex {
        if (self.defs == null) {
            self.defs = try LocalIndex.build(self.allocator, self.store, self.graph.nodes.items, .defs);
        }
        return &self.defs.?;
    }

    fn readIndex(self: *PlanProc) Allocator.Error!*const LocalIndex {
        if (self.reads == null) {
            self.reads = try LocalIndex.build(self.allocator, self.store, self.graph.nodes.items, .reads);
        }
        return &self.reads.?;
    }

    /// The fact about `key` that holds every time control reaches node `t`, if any.
    ///
    /// A fact produced by statement `d` holds at `t` when `d` strictly dominates `t`
    /// and no statement on a `d`-free path from `d` to `t` (other than `t` itself)
    /// redefines the fact's key or its source local. Only the nearest dominating
    /// definition of `key` can qualify: any other dominating definition lies on such
    /// a path and is itself a redefinition.
    fn baseFact(self: *PlanProc, t: u32, key: LocalId) Allocator.Error!?FactValue {
        const dom = try self.domTree();
        const defs = try self.defIndex();
        const key_defs = defs.nodesOf(key);

        var nearest: u32 = none_idx;
        for (key_defs) |p| {
            if (!dom.strictlyDominates(p.node, t)) continue;
            if (nearest == none_idx or dom.pre[p.node] > dom.pre[nearest]) nearest = p.node;
        }
        if (nearest == none_idx) return null;

        const fact = stmtFact(self.store, self.store.getCFStmt(self.graph.nodes.items[nearest])) orelse return null;
        if (fact.key != key) return null;
        const fact_locals = fact.value.locals();
        const val_defs0: []const LocalIndex.Pair = if (fact_locals[0]) |v| defs.nodesOf(v) else &.{};
        const val_defs1: []const LocalIndex.Pair = if (fact_locals[1]) |v| defs.nodesOf(v) else &.{};

        var has_suspect = false;
        for (key_defs) |p| {
            if (p.node != nearest and p.node != t) has_suspect = true;
        }
        for (val_defs0) |p| {
            if (p.node != nearest and p.node != t) has_suspect = true;
        }
        for (val_defs1) |p| {
            if (p.node != nearest and p.node != t) has_suspect = true;
        }
        if (!has_suspect) return fact.value;

        try self.markBetween(nearest, t);
        for (key_defs) |p| {
            if (p.node != nearest and p.node != t and self.mark_fwd.has(p.node)) return null;
        }
        for (val_defs0) |p| {
            if (p.node != nearest and p.node != t and self.mark_fwd.has(p.node)) return null;
        }
        for (val_defs1) |p| {
            if (p.node != nearest and p.node != t and self.mark_fwd.has(p.node)) return null;
        }
        return fact.value;
    }

    /// Collect every `rhs` local for which a dominating `switch_stmt` on
    /// `cmp_op` forces the comparison on every path to `target`, with neither
    /// operand redefined between the comparison and `target`.
    /// Supports `.num_is_lt` (`lhs < rhs`), `.num_is_lte` (`lhs <= rhs`), and
    /// `.num_is_eq` (`lhs == rhs`, matched in either operand order).
    fn collectDominatingCmpUppers(
        self: *PlanProc,
        target: u32,
        lhs: LocalId,
        cmp_op: LowLevel,
        out: *std.ArrayList(LocalId),
    ) Allocator.Error!void {
        const dom = try self.domTree();
        const defs = try self.defIndex();
        const n = self.graph.nodes.items.len;
        for (0..n) |sw_usize| {
            const sw_node: u32 = @intCast(sw_usize);
            if (!self.graph.live[sw_node] or !dom.strictlyDominates(sw_node, target)) continue;
            const sw_stmt = self.store.getCFStmt(self.graph.nodes.items[sw_node]);
            if (sw_stmt != .switch_stmt) continue;
            const sw = sw_stmt.switch_stmt;
            const branches = self.store.getCFSwitchBranches(sw.branches);
            if (branches.len != 1) continue;
            const b0 = GuardedList.at(branches, 0);
            const true_stmt: CFStmtId = if (b0.value == 1) b0.body else if (b0.value == 0) sw.default_branch else continue;
            const false_stmt: CFStmtId = if (b0.value == 1) sw.default_branch else b0.body;
            if (@backingInt(true_stmt) == @backingInt(false_stmt)) continue;
            const true_node = self.graph.indexOf(true_stmt) orelse continue;
            if (!dom.dominates(true_node, target)) continue;
            // Ensure `true_node` is reachable ONLY via the true edge from `sw_node`.
            var unique_from_sw = true;
            var pred_seen = false;
            for (self.graph.pred.of(true_node)) |p| {
                if (!self.graph.live[p]) continue;
                if (p != sw_node) {
                    unique_from_sw = false;
                    break;
                }
                pred_seen = true;
            }
            if (!unique_from_sw or !pred_seen) continue;

            // Locate nearest dominating definition of `sw.cond`.
            var cond_node: u32 = none_idx;
            for (defs.nodesOf(sw.cond)) |p| {
                if (!dom.strictlyDominates(p.node, sw_node)) continue;
                if (cond_node == none_idx or dom.pre[p.node] > dom.pre[cond_node]) cond_node = p.node;
            }
            if (cond_node == none_idx) continue;
            const cond_stmt = self.store.getCFStmt(self.graph.nodes.items[cond_node]);
            if (cond_stmt != .assign_low_level) continue;
            const ll = cond_stmt.assign_low_level;
            const args = self.store.getLocalSpan(ll.args);
            if (args.len != 2) continue;
            const a0 = GuardedList.at(args, 0);
            const a1 = GuardedList.at(args, 1);
            if (self.store.getLocal(a0).layout_idx != .u64 or self.store.getLocal(a1).layout_idx != .u64) continue;
            const rhs_candidate = matchCmpUpperRhs(cmp_op, ll.op, a0, a1, lhs) orelse continue;

            // Verify `sw.cond` not redefined between `cond_node` and `sw_node`.
            try self.markBetween(cond_node, sw_node);
            var cond_killed = false;
            for (defs.nodesOf(sw.cond)) |p| {
                if (p.node != cond_node and p.node != sw_node and self.mark_fwd.has(p.node)) {
                    cond_killed = true;
                    break;
                }
            }
            if (cond_killed) continue;

            // Verify `a0` and `a1` not redefined between `cond_node` and `target`.
            try self.markBetween(cond_node, target);
            var op_killed = false;
            for (defs.nodesOf(a0)) |p| {
                if (p.node != cond_node and p.node != target and self.mark_fwd.has(p.node)) {
                    op_killed = true;
                    break;
                }
            }
            if (!op_killed) {
                for (defs.nodesOf(a1)) |p| {
                    if (p.node != cond_node and p.node != target and self.mark_fwd.has(p.node)) {
                        op_killed = true;
                        break;
                    }
                }
            }
            if (op_killed) continue;
            try out.append(self.allocator, rhs_candidate);
        }
    }

    /// Collect all non-overflowing `u64` multiply targets strictly dominating `target`.
    fn collectMulNoOvfLocals(self: *PlanProc, target: u32, out: *std.ArrayList(LocalId)) Allocator.Error!void {
        const dom = try self.domTree();
        for (self.graph.nodes.items, 0..) |sid, u_usize| {
            const u: u32 = @intCast(u_usize);
            if (!self.graph.live[u] or !dom.strictlyDominates(u, target)) continue;
            const stmt = self.store.getCFStmt(sid);
            if (stmt != .assign_low_level) continue;
            const ll = stmt.assign_low_level;
            const args = self.store.getLocalSpan(ll.args);
            if (isNoOverflowU64Mul(self.store, ll, args)) {
                try out.append(self.allocator, ll.target);
            }
        }
    }

    /// Collect all non-overflowing `u64` add targets strictly dominating `target`.
    fn collectAddNoOvfLocals(self: *PlanProc, target: u32, out: *std.ArrayList(LocalId)) Allocator.Error!void {
        const dom = try self.domTree();
        for (self.graph.nodes.items, 0..) |sid, u_usize| {
            const u: u32 = @intCast(u_usize);
            if (!self.graph.live[u] or !dom.strictlyDominates(u, target)) continue;
            const stmt = self.store.getCFStmt(sid);
            if (stmt != .assign_low_level) continue;
            const ll = stmt.assign_low_level;
            const args = self.store.getLocalSpan(ll.args);
            if (isNoOverflowU64Add(self.store, ll, args)) {
                try out.append(self.allocator, ll.target);
            }
        }
    }

    /// Sets `mark_fwd` for exactly the nodes lying on a `d`-free path from a
    /// successor of `d` to `t`.
    fn markBetween(self: *PlanProc, d: u32, t: u32) Allocator.Error!void {
        const n = self.graph.nodes.items.len;
        try self.mark_back.begin(self.allocator, n);
        try self.mark_fwd.begin(self.allocator, n);

        self.queue.clearRetainingCapacity();
        self.mark_back.set(t);
        try self.queue.append(self.allocator, t);
        while (self.queue.pop()) |u| {
            for (self.graph.pred.of(u)) |p| {
                if (p == d or self.mark_back.has(p)) continue;
                self.mark_back.set(p);
                try self.queue.append(self.allocator, p);
            }
        }

        self.queue.clearRetainingCapacity();
        for (self.graph.succ.of(d)) |v| {
            if (v == d or !self.mark_back.has(v) or self.mark_fwd.has(v)) continue;
            self.mark_fwd.set(v);
            try self.queue.append(self.allocator, v);
        }
        while (self.queue.pop()) |u| {
            for (self.graph.succ.of(u)) |v| {
                if (v == d or !self.mark_back.has(v) or self.mark_fwd.has(v)) continue;
                self.mark_fwd.set(v);
                try self.queue.append(self.allocator, v);
            }
        }
    }

    /// Returns true if a statement that reads a local in `body_defs` can execute
    /// after the loop exits and before the loop body redefines it.
    ///
    /// The scan walks everything reachable from the exit edge. Reaching the loop's
    /// own join statement means the loop can be entered again (an enclosing loop's
    /// backedge), so then the join's remainder must not read a body-defined local
    /// either: after the SIMD prefix the scalar body may not have run at all.
    fn exitRegionReadsAny(
        self: *PlanProc,
        region: *const LoopRegion,
        body_defs: *const std.AutoHashMap(u32, usize),
    ) Allocator.Error!bool {
        if (try self.loopRegionIsSealed(region, body_defs)) return false;

        const allocator = self.allocator;
        const store = self.store;
        const loop_join_stmt = self.graph.nodes.items[region.join_node];

        var visited = std.AutoHashMap(u32, void).init(allocator);
        defer visited.deinit();
        var stack: std.ArrayList(CFStmtId) = .empty;
        defer stack.deinit(allocator);

        const ReadCheck = struct {
            defs: *const std.AutoHashMap(u32, usize),
            found: *bool,
            fn note(ctx: @This(), read: LocalId) void {
                if (ctx.defs.contains(@backingInt(read))) ctx.found.* = true;
            }
        };

        var reentered = false;
        try stack.append(allocator, region.exit_head);
        while (stack.pop()) |sid| {
            if (@backingInt(sid) == @backingInt(loop_join_stmt)) {
                reentered = true;
                continue;
            }
            if ((try visited.getOrPut(@backingInt(sid))).found_existing) continue;
            const stmt = store.getCFStmt(sid);

            var hit = false;
            BodyClone.forEachStmtRead(store, stmt, ReadCheck{ .defs = body_defs, .found = &hit }, ReadCheck.note);
            if (hit) return true;

            if (stmt == .join) {
                try stack.append(allocator, stmt.join.body);
            }
            if (stmt == .jump) {
                if (self.graph.join_bodies.get(@backingInt(stmt.jump.target))) |jb| {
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

        if (reentered) {
            for (region.remainder_stmts) |sid| {
                var hit = false;
                BodyClone.forEachStmtRead(store, store.getCFStmt(sid), ReadCheck{ .defs = body_defs, .found = &hit }, ReadCheck.note);
                if (hit) return true;
            }
        }
        return false;
    }

    /// Cheap sufficient condition for "nothing after the exit reads a body-defined
    /// local": the loop's statements (header, body, backedge, remainder) can only be
    /// entered through the loop's own join statement, and every reader of a
    /// body-defined local is a header/body statement. Then the exit scan could never
    /// reach a reader, so it is skipped. Anything else falls back to the full scan.
    fn loopRegionIsSealed(
        self: *PlanProc,
        region: *const LoopRegion,
        body_defs: *const std.AutoHashMap(u32, usize),
    ) Allocator.Error!bool {
        try self.ensureEdges();
        const graph = &self.graph;

        var loop_nodes = std.AutoHashMap(u32, void).init(self.allocator);
        defer loop_nodes.deinit();
        var all_nodes = std.AutoHashMap(u32, void).init(self.allocator);
        defer all_nodes.deinit();

        const cond_node = graph.indexOf(region.cond_stmt) orelse return false;
        {
            try loop_nodes.put(cond_node, {});
            try loop_nodes.put(graph.indexOf(region.header_switch) orelse return false, {});
            for (region.body_stmts) |sid| try loop_nodes.put(graph.indexOf(sid) orelse return false, {});
            try loop_nodes.put(graph.indexOf(region.backedge_jump) orelse return false, {});
            var it = loop_nodes.keyIterator();
            while (it.next()) |k| try all_nodes.put(k.*, {});
            for (region.remainder_stmts) |sid| try all_nodes.put(graph.indexOf(sid) orelse return false, {});
        }
        if (all_nodes.contains(graph.indexOf(region.exit_head) orelse return false)) return false;

        var it = all_nodes.keyIterator();
        while (it.next()) |k| {
            const x = k.*;
            for (graph.pred.of(x)) |p| {
                if (p != region.join_node and !all_nodes.contains(p)) return false;
            }
            for (graph.join_owner.of(x)) |owner| {
                if (owner != region.join_node or x != cond_node) return false;
            }
        }

        const reads = try self.readIndex();
        var defs_it = body_defs.keyIterator();
        while (defs_it.next()) |raw| {
            for (reads.nodesOf(@fromBackingInt(raw.*))) |p| {
                if (!loop_nodes.contains(p.node)) return false;
            }
        }
        return true;
    }

    /// Forward greatest-fixed-point Must-dataflow proving `len(list_local) == limit_local`
    /// on entry to `target_node` across arbitrary joins, branches, and outer loops.
    /// Exact Galois dual of `VerifyProc.certifiesMustHaveLen`.
    fn provesMustHaveLen(
        self: *PlanProc,
        target_node: u32,
        limit_local: LocalId,
        list_local: LocalId,
    ) Allocator.Error!bool {
        try self.ensureEdges();
        const graph = &self.graph;
        const n = graph.nodes.items.len;
        if (target_node == 0 or target_node >= n or !graph.live[target_node]) return false;

        var domain = try buildLenDomain(self.allocator, self.store, graph, limit_local, list_local);
        defer domain.deinit();
        const words = domain.words;
        const last_mask = domain.last_mask;

        const in_bits = try self.allocator.alloc(u64, n * words);
        defer self.allocator.free(in_bits);
        const out_bits = try self.allocator.alloc(u64, n * words);
        defer self.allocator.free(out_bits);
        const tmp_in = try self.allocator.alloc(u64, words);
        defer self.allocator.free(tmp_in);
        const tmp_out = try self.allocator.alloc(u64, words);
        defer self.allocator.free(tmp_out);
        const in_queue = try self.allocator.alloc(bool, n);
        defer self.allocator.free(in_queue);
        @memset(in_queue, false);

        var worklist: std.ArrayList(u32) = .empty;
        defer worklist.deinit(self.allocator);

        const limit_raw = @backingInt(limit_local);

        const transferNode = struct {
            fn apply(
                store: *const LirStore,
                stmt: LIR.CFStmt,
                dom_map: *const std.AutoHashMap(u32, u32),
                lim_raw: u32,
                in_w: []const u64,
                out_w: []u64,
            ) void {
                // Entering a `.join` binds a continuation and proceeds to `join.remainder`
                // without mutating any local; join parameters are written strictly by `set_local`.
                if (stmt == .join) {
                    @memcpy(out_w, in_w);
                    return;
                }
                if (stmtDefinesLocal(store, stmt, lim_raw)) {
                    @memset(out_w, 0);
                    if (stmt == .assign_low_level) {
                        const ll = stmt.assign_low_level;
                        const args = store.getLocalSpan(ll.args);
                        if (ll.op == .list_len and args.len == 1 and @backingInt(ll.target) == lim_raw) {
                            if (dom_map.get(@backingInt(GuardedList.at(args, 0)))) |bit| {
                                out_w[bit / 64] |= @as(u64, 1) << @intCast(bit % 64);
                            }
                        }
                    }
                    return;
                }
                @memcpy(out_w, in_w);
                var src_was_in = false;
                const lp = lengthPreservingSource(store, stmt);
                if (lp) |edge| {
                    if (dom_map.get(@backingInt(edge.source))) |sbit| {
                        src_was_in = (in_w[sbit / 64] & (@as(u64, 1) << @intCast(sbit % 64))) != 0;
                    }
                }
                const KillCtx = struct {
                    map: *const std.AutoHashMap(u32, u32),
                    bits: []u64,
                    fn note(ctx: @This(), def_local: LocalId) void {
                        if (ctx.map.get(@backingInt(def_local))) |dbit| {
                            ctx.bits[dbit / 64] &= ~(@as(u64, 1) << @intCast(dbit % 64));
                        }
                    }
                };
                BodyClone.forEachStmtDef(store, stmt, KillCtx{ .map = dom_map, .bits = out_w }, KillCtx.note);
                if (lp) |edge| {
                    if (src_was_in) {
                        if (dom_map.get(@backingInt(edge.target))) |tbit| {
                            out_w[tbit / 64] |= @as(u64, 1) << @intCast(tbit % 64);
                        }
                    }
                }
            }
        }.apply;

        // Entry node 0 starts empty; all other live nodes start at TOP (all K bits set).
        @memset(in_bits[0..words], 0);
        transferNode(self.store, self.store.getCFStmt(graph.nodes.items[0]), &domain.map, limit_raw, in_bits[0..words], out_bits[0..words]);
        for (1..n) |u_usize| {
            const u: u32 = @intCast(u_usize);
            const in_slice = in_bits[u_usize * words .. (u_usize + 1) * words];
            const out_slice = out_bits[u_usize * words .. (u_usize + 1) * words];
            if (!graph.live[u]) {
                @memset(in_slice, 0);
                @memset(out_slice, 0);
                continue;
            }
            @memset(in_slice, ~@as(u64, 0));
            in_slice[words - 1] &= last_mask;
            transferNode(self.store, self.store.getCFStmt(graph.nodes.items[u]), &domain.map, limit_raw, in_slice, out_slice);
            in_queue[u] = true;
            try worklist.append(self.allocator, u);
        }

        while (worklist.pop()) |v| {
            in_queue[v] = false;
            var has_live_pred = false;
            @memset(tmp_in, ~@as(u64, 0));
            tmp_in[words - 1] &= last_mask;
            for (graph.pred.of(v)) |p| {
                if (!graph.live[p]) continue;
                has_live_pred = true;
                const p_out = out_bits[@as(usize, p) * words .. (@as(usize, p) + 1) * words];
                for (0..words) |w| tmp_in[w] &= p_out[w];
            }
            if (!has_live_pred) @memset(tmp_in, 0);

            const v_in = in_bits[@as(usize, v) * words .. (@as(usize, v) + 1) * words];
            if (std.mem.eql(u64, v_in, tmp_in)) continue;
            @memcpy(v_in, tmp_in);

            transferNode(self.store, self.store.getCFStmt(graph.nodes.items[v]), &domain.map, limit_raw, v_in, tmp_out);
            const v_out = out_bits[@as(usize, v) * words .. (@as(usize, v) + 1) * words];
            if (std.mem.eql(u64, v_out, tmp_out)) continue;
            @memcpy(v_out, tmp_out);

            for (graph.succ.of(v)) |s| {
                if (s == 0 or !graph.live[s] or in_queue[s]) continue;
                in_queue[s] = true;
                try worklist.append(self.allocator, s);
            }
        }

        return (in_bits[@as(usize, target_node) * words] & 1) != 0;
    }
};

/// Certifier-side per-procedure analysis state. It shares the graph and index
/// *data structures* with the planner but decides dominance (Semi-NCA instead of
/// reverse-postorder intersection), fact validity (a backward scan of statements
/// instead of forward/backward marking against definition lists) and post-exit
/// liveness (backward from the readers instead of forward from the exit) with its
/// own algorithms.
const VerifyProc = struct {
    allocator: Allocator,
    store: *const LirStore,
    graph: ProcGraph,
    dom: ?DomTree = null,
    defs: ?LocalIndex = null,
    reads: ?LocalIndex = null,
    seen: NodeMarks = .{},
    stack: std.ArrayList(u32) = .empty,

    fn init(allocator: Allocator, store: *const LirStore, root: CFStmtId) Allocator.Error!VerifyProc {
        var graph = try ProcGraph.init(allocator, store, root);
        errdefer graph.deinit(allocator);
        try graph.ensureEdges(allocator, store);
        return .{ .allocator = allocator, .store = store, .graph = graph };
    }

    fn deinit(self: *VerifyProc) void {
        if (self.dom) |*d| d.deinit(self.allocator);
        if (self.defs) |*d| d.deinit(self.allocator);
        if (self.reads) |*r| r.deinit(self.allocator);
        self.seen.deinit(self.allocator);
        self.stack.deinit(self.allocator);
        self.graph.deinit(self.allocator);
    }

    fn domTree(self: *VerifyProc) Allocator.Error!*const DomTree {
        if (self.dom == null) {
            const idom = try idomBySemiNca(self.allocator, self.graph.nodes.items.len, &self.graph.succ, &self.graph.pred);
            defer self.allocator.free(idom);
            self.dom = try DomTree.fromIdom(self.allocator, idom);
        }
        return &self.dom.?;
    }

    fn defIndex(self: *VerifyProc) Allocator.Error!*const LocalIndex {
        if (self.defs == null) {
            self.defs = try LocalIndex.build(self.allocator, self.store, self.graph.nodes.items, .defs);
        }
        return &self.defs.?;
    }

    fn readIndex(self: *VerifyProc) Allocator.Error!*const LocalIndex {
        if (self.reads == null) {
            self.reads = try LocalIndex.build(self.allocator, self.store, self.graph.nodes.items, .reads);
        }
        return &self.reads.?;
    }

    fn resetSeen(self: *VerifyProc) Allocator.Error!void {
        try self.seen.begin(self.allocator, self.graph.nodes.items.len);
        self.stack.clearRetainingCapacity();
    }

    /// The fact about `key` that holds every time control reaches node `t`, if any.
    /// Every fact-producing definition of `key` is tried on its own merits.
    fn baseFact(self: *VerifyProc, t: u32, key: LocalId) Allocator.Error!?FactValue {
        const dom = try self.domTree();
        const defs = try self.defIndex();
        for (defs.nodesOf(key)) |p| {
            const d = p.node;
            if (d == t) continue;
            const fact = stmtFact(self.store, self.store.getCFStmt(self.graph.nodes.items[d])) orelse continue;
            if (fact.key != key) continue;
            if (!dom.strictlyDominates(d, t)) continue;
            if (try self.redefinedBetween(d, t, key, fact.value.locals())) continue;
            return fact.value;
        }
        return null;
    }

    /// True if a reachable statement other than `d` and `t`, from which `t` can be
    /// reached without passing through `d`, defines `key` or any local in `vals`.
    /// Found by walking predecessors from `t` and never stepping into `d`.
    fn redefinedBetween(self: *VerifyProc, d: u32, t: u32, key: LocalId, vals: [2]?LocalId) Allocator.Error!bool {
        const defs = try self.defIndex();
        var other_def = false;
        for (defs.nodesOf(key)) |p| {
            if (p.node != d and p.node != t) other_def = true;
        }
        for (vals) |maybe_v| {
            if (maybe_v) |v| {
                for (defs.nodesOf(v)) |p| {
                    if (p.node != d and p.node != t) other_def = true;
                }
            }
        }
        if (!other_def) return false;

        try self.resetSeen();
        self.seen.set(t);
        try self.stack.append(self.allocator, t);
        while (self.stack.pop()) |u| {
            if (u != t) {
                if (!self.graph.live[u]) continue;
                // A `d`-free path from the root into `t` would contradict dominance.
                if (u == 0) return true;
                var hit = false;
                const DefCheck = struct {
                    key_raw: u32,
                    val0_raw: ?u32,
                    val1_raw: ?u32,
                    hit: *bool,
                    fn note(ctx: @This(), def_local: LocalId) void {
                        const r = @backingInt(def_local);
                        if (r == ctx.key_raw) ctx.hit.* = true;
                        if (ctx.val0_raw) |vr| {
                            if (r == vr) ctx.hit.* = true;
                        }
                        if (ctx.val1_raw) |vr| {
                            if (r == vr) ctx.hit.* = true;
                        }
                    }
                };
                BodyClone.forEachStmtDef(
                    self.store,
                    self.store.getCFStmt(self.graph.nodes.items[u]),
                    DefCheck{
                        .key_raw = @backingInt(key),
                        .val0_raw = if (vals[0]) |v| @backingInt(v) else null,
                        .val1_raw = if (vals[1]) |v| @backingInt(v) else null,
                        .hit = &hit,
                    },
                    DefCheck.note,
                );
                if (hit) return true;
            }
            for (self.graph.pred.of(u)) |p| {
                if (p == d or self.seen.has(p)) continue;
                self.seen.set(p);
                try self.stack.append(self.allocator, p);
            }
        }
        return false;
    }

    /// Independent certifier-side dominating comparison collector using Semi-NCA
    /// dominance and backward predecessor redefinition checking.
    fn collectDominatingCmpUppers(
        self: *VerifyProc,
        target: u32,
        lhs: LocalId,
        cmp_op: LowLevel,
        out: *std.ArrayList(LocalId),
    ) Allocator.Error!void {
        const dom = try self.domTree();
        const defs = try self.defIndex();
        const n = self.graph.nodes.items.len;
        for (0..n) |sw_usize| {
            const sw_node: u32 = @intCast(sw_usize);
            if (!self.graph.live[sw_node] or !dom.strictlyDominates(sw_node, target)) continue;
            const sw_stmt = self.store.getCFStmt(self.graph.nodes.items[sw_node]);
            if (sw_stmt != .switch_stmt) continue;
            const sw = sw_stmt.switch_stmt;
            const branches = self.store.getCFSwitchBranches(sw.branches);
            if (branches.len != 1) continue;
            const b0 = GuardedList.at(branches, 0);
            const true_stmt: CFStmtId = if (b0.value == 1) b0.body else if (b0.value == 0) sw.default_branch else continue;
            const false_stmt: CFStmtId = if (b0.value == 1) sw.default_branch else b0.body;
            if (@backingInt(true_stmt) == @backingInt(false_stmt)) continue;
            const true_node = self.graph.indexOf(true_stmt) orelse continue;
            if (!dom.dominates(true_node, target)) continue;
            var unique_from_sw = true;
            var pred_seen = false;
            for (self.graph.pred.of(true_node)) |p| {
                if (!self.graph.live[p]) continue;
                if (p != sw_node) {
                    unique_from_sw = false;
                    break;
                }
                pred_seen = true;
            }
            if (!unique_from_sw or !pred_seen) continue;

            for (defs.nodesOf(sw.cond)) |p| {
                const cond_node = p.node;
                if (!dom.strictlyDominates(cond_node, sw_node)) continue;
                const cond_stmt = self.store.getCFStmt(self.graph.nodes.items[cond_node]);
                if (cond_stmt != .assign_low_level) continue;
                const ll = cond_stmt.assign_low_level;
                const args = self.store.getLocalSpan(ll.args);
                if (args.len != 2) continue;
                const a0 = GuardedList.at(args, 0);
                const a1 = GuardedList.at(args, 1);
                if (self.store.getLocal(a0).layout_idx != .u64 or self.store.getLocal(a1).layout_idx != .u64) continue;
                const rhs_candidate = matchCmpUpperRhs(cmp_op, ll.op, a0, a1, lhs) orelse continue;
                if (try self.redefinedBetween(cond_node, sw_node, sw.cond, .{ null, null })) continue;
                if (try self.redefinedBetween(cond_node, target, a0, .{ a1, null })) continue;
                try out.append(self.allocator, rhs_candidate);
                break;
            }
        }
    }

    /// Independent certifier-side collector of dominating non-overflowing `u64` multiplies.
    fn collectMulNoOvfLocals(self: *VerifyProc, target: u32, out: *std.ArrayList(LocalId)) Allocator.Error!void {
        const dom = try self.domTree();
        for (self.graph.nodes.items, 0..) |sid, u_usize| {
            const u: u32 = @intCast(u_usize);
            if (!self.graph.live[u] or !dom.strictlyDominates(u, target)) continue;
            const stmt = self.store.getCFStmt(sid);
            if (stmt != .assign_low_level) continue;
            const ll = stmt.assign_low_level;
            const args = self.store.getLocalSpan(ll.args);
            if (isNoOverflowU64Mul(self.store, ll, args)) {
                try out.append(self.allocator, ll.target);
            }
        }
    }

    /// Independent certifier-side collector of dominating non-overflowing `u64` adds.
    fn collectAddNoOvfLocals(self: *VerifyProc, target: u32, out: *std.ArrayList(LocalId)) Allocator.Error!void {
        const dom = try self.domTree();
        for (self.graph.nodes.items, 0..) |sid, u_usize| {
            const u: u32 = @intCast(u_usize);
            if (!self.graph.live[u] or !dom.strictlyDominates(u, target)) continue;
            const stmt = self.store.getCFStmt(sid);
            if (stmt != .assign_low_level) continue;
            const ll = stmt.assign_low_level;
            const args = self.store.getLocalSpan(ll.args);
            if (isNoOverflowU64Add(self.store, ll, args)) {
                try out.append(self.allocator, ll.target);
            }
        }
    }

    /// True if a statement that reads a local in `body_defs` can execute after the
    /// loop exits and before the loop body redefines it.
    ///
    /// Decided backward: start from every reader of a body-defined local and walk
    /// the post-exit successor relation in reverse; the loop is unsafe exactly when
    /// that walk arrives at the exit edge. The loop's own join statement is never
    /// walked *through* (re-entering the loop runs the header and body, which
    /// define before they read), but when the join's remainder itself reads a
    /// body-defined local the join statement is a start node too, so a loop that
    /// can be re-entered from its exit is rejected.
    fn exitCanReachBodyDefReader(
        self: *VerifyProc,
        exit_node: u32,
        join_node: u32,
        remainder_stmts: []const CFStmtId,
        body_defs: *const std.AutoHashMap(u32, usize),
    ) Allocator.Error!bool {
        const reads = try self.readIndex();
        try self.resetSeen();

        var defs_it = body_defs.keyIterator();
        while (defs_it.next()) |raw| {
            for (reads.nodesOf(@fromBackingInt(raw.*))) |p| {
                if (p.node == join_node or self.seen.has(p.node)) continue;
                self.seen.set(p.node);
                try self.stack.append(self.allocator, p.node);
            }
        }
        var remainder_reads = false;
        for (remainder_stmts) |sid| {
            const node = self.graph.indexOf(sid) orelse continue;
            if (self.seen.has(node)) remainder_reads = true;
        }
        if (remainder_reads) {
            self.seen.set(join_node);
            try self.stack.append(self.allocator, join_node);
        }

        while (self.stack.pop()) |u| {
            if (u == exit_node) return true;
            for (self.graph.pred.of(u)) |p| {
                if (p == join_node or self.seen.has(p)) continue;
                self.seen.set(p);
                try self.stack.append(self.allocator, p);
            }
            for (self.graph.join_owner.of(u)) |owner| {
                if (owner == join_node or self.seen.has(owner)) continue;
                self.seen.set(owner);
                try self.stack.append(self.allocator, owner);
            }
        }
        return false;
    }

    /// Independent backward least-fixed-point proof-obligation discharge certifying
    /// `len(list_local) == limit_local` on entry to `target_node`.
    /// Exact Galois adjoint of `PlanProc.provesMustHaveLen`.
    fn certifiesMustHaveLen(
        self: *VerifyProc,
        target_node: u32,
        limit_local: LocalId,
        list_local: LocalId,
    ) Allocator.Error!bool {
        const graph = &self.graph;
        const n = graph.nodes.items.len;
        if (target_node == 0 or target_node >= n or !graph.live[target_node]) return false;

        var domain = try buildLenDomain(self.allocator, self.store, graph, limit_local, list_local);
        defer domain.deinit();
        const words = domain.words;

        const need_out = try self.allocator.alloc(u64, n * words);
        defer self.allocator.free(need_out);
        @memset(need_out, 0);
        const need_in = try self.allocator.alloc(u64, words);
        defer self.allocator.free(need_in);
        const in_queue = try self.allocator.alloc(bool, n);
        defer self.allocator.free(in_queue);
        @memset(in_queue, false);

        var worklist: std.ArrayList(u32) = .empty;
        defer worklist.deinit(self.allocator);

        for (graph.pred.of(target_node)) |p| {
            if (!graph.live[p]) continue;
            need_out[@as(usize, p) * words] |= 1;
            if (!in_queue[p]) {
                in_queue[p] = true;
                try worklist.append(self.allocator, p);
            }
        }
        if (worklist.items.len == 0) return false;

        const limit_raw = @backingInt(limit_local);
        while (worklist.pop()) |u| {
            in_queue[u] = false;
            const out_w = need_out[@as(usize, u) * words .. (@as(usize, u) + 1) * words];
            const stmt = self.store.getCFStmt(graph.nodes.items[u]);

            if (stmt == .join) {
                @memcpy(need_in, out_w);
            } else if (stmtDefinesLocal(self.store, stmt, limit_raw)) {
                var allowed_bit: ?u32 = null;
                if (stmt == .assign_low_level) {
                    const ll = stmt.assign_low_level;
                    const args = self.store.getLocalSpan(ll.args);
                    if (ll.op == .list_len and args.len == 1 and @backingInt(ll.target) == limit_raw) {
                        allowed_bit = domain.map.get(@backingInt(GuardedList.at(args, 0)));
                    }
                }
                for (0..words) |w| {
                    var rem = out_w[w];
                    if (allowed_bit) |ab| {
                        if (ab / 64 == w) rem &= ~(@as(u64, 1) << @intCast(ab % 64));
                    }
                    if (rem != 0) return false;
                }
                // All obligations on exit from `u` are discharged by `limit_local = list_len(src)`.
                continue;
            } else {
                @memcpy(need_in, out_w);
                if (lengthPreservingSource(self.store, stmt)) |edge| {
                    if (domain.map.get(@backingInt(edge.target))) |tbit| {
                        const tw = tbit / 64;
                        const tm = @as(u64, 1) << @intCast(tbit % 64);
                        if ((out_w[tw] & tm) != 0) {
                            need_in[tw] &= ~tm;
                            const sbit = domain.map.get(@backingInt(edge.source)) orelse return false;
                            need_in[sbit / 64] |= @as(u64, 1) << @intCast(sbit % 64);
                        }
                    }
                } else {
                    var killed_needed = false;
                    const KillCheck = struct {
                        map: *const std.AutoHashMap(u32, u32),
                        out_bits: []const u64,
                        hit: *bool,
                        fn note(ctx: @This(), def_local: LocalId) void {
                            if (ctx.map.get(@backingInt(def_local))) |dbit| {
                                if ((ctx.out_bits[dbit / 64] & (@as(u64, 1) << @intCast(dbit % 64))) != 0) {
                                    ctx.hit.* = true;
                                }
                            }
                        }
                    };
                    BodyClone.forEachStmtDef(
                        self.store,
                        stmt,
                        KillCheck{ .map = &domain.map, .out_bits = out_w, .hit = &killed_needed },
                        KillCheck.note,
                    );
                    if (killed_needed) return false;
                }
            }

            var any_need = false;
            for (need_in) |w| {
                if (w != 0) {
                    any_need = true;
                    break;
                }
            }
            if (!any_need) continue;
            if (u == 0) return false;

            for (graph.pred.of(u)) |p| {
                if (!graph.live[p]) continue;
                const p_out = need_out[@as(usize, p) * words .. (@as(usize, p) + 1) * words];
                var changed = false;
                for (0..words) |w| {
                    const merged = p_out[w] | need_in[w];
                    if (merged != p_out[w]) {
                        p_out[w] = merged;
                        changed = true;
                    }
                }
                if (changed and !in_queue[p]) {
                    in_queue[p] = true;
                    try worklist.append(self.allocator, p);
                }
            }
        }
        return true;
    }
};

const LenDomain = struct {
    map: std.AutoHashMap(u32, u32),
    words: usize,
    last_mask: u64,

    fn deinit(self: *LenDomain) void {
        self.map.deinit();
    }
};

fn buildLenDomain(
    allocator: Allocator,
    store: *const LirStore,
    graph: *const ProcGraph,
    limit_local: LocalId,
    list_local: LocalId,
) Allocator.Error!LenDomain {
    var map = std.AutoHashMap(u32, u32).init(allocator);
    errdefer map.deinit();
    try map.put(@backingInt(list_local), 0);
    var next_bit: u32 = 1;
    const limit_raw = @backingInt(limit_local);

    for (graph.nodes.items, 0..) |sid, idx| {
        if (!graph.live[idx]) continue;
        const stmt = store.getCFStmt(sid);
        if (stmt == .assign_low_level) {
            const ll = stmt.assign_low_level;
            const args = store.getLocalSpan(ll.args);
            if (ll.op == .list_len and args.len == 1 and @backingInt(ll.target) == limit_raw) {
                const gop = try map.getOrPut(@backingInt(GuardedList.at(args, 0)));
                if (!gop.found_existing) {
                    gop.value_ptr.* = next_bit;
                    next_bit += 1;
                }
            }
        }
        if (lengthPreservingSource(store, stmt)) |edge| {
            for ([_]LocalId{ edge.target, edge.source }) |loc| {
                const gop = try map.getOrPut(@backingInt(loc));
                if (!gop.found_existing) {
                    gop.value_ptr.* = next_bit;
                    next_bit += 1;
                }
            }
        }
    }
    const words = (next_bit + 63) / 64;
    const rem = next_bit % 64;
    const last_mask: u64 = if (rem == 0) ~@as(u64, 0) else (@as(u64, 1) << @intCast(rem)) - 1;
    return .{ .map = map, .words = words, .last_mask = last_mask };
}

fn stmtDefinesLocal(store: *const LirStore, stmt: LIR.CFStmt, target_raw: u32) bool {
    var hit = false;
    const Ctx = struct {
        needle: u32,
        found: *bool,
        fn note(ctx: @This(), def_local: LocalId) void {
            if (@backingInt(def_local) == ctx.needle) ctx.found.* = true;
        }
    };
    BodyClone.forEachStmtDef(store, stmt, Ctx{ .needle = target_raw, .found = &hit }, Ctx.note);
    return hit;
}

const FactSource = union(enum) {
    planner: *PlanProc,
    verifier: *VerifyProc,
};

/// The facts known on entry to one loop: the dominating facts of the procedure
/// (looked up on demand from `source`) overlaid with what the walk of the join's
/// remainder kills and establishes.
const FactView = struct {
    source: FactSource,
    target: u32,
    len_over: std.AutoHashMap(u32, LocalId),
    alias_over: std.AutoHashMap(u32, LocalId),
    same_len_over: std.AutoHashMap(u32, LocalId),
    mul_over: std.AutoHashMap(u32, BinPair),
    add_over: std.AutoHashMap(u32, BinPair),
    lit_over: std.AutoHashMap(u32, i64),
    /// Locals redefined by the remainder: no dominating fact keyed by one survives.
    dead_keys: std.AutoHashMap(u32, void),
    /// Locals redefined by the remainder: no dominating fact sourced from one survives.
    dead_vals: std.AutoHashMap(u32, void),
    cache: std.AutoHashMap(u32, ?FactValue),
    allocator: Allocator,

    fn init(allocator: Allocator, source: FactSource, target: u32) FactView {
        return .{
            .source = source,
            .target = target,
            .len_over = std.AutoHashMap(u32, LocalId).init(allocator),
            .alias_over = std.AutoHashMap(u32, LocalId).init(allocator),
            .same_len_over = std.AutoHashMap(u32, LocalId).init(allocator),
            .mul_over = std.AutoHashMap(u32, BinPair).init(allocator),
            .add_over = std.AutoHashMap(u32, BinPair).init(allocator),
            .lit_over = std.AutoHashMap(u32, i64).init(allocator),
            .dead_keys = std.AutoHashMap(u32, void).init(allocator),
            .dead_vals = std.AutoHashMap(u32, void).init(allocator),
            .cache = std.AutoHashMap(u32, ?FactValue).init(allocator),
            .allocator = allocator,
        };
    }

    fn deinit(self: *FactView) void {
        self.len_over.deinit();
        self.alias_over.deinit();
        self.same_len_over.deinit();
        self.mul_over.deinit();
        self.add_over.deinit();
        self.lit_over.deinit();
        self.dead_keys.deinit();
        self.dead_vals.deinit();
        self.cache.deinit();
    }

    /// Kill every fact referencing `local` as either key or source (redefinition invalidation).
    fn killLocal(self: *FactView, local: LocalId) Allocator.Error!void {
        const raw = @backingInt(local);
        try self.dead_keys.put(raw, {});
        try self.dead_vals.put(raw, {});
        _ = self.len_over.remove(raw);
        _ = self.alias_over.remove(raw);
        _ = self.same_len_over.remove(raw);
        _ = self.mul_over.remove(raw);
        _ = self.add_over.remove(raw);
        _ = self.lit_over.remove(raw);

        var dead: std.ArrayList(u32) = .empty;
        defer dead.deinit(self.allocator);
        {
            var it = self.len_over.iterator();
            while (it.next()) |e| {
                if (@backingInt(e.value_ptr.*) == raw) try dead.append(self.allocator, e.key_ptr.*);
            }
            for (dead.items) |k| _ = self.len_over.remove(k);
        }
        dead.clearRetainingCapacity();
        {
            var it = self.alias_over.iterator();
            while (it.next()) |e| {
                if (@backingInt(e.value_ptr.*) == raw) try dead.append(self.allocator, e.key_ptr.*);
            }
            for (dead.items) |k| _ = self.alias_over.remove(k);
        }
        dead.clearRetainingCapacity();
        {
            var it = self.same_len_over.iterator();
            while (it.next()) |e| {
                if (@backingInt(e.value_ptr.*) == raw) try dead.append(self.allocator, e.key_ptr.*);
            }
            for (dead.items) |k| _ = self.same_len_over.remove(k);
        }
        dead.clearRetainingCapacity();
        {
            var it = self.mul_over.iterator();
            while (it.next()) |e| {
                if (@backingInt(e.value_ptr.lhs) == raw or @backingInt(e.value_ptr.rhs) == raw) {
                    try dead.append(self.allocator, e.key_ptr.*);
                }
            }
            for (dead.items) |k| _ = self.mul_over.remove(k);
        }
        dead.clearRetainingCapacity();
        {
            var it = self.add_over.iterator();
            while (it.next()) |e| {
                if (@backingInt(e.value_ptr.lhs) == raw or @backingInt(e.value_ptr.rhs) == raw) {
                    try dead.append(self.allocator, e.key_ptr.*);
                }
            }
            for (dead.items) |k| _ = self.add_over.remove(k);
        }
    }

    /// Record `key = list_len(list)`. `key` must have been killed first.
    fn putLen(self: *FactView, key: LocalId, list: LocalId) Allocator.Error!void {
        std.debug.assert(self.dead_keys.contains(@backingInt(key)));
        try self.len_over.put(@backingInt(key), list);
    }

    /// Record `key = source`. `key` must have been killed first.
    fn putAlias(self: *FactView, key: LocalId, source_local: LocalId) Allocator.Error!void {
        std.debug.assert(self.dead_keys.contains(@backingInt(key)));
        try self.alias_over.put(@backingInt(key), source_local);
    }

    /// Record `key = same_len_list(source)`. `key` must have been killed first.
    fn putSameLenList(self: *FactView, key: LocalId, source_local: LocalId) Allocator.Error!void {
        std.debug.assert(self.dead_keys.contains(@backingInt(key)));
        try self.same_len_over.put(@backingInt(key), source_local);
    }

    /// Record `key = lhs * rhs` (non-overflowing `u64`). `key` must have been killed first.
    fn putMulNoOvf(self: *FactView, key: LocalId, lhs: LocalId, rhs: LocalId) Allocator.Error!void {
        std.debug.assert(self.dead_keys.contains(@backingInt(key)));
        try self.mul_over.put(@backingInt(key), .{ .lhs = lhs, .rhs = rhs });
    }

    /// Record `key = lhs + rhs` (non-overflowing `u64`). `key` must have been killed first.
    fn putAddNoOvf(self: *FactView, key: LocalId, lhs: LocalId, rhs: LocalId) Allocator.Error!void {
        std.debug.assert(self.dead_keys.contains(@backingInt(key)));
        try self.add_over.put(@backingInt(key), .{ .lhs = lhs, .rhs = rhs });
    }

    /// Record `key = value`. `key` must have been killed first.
    fn putLit(self: *FactView, key: LocalId, value: i64) Allocator.Error!void {
        std.debug.assert(self.dead_keys.contains(@backingInt(key)));
        try self.lit_over.put(@backingInt(key), value);
    }

    fn base(self: *FactView, key: LocalId) Allocator.Error!?FactValue {
        const raw = @backingInt(key);
        if (self.dead_keys.contains(raw)) return null;
        const found: ?FactValue = if (self.cache.get(raw)) |cached| cached else blk: {
            const computed = switch (self.source) {
                .planner => |p| try p.baseFact(self.target, key),
                .verifier => |v| try v.baseFact(self.target, key),
            };
            try self.cache.put(raw, computed);
            break :blk computed;
        };
        const fact = found orelse return null;
        for (fact.locals()) |maybe_src| {
            if (maybe_src) |source_local| {
                if (self.dead_vals.contains(@backingInt(source_local))) return null;
            }
        }
        return fact;
    }

    fn lenOf(self: *FactView, key: LocalId) Allocator.Error!?LocalId {
        if (self.len_over.get(@backingInt(key))) |list| return list;
        const fact = (try self.base(key)) orelse return null;
        return switch (fact) {
            .len => |list| list,
            .alias, .same_len_list, .mul_no_ovf, .add_no_ovf, .lit => null,
        };
    }

    fn aliasOf(self: *FactView, key: LocalId) Allocator.Error!?LocalId {
        if (self.alias_over.get(@backingInt(key))) |source_local| return source_local;
        const fact = (try self.base(key)) orelse return null;
        return switch (fact) {
            .alias => |source_local| source_local,
            .len, .same_len_list, .mul_no_ovf, .add_no_ovf, .lit => null,
        };
    }

    fn sameLenOf(self: *FactView, key: LocalId) Allocator.Error!?LocalId {
        if (self.same_len_over.get(@backingInt(key))) |source_local| return source_local;
        const fact = (try self.base(key)) orelse return null;
        return switch (fact) {
            .same_len_list => |source_local| source_local,
            .len, .alias, .mul_no_ovf, .add_no_ovf, .lit => null,
        };
    }

    fn mulNoOvfOf(self: *FactView, key: LocalId) Allocator.Error!?BinPair {
        if (self.mul_over.get(@backingInt(key))) |m| return m;
        const fact = (try self.base(key)) orelse return null;
        return switch (fact) {
            .mul_no_ovf => |m| m,
            .len, .alias, .same_len_list, .add_no_ovf, .lit => null,
        };
    }

    fn addNoOvfOf(self: *FactView, key: LocalId) Allocator.Error!?BinPair {
        if (self.add_over.get(@backingInt(key))) |a| return a;
        const fact = (try self.base(key)) orelse return null;
        return switch (fact) {
            .add_no_ovf => |a| a,
            .len, .alias, .same_len_list, .mul_no_ovf, .lit => null,
        };
    }

    fn litOf(self: *FactView, key: LocalId) Allocator.Error!?i64 {
        const root = try self.resolveRoot(key);
        if (self.lit_over.get(@backingInt(root))) |value| return value;
        const fact = (try self.base(root)) orelse return null;
        return switch (fact) {
            .lit => |value| value,
            .len, .alias, .same_len_list, .mul_no_ovf, .add_no_ovf => null,
        };
    }

    fn resolveRoot(self: *FactView, start: LocalId) Allocator.Error!LocalId {
        var cur = start;
        var steps: u32 = 0;
        while (steps < 32) : (steps += 1) {
            const next = (try self.aliasOf(cur)) orelse break;
            if (@backingInt(next) == @backingInt(cur)) break;
            cur = next;
        }
        return cur;
    }

    fn resolveListRoot(self: *FactView, start: LocalId) Allocator.Error!LocalId {
        var cur = start;
        var steps: u32 = 0;
        while (steps < 32) : (steps += 1) {
            const next = (try self.aliasOf(cur)) orelse (try self.sameLenOf(cur)) orelse break;
            if (@backingInt(next) == @backingInt(cur)) break;
            cur = next;
        }
        return cur;
    }

    fn provesLimitForList(
        self: *FactView,
        limit_local: LocalId,
        list_local: LocalId,
        entry_jump_node: u32,
    ) Allocator.Error!bool {
        const list_root = try self.resolveListRoot(list_local);
        var cur = limit_local;
        var steps: u32 = 0;
        while (steps < 32) : (steps += 1) {
            if (try self.lenOf(cur)) |measured_list| {
                if (@backingInt(try self.resolveListRoot(measured_list)) == @backingInt(list_root)) {
                    return true;
                }
            }
            const next = (try self.aliasOf(cur)) orelse break;
            if (@backingInt(next) == @backingInt(cur)) break;
            cur = next;
        }
        const limit_root = try self.resolveRoot(limit_local);
        return switch (self.source) {
            .planner => |p| try p.provesMustHaveLen(entry_jump_node, limit_root, list_local),
            .verifier => |v| try v.certifiesMustHaveLen(entry_jump_node, limit_root, list_local),
        };
    }

    /// Prove `bound_local <= len(list_local)` via exact `provesLimitForList` OR a
    /// dominating `num_is_lte(bound_local, len_l)` / `num_is_eq(bound_local, len_l)`
    /// guard where `provesLimitForList(len_l, list_local, entry_jump_node)` holds.
    fn provesBoundLeqListLen(
        self: *FactView,
        bound_local: LocalId,
        list_local: LocalId,
        entry_jump_node: u32,
    ) Allocator.Error!bool {
        if (try self.provesLimitForList(bound_local, list_local, entry_jump_node)) return true;
        const bound_root = try self.resolveRoot(bound_local);
        if (self.dead_vals.contains(@backingInt(bound_root))) return false;
        var cmp_uppers: std.ArrayList(LocalId) = .empty;
        defer cmp_uppers.deinit(self.allocator);
        for ([_]LowLevel{ .num_is_lte, .num_is_eq }) |cmp_op| {
            switch (self.source) {
                .planner => |p| try p.collectDominatingCmpUppers(self.target, bound_root, cmp_op, &cmp_uppers),
                .verifier => |v| try v.collectDominatingCmpUppers(self.target, bound_root, cmp_op, &cmp_uppers),
            }
        }
        for (cmp_uppers.items) |len_candidate| {
            if (self.dead_vals.contains(@backingInt(len_candidate))) continue;
            if (try self.provesLimitForList(len_candidate, list_local, entry_jump_node)) {
                return true;
            }
        }
        return false;
    }

    /// Prove that every access `base + iv` for `0 <= iv < limit_local` is strictly
    /// in bounds of `list_local` (`base + limit_local <= len(list_local) < 2^64`).
    /// When `base_local == null`, reduces directly to `provesLimitForList`.
    fn provesAffineLimitForList(
        self: *FactView,
        base_local: ?LocalId,
        limit_local: LocalId,
        list_local: LocalId,
        entry_jump_node: u32,
    ) Allocator.Error!bool {
        const b = base_local orelse return self.provesLimitForList(limit_local, list_local, entry_jump_node);
        const b_root = try self.resolveRoot(b);
        const lim_root = try self.resolveRoot(limit_local);

        // Rule 1 (direct linear slice bound): a dominating non-overflowing
        // `end = base + limit` satisfies `end <= len(list)`.
        {
            var add_locals: std.ArrayList(LocalId) = .empty;
            defer add_locals.deinit(self.allocator);
            var add_over_it = self.add_over.keyIterator();
            while (add_over_it.next()) |k| {
                try add_locals.append(self.allocator, @fromBackingInt(k.*));
            }
            switch (self.source) {
                .planner => |p| try p.collectAddNoOvfLocals(self.target, &add_locals),
                .verifier => |v| try v.collectAddNoOvfLocals(self.target, &add_locals),
            }
            for (add_locals.items) |end_local| {
                const add_pair = (try self.addNoOvfOf(end_local)) orelse continue;
                const a0 = try self.resolveRoot(add_pair.lhs);
                const a1 = try self.resolveRoot(add_pair.rhs);
                const matches_sum =
                    (@backingInt(a0) == @backingInt(b_root) and @backingInt(a1) == @backingInt(lim_root)) or
                    (@backingInt(a1) == @backingInt(b_root) and @backingInt(a0) == @backingInt(lim_root));
                if (!matches_sum) continue;
                if (try self.provesBoundLeqListLen(end_local, list_local, entry_jump_node)) {
                    return true;
                }
            }
        }

        // Rule 2 (2D row-major product bound): `base = outer_iv * limit`,
        // dominating `outer_iv < outer_lim`, dominating non-overflowing
        // `total = outer_lim * limit`, and `total <= len(list)`.
        const mul = (try self.mulNoOvfOf(b_root)) orelse return false;
        const m0 = try self.resolveRoot(mul.lhs);
        const m1 = try self.resolveRoot(mul.rhs);
        const outer_iv: LocalId = if (@backingInt(m0) == @backingInt(lim_root))
            m1
        else if (@backingInt(m1) == @backingInt(lim_root))
            m0
        else
            return false;
        if (self.dead_vals.contains(@backingInt(outer_iv))) return false;

        var uppers: std.ArrayList(LocalId) = .empty;
        defer uppers.deinit(self.allocator);
        switch (self.source) {
            .planner => |p| try p.collectDominatingCmpUppers(self.target, outer_iv, .num_is_lt, &uppers),
            .verifier => |v| try v.collectDominatingCmpUppers(self.target, outer_iv, .num_is_lt, &uppers),
        }
        if (uppers.items.len == 0) return false;

        var mul_locals: std.ArrayList(LocalId) = .empty;
        defer mul_locals.deinit(self.allocator);
        var over_it = self.mul_over.keyIterator();
        while (over_it.next()) |k| {
            try mul_locals.append(self.allocator, @fromBackingInt(k.*));
        }
        switch (self.source) {
            .planner => |p| try p.collectMulNoOvfLocals(self.target, &mul_locals),
            .verifier => |v| try v.collectMulNoOvfLocals(self.target, &mul_locals),
        }

        for (uppers.items) |raw_upper| {
            if (self.dead_vals.contains(@backingInt(raw_upper))) continue;
            const outer_lim = try self.resolveRoot(raw_upper);
            for (mul_locals.items) |total_len| {
                const tm = (try self.mulNoOvfOf(total_len)) orelse continue;
                const t0 = try self.resolveRoot(tm.lhs);
                const t1 = try self.resolveRoot(tm.rhs);
                const matches_product =
                    (@backingInt(t0) == @backingInt(outer_lim) and @backingInt(t1) == @backingInt(lim_root)) or
                    (@backingInt(t1) == @backingInt(outer_lim) and @backingInt(t0) == @backingInt(lim_root));
                if (!matches_product) continue;
                if (try self.provesBoundLeqListLen(total_len, list_local, entry_jump_node)) {
                    return true;
                }
            }
        }
        return false;
    }
};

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
        return op == .num_sqrt or op == .num_negate or op == .num_abs;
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

/// Map a scalar binary op to a 128-bit SIMD op supported identically by
/// Native, LLVM, Dev (x86_64/AArch64), and Wasm for `elem_kind`.
fn mapScalarBinaryToSimd(op: LowLevel, elem_kind: ElemKind) ?LowLevel {
    if (elem_kind.isFloat()) {
        if (op == .num_float_add) return .simd_fadd;
        if (op == .num_float_sub) return .simd_fsub;
        if (op == .num_float_mul) return .simd_fmul;
        if (op == .num_div_by) return .simd_fdiv;
        return null;
    }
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

/// Map a scalar unary op to a 128-bit SIMD op supported identically by
/// Native, LLVM, Dev (x86_64/AArch64), and Wasm for `elem_kind`.
fn mapScalarUnaryToSimd(op: LowLevel, elem_kind: ElemKind) ?LowLevel {
    if (elem_kind.isFloat()) {
        if (op == .num_negate) return .simd_fneg;
        if (op == .num_abs) return .simd_fabs;
        if (op == .num_sqrt) return .simd_fsqrt;
        return null;
    }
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
    plan_proc: *PlanProc,
    join_stmt: CFStmtId,
) Allocator.Error!?VectorLoopCandidate {
    const jstmt = store.getCFStmt(join_stmt);
    if (jstmt != .join) return null;
    const j = jstmt.join;

    // Cheap, purely local rejections first: nothing below this block may run for
    // a join whose header is not `cond = iv < limit; switch cond { one branch }`.
    const total_jumps = plan_proc.graph.jump_counts.get(@backingInt(j.id)) orelse return null;
    if (total_jumps != 2) return null;

    const params_span = store.getLocalSpan(j.params);
    if (params_span.len == 0) return null;

    const cond_stmt = j.body;
    const cond_cf = store.getCFStmt(cond_stmt);
    if (cond_cf != .assign_low_level) return null;
    const cond_ll = cond_cf.assign_low_level;
    if (cond_ll.op != .num_is_lt) return null;
    const cond_args = store.getLocalSpan(cond_ll.args);
    if (cond_args.len != 2) return null;
    const iv_local = GuardedList.at(cond_args, 0);
    const limit_local = GuardedList.at(cond_args, 1);
    // The header switch tests `cond` as a boolean, and nothing else may be typed
    // into it: a `cond` with an element layout could be consumed by the body as
    // a "loop-invariant" operand even though the header reassigns it every trip.
    if (store.getLocal(cond_ll.target).layout_idx != .bool) return null;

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

    var param_set = std.AutoHashMap(u32, u32).init(allocator);
    defer param_set.deinit();
    for (0..params_span.len) |idx| {
        const p = GuardedList.at(params_span, idx);
        const gop = try param_set.getOrPut(@backingInt(p));
        if (gop.found_existing) return null;
        gop.value_ptr.* = @intCast(idx);
    }

    const iv_idx = param_set.get(@backingInt(iv_local)) orelse return null;
    if (param_set.contains(@backingInt(limit_local))) return null;
    if (ElemKind.fromScalarLayout(layouts, store.getLocal(iv_local).layout_idx) != .u64) return null;
    if (ElemKind.fromScalarLayout(layouts, store.getLocal(limit_local).layout_idx) != .u64) return null;

    // Facts that hold on entry to this join. Dominating facts are looked up on
    // demand, so no procedure-wide analysis runs unless the loop needs one.
    const join_node = plan_proc.graph.indexOf(join_stmt) orelse return null;
    var dom = FactView.init(allocator, .{ .planner = plan_proc }, join_node);
    defer dom.deinit();

    var remainder_stmts: std.ArrayList(CFStmtId) = .empty;
    defer remainder_stmts.deinit(allocator);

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
            try remainder_stmts.append(allocator, cur);
            switch (s) {
                .set_local => |sl| {
                    // Only join parameter initialization is permitted in `j.remainder`.
                    const pidx = param_set.get(@backingInt(sl.target)) orelse return null;
                    if (param_inits[pidx] != null) return null;
                    // Forbid setting a param from another join param that may already have been written.
                    if (param_set.contains(@backingInt(sl.value)) and @backingInt(sl.value) != @backingInt(sl.target)) {
                        return null;
                    }
                    param_inits[pidx] = sl.value;
                    try captured_inits.put(@backingInt(sl.value), {});
                    if (@backingInt(sl.value) != @backingInt(sl.target)) {
                        try dom.killLocal(sl.target);
                        try dom.putAlias(sl.target, sl.value);
                    }
                    cur = sl.next;
                },
                .assign_literal => |lit| {
                    if (param_set.contains(@backingInt(lit.target)) or captured_inits.contains(@backingInt(lit.target))) {
                        return null;
                    }
                    try dom.killLocal(lit.target);
                    if (literalAsI64(store, lit.value)) |v| {
                        try dom.putLit(lit.target, v);
                    }
                    cur = lit.next;
                },
                .assign_low_level => |ll| {
                    if (param_set.contains(@backingInt(ll.target)) or captured_inits.contains(@backingInt(ll.target))) {
                        return null;
                    }
                    const args = store.getLocalSpan(ll.args);
                    try dom.killLocal(ll.target);
                    if (ll.op == .list_len and args.len == 1) {
                        try dom.putLen(ll.target, GuardedList.at(args, 0));
                    } else if (lengthPreservingSource(store, s)) |edge| {
                        try dom.putSameLenList(edge.target, edge.source);
                    } else if (isNoOverflowU64Mul(store, ll, args)) {
                        try dom.putMulNoOvf(ll.target, GuardedList.at(args, 0), GuardedList.at(args, 1));
                    } else if (isNoOverflowU64Add(store, ll, args)) {
                        try dom.putAddNoOvf(ll.target, GuardedList.at(args, 0), GuardedList.at(args, 1));
                    }
                    cur = ll.next;
                },
                .assign_ref => |ar| {
                    if (param_set.contains(@backingInt(ar.target)) or captured_inits.contains(@backingInt(ar.target))) {
                        return null;
                    }
                    try dom.killLocal(ar.target);
                    if (ar.op.kind == .local) {
                        try dom.putAlias(ar.target, ar.op.source);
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
        concrete_inits[idx] = maybe_init orelse GuardedList.at(params_span, idx);
    }

    if (ElemKind.fromScalarLayout(layouts, store.getLocal(concrete_inits[iv_idx]).layout_idx) != .u64) return null;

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
                    if (literalAsI64(store, lit.value)) |v| {
                        try body_literals.put(@backingInt(lit.target), v);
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
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .join,
                .ret,
                .crash,
                .arena_enter,
                .arena_exit,
                => return null,
            }
        }
    }
    const backedge_jump_id = backedge_jump orelse return null;

    const step_result_local = param_next[iv_idx] orelse return null;
    if (@backingInt(step_result_local) == @backingInt(iv_local)) return null;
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
        } else (try dom.litOf(one_candidate)) orelse return null;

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
                    // Forbid setting a join param directly to a different join param.
                    if (param_set.contains(@backingInt(sl.value)) and @backingInt(sl.value) != @backingInt(sl.target)) {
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
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .join,
                .jump,
                .ret,
                .crash,
                .arena_enter,
                .arena_exit,
                => return null,
            }
            _ = pos;
        }
        // `step_stmt` must happen strictly before backedge `set_local iv`.
        if (step_stmt_pos >= param_set_pos[iv_idx].?) return null;
    }

    // A loop in a join body nothing jumps to never runs; it is not worth a plan,
    // and dominance has no meaning for it.
    try plan_proc.ensureEdges();
    if (!plan_proc.graph.live[join_node]) return null;

    // Reject if ANY body-defined local (including `step_result_local` and `step_one_local`)
    // is live-out and read anywhere reachable from `exit_head` (P0-5), or by this
    // join's own remainder when the loop can be entered again after it exits.
    {
        const region = LoopRegion{
            .join_node = join_node,
            .cond_stmt = cond_stmt,
            .header_switch = header_switch_id,
            .exit_head = exit_head,
            .body_stmts = body_stmts.items,
            .backedge_jump = backedge_jump_id,
            .remainder_stmts = remainder_stmts.items,
        };
        if (try plan_proc.exitRegionReadsAny(&region, &all_body_defs)) {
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
        const is_invariant = param_next[idx] == null or @backingInt(param_next[idx].?) == @backingInt(p);
        if (is_invariant) {
            param_handled[idx] = true;
            continue;
        }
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
    var affine_idx_base = std.AutoHashMap(u32, LocalId).init(allocator);
    defer affine_idx_base.deinit();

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
                    affine_idx_base.contains(@backingInt(src)) or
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
                    const base_local: ?LocalId = if (@backingInt(idx_local) == @backingInt(iv_local))
                        null
                    else if (affine_idx_base.get(@backingInt(idx_local))) |b|
                        b
                    else
                        return null;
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
                        .base_local = base_local,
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
                    const base_local: ?LocalId = if (@backingInt(idx_local) == @backingInt(iv_local))
                        null
                    else if (affine_idx_base.get(@backingInt(idx_local))) |b|
                        b
                    else
                        return null;
                    if (acc_param_set.contains(@backingInt(val_local)) or
                        dst_param_set.contains(@backingInt(val_local)) or
                        affine_idx_base.contains(@backingInt(val_local)) or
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
                        .base_local = base_local,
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
                    if (ll.op == .num_int_add_proven_cannot_overflow and
                        store.getLocal(ll.target).layout_idx == .u64 and
                        store.getLocal(a0).layout_idx == .u64 and
                        store.getLocal(a1).layout_idx == .u64 and
                        (@backingInt(a0) == @backingInt(iv_local) or @backingInt(a1) == @backingInt(iv_local)))
                    {
                        const base_local = if (@backingInt(a0) == @backingInt(iv_local)) a1 else a0;
                        if (@backingInt(base_local) == @backingInt(iv_local) or
                            all_body_defs.contains(@backingInt(base_local)) or
                            acc_param_set.contains(@backingInt(base_local)) or
                            dst_param_set.contains(@backingInt(base_local)))
                        {
                            return null;
                        }
                        try affine_idx_base.put(@backingInt(ll.target), base_local);
                        try body_ops.append(allocator, .{
                            .stmt = sid,
                            .kind = .affine_index,
                            .op = ll.op,
                            .target = ll.target,
                            .arg0 = base_local,
                            .arg1 = iv_local,
                            .literal_value = null,
                        });
                        continue;
                    }
                    if (affine_idx_base.contains(@backingInt(a0)) or affine_idx_base.contains(@backingInt(a1))) {
                        return null;
                    }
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
                    if (acc_param_set.contains(@backingInt(a0)) or
                        affine_idx_base.contains(@backingInt(a0)) or
                        @backingInt(a0) == @backingInt(iv_local))
                    {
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
        const dst_root = try dom.resolveListRoot(st_slot.param_local);
        for (loads.items) |ld| {
            if (@backingInt(ld.list_local) == @backingInt(st_slot.param_local)) {
                if (!sameOptLocal(ld.base_local, st_slot.base_local)) return null;
                continue;
            }
            if (@backingInt(try dom.resolveListRoot(ld.list_local)) == @backingInt(dst_root)) {
                return null;
            }
        }
        for (stores.items) |other_st| {
            if (other_st.param_index == st_slot.param_index) continue;
            if (@backingInt(try dom.resolveListRoot(other_st.param_local)) == @backingInt(dst_root)) {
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
    // kill-aware dominator facts (and Must-dataflow across joins/branches when needed).
    const entry_jump_node = plan_proc.graph.indexOf(entry_jump_id) orelse return null;
    var proven_in_bounds = true;
    for (loads.items) |ld| {
        if (!try dom.provesAffineLimitForList(ld.base_local, limit_local, ld.list_local, entry_jump_node)) {
            proven_in_bounds = false;
            break;
        }
    }
    if (proven_in_bounds) {
        for (stores.items) |st_slot| {
            if (!try dom.provesAffineLimitForList(st_slot.base_local, limit_local, st_slot.param_local, entry_jump_node)) {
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

    const is_guarded_unsigned_add_red = loop_kind == .int_checked_guarded and
        overflow_mode == .checked_add and
        stores.items.len == 0 and
        reductions.items.len > 0 and
        ek.isUnsignedInt();
    var can_rewrite_now = (loop_kind == .int_reduction or
        loop_kind == .int_elemwise_map or
        loop_kind == .float_elemwise_map or
        is_guarded_unsigned_add_red) and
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
                .load, .store, .reduction_update, .copy_local, .literal, .affine_index => {},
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

/// Structural certifier for a `Plan`.
///
/// Re-verifies every candidate directly from `LirStore` and `layout.Store`:
/// re-derives every body op, load, store, reduction, `param_inits`, exit-region
/// liveness, bounds proof, non-aliasing, overflow mode, loop kind, and rewrite
/// eligibility, and asserts exact field-by-field structural equality against
/// `plan`. It does not call `recognizeCountedLoop`. The per-procedure graph,
/// the fact definition and the remainder overlay are shared with the planner;
/// dominance, fact survival and post-exit liveness are decided by `VerifyProc`
/// with algorithms different from the planner's `PlanProc`. One `VerifyProc`
/// is built per procedure named by the plan and reused by all its candidates.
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
    var procs = VerifyProcCache.init(allocator, store);
    defer procs.deinit();

    for (plan.candidates) |cand| {
        const join_key = (@as(u64, @backingInt(cand.proc)) << 32) | @as(u64, @backingInt(cand.join_stmt));
        if ((try seen_joins.getOrPut(join_key)).found_existing) return error.DuplicateCandidate;
        const entry_key = (@as(u64, @backingInt(cand.proc)) << 32) | @as(u64, @backingInt(cand.entry_jump));
        if ((try seen_entries.getOrPut(entry_key)).found_existing) return error.DuplicateCandidate;

        try verifyCandidateIndependent(allocator, store, layouts, &procs, &cand);
    }
}

/// The certifier's per-procedure analyses, one per procedure named by the plan.
const VerifyProcCache = struct {
    allocator: Allocator,
    store: *const LirStore,
    by_proc: std.AutoHashMap(u32, *VerifyProc),

    fn init(allocator: Allocator, store: *const LirStore) VerifyProcCache {
        return .{ .allocator = allocator, .store = store, .by_proc = std.AutoHashMap(u32, *VerifyProc).init(allocator) };
    }

    fn deinit(self: *VerifyProcCache) void {
        var it = self.by_proc.valueIterator();
        while (it.next()) |vp| {
            vp.*.deinit();
            self.allocator.destroy(vp.*);
        }
        self.by_proc.deinit();
    }

    fn get(self: *VerifyProcCache, proc: LirProcSpecId, root: CFStmtId) Allocator.Error!*VerifyProc {
        if (self.by_proc.get(@backingInt(proc))) |existing| return existing;
        const vp = try self.allocator.create(VerifyProc);
        errdefer self.allocator.destroy(vp);
        vp.* = try VerifyProc.init(self.allocator, self.store, root);
        errdefer vp.deinit();
        try self.by_proc.put(@backingInt(proc), vp);
        return vp;
    }
};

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
    procs: *VerifyProcCache,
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

    // 1) Procedure CFG, built once per procedure and shared by every candidate of
    //    the plan: the join is a statement of this procedure and exactly two jumps
    //    target `j.id`.
    const vp = try procs.get(cand.proc, root);
    const join_node = vp.graph.indexOf(cand.join_stmt) orelse return error.InvalidJoinStmt;
    const target_jumps = vp.graph.jump_counts.get(@backingInt(j.id)) orelse 0;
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
    // `cond` must be a boolean and nothing else: with an element layout the body
    // could consume it as an invariant operand although the header rewrites it.
    if (store.getLocal(c_cf.assign_low_level.target).layout_idx != .bool) return error.InvalidConditionStmt;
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

    // 3) Facts holding on entry to `cand.join_stmt`: dominating facts come from the
    //    certifier's own per-procedure analysis (Semi-NCA dominators, backward
    //    redefinition scan), looked up on demand; the walk of `j.remainder` below
    //    overlays what the remainder kills and establishes.
    if (!vp.graph.live[join_node]) return error.InvalidJoinStmt;
    var facts = FactView.init(allocator, .{ .verifier = vp }, join_node);
    defer facts.deinit();
    var v_remainder: std.ArrayList(CFStmtId) = .empty;
    defer v_remainder.deinit(allocator);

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
            try v_remainder.append(allocator, cur);
            switch (cf) {
                .set_local => |sl| {
                    const pidx = p_idx_map.get(@backingInt(sl.target)) orelse return error.NonSingleEntryOrBackedge;
                    if (derived_inits[pidx] != null) return error.NonSingleEntryOrBackedge;
                    if (p_idx_map.contains(@backingInt(sl.value)) and @backingInt(sl.value) != @backingInt(sl.target)) {
                        return error.NonSingleEntryOrBackedge;
                    }
                    derived_inits[pidx] = sl.value;
                    try v_captured_inits.put(@backingInt(sl.value), {});
                    if (@backingInt(sl.value) != @backingInt(sl.target)) {
                        try facts.killLocal(sl.target);
                        try facts.putAlias(sl.target, sl.value);
                    }
                    cur = sl.next;
                },
                .assign_literal => |lit| {
                    if (p_idx_map.contains(@backingInt(lit.target)) or v_captured_inits.contains(@backingInt(lit.target))) {
                        return error.NonSingleEntryOrBackedge;
                    }
                    try facts.killLocal(lit.target);
                    if (literalAsI64(store, lit.value)) |v| {
                        try facts.putLit(lit.target, v);
                    }
                    cur = lit.next;
                },
                .assign_low_level => |ll| {
                    if (p_idx_map.contains(@backingInt(ll.target)) or v_captured_inits.contains(@backingInt(ll.target))) {
                        return error.NonSingleEntryOrBackedge;
                    }
                    const args = store.getLocalSpan(ll.args);
                    try facts.killLocal(ll.target);
                    if (ll.op == .list_len and args.len == 1) {
                        try facts.putLen(ll.target, GuardedList.at(args, 0));
                    } else if (lengthPreservingSource(store, cf)) |edge| {
                        try facts.putSameLenList(edge.target, edge.source);
                    } else if (isNoOverflowU64Mul(store, ll, args)) {
                        try facts.putMulNoOvf(ll.target, GuardedList.at(args, 0), GuardedList.at(args, 1));
                    } else if (isNoOverflowU64Add(store, ll, args)) {
                        try facts.putAddNoOvf(ll.target, GuardedList.at(args, 0), GuardedList.at(args, 1));
                    }
                    cur = ll.next;
                },
                .assign_ref => |ar| {
                    if (p_idx_map.contains(@backingInt(ar.target)) or v_captured_inits.contains(@backingInt(ar.target))) {
                        return error.NonSingleEntryOrBackedge;
                    }
                    try facts.killLocal(ar.target);
                    if (ar.op.kind == .local) try facts.putAlias(ar.target, ar.op.source);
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
        const di = maybe_init orelse GuardedList.at(params, idx);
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
                    if (literalAsI64(store, lit.value)) |v| {
                        try body_lit_map.put(@backingInt(lit.target), v);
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
                    if (p_idx_map.contains(@backingInt(sl.value)) and @backingInt(sl.value) != @backingInt(sl.target)) {
                        return error.InvalidBodyStatement;
                    }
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
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .join,
                .ret,
                .crash,
                .arena_enter,
                .arena_exit,
                => return error.InvalidBodyStatement,
            }
        }
    }
    if (!found_backedge) return error.NonSingleEntryOrBackedge;
    const iv_next_local = param_next[cand.iv_param_index] orelse return error.InvalidInductionStep;
    if (@backingInt(iv_next_local) == @backingInt(cand.iv_local) or
        @backingInt(iv_next_local) != @backingInt(cand.step_result_local))
    {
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
        } else (try facts.litOf(other)) orelse return error.InvalidInductionStep;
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
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .join,
                .jump,
                .ret,
                .crash,
                .arena_enter,
                .arena_exit,
                => return error.InvalidBodyStatement,
            }
        }
    }

    // Exit liveness (P0-5), decided backward from the readers of body-defined
    // locals; covers this join's own remainder when the loop can be re-entered.
    {
        const exit_node = vp.graph.indexOf(cand.exit_head) orelse return error.InvalidHeaderSwitch;
        if (try vp.exitCanReachBodyDefReader(exit_node, join_node, v_remainder.items, &body_def_pos)) {
            return error.LiveOutBodyLocal;
        }
    }

    // 6) Independently re-derive loads, stores, reductions, body_ops, overflow_mode,
    //    loop_kind, and can_rewrite_now, then assert exact equality with `cand`.
    var acc_params = std.AutoHashMap(u32, u32).init(allocator);
    defer acc_params.deinit();
    var dst_params = std.AutoHashMap(u32, u32).init(allocator);
    defer dst_params.deinit();
    const d_handled = try allocator.alloc(bool, params.len);
    defer allocator.free(d_handled);
    @memset(d_handled, false);
    d_handled[cand.iv_param_index] = true;
    for (0..params.len) |i| {
        if (i == cand.iv_param_index) continue;
        const p = GuardedList.at(params, i);
        const is_invariant = param_next[i] == null or @backingInt(param_next[i].?) == @backingInt(p);
        if (is_invariant) {
            d_handled[i] = true;
            continue;
        }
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
    var d_affine_base = std.AutoHashMap(u32, LocalId).init(allocator);
    defer d_affine_base.deinit();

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
                    d_affine_base.contains(@backingInt(src)) or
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
                    if (args.len != 2) return error.NonContiguousAccess;
                    const idx_local = GuardedList.at(args, 1);
                    const base_local: ?LocalId = if (@backingInt(idx_local) == @backingInt(cand.iv_local))
                        null
                    else if (d_affine_base.get(@backingInt(idx_local))) |b|
                        b
                    else
                        return error.NonContiguousAccess;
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
                        .base_local = base_local,
                        .elem_kind = lek,
                    });
                    try d_ops.append(allocator, .{
                        .stmt = sid,
                        .kind = .load,
                        .op = .list_get_unsafe,
                        .target = ll.target,
                        .arg0 = lst,
                        .arg1 = idx_local,
                        .literal_value = null,
                    });
                } else if (ll.op == .list_set_in_place_unsafe) {
                    if (args.len != 3) return error.NonContiguousAccess;
                    const idx_local = GuardedList.at(args, 1);
                    const base_local: ?LocalId = if (@backingInt(idx_local) == @backingInt(cand.iv_local))
                        null
                    else if (d_affine_base.get(@backingInt(idx_local))) |b|
                        b
                    else
                        return error.NonContiguousAccess;
                    const dst = GuardedList.at(args, 0);
                    const val = GuardedList.at(args, 2);
                    if (acc_params.contains(@backingInt(val)) or dst_params.contains(@backingInt(val)) or
                        d_affine_base.contains(@backingInt(val)) or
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
                        .base_local = base_local,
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
                    if (ll.op == .num_int_add_proven_cannot_overflow and
                        store.getLocal(ll.target).layout_idx == .u64 and
                        store.getLocal(a0).layout_idx == .u64 and
                        store.getLocal(a1).layout_idx == .u64 and
                        (@backingInt(a0) == @backingInt(cand.iv_local) or @backingInt(a1) == @backingInt(cand.iv_local)))
                    {
                        const base_local = if (@backingInt(a0) == @backingInt(cand.iv_local)) a1 else a0;
                        if (@backingInt(base_local) == @backingInt(cand.iv_local) or
                            body_def_pos.contains(@backingInt(base_local)) or
                            acc_params.contains(@backingInt(base_local)) or
                            dst_params.contains(@backingInt(base_local)))
                        {
                            return error.NonContiguousAccess;
                        }
                        try d_affine_base.put(@backingInt(ll.target), base_local);
                        try d_ops.append(allocator, .{
                            .stmt = sid,
                            .kind = .affine_index,
                            .op = ll.op,
                            .target = ll.target,
                            .arg0 = base_local,
                            .arg1 = cand.iv_local,
                            .literal_value = null,
                        });
                        continue;
                    }
                    if (d_affine_base.contains(@backingInt(a0)) or d_affine_base.contains(@backingInt(a1))) {
                        return error.InvalidBodyStatement;
                    }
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
                    if (acc_params.contains(@backingInt(a0)) or
                        d_affine_base.contains(@backingInt(a0)) or
                        @backingInt(a0) == @backingInt(cand.iv_local))
                    {
                        return error.InvalidBodyStatement;
                    }
                    const tek = ElemKind.fromScalarLayout(layouts, store.getLocal(ll.target).layout_idx) orelse
                        return error.ElemKindOrLaneMismatch;
                    const e0 = ElemKind.fromScalarLayout(layouts, store.getLocal(a0).layout_idx) orelse
                        return error.ElemKindOrLaneMismatch;
                    if (tek != cand.elem_kind or e0 != cand.elem_kind) return error.ElemKindOrLaneMismatch;
                    const un_ok = if (cand.elem_kind.isFloat())
                        (ll.op == .num_sqrt or ll.op == .num_negate or ll.op == .num_abs)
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
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .jump,
            .ret,
            .crash,
            .arena_enter,
            .arena_exit,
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
    const v_entry_jump_node = vp.graph.indexOf(cand.entry_jump) orelse return error.NonSingleEntryOrBackedge;
    for (d_stores.items) |st| {
        const dst_root = try facts.resolveListRoot(st.param_local);
        for (d_loads.items) |ld| {
            if (@backingInt(ld.list_local) == @backingInt(st.param_local)) {
                if (!sameOptLocal(ld.base_local, st.base_local)) return error.AliasingOrHazardViolation;
                continue;
            }
            if (@backingInt(try facts.resolveListRoot(ld.list_local)) == @backingInt(dst_root)) {
                return error.AliasingOrHazardViolation;
            }
        }
        for (d_stores.items) |ost| {
            if (ost.param_index == st.param_index) continue;
            if (@backingInt(try facts.resolveListRoot(ost.param_local)) == @backingInt(dst_root)) {
                return error.AliasingOrHazardViolation;
            }
        }
        if (!try facts.provesAffineLimitForList(st.base_local, cand.limit_local, st.param_local, v_entry_jump_node)) {
            return error.UnprovenBounds;
        }
    }
    for (d_loads.items) |ld| {
        if (!try facts.provesAffineLimitForList(ld.base_local, cand.limit_local, ld.list_local, v_entry_jump_node)) {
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

    const d_is_guarded_unsigned_add_red = d_loop_kind == .int_checked_guarded and
        d_overflow == .checked_add and
        d_stores.items.len == 0 and
        d_reds.items.len > 0 and
        cand.elem_kind.isUnsignedInt();
    var d_can_rewrite = (d_loop_kind == .int_reduction or
        d_loop_kind == .int_elemwise_map or
        d_loop_kind == .float_elemwise_map or
        d_is_guarded_unsigned_add_red) and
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
                .load, .store, .reduction_update, .copy_local, .literal, .affine_index => {},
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
            !sameOptLocal(a.base_local, b.base_local) or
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
            !sameOptLocal(a.base_local, b.base_local) or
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

    // Per-procedure rewrite state, so a procedure with many loops is walked for
    // its largest join id once and has its frame locals rebuilt once.
    var states: std.ArrayList(RewriteProcState) = .empty;
    defer {
        for (states.items) |*st| st.new_local_ranges.deinit(allocator);
        states.deinit(allocator);
    }
    var state_of_proc = std.AutoHashMap(u32, usize).init(allocator);
    defer state_of_proc.deinit();

    for (plan.candidates) |cand| {
        if (!cand.can_rewrite_now) continue;
        const state_index = state_of_proc.get(@backingInt(cand.proc)) orelse blk: {
            const max_join = try findMaxJoinId(allocator, store, cand.proc);
            try states.append(allocator, .{ .proc = cand.proc, .next_join = max_join + 1 });
            try state_of_proc.put(@backingInt(cand.proc), states.items.len - 1);
            break :blk states.items.len - 1;
        };
        try rewriteVectorLoop(allocator, store, &cand, &states.items[state_index]);
        rewritten += 1;
    }

    // Keep each touched `proc.frame_locals` complete, unique, and sorted ascending
    // for downstream post-ARC passes (`ArenaLower`) and backends.
    for (states.items) |*st| {
        if (st.new_local_ranges.items.len == 0) continue;
        const existing_frame = store.getLocalSpan(store.getProcSpec(st.proc).frame_locals);
        var combined: std.ArrayList(LocalId) = .empty;
        defer combined.deinit(allocator);
        var added: usize = 0;
        for (st.new_local_ranges.items) |range| added += range[1] - range[0];
        try combined.ensureTotalCapacity(allocator, existing_frame.len + added);
        for (0..existing_frame.len) |i| {
            combined.appendAssumeCapacity(GuardedList.at(existing_frame, i));
        }
        for (st.new_local_ranges.items) |range| {
            for (range[0]..range[1]) |li| {
                combined.appendAssumeCapacity(@fromBackingInt(@intCast(li)));
            }
        }
        const new_frame_span = try store.addLocalSpan(combined.items);
        store.getProcSpecPtr(st.proc).frame_locals = new_frame_span;
        try rebuildProcJoinPoints(allocator, store, st.proc);
    }
    return rewritten;
}

fn rebuildProcJoinPoints(allocator: Allocator, store: *LirStore, proc_id: LirProcSpecId) Allocator.Error!void {
    const root = store.getProcSpec(proc_id).body.get() orelse return;
    var seen = collections.DenseMap(CFStmtId, void).init(allocator);
    defer seen.deinit();
    var work: std.ArrayList(CFStmtId) = .empty;
    defer work.deinit(allocator);
    var joins: std.ArrayList(LIR.JoinPoint) = .empty;
    defer joins.deinit(allocator);

    try seen.put(root, {});
    try work.append(allocator, root);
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
    while (work.pop()) |sid| {
        const sp = store.getCFStmtImmediate(sid);
        if (sp.* == .join) {
            try joins.append(allocator, .{ .id = sp.join.id, .params = sp.join.params, .body = sp.join.body });
        }
        var pctx: PushCtx = .{ .seen = &seen, .work = &work, .allocator = allocator };
        BodyClone.forEachSuccessor(store, sp, .{ .switch_edges = .arms_only, .join_body = true }, &pctx, PushCtx.visit);
        if (pctx.err) |e| return e;
    }
    if (joins.items.len == 0) {
        store.getProcSpecPtr(proc_id).join_points = LIR.JoinPointSpan.empty();
        return;
    }
    std.mem.sort(LIR.JoinPoint, joins.items, {}, struct {
        fn lt(_: void, a: LIR.JoinPoint, b: LIR.JoinPoint) bool {
            return @backingInt(a.id) < @backingInt(b.id);
        }
    }.lt);
    const span = try store.addJoinPointSpan(joins.items);
    store.getProcSpecPtr(proc_id).join_points = span;
}

const RewriteProcState = struct {
    proc: LirProcSpecId,
    /// The next unused join id of the procedure.
    next_join: u32,
    /// Half-open ranges of the locals each rewritten loop added, in creation order.
    new_local_ranges: std.ArrayList([2]usize) = .empty,
};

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

fn rewriteVectorLoop(
    allocator: Allocator,
    store: *LirStore,
    cand: *const VectorLoopCandidate,
    state: *RewriteProcState,
) Allocator.Error!void {
    const vec_layout = cand.elem_kind.toVectorLayoutIdx() orelse return;
    const scalar_layout = cand.elem_kind.toScalarLayoutIdx();
    const lanes: u64 = cand.lanes;
    const elem_bytes: u64 = cand.elem_kind.elemBytes();
    const origin: StmtOrigin = store.stmtOrigin(cand.join_stmt);
    const first_new_local = store.getLocals().len;

    // The vector join this rewrite adds becomes reachable from the procedure root,
    // so the next rewrite of the same procedure takes the following id.
    const vec_join_id: JoinPointId = @fromBackingInt(state.next_join);
    state.next_join += 1;

    const unroll_factor: usize = cand.unrollFactor();
    const step_elems: u64 = lanes * @as(u64, @intCast(unroll_factor));

    const iv_vec = try store.addLocal(.{ .layout_idx = .u64 });
    var vec_params: std.ArrayList(LocalId) = .empty;
    defer vec_params.deinit(allocator);
    try vec_params.append(allocator, iv_vec);

    const red_vec_params = try allocator.alloc(LocalId, cand.reductions.len * unroll_factor);
    defer allocator.free(red_vec_params);
    for (0..cand.reductions.len * unroll_factor) |ri| {
        red_vec_params[ri] = try store.addLocal(.{ .layout_idx = vec_layout });
        try vec_params.append(allocator, red_vec_params[ri]);
    }

    const is_checked_add_red = cand.loop_kind == .int_checked_guarded and
        cand.overflow_mode == .checked_add and
        cand.stores.len == 0 and
        cand.reductions.len > 0 and
        cand.elem_kind.isUnsignedInt();
    const ovf_vec_param: ?LocalId = if (is_checked_add_red) blk: {
        const lid = try store.addLocal(.{ .layout_idx = vec_layout });
        try vec_params.append(allocator, lid);
        break :blk lid;
    } else null;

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
            .load, .literal, .affine_index => {},
        }
    }

    // Plan post-loop multi-accumulator vector tree combine (when `unroll_factor > 1`).
    // For checked unsigned additions, any carry during vector combine is ORed into
    // `final_ovf_vec` BEFORE the `simd_bitmask == 0` check and horizontal scalar fold.
    const CombineOp = struct {
        target: LocalId,
        op: LowLevel,
        a0: LocalId,
        a1: LocalId,
        carry_ovf_in: ?LocalId,
        carry_ovf_out: ?LocalId,
    };
    var combine_ops: std.ArrayList(CombineOp) = .empty;
    defer combine_ops.deinit(allocator);
    const final_red_vecs = try allocator.alloc(LocalId, cand.reductions.len);
    defer allocator.free(final_red_vecs);
    var final_ovf_vec: ?LocalId = ovf_vec_param;

    for (cand.reductions, 0..) |red, ri| {
        if (unroll_factor == 1) {
            final_red_vecs[ri] = red_vec_params[ri];
            continue;
        }
        const red_stmt = store.getCFStmt(red.update_stmt);
        const red_is_checked = is_checked_add_red and
            red_stmt == .assign_low_level and
            red_stmt.assign_low_level.op == .num_int_add_crash_on_overflow;
        const combine_ll: LowLevel = if (red_is_checked) .simd_add_wrap else red.op.toSimdOp();
        std.debug.assert(unroll_factor <= 4);
        var layer: [4]LocalId = undefined;
        for (0..unroll_factor) |u| {
            layer[u] = red_vec_params[ri * unroll_factor + u];
        }
        var layer_len: usize = unroll_factor;
        while (layer_len > 1) {
            var next_len: usize = 0;
            var p: usize = 0;
            while (p + 1 < layer_len) : (p += 2) {
                const sum_v = try store.addLocal(.{ .layout_idx = vec_layout });
                if (red_is_checked) {
                    const next_ovf = try store.addLocal(.{ .layout_idx = vec_layout });
                    try combine_ops.append(allocator, .{
                        .target = sum_v,
                        .op = .simd_add_wrap,
                        .a0 = layer[p],
                        .a1 = layer[p + 1],
                        .carry_ovf_in = final_ovf_vec,
                        .carry_ovf_out = next_ovf,
                    });
                    final_ovf_vec = next_ovf;
                } else {
                    try combine_ops.append(allocator, .{
                        .target = sum_v,
                        .op = combine_ll,
                        .a0 = layer[p],
                        .a1 = layer[p + 1],
                        .carry_ovf_in = null,
                        .carry_ovf_out = null,
                    });
                }
                layer[next_len] = sum_v;
                next_len += 1;
            }
            if (p < layer_len) {
                layer[next_len] = layer[p];
                next_len += 1;
            }
            layer_len = next_len;
        }
        final_red_vecs[ri] = layer[0];
    }

    // Build SIMD exit tail:
    // 1) Combine `unroll_factor` vector accumulators per reduction into `final_red_vecs[ri]`
    //    (accumulating any unsigned combine carries into `final_ovf_vec`).
    // 2) If checked reductions are present, check `simd_bitmask(final_ovf_vec) == 0`
    //    and compute every horizontal fold into fresh temporaries BEFORE mutating any
    //    `red.param_local` or `cand.iv_local`. Any lane wrap, combine wrap, or fold carry
    //    replays the original scalar loop from untouched `(start_local, init_accs...)`,
    //    preserving exact scalar trap ordering and `StmtOrigin` even with multiple checked reductions.
    // 3) Commit `red.param_local`, `cand.iv_local`, and `st.param_local`, then jump to
    //    the original scalar epilogue `cand.join_id`.
    const combined_locals = try allocator.alloc(LocalId, cand.reductions.len);
    defer allocator.free(combined_locals);
    for (0..cand.reductions.len) |ri| {
        combined_locals[ri] = try store.addLocal(.{ .layout_idx = scalar_layout });
    }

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

    {
        var ri: usize = cand.reductions.len;
        while (ri > 0) {
            ri -= 1;
            exit_tail = try store.addCFStmt(.{ .set_local = .{
                .target = cand.reductions[ri].param_local,
                .value = combined_locals[ri],
                .mode = .initialize_join_param,
                .next = exit_tail,
            } }, origin);
        }
    }

    {
        var ri: usize = cand.reductions.len;
        while (ri > 0) {
            ri -= 1;
            const red = cand.reductions[ri];
            // Read `red.param_local` directly (already initialized by `j.remainder` before
            // `entry_jump` and untouched during `vec_join`), never re-reading `param_inits`.
            const init_acc = red.param_local;
            const red_stmt = store.getCFStmt(red.update_stmt);
            const red_is_checked = is_checked_add_red and
                red_stmt == .assign_low_level and
                red_stmt.assign_low_level.op == .num_int_add_crash_on_overflow;
            const combined = combined_locals[ri];

            // `simd_sum_lanes_wrap` is defined strictly for 64-bit wrapping lanes (`u64x2`/`i64x2`);
            // checked reductions, narrower widths, and non-add ops use explicit `simd_get_lane_unchecked` folds.
            if (!red_is_checked and red.op == .add_wrap and (cand.elem_kind == .u64 or cand.elem_kind == .i64)) {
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
                    &.{final_red_vecs[ri]},
                    exit_tail,
                    origin,
                );
            } else {
                const lane_accs = try allocator.alloc(LocalId, lanes);
                defer allocator.free(lane_accs);
                for (0..lanes) |li| {
                    lane_accs[li] = if (li + 1 == lanes) combined else try store.addLocal(.{ .layout_idx = scalar_layout });
                }
                const fold_op: LowLevel = if (red_is_checked) .num_int_add_wrap else red.op.toScalarOp();
                var li: usize = lanes;
                while (li > 0) {
                    li -= 1;
                    const lane_idx_local = try store.addLocal(.{ .layout_idx = .u8 });
                    const lane_val_local = try store.addLocal(.{ .layout_idx = scalar_layout });
                    const prev_acc = if (li == 0) init_acc else lane_accs[li - 1];
                    if (red_is_checked) {
                        const fold_ovf_jump = try store.addCFStmt(.{ .jump = .{ .target = cand.join_id } }, origin);
                        const fold_carry = try store.addLocal(.{ .layout_idx = .bool });
                        exit_tail = try store.addCFStmt(.{ .switch_stmt = .{
                            .cond = fold_carry,
                            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = fold_ovf_jump }}),
                            .default_branch = exit_tail,
                        } }, origin);
                        exit_tail = try store.addLowLevelStmt(
                            fold_carry,
                            .num_is_lt,
                            &.{ lane_accs[li], prev_acc },
                            exit_tail,
                            origin,
                        );
                    }
                    exit_tail = try store.addLowLevelStmt(
                        lane_accs[li],
                        fold_op,
                        &.{ prev_acc, lane_val_local },
                        exit_tail,
                        origin,
                    );
                    exit_tail = try store.addLowLevelStmt(
                        lane_val_local,
                        .simd_get_lane_unchecked,
                        &.{ final_red_vecs[ri], lane_idx_local },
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
    }

    if (final_ovf_vec) |ovf_p| {
        // If any lane overflowed during the vector loop or tree combine, replay the original
        // scalar loop from `(start_local, acc_init)` (still intact in `cand.iv_local` and
        // `red.param_local`) so the exact original checked-add crash fires with its original `StmtOrigin`.
        const ovf_replay_jump = try store.addCFStmt(.{ .jump = .{ .target = cand.join_id } }, origin);
        const mask_layout: layout_mod.Idx = if (cand.elem_kind == .u8) .u16 else .u8;
        const ovf_mask = try store.addLocal(.{ .layout_idx = mask_layout });
        const ovf_switch = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = ovf_mask,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = exit_tail }}),
            .default_branch = ovf_replay_jump,
        } }, origin);
        exit_tail = try store.addLowLevelStmt(ovf_mask, .simd_bitmask, &.{ovf_p}, ovf_switch, origin);
    }

    {
        var ci: usize = combine_ops.items.len;
        while (ci > 0) {
            ci -= 1;
            const cop = combine_ops.items[ci];
            if (cop.carry_ovf_out) |ovf_out| {
                const v_carry = try store.addLocal(.{ .layout_idx = vec_layout });
                exit_tail = try store.addLowLevelStmt(ovf_out, .simd_or, &.{ cop.carry_ovf_in.?, v_carry }, exit_tail, origin);
                exit_tail = try store.addLowLevelStmt(v_carry, .simd_gt_lanes, &.{ cop.a1, cop.target }, exit_tail, origin);
            }
            exit_tail = try store.addLowLevelStmt(cop.target, cop.op, &.{ cop.a0, cop.a1 }, exit_tail, origin);
        }
    }

    var vec_map = std.AutoHashMap(u32, LocalId).init(allocator);
    defer vec_map.deinit();

    const red_next_locals = try allocator.alloc(LocalId, cand.reductions.len * unroll_factor);
    defer allocator.free(red_next_locals);
    const dst_next_locals = try allocator.alloc(LocalId, cand.stores.len);
    defer allocator.free(dst_next_locals);

    const iv_vec_step = try store.addLocal(.{ .layout_idx = .u64 });
    const iv_vec_next = try store.addLocal(.{ .layout_idx = .u64 });

    const VecEmitted = struct {
        kind: enum {
            iv_offset,
            affine_index,
            load,
            store,
            unary,
            binary,
            reduction,
            checked_reduction,
            copy,
            literal_splat,
        },
        op: LowLevel,
        target: LocalId,
        a0: LocalId,
        a1: ?LocalId,
        idx_local: ?LocalId = null,
        carry_out: ?LocalId = null,
        lit_val: ?LIR.LiteralValue,
    };
    var emitted: std.ArrayList(VecEmitted) = .empty;
    defer emitted.deinit(allocator);
    var carry_locals: std.ArrayList(LocalId) = .empty;
    defer carry_locals.deinit(allocator);
    var affine_idx_map = std.AutoHashMap(u32, LocalId).init(allocator);
    defer affine_idx_map.deinit();

    for (0..unroll_factor) |u| {
        vec_map.clearRetainingCapacity();
        affine_idx_map.clearRetainingCapacity();
        const iv_u: LocalId = if (u == 0) iv_vec else blk_ivu: {
            const lid = try store.addLocal(.{ .layout_idx = .u64 });
            try emitted.append(allocator, .{
                .kind = .iv_offset,
                .op = .num_int_add_proven_cannot_overflow,
                .target = lid,
                .a0 = iv_vec,
                .a1 = null,
                .lit_val = .{ .i64_literal = .{ .value = @intCast(u * lanes), .layout_idx = .u64 } },
            });
            break :blk_ivu lid;
        };

        for (cand.body_ops) |op| {
            switch (op.kind) {
                .affine_index => {
                    const base_l = op.arg0.?;
                    const idx_u = try store.addLocal(.{ .layout_idx = .u64 });
                    try affine_idx_map.put(@backingInt(op.target), idx_u);
                    try emitted.append(allocator, .{
                        .kind = .affine_index,
                        .op = .num_int_add_proven_cannot_overflow,
                        .target = idx_u,
                        .a0 = base_l,
                        .a1 = iv_u,
                        .lit_val = null,
                    });
                },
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
                    const load_idx = if (affine_idx_map.get(@backingInt(op.arg1.?))) |ai| ai else iv_u;
                    try emitted.append(allocator, .{
                        .kind = .load,
                        .op = .simd_load_16_unchecked,
                        .target = v_dst,
                        .a0 = list_src,
                        .a1 = load_idx,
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
                    const acc_slot = r_idx * unroll_factor + u;
                    const v_rhs = vec_map.get(@backingInt(op.arg1.?)) orelse inv_splats.get(@backingInt(op.arg1.?)).?;
                    const v_next = try store.addLocal(.{ .layout_idx = vec_layout });
                    red_next_locals[acc_slot] = v_next;
                    if (is_checked_add_red and op.op.? == .num_int_add_crash_on_overflow) {
                        const v_carry = try store.addLocal(.{ .layout_idx = vec_layout });
                        try emitted.append(allocator, .{
                            .kind = .checked_reduction,
                            .op = .simd_add_wrap,
                            .target = v_next,
                            .a0 = red_vec_params[acc_slot],
                            .a1 = v_rhs,
                            .carry_out = v_carry,
                            .lit_val = null,
                        });
                        try carry_locals.append(allocator, v_carry);
                    } else {
                        try emitted.append(allocator, .{
                            .kind = .reduction,
                            .op = cand.reductions[r_idx].op.toSimdOp(),
                            .target = v_next,
                            .a0 = red_vec_params[acc_slot],
                            .a1 = v_rhs,
                            .lit_val = null,
                        });
                    }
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
                    const orig_st = store.getCFStmt(cand.stores[s_idx].store_stmt).assign_low_level;
                    const orig_idx = GuardedList.at(store.getLocalSpan(orig_st.args), 1);
                    const store_idx = if (affine_idx_map.get(@backingInt(orig_idx))) |ai| ai else iv_vec;
                    try emitted.append(allocator, .{
                        .kind = .store,
                        .op = .simd_store_16_in_place_unchecked,
                        .target = dst_next,
                        .a0 = v_val,
                        .a1 = dst_vec_params[s_idx],
                        .idx_local = store_idx,
                        .lit_val = null,
                    });
                },
            }
        }
    }

    // Balanced tree-OR all in-loop checked-add carries and merge into `ovf_vec_param` once per trip.
    var ovf_running: ?LocalId = ovf_vec_param;
    if (carry_locals.items.len > 0) {
        var layer: std.ArrayList(LocalId) = .empty;
        defer layer.deinit(allocator);
        try layer.appendSlice(allocator, carry_locals.items);
        var next_layer: std.ArrayList(LocalId) = .empty;
        defer next_layer.deinit(allocator);
        while (layer.items.len > 1) {
            next_layer.clearRetainingCapacity();
            var p: usize = 0;
            while (p + 1 < layer.items.len) : (p += 2) {
                const or_v = try store.addLocal(.{ .layout_idx = vec_layout });
                try emitted.append(allocator, .{
                    .kind = .binary,
                    .op = .simd_or,
                    .target = or_v,
                    .a0 = layer.items[p],
                    .a1 = layer.items[p + 1],
                    .lit_val = null,
                });
                try next_layer.append(allocator, or_v);
            }
            if (p < layer.items.len) {
                try next_layer.append(allocator, layer.items[p]);
            }
            std.mem.swap(std.ArrayList(LocalId), &layer, &next_layer);
        }
        const ovf_next = try store.addLocal(.{ .layout_idx = vec_layout });
        try emitted.append(allocator, .{
            .kind = .binary,
            .op = .simd_or,
            .target = ovf_next,
            .a0 = ovf_vec_param.?,
            .a1 = layer.items[0],
            .lit_val = null,
        });
        ovf_running = ovf_next;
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
    if (ovf_vec_param) |ovf_p| {
        vbody = try store.addCFStmt(.{ .set_local = .{
            .target = ovf_p,
            .value = ovf_running.?,
            .mode = .initialize_join_param,
            .next = vbody,
        } }, origin);
    }
    for (0..cand.reductions.len * unroll_factor) |ri| {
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
        .value = .{ .i64_literal = .{ .value = @intCast(step_elems), .layout_idx = .u64 } },
        .next = vbody,
    } }, origin);

    var ei: usize = emitted.items.len;
    while (ei > 0) {
        ei -= 1;
        const em = emitted.items[ei];
        switch (em.kind) {
            .iv_offset => {
                const off_lit = try store.addLocal(.{ .layout_idx = .u64 });
                vbody = try store.addLowLevelStmt(em.target, .num_int_add_proven_cannot_overflow, &.{ em.a0, off_lit }, vbody, origin);
                vbody = try store.addCFStmt(.{ .assign_literal = .{
                    .target = off_lit,
                    .value = em.lit_val.?,
                    .next = vbody,
                } }, origin);
            },
            .affine_index, .load, .binary, .reduction => {
                vbody = try store.addLowLevelStmt(em.target, em.op, &.{ em.a0, em.a1.? }, vbody, origin);
            },
            .checked_reduction => {
                // Exact unsigned overflow identity: `a + b >= 2^W  <=>  b > (a +% b)`.
                // Reading `em.a1` (rhs) instead of `em.a0` (acc) kills `acc` at `simd_add_wrap`,
                // allowing register allocation to update `acc` in place without a loop `vmov`.
                vbody = try store.addLowLevelStmt(em.carry_out.?, .simd_gt_lanes, &.{ em.a1.?, em.target }, vbody, origin);
                vbody = try store.addLowLevelStmt(em.target, .simd_add_wrap, &.{ em.a0, em.a1.? }, vbody, origin);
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
                // `simd_store_16_in_place_unchecked` writes 16 bytes directly at
                // `index * elem_size` into the proven-unique destination list,
                // matching the unconditional in-place contract of `list_set_in_place_unsafe`.
                std.debug.assert(unroll_factor == 1);
                std.debug.assert(elem_bytes == 1 or elem_bytes == 2 or elem_bytes == 4 or elem_bytes == 8);
                vbody = try store.addLowLevelStmt(
                    em.target,
                    .simd_store_16_in_place_unchecked,
                    &.{ em.a0, em.a1.?, em.idx_local orelse iv_vec },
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
    if (ovf_vec_param) |ovf_p| {
        const zero_scalar = try store.addLocal(.{ .layout_idx = scalar_layout });
        const zero_vec = try store.addLocal(.{ .layout_idx = vec_layout });
        enter_vec = try store.addCFStmt(.{ .set_local = .{
            .target = ovf_p,
            .value = zero_vec,
            .mode = .initialize_join_param,
            .next = enter_vec,
        } }, origin);
        enter_vec = try store.addLowLevelStmt(zero_vec, .simd_splat, &.{zero_scalar}, enter_vec, origin);
        enter_vec = try store.addCFStmt(.{ .assign_literal = .{
            .target = zero_scalar,
            .value = .{ .i64_literal = .{ .value = 0, .layout_idx = scalar_layout } },
            .next = enter_vec,
        } }, origin);
    }
    for (cand.reductions, 0..) |red, ri| {
        const id_scalar = try store.addLocal(.{ .layout_idx = scalar_layout });
        const id_vec = try store.addLocal(.{ .layout_idx = vec_layout });
        for (0..unroll_factor) |u| {
            enter_vec = try store.addCFStmt(.{ .set_local = .{
                .target = red_vec_params[ri * unroll_factor + u],
                .value = id_vec,
                .mode = .initialize_join_param,
                .next = enter_vec,
            } }, origin);
        }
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
        .value = .{ .i64_literal = .{ .value = @intCast(step_elems - 1), .layout_idx = .u64 } },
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

    // The locals added here join `proc.frame_locals` when `rewritePlan` finishes.
    const total_locals_after = store.getLocals().len;
    if (total_locals_after > first_new_local) {
        try state.new_local_ranges.append(allocator, .{ first_new_local, total_locals_after });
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

test "u64 sum reduction rewrites to 128-bit SIMD and passes ARC (Stage 2B.1)" {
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
    try testing.expect(plan.candidates[0].can_rewrite_now);
    try verifyPlan(allocator, &env.store, &env.layouts, &plan);
    try testing.expectEqual(@as(usize, 1), try rewritePlan(allocator, &env.store, &plan));
    _ = try Arc.insert(&env.store, &env.layouts, .{ .roots = &.{proc_id}, .prove_uniqueness = true });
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
    try testing.expect(plan.candidates[0].can_rewrite_now);
    try verifyPlan(allocator, &env.store, &env.layouts, &plan);

    // Mutation 1: Claiming float loop cannot rewrite now.
    plan.candidates[0].can_rewrite_now = false;
    try testing.expectError(error.InvalidRewriteEligibility, verifyPlan(allocator, &env.store, &env.layouts, &plan));
    plan.candidates[0].can_rewrite_now = true;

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

test "procedure shapes admit a counted loop only with a parameterized join and a switch" {
    try testing.expect(!shapesAdmitCountedLoop(.{}));
    try testing.expect(!shapesAdmitCountedLoop(.{ .join_param = true }));
    try testing.expect(!shapesAdmitCountedLoop(.{ .switch_stmt = true }));
    try testing.expect(shapesAdmitCountedLoop(.{ .join_param = true, .switch_stmt = true }));
}

test "reverse-postorder and Semi-NCA dominators agree with removal reachability on random graphs" {
    const allocator = testing.allocator;
    var prng = std.Random.DefaultPrng.init(0x5eed_d0a1_2026_1203);
    const rng = prng.random();

    for (0..500) |_| {
        const n = rng.intRangeAtMost(usize, 1, 14);
        var edges: std.ArrayList([2]u32) = .empty;
        defer edges.deinit(allocator);
        const edge_count = rng.intRangeAtMost(usize, 0, n * 2);
        for (0..edge_count) |_| {
            try edges.append(allocator, .{
                rng.intRangeLessThan(u32, 0, @intCast(n)),
                rng.intRangeLessThan(u32, 0, @intCast(n)),
            });
        }
        var succ = try Csr.fromEdges(allocator, n, edges.items, 0);
        defer succ.deinit(allocator);
        var pred = try Csr.fromEdges(allocator, n, edges.items, 1);
        defer pred.deinit(allocator);

        const idom_rpo = try idomByRpoIntersection(allocator, n, &succ, &pred);
        defer allocator.free(idom_rpo);
        const idom_nca = try idomBySemiNca(allocator, n, &succ, &pred);
        defer allocator.free(idom_nca);
        try testing.expectEqualSlices(u32, idom_rpo, idom_nca);

        var tree = try DomTree.fromIdom(allocator, idom_nca);
        defer tree.deinit(allocator);

        for (0..n) |a| {
            // Nodes reachable from the root without passing through `a`.
            var reach_without: [16]bool = @splat(false);
            var stack: [16]u32 = undefined;
            var top: usize = 0;
            if (a != 0) {
                reach_without[0] = true;
                stack[top] = 0;
                top += 1;
            }
            while (top > 0) {
                top -= 1;
                for (succ.of(stack[top])) |v| {
                    if (v == a or reach_without[v]) continue;
                    reach_without[v] = true;
                    stack[top] = v;
                    top += 1;
                }
            }
            for (0..n) |b| {
                const reachable = idom_nca[b] != none_idx;
                const expected = a != b and reachable and idom_nca[a] != none_idx and !reach_without[b];
                try testing.expectEqual(expected, tree.strictlyDominates(@intCast(a), @intCast(b)));
            }
        }
    }
}

/// The dominating-fact rule, stated directly: statement `d` contributes its fact
/// about `key` at `t` when removing `d` disconnects the root from `t`, and no
/// statement other than `t` on a `d`-free path from `d` to `t` defines the fact's
/// key or source local. Returns the surviving fact and how many statements
/// contributed one.
fn testReferenceBaseFact(
    allocator: Allocator,
    store: *const LirStore,
    graph: *const ProcGraph,
    t: u32,
    key: LocalId,
    survivors: *usize,
) Allocator.Error!?FactValue {
    const n = graph.nodes.items.len;
    const back = try allocator.alloc(bool, n);
    defer allocator.free(back);
    const fwd = try allocator.alloc(bool, n);
    defer allocator.free(fwd);
    var queue: std.ArrayList(u32) = .empty;
    defer queue.deinit(allocator);

    var result: ?FactValue = null;
    survivors.* = 0;
    for (0..n) |d_usize| {
        const d: u32 = @intCast(d_usize);
        if (d == t) continue;
        const fact = stmtFact(store, store.getCFStmt(graph.nodes.items[d])) orelse continue;
        if (@backingInt(fact.key) != @backingInt(key)) continue;

        // Dominance: the root cannot reach `t` once `d` is removed.
        @memset(fwd, false);
        queue.clearRetainingCapacity();
        if (d != 0) {
            fwd[0] = true;
            try queue.append(allocator, 0);
        }
        while (queue.pop()) |u| {
            for (graph.succ.of(u)) |v| {
                if (v == d or fwd[v]) continue;
                fwd[v] = true;
                try queue.append(allocator, v);
            }
        }
        if (fwd[t]) continue;

        // Redefinition: anything between `d` and `t` on a `d`-free path.
        @memset(back, false);
        queue.clearRetainingCapacity();
        back[t] = true;
        try queue.append(allocator, t);
        while (queue.pop()) |u| {
            for (graph.pred.of(u)) |p| {
                if (p == d or back[p]) continue;
                back[p] = true;
                try queue.append(allocator, p);
            }
        }
        @memset(fwd, false);
        queue.clearRetainingCapacity();
        for (graph.succ.of(d)) |v| {
            if (v == d or !back[v] or fwd[v]) continue;
            fwd[v] = true;
            try queue.append(allocator, v);
        }
        var redefined = false;
        while (queue.pop()) |u| {
            if (u != t) {
                const DefCheck = struct {
                    key_raw: u32,
                    val0_raw: ?u32,
                    val1_raw: ?u32,
                    hit: *bool,
                    fn note(check: @This(), def_local: LocalId) void {
                        const r = @backingInt(def_local);
                        if (r == check.key_raw) check.hit.* = true;
                        if (check.val0_raw) |vr| {
                            if (r == vr) check.hit.* = true;
                        }
                        if (check.val1_raw) |vr| {
                            if (r == vr) check.hit.* = true;
                        }
                    }
                };
                const fact_locals = fact.value.locals();
                BodyClone.forEachStmtDef(
                    store,
                    store.getCFStmt(graph.nodes.items[u]),
                    DefCheck{
                        .key_raw = @backingInt(key),
                        .val0_raw = if (fact_locals[0]) |l| @backingInt(l) else null,
                        .val1_raw = if (fact_locals[1]) |l| @backingInt(l) else null,
                        .hit = &redefined,
                    },
                    DefCheck.note,
                );
            }
            for (graph.succ.of(u)) |v| {
                if (v == d or !back[v] or fwd[v]) continue;
                fwd[v] = true;
                try queue.append(allocator, v);
            }
        }
        if (redefined) continue;

        result = fact.value;
        survivors.* += 1;
    }
    return result;
}

test "planner and certifier dominating facts both match the reference rule on random control flow" {
    const allocator = testing.allocator;
    var prng = std.Random.DefaultPrng.init(0xfac7_5eed_2026_1203);
    const rng = prng.random();
    const origin: StmtOrigin = .test_fixture;

    var facts_found: usize = 0;
    var queries: usize = 0;

    for (0..400) |_| {
        var env = try initTestEnv(allocator);
        defer env.store.deinit();
        defer env.layouts.deinit();

        // A few mutable `u64` locals and two list locals; every statement picks among them.
        const list_u64 = try makeListLayout(&env.layouts, .u64);
        var scalars: [5]LocalId = undefined;
        for (&scalars) |*l| l.* = try env.store.addLocal(.{ .layout_idx = .u64 });
        var lists: [2]LocalId = undefined;
        for (&lists) |*l| l.* = try env.store.addLocal(.{ .layout_idx = list_u64 });

        // Statements are created last-to-first, so fall-through and branch targets
        // are earlier-created statements; `jump`s to join ids close the cycles.
        const join_id_count: u32 = 4;
        var next_join_id: u32 = 0;
        var stmts: std.ArrayList(CFStmtId) = .empty;
        defer stmts.deinit(allocator);
        try stmts.append(allocator, try env.store.addCFStmt(.{ .ret = .{ .value = scalars[0] } }, origin));

        const stmt_count = rng.intRangeAtMost(usize, 4, 28);
        for (0..stmt_count) |_| {
            const pick = stmts.items[rng.intRangeLessThan(usize, 0, stmts.items.len)];
            const other = stmts.items[rng.intRangeLessThan(usize, 0, stmts.items.len)];
            const a = scalars[rng.intRangeLessThan(usize, 0, scalars.len)];
            const b = scalars[rng.intRangeLessThan(usize, 0, scalars.len)];
            const created = switch (rng.intRangeLessThan(u8, 0, 10)) {
                0, 1 => try env.store.addCFStmt(.{ .assign_literal = .{
                    .target = a,
                    .value = .{ .i64_literal = .{ .value = rng.intRangeAtMost(i64, 0, 3), .layout_idx = .u64 } },
                    .next = pick,
                } }, origin),
                2 => try env.store.addCFStmt(.{ .assign_ref = .{ .target = a, .op = .{ .kind = .local, .source = b }, .next = pick } }, origin),
                3 => try env.store.addCFStmt(.{ .set_local = .{ .target = a, .value = b, .mode = .replace_existing, .next = pick } }, origin),
                4 => try env.store.addLowLevelStmt(a, .list_len, &.{lists[rng.intRangeLessThan(usize, 0, lists.len)]}, pick, origin),
                5 => blk: {
                    // A list alias, so list-valued facts can be invalidated too.
                    const dst = lists[rng.intRangeLessThan(usize, 0, lists.len)];
                    const src = lists[rng.intRangeLessThan(usize, 0, lists.len)];
                    break :blk try env.store.addCFStmt(.{ .set_local = .{ .target = dst, .value = src, .mode = .replace_existing, .next = pick } }, origin);
                },
                6, 7 => try env.store.addCFStmt(.{ .switch_stmt = .{
                    .cond = a,
                    .branches = try env.store.addCFSwitchBranches(&.{.{ .value = 1, .body = pick }}),
                    .default_branch = other,
                } }, origin),
                8 => try env.store.addCFStmt(.{ .jump = .{ .target = @fromBackingInt(rng.intRangeLessThan(u32, 0, join_id_count)) } }, origin),
                else => blk: {
                    if (next_join_id == join_id_count) {
                        break :blk try env.store.addLowLevelStmt(a, .num_int_add_wrap, &.{ a, b }, pick, origin);
                    }
                    const id: JoinPointId = @fromBackingInt(next_join_id);
                    next_join_id += 1;
                    const params: []const LocalId = if (rng.boolean()) &.{a} else &.{};
                    break :blk try env.store.addCFStmt(.{ .join = .{
                        .id = id,
                        .params = try env.store.addLocalSpan(params),
                        .body = pick,
                        .remainder = other,
                    } }, origin);
                },
            };
            try stmts.append(allocator, created);
        }
        const root = stmts.items[stmts.items.len - 1];

        var planner = try PlanProc.init(allocator, &env.store, root);
        defer planner.deinit();
        try planner.ensureEdges();
        var certifier = try VerifyProc.init(allocator, &env.store, root);
        defer certifier.deinit();

        for (planner.graph.nodes.items, 0..) |_, t_usize| {
            const t: u32 = @intCast(t_usize);
            // Facts are only ever asked for at a statement control can reach.
            if (!planner.graph.live[t]) continue;
            for (scalars) |key| {
                var survivors: usize = 0;
                const expected = try testReferenceBaseFact(allocator, &env.store, &planner.graph, t, key, &survivors);
                // At most one statement can contribute a fact about `key`.
                try testing.expect(survivors <= 1);
                const planned = try planner.baseFact(t, key);
                const certified = try certifier.baseFact(t, key);
                try testing.expect(std.meta.eql(expected, planned));
                try testing.expect(std.meta.eql(expected, certified));
                queries += 1;
                if (expected != null) facts_found += 1;
            }
        }
    }

    // The generator must actually produce both outcomes.
    try testing.expect(facts_found > 500);
    try testing.expect(queries - facts_found > 500);
}

const ReentryFixture = struct {
    proc_id: LirProcSpecId,
    /// `z = <source>` in the inner join's remainder.
    remainder_copy: CFStmtId,
    remainder_copy_next: CFStmtId,
    z: LocalId,
    /// Assigned before the loops and again by the loop body.
    body_local: LocalId,
};

/// A `u32` sum loop whose join remainder starts with `z = <source>; acc = z`, where
/// the body also assigns `body_local`. With `nested`, the loop sits inside an outer
/// counted loop, so the remainder runs again after the loop has exited.
fn buildReentryFixture(env: *TestEnv, nested: bool, remainder_reads_body_local: bool) Allocator.Error!ReentryFixture {
    const store = &env.store;
    const origin: StmtOrigin = .test_fixture;
    const list_u32 = try makeListLayout(&env.layouts, .u32);
    const xs = try store.addLocal(.{ .layout_idx = list_u32 });
    const outer_limit = try store.addLocal(.{ .layout_idx = .u64 });
    const limit = try store.addLocal(.{ .layout_idx = .u64 });
    const zero_iv = try store.addLocal(.{ .layout_idx = .u64 });
    const one = try store.addLocal(.{ .layout_idx = .u64 });
    const zero_acc = try store.addLocal(.{ .layout_idx = .u32 });
    const five = try store.addLocal(.{ .layout_idx = .u32 });
    const body_local = try store.addLocal(.{ .layout_idx = .u32 });
    const outer_iv = try store.addLocal(.{ .layout_idx = .u64 });
    const outer_acc = try store.addLocal(.{ .layout_idx = .u32 });
    const outer_cond = try store.addLocal(.{ .layout_idx = .bool });
    const outer_iv_next = try store.addLocal(.{ .layout_idx = .u64 });
    const iv = try store.addLocal(.{ .layout_idx = .u64 });
    const acc = try store.addLocal(.{ .layout_idx = .u32 });
    const cond = try store.addLocal(.{ .layout_idx = .bool });
    const elem = try store.addLocal(.{ .layout_idx = .u32 });
    const acc_next = try store.addLocal(.{ .layout_idx = .u32 });
    const iv_next = try store.addLocal(.{ .layout_idx = .u64 });
    const z = try store.addLocal(.{ .layout_idx = .u32 });
    const total = try store.addLocal(.{ .layout_idx = .u32 });

    const outer_join: JoinPointId = @fromBackingInt(1);
    const inner_join: JoinPointId = @fromBackingInt(2);

    // What runs when the loop exits.
    var exit_head: CFStmtId = undefined;
    if (nested) {
        const outer_backedge = try store.addCFStmt(.{ .jump = .{ .target = outer_join } }, origin);
        const set_outer_acc = try store.addCFStmt(.{ .set_local = .{ .target = outer_acc, .value = total, .mode = .initialize_join_param, .next = outer_backedge } }, origin);
        const set_outer_iv = try store.addCFStmt(.{ .set_local = .{ .target = outer_iv, .value = outer_iv_next, .mode = .initialize_join_param, .next = set_outer_acc } }, origin);
        const outer_step = try store.addLowLevelStmt(outer_iv_next, .num_int_add_wrap, &.{ outer_iv, one }, set_outer_iv, origin);
        exit_head = try store.addLowLevelStmt(total, .num_int_add_wrap, &.{ outer_acc, acc }, outer_step, origin);
    } else {
        exit_head = try store.addCFStmt(.{ .ret = .{ .value = acc } }, origin);
    }

    const backedge = try store.addCFStmt(.{ .jump = .{ .target = inner_join } }, origin);
    const set_acc_b = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = acc_next, .mode = .initialize_join_param, .next = backedge } }, origin);
    const set_iv_b = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = iv_next, .mode = .initialize_join_param, .next = set_acc_b } }, origin);
    const step_stmt = try store.addLowLevelStmt(iv_next, .num_int_add_wrap, &.{ iv, one }, set_iv_b, origin);
    const add_stmt = try store.addLowLevelStmt(acc_next, .num_int_add_wrap, &.{ acc, elem }, step_stmt, origin);
    const body_def = try store.addLowLevelStmt(body_local, .num_int_add_wrap, &.{ elem, five }, add_stmt, origin);
    const load_stmt = try store.addLowLevelStmt(elem, .list_get_unsafe, &.{ xs, iv }, body_def, origin);
    const header_switch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = load_stmt }}),
        .default_branch = exit_head,
    } }, origin);
    const cond_stmt = try store.addLowLevelStmt(cond, .num_is_lt, &.{ iv, limit }, header_switch, origin);

    const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = inner_join } }, origin);
    const set_acc_0 = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = z, .mode = .initialize_join_param, .next = entry_jump } }, origin);
    const set_iv_0 = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = zero_iv, .mode = .initialize_join_param, .next = set_acc_0 } }, origin);
    const remainder_copy = try store.addCFStmt(.{ .assign_ref = .{
        .target = z,
        .op = .{ .kind = .local, .source = if (remainder_reads_body_local) body_local else zero_acc },
        .next = set_iv_0,
    } }, origin);
    const inner_join_stmt = try store.addCFStmt(.{ .join = .{
        .id = inner_join,
        .params = try store.addLocalSpan(&.{ iv, acc }),
        .body = cond_stmt,
        .remainder = remainder_copy,
    } }, origin);

    var after_setup = inner_join_stmt;
    if (nested) {
        const outer_ret = try store.addCFStmt(.{ .ret = .{ .value = outer_acc } }, origin);
        const outer_switch = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = outer_cond,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = inner_join_stmt }}),
            .default_branch = outer_ret,
        } }, origin);
        const outer_cond_stmt = try store.addLowLevelStmt(outer_cond, .num_is_lt, &.{ outer_iv, outer_limit }, outer_switch, origin);
        const outer_entry = try store.addCFStmt(.{ .jump = .{ .target = outer_join } }, origin);
        const set_outer_acc_0 = try store.addCFStmt(.{ .set_local = .{ .target = outer_acc, .value = zero_acc, .mode = .initialize_join_param, .next = outer_entry } }, origin);
        const set_outer_iv_0 = try store.addCFStmt(.{ .set_local = .{ .target = outer_iv, .value = zero_iv, .mode = .initialize_join_param, .next = set_outer_acc_0 } }, origin);
        after_setup = try store.addCFStmt(.{ .join = .{
            .id = outer_join,
            .params = try store.addLocalSpan(&.{ outer_iv, outer_acc }),
            .body = outer_cond_stmt,
            .remainder = set_outer_iv_0,
        } }, origin);
    }

    var entry = try store.addCFStmt(.{ .assign_literal = .{ .target = body_local, .value = .{ .i64_literal = .{ .value = 7, .layout_idx = .u32 } }, .next = after_setup } }, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = five, .value = .{ .i64_literal = .{ .value = 5, .layout_idx = .u32 } }, .next = entry } }, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero_acc, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u32 } }, .next = entry } }, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = entry } }, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero_iv, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = entry } }, origin);
    entry = try store.addLowLevelStmt(limit, .list_len, &.{xs}, entry, origin);

    const proc_id = try addTestProc(store, &.{ xs, outer_limit }, .u32, entry);
    return .{
        .proc_id = proc_id,
        .remainder_copy = remainder_copy,
        .remainder_copy_next = set_iv_0,
        .z = z,
        .body_local = body_local,
    };
}

test "rejects a re-entered loop whose join remainder reads a body-defined local" {
    const allocator = testing.allocator;
    var env = try initTestEnv(allocator);
    defer env.store.deinit();
    defer env.layouts.deinit();

    // The inner loop is entered once per outer iteration. Its remainder reads
    // `body_local`, which the scalar body leaves at its last-iteration value but a
    // vector prefix covering every element would leave stale.
    const fixture = try buildReentryFixture(&env, true, true);
    var plan = try analyzeProc(allocator, &env.store, &env.layouts, fixture.proc_id);
    defer plan.deinit(allocator);
    try testing.expectEqual(@as(usize, 0), plan.candidates.len);
}

test "certifier rejects a plan for a re-entered loop whose remainder reads a body-defined local" {
    const allocator = testing.allocator;
    var env = try initTestEnv(allocator);
    defer env.store.deinit();
    defer env.layouts.deinit();

    // With the remainder reading a loop-invariant local the nested loop is planned
    // and certified.
    const fixture = try buildReentryFixture(&env, true, false);
    var plan = try analyzeProc(allocator, &env.store, &env.layouts, fixture.proc_id);
    defer plan.deinit(allocator);
    try testing.expectEqual(@as(usize, 1), plan.candidates.len);
    try testing.expect(plan.candidates[0].can_rewrite_now);
    try verifyPlan(allocator, &env.store, &env.layouts, &plan);

    // Point the remainder at the body-defined local instead. Every field of the
    // plan still describes the loop, so only the liveness rule can reject it.
    try env.store.replaceCFStmt(fixture.remainder_copy, .{ .assign_ref = .{
        .target = fixture.z,
        .op = .{ .kind = .local, .source = fixture.body_local },
        .next = fixture.remainder_copy_next,
    } }, .test_fixture);

    try testing.expectError(error.LiveOutBodyLocal, verifyPlan(allocator, &env.store, &env.layouts, &plan));

    var replanned = try analyzeProc(allocator, &env.store, &env.layouts, fixture.proc_id);
    defer replanned.deinit(allocator);
    try testing.expectEqual(@as(usize, 0), replanned.candidates.len);
}

test "still vectorizes a loop entered once whose remainder reads a body-defined local" {
    const allocator = testing.allocator;
    var env = try initTestEnv(allocator);
    defer env.store.deinit();
    defer env.layouts.deinit();

    // Without an enclosing loop the remainder runs once, before the body ever
    // does, so reading the local there is unaffected by vectorization.
    const fixture = try buildReentryFixture(&env, false, true);
    var plan = try analyzeProc(allocator, &env.store, &env.layouts, fixture.proc_id);
    defer plan.deinit(allocator);
    try testing.expectEqual(@as(usize, 1), plan.candidates.len);
    try verifyPlan(allocator, &env.store, &env.layouts, &plan);
}

test "rejects a header condition whose target is not a boolean, in planner and certifier" {
    const allocator = testing.allocator;
    var env = try initTestEnv(allocator);
    defer env.store.deinit();
    defer env.layouts.deinit();
    const store = &env.store;
    const origin: StmtOrigin = .test_fixture;

    const list_u8 = try makeListLayout(&env.layouts, .u8);
    const xs = try store.addLocal(.{ .layout_idx = list_u8 });
    const limit = try store.addLocal(.{ .layout_idx = .u64 });
    const zero_iv = try store.addLocal(.{ .layout_idx = .u64 });
    const one = try store.addLocal(.{ .layout_idx = .u64 });
    const zero_acc = try store.addLocal(.{ .layout_idx = .u8 });
    const iv = try store.addLocal(.{ .layout_idx = .u64 });
    const acc = try store.addLocal(.{ .layout_idx = .u8 });
    const cond = try store.addLocal(.{ .layout_idx = .bool });
    // A `u8` local the body adds to every element as a loop-invariant operand.
    const addend = try store.addLocal(.{ .layout_idx = .u8 });
    const elem = try store.addLocal(.{ .layout_idx = .u8 });
    const sum = try store.addLocal(.{ .layout_idx = .u8 });
    const acc_next = try store.addLocal(.{ .layout_idx = .u8 });
    const iv_next = try store.addLocal(.{ .layout_idx = .u64 });

    const join_id: JoinPointId = @fromBackingInt(1);
    const backedge = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
    const set_acc_b = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = acc_next, .mode = .initialize_join_param, .next = backedge } }, origin);
    const set_iv_b = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = iv_next, .mode = .initialize_join_param, .next = set_acc_b } }, origin);
    const step_stmt = try store.addLowLevelStmt(iv_next, .num_int_add_wrap, &.{ iv, one }, set_iv_b, origin);
    const add_stmt = try store.addLowLevelStmt(acc_next, .num_int_add_wrap, &.{ acc, sum }, step_stmt, origin);
    const sum_stmt = try store.addLowLevelStmt(sum, .num_int_add_wrap, &.{ elem, addend }, add_stmt, origin);
    const load_stmt = try store.addLowLevelStmt(elem, .list_get_unsafe, &.{ xs, iv }, sum_stmt, origin);
    const exit_ret = try store.addCFStmt(.{ .ret = .{ .value = acc } }, origin);
    const header_switch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = load_stmt }}),
        .default_branch = exit_ret,
    } }, origin);
    const cond_stmt = try store.addLowLevelStmt(cond, .num_is_lt, &.{ iv, limit }, header_switch, origin);
    const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
    const set_acc_0 = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = zero_acc, .mode = .initialize_join_param, .next = entry_jump } }, origin);
    const set_iv_0 = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = zero_iv, .mode = .initialize_join_param, .next = set_acc_0 } }, origin);
    const join_stmt = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{ iv, acc }),
        .body = cond_stmt,
        .remainder = set_iv_0,
    } }, origin);
    var entry = try store.addCFStmt(.{ .assign_literal = .{ .target = addend, .value = .{ .i64_literal = .{ .value = 3, .layout_idx = .u8 } }, .next = join_stmt } }, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero_acc, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u8 } }, .next = entry } }, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = entry } }, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero_iv, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = entry } }, origin);
    entry = try store.addLowLevelStmt(limit, .list_len, &.{xs}, entry, origin);
    const proc_id = try addTestProc(store, &.{xs}, .u8, entry);

    // With a boolean condition `addend` really is loop-invariant.
    var plan = try analyzeProc(allocator, store, &env.layouts, proc_id);
    defer plan.deinit(allocator);
    try testing.expectEqual(@as(usize, 1), plan.candidates.len);
    try verifyPlan(allocator, store, &env.layouts, &plan);

    // Now let the header assign its condition into `addend` and switch on it. The
    // body's "invariant" operand is then rewritten on every trip, which a splat
    // hoisted in front of the vector loop would miss.
    var retargeted_cond = store.getCFStmt(cond_stmt);
    retargeted_cond.assign_low_level.target = addend;
    try store.replaceCFStmt(cond_stmt, retargeted_cond, origin);
    var retargeted_switch = store.getCFStmt(header_switch);
    retargeted_switch.switch_stmt.cond = addend;
    try store.replaceCFStmt(header_switch, retargeted_switch, origin);

    try testing.expectError(error.InvalidConditionStmt, verifyPlan(allocator, store, &env.layouts, &plan));

    var replanned = try analyzeProc(allocator, store, &env.layouts, proc_id);
    defer replanned.deinit(allocator);
    try testing.expectEqual(@as(usize, 0), replanned.candidates.len);
}

test "rewrites every loop of a multi-loop procedure with distinct join ids and complete frame locals" {
    const allocator = testing.allocator;
    var env = try initTestEnv(allocator);
    defer env.store.deinit();
    defer env.layouts.deinit();
    const store = &env.store;
    const origin: StmtOrigin = .test_fixture;

    const list_u32 = try makeListLayout(&env.layouts, .u32);
    const xs = try store.addLocal(.{ .layout_idx = list_u32 });
    const limit = try store.addLocal(.{ .layout_idx = .u64 });
    const zero_iv = try store.addLocal(.{ .layout_idx = .u64 });
    const one = try store.addLocal(.{ .layout_idx = .u64 });
    const zero_acc = try store.addLocal(.{ .layout_idx = .u32 });

    // Three sequential xor reductions; each seeds the next.
    const loop_count = 3;
    var result = try store.addLocal(.{ .layout_idx = .u32 });
    var tail = try store.addCFStmt(.{ .ret = .{ .value = result } }, origin);
    var index: u32 = loop_count;
    while (index > 0) {
        index -= 1;
        const join_id: JoinPointId = @fromBackingInt(index + 1);
        const iv = try store.addLocal(.{ .layout_idx = .u64 });
        const acc = try store.addLocal(.{ .layout_idx = .u32 });
        const cond = try store.addLocal(.{ .layout_idx = .bool });
        const elem = try store.addLocal(.{ .layout_idx = .u32 });
        const acc_next = try store.addLocal(.{ .layout_idx = .u32 });
        const iv_next = try store.addLocal(.{ .layout_idx = .u64 });
        const seed = if (index == 0) zero_acc else try store.addLocal(.{ .layout_idx = .u32 });

        const backedge = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
        const set_acc_b = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = acc_next, .mode = .initialize_join_param, .next = backedge } }, origin);
        const set_iv_b = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = iv_next, .mode = .initialize_join_param, .next = set_acc_b } }, origin);
        const step_stmt = try store.addLowLevelStmt(iv_next, .num_int_add_wrap, &.{ iv, one }, set_iv_b, origin);
        const xor_stmt = try store.addLowLevelStmt(acc_next, .num_bitwise_xor, &.{ acc, elem }, step_stmt, origin);
        const load_stmt = try store.addLowLevelStmt(elem, .list_get_unsafe, &.{ xs, iv }, xor_stmt, origin);
        const exit_copy = try store.addCFStmt(.{ .assign_ref = .{ .target = result, .op = .{ .kind = .local, .source = acc }, .next = tail } }, origin);
        const header_switch = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = load_stmt }}),
            .default_branch = exit_copy,
        } }, origin);
        const cond_stmt = try store.addLowLevelStmt(cond, .num_is_lt, &.{ iv, limit }, header_switch, origin);
        const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
        const set_acc_0 = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = seed, .mode = .initialize_join_param, .next = entry_jump } }, origin);
        const set_iv_0 = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = zero_iv, .mode = .initialize_join_param, .next = set_acc_0 } }, origin);
        tail = try store.addCFStmt(.{ .join = .{
            .id = join_id,
            .params = try store.addLocalSpan(&.{ iv, acc }),
            .body = cond_stmt,
            .remainder = set_iv_0,
        } }, origin);
        result = seed;
    }
    var entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero_acc, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u32 } }, .next = tail } }, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = entry } }, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero_iv, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = entry } }, origin);
    entry = try store.addLowLevelStmt(limit, .list_len, &.{xs}, entry, origin);
    const proc_id = try addTestProc(store, &.{xs}, .u32, entry);

    var plan = try analyzeProc(allocator, store, &env.layouts, proc_id);
    defer plan.deinit(allocator);
    try testing.expectEqual(@as(usize, loop_count), plan.candidates.len);
    try verifyPlan(allocator, store, &env.layouts, &plan);

    const locals_before = store.getLocals().len;
    try testing.expectEqual(@as(usize, loop_count), try rewritePlan(allocator, store, &plan));

    // Every join of the rewritten procedure has its own id.
    var graph = try ProcGraph.init(allocator, store, store.getProcSpec(proc_id).body.get().?);
    defer graph.deinit(allocator);
    try testing.expectEqual(@as(usize, 2 * loop_count), graph.joins.items.len);
    try testing.expectEqual(@as(u32, 2 * loop_count), graph.join_bodies.count());

    // The frame lists every local exactly once, ascending, including the new ones.
    const locals_after = store.getLocals().len;
    try testing.expect(locals_after > locals_before);
    const frame = store.getLocalSpan(store.getProcSpec(proc_id).frame_locals);
    try testing.expectEqual(locals_after, frame.len);
    for (0..frame.len) |i| {
        try testing.expectEqual(@as(u32, @intCast(i)), @backingInt(GuardedList.at(frame, i)));
    }

    // Real ARC insertion + ArcCertify accept the rewritten procedure.
    _ = try Arc.insert(store, &env.layouts, .{ .roots = &.{proc_id}, .prove_uniqueness = true });
}

test "unswitched unique fast-path loop proves length across join cycle via Galois-dual dataflow" {
    const allocator = testing.allocator;
    var env = try initTestEnv(allocator);
    defer env.store.deinit();
    defer env.layouts.deinit();

    const store = &env.store;
    const list_u32 = try makeListLayout(&env.layouts, .u32);
    const origin: StmtOrigin = .test_fixture;

    const xs_in = try store.addLocal(.{ .layout_idx = list_u32 });
    const flag_in = try store.addLocal(.{ .layout_idx = .u64 });
    const limit = try store.addLocal(.{ .layout_idx = .u64 });
    const one_lit = try store.addLocal(.{ .layout_idx = .u64 });
    const one_alias = try store.addLocal(.{ .layout_idx = .u64 });
    const zero_iv = try store.addLocal(.{ .layout_idx = .u64 });
    const k_three = try store.addLocal(.{ .layout_idx = .u32 });
    const prepared = try store.addLocal(.{ .layout_idx = list_u32 });
    const p_list = try store.addLocal(.{ .layout_idx = list_u32 });
    const p_iv = try store.addLocal(.{ .layout_idx = .u64 });
    const p_flag = try store.addLocal(.{ .layout_idx = .u64 });
    const p_inv = try store.addLocal(.{ .layout_idx = .u64 });
    const cond_fast = try store.addLocal(.{ .layout_idx = .bool });
    const cond_slow = try store.addLocal(.{ .layout_idx = .bool });
    const elem_f = try store.addLocal(.{ .layout_idx = .u32 });
    const val_f = try store.addLocal(.{ .layout_idx = .u32 });
    const dst_f = try store.addLocal(.{ .layout_idx = list_u32 });
    const iv_f = try store.addLocal(.{ .layout_idx = .u64 });
    const elem_s = try store.addLocal(.{ .layout_idx = .u32 });
    const dst_s = try store.addLocal(.{ .layout_idx = list_u32 });
    const iv_s = try store.addLocal(.{ .layout_idx = .u64 });

    const j_outer: JoinPointId = @fromBackingInt(1);
    const j_fast: JoinPointId = @fromBackingInt(2);

    // Fast unswitched loop (self-initialized remainder `jump j_fast`, invariant `p_inv`/`p_flag`,
    // alias step-one `one_alias = ref.local one_lit`):
    const fast_back = try store.addCFStmt(.{ .jump = .{ .target = j_fast } }, origin);
    const fast_set_iv = try store.addCFStmt(.{ .set_local = .{ .target = p_iv, .value = iv_f, .mode = .initialize_join_param, .next = fast_back } }, origin);
    const fast_set_list = try store.addCFStmt(.{ .set_local = .{ .target = p_list, .value = dst_f, .mode = .initialize_join_param, .next = fast_set_iv } }, origin);
    const fast_set_inv = try store.addCFStmt(.{ .set_local = .{ .target = p_inv, .value = p_inv, .mode = .initialize_join_param, .next = fast_set_list } }, origin);
    const fast_step = try store.addLowLevelStmt(iv_f, .num_int_add_proven_cannot_overflow, &.{ p_iv, one_alias }, fast_set_inv, origin);
    const fast_store = try store.addLowLevelStmt(dst_f, .list_set_in_place_unsafe, &.{ p_list, p_iv, val_f }, fast_step, origin);
    const fast_mul = try store.addLowLevelStmt(val_f, .num_int_mul_wrap, &.{ elem_f, k_three }, fast_store, origin);
    const fast_load = try store.addLowLevelStmt(elem_f, .list_get_unsafe, &.{ p_list, p_iv }, fast_mul, origin);
    const fast_exit = try store.addCFStmt(.{ .ret = .{ .value = p_list } }, origin);
    const fast_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond_fast,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = fast_load }}),
        .default_branch = fast_exit,
    } }, origin);
    const fast_cond = try store.addLowLevelStmt(cond_fast, .num_is_lt, &.{ p_iv, limit }, fast_sw, origin);
    const fast_entry = try store.addCFStmt(.{ .jump = .{ .target = j_fast } }, origin);
    const fast_join = try store.addCFStmt(.{ .join = .{
        .id = j_fast,
        .params = try store.addLocalSpan(&.{ p_list, p_iv, p_inv, p_flag }),
        .body = fast_cond,
        .remainder = fast_entry,
    } }, origin);

    // Slow path: `list_set(p_list, ...)` + `set p_flag := one_lit` + `jump j_outer`.
    const slow_back = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
    const slow_set_flag = try store.addCFStmt(.{ .set_local = .{ .target = p_flag, .value = one_lit, .mode = .initialize_join_param, .next = slow_back } }, origin);
    const slow_set_iv = try store.addCFStmt(.{ .set_local = .{ .target = p_iv, .value = iv_s, .mode = .initialize_join_param, .next = slow_set_flag } }, origin);
    const slow_set_list = try store.addCFStmt(.{ .set_local = .{ .target = p_list, .value = dst_s, .mode = .initialize_join_param, .next = slow_set_iv } }, origin);
    const slow_step = try store.addLowLevelStmt(iv_s, .num_int_add_proven_cannot_overflow, &.{ p_iv, one_lit }, slow_set_list, origin);
    const slow_store = try store.addLowLevelStmt(dst_s, .list_set, &.{ p_list, p_iv, elem_s }, slow_step, origin);
    const slow_load = try store.addLowLevelStmt(elem_s, .list_get_unsafe, &.{ p_list, p_iv }, slow_store, origin);
    const slow_exit = try store.addCFStmt(.{ .ret = .{ .value = p_list } }, origin);
    const slow_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond_slow,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = slow_load }}),
        .default_branch = slow_exit,
    } }, origin);
    const slow_cond = try store.addLowLevelStmt(cond_slow, .num_is_lt, &.{ p_iv, limit }, slow_sw, origin);

    const outer_dispatch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = p_flag,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = fast_join }}),
        .default_branch = slow_cond,
    } }, origin);
    const outer_entry = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
    const init_flag = try store.addCFStmt(.{ .set_local = .{ .target = p_flag, .value = flag_in, .mode = .initialize_join_param, .next = outer_entry } }, origin);
    const init_inv = try store.addCFStmt(.{ .set_local = .{ .target = p_inv, .value = zero_iv, .mode = .initialize_join_param, .next = init_flag } }, origin);
    const init_iv = try store.addCFStmt(.{ .set_local = .{ .target = p_iv, .value = zero_iv, .mode = .initialize_join_param, .next = init_inv } }, origin);
    const init_list = try store.addCFStmt(.{ .set_local = .{ .target = p_list, .value = prepared, .mode = .initialize_join_param, .next = init_iv } }, origin);
    const prep = try store.addLowLevelStmt(prepared, .list_map_prepare_reuse, &.{xs_in}, init_list, origin);
    const outer_join = try store.addCFStmt(.{ .join = .{
        .id = j_outer,
        .params = try store.addLocalSpan(&.{ p_list, p_iv, p_inv, p_flag }),
        .body = outer_dispatch,
        .remainder = prep,
    } }, origin);

    var entry = try store.addCFStmt(.{ .assign_literal = .{ .target = k_three, .value = .{ .i64_literal = .{ .value = 3, .layout_idx = .u32 } }, .next = outer_join } }, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero_iv, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = entry } }, origin);
    entry = try store.addCFStmt(.{ .assign_ref = .{ .target = one_alias, .op = .{ .kind = .local, .source = one_lit }, .next = entry } }, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one_lit, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = entry } }, origin);
    entry = try store.addLowLevelStmt(limit, .list_len, &.{xs_in}, entry, origin);
    const proc_id = try addTestProc(store, &.{ xs_in, flag_in }, list_u32, entry);

    var plan = try analyzeProc(allocator, store, &env.layouts, proc_id);
    defer plan.deinit(allocator);
    try testing.expectEqual(@as(usize, 1), plan.candidates.len);
    try testing.expect(plan.candidates[0].can_rewrite_now);
    try verifyPlan(allocator, store, &env.layouts, &plan);
    try testing.expectEqual(@as(usize, 1), try rewritePlan(allocator, store, &plan));
    _ = try Arc.insert(store, &env.layouts, .{ .roots = &.{proc_id}, .prove_uniqueness = true });
}

test "Galois-dual length dataflow rejects stale list surviving across limit redefinition" {
    const allocator = testing.allocator;
    var env = try initTestEnv(allocator);
    defer env.store.deinit();
    defer env.layouts.deinit();

    const store = &env.store;
    const list_u32 = try makeListLayout(&env.layouts, .u32);
    const origin: StmtOrigin = .test_fixture;

    // `other_list` is NOT proven to have `len(xs_in)` on the `flag_in == 0` branch;
    // both `provesMustHaveLen` and `certifiesMustHaveLen` must reject vectorizing the loop.
    const xs_in = try store.addLocal(.{ .layout_idx = list_u32 });
    const other_list = try store.addLocal(.{ .layout_idx = list_u32 });
    const flag_in = try store.addLocal(.{ .layout_idx = .u64 });
    const limit = try store.addLocal(.{ .layout_idx = .u64 });
    const one_lit = try store.addLocal(.{ .layout_idx = .u64 });
    const zero_iv = try store.addLocal(.{ .layout_idx = .u64 });
    const zero_acc = try store.addLocal(.{ .layout_idx = .u32 });
    const chosen = try store.addLocal(.{ .layout_idx = list_u32 });
    const p_iv = try store.addLocal(.{ .layout_idx = .u64 });
    const p_acc = try store.addLocal(.{ .layout_idx = .u32 });
    const cond = try store.addLocal(.{ .layout_idx = .bool });
    const elem = try store.addLocal(.{ .layout_idx = .u32 });
    const acc_next = try store.addLocal(.{ .layout_idx = .u32 });
    const iv_next = try store.addLocal(.{ .layout_idx = .u64 });

    const j_merge: JoinPointId = @fromBackingInt(1);
    const j_loop: JoinPointId = @fromBackingInt(2);

    const loop_back = try store.addCFStmt(.{ .jump = .{ .target = j_loop } }, origin);
    const set_acc_b = try store.addCFStmt(.{ .set_local = .{ .target = p_acc, .value = acc_next, .mode = .initialize_join_param, .next = loop_back } }, origin);
    const set_iv_b = try store.addCFStmt(.{ .set_local = .{ .target = p_iv, .value = iv_next, .mode = .initialize_join_param, .next = set_acc_b } }, origin);
    const step_stmt = try store.addLowLevelStmt(iv_next, .num_int_add_proven_cannot_overflow, &.{ p_iv, one_lit }, set_iv_b, origin);
    const add_stmt = try store.addLowLevelStmt(acc_next, .num_int_add_wrap, &.{ p_acc, elem }, step_stmt, origin);
    const load_stmt = try store.addLowLevelStmt(elem, .list_get_unsafe, &.{ chosen, p_iv }, add_stmt, origin);
    const exit_ret = try store.addCFStmt(.{ .ret = .{ .value = p_acc } }, origin);
    const header_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = load_stmt }}),
        .default_branch = exit_ret,
    } }, origin);
    const cond_stmt = try store.addLowLevelStmt(cond, .num_is_lt, &.{ p_iv, limit }, header_sw, origin);
    const loop_entry = try store.addCFStmt(.{ .jump = .{ .target = j_loop } }, origin);
    const set_acc_0 = try store.addCFStmt(.{ .set_local = .{ .target = p_acc, .value = zero_acc, .mode = .initialize_join_param, .next = loop_entry } }, origin);
    const set_iv_0 = try store.addCFStmt(.{ .set_local = .{ .target = p_iv, .value = zero_iv, .mode = .initialize_join_param, .next = set_acc_0 } }, origin);
    const loop_join = try store.addCFStmt(.{ .join = .{
        .id = j_loop,
        .params = try store.addLocalSpan(&.{ p_iv, p_acc }),
        .body = cond_stmt,
        .remainder = set_iv_0,
    } }, origin);

    const merge_jump_1 = try store.addCFStmt(.{ .jump = .{ .target = j_merge } }, origin);
    const pick_xs = try store.addCFStmt(.{ .set_local = .{ .target = chosen, .value = xs_in, .mode = .initialize_join_param, .next = merge_jump_1 } }, origin);
    const merge_jump_0 = try store.addCFStmt(.{ .jump = .{ .target = j_merge } }, origin);
    const pick_other = try store.addCFStmt(.{ .set_local = .{ .target = chosen, .value = other_list, .mode = .initialize_join_param, .next = merge_jump_0 } }, origin);
    const pick_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = flag_in,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = pick_xs }}),
        .default_branch = pick_other,
    } }, origin);
    const merge_join = try store.addCFStmt(.{ .join = .{
        .id = j_merge,
        .params = try store.addLocalSpan(&.{chosen}),
        .body = loop_join,
        .remainder = pick_sw,
    } }, origin);

    var entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero_acc, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u32 } }, .next = merge_join } }, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero_iv, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = entry } }, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one_lit, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = entry } }, origin);
    entry = try store.addLowLevelStmt(limit, .list_len, &.{xs_in}, entry, origin);
    const proc_id = try addTestProc(store, &.{ xs_in, other_list, flag_in }, .u32, entry);

    var plan = try analyzeProc(allocator, store, &env.layouts, proc_id);
    defer plan.deinit(allocator);
    try testing.expectEqual(@as(usize, 0), plan.candidates.len);

    // Confirm both planner and certifier directly return false on `chosen`.
    var pp = try PlanProc.init(allocator, store, entry);
    defer pp.deinit();
    const target_node = pp.graph.indexOf(loop_entry).?;
    try testing.expect(!try pp.provesMustHaveLen(target_node, limit, chosen));

    var vp = try VerifyProc.init(allocator, store, entry);
    defer vp.deinit();
    const v_target_node = vp.graph.indexOf(loop_entry).?;
    try testing.expect(!try vp.certifiesMustHaveLen(v_target_node, limit, chosen));
}

test "Stage 2B.1c: affine row_base + iv f64x2 map plans, certifies, rewrites, and rejects bad mutations" {
    const allocator = testing.allocator;
    var env = try initTestEnv(allocator);
    defer env.store.deinit();
    defer env.layouts.deinit();
    const store = &env.store;
    const list_f64 = try makeListLayout(&env.layouts, .f64);
    const origin: StmtOrigin = .test_fixture;

    // 2-level `(k, j)` post-interchange matmul kernel:
    //   n = n_in; nn = n * n; assume len(b) == nn and len(c) == nn via list_len;
    //   for k in 0..n:
    //     row_b = k * n
    //     row_c = i_in * n (with i_in < n guard)
    //     for j in 0..n:
    //       c[row_c + j] = c[row_c + j] + a_ik * b[row_b + j]
    const b_in = try store.addLocal(.{ .layout_idx = list_f64 });
    const c_in = try store.addLocal(.{ .layout_idx = list_f64 });
    const a_ik = try store.addLocal(.{ .layout_idx = .f64 });
    const n_in = try store.addLocal(.{ .layout_idx = .u64 });
    const i_in = try store.addLocal(.{ .layout_idx = .u64 });

    const nn = try store.addLocal(.{ .layout_idx = .u64 });
    const len_b = try store.addLocal(.{ .layout_idx = .u64 });
    const len_c = try store.addLocal(.{ .layout_idx = .u64 });
    const ok_b = try store.addLocal(.{ .layout_idx = .bool });
    const ok_c = try store.addLocal(.{ .layout_idx = .bool });
    const ok_i = try store.addLocal(.{ .layout_idx = .bool });
    const zero_u64 = try store.addLocal(.{ .layout_idx = .u64 });
    const one_u64 = try store.addLocal(.{ .layout_idx = .u64 });

    const p_k = try store.addLocal(.{ .layout_idx = .u64 });
    const p_c_outer = try store.addLocal(.{ .layout_idx = list_f64 });
    const cond_k = try store.addLocal(.{ .layout_idx = .bool });
    const k_next = try store.addLocal(.{ .layout_idx = .u64 });
    const row_b = try store.addLocal(.{ .layout_idx = .u64 });
    const row_c = try store.addLocal(.{ .layout_idx = .u64 });

    const p_j = try store.addLocal(.{ .layout_idx = .u64 });
    const p_c_inner = try store.addLocal(.{ .layout_idx = list_f64 });
    const cond_j = try store.addLocal(.{ .layout_idx = .bool });
    const idx_b = try store.addLocal(.{ .layout_idx = .u64 });
    const idx_c = try store.addLocal(.{ .layout_idx = .u64 });
    const vb = try store.addLocal(.{ .layout_idx = .f64 });
    const vc = try store.addLocal(.{ .layout_idx = .f64 });
    const prod = try store.addLocal(.{ .layout_idx = .f64 });
    const sum = try store.addLocal(.{ .layout_idx = .f64 });
    const c_next = try store.addLocal(.{ .layout_idx = list_f64 });
    const j_next = try store.addLocal(.{ .layout_idx = .u64 });

    const j_outer: JoinPointId = @fromBackingInt(1);
    const j_inner: JoinPointId = @fromBackingInt(2);

    // Inner loop body: idx_b = row_b + j; idx_c = row_c + j; c[idx_c] = c[idx_c] + a_ik * b[idx_b]
    const inner_back = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
    const set_c_in_b = try store.addCFStmt(.{ .set_local = .{ .target = p_c_inner, .value = c_next, .mode = .initialize_join_param, .next = inner_back } }, origin);
    const set_j_b = try store.addCFStmt(.{ .set_local = .{ .target = p_j, .value = j_next, .mode = .initialize_join_param, .next = set_c_in_b } }, origin);
    const step_j = try store.addLowLevelStmt(j_next, .num_int_add_proven_cannot_overflow, &.{ p_j, one_u64 }, set_j_b, origin);
    const st_c = try store.addLowLevelStmt(c_next, .list_set_in_place_unsafe, &.{ p_c_inner, idx_c, sum }, step_j, origin);
    const add_s = try store.addLowLevelStmt(sum, .num_float_add, &.{ vc, prod }, st_c, origin);
    const mul_s = try store.addLowLevelStmt(prod, .num_float_mul, &.{ a_ik, vb }, add_s, origin);
    const ld_c = try store.addLowLevelStmt(vc, .list_get_unsafe, &.{ p_c_inner, idx_c }, mul_s, origin);
    const ld_b = try store.addLowLevelStmt(vb, .list_get_unsafe, &.{ b_in, idx_b }, ld_c, origin);
    const add_ic = try store.addLowLevelStmt(idx_c, .num_int_add_proven_cannot_overflow, &.{ row_c, p_j }, ld_b, origin);
    const add_ib = try store.addLowLevelStmt(idx_b, .num_int_add_proven_cannot_overflow, &.{ row_b, p_j }, add_ic, origin);

    // Outer loop step after inner exit
    const outer_back = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
    const set_co_b = try store.addCFStmt(.{ .set_local = .{ .target = p_c_outer, .value = p_c_inner, .mode = .initialize_join_param, .next = outer_back } }, origin);
    const set_k_b = try store.addCFStmt(.{ .set_local = .{ .target = p_k, .value = k_next, .mode = .initialize_join_param, .next = set_co_b } }, origin);
    const step_k = try store.addLowLevelStmt(k_next, .num_int_add_proven_cannot_overflow, &.{ p_k, one_u64 }, set_k_b, origin);

    const inner_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond_j,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = add_ib }}),
        .default_branch = step_k,
    } }, origin);
    const inner_cond = try store.addLowLevelStmt(cond_j, .num_is_lt, &.{ p_j, n_in }, inner_sw, origin);
    const inner_enter = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
    const set_ci_0 = try store.addCFStmt(.{ .set_local = .{ .target = p_c_inner, .value = p_c_outer, .mode = .initialize_join_param, .next = inner_enter } }, origin);
    const set_j_0 = try store.addCFStmt(.{ .set_local = .{ .target = p_j, .value = zero_u64, .mode = .initialize_join_param, .next = set_ci_0 } }, origin);
    const inner_join = try store.addCFStmt(.{ .join = .{
        .id = j_inner,
        .params = try store.addLocalSpan(&.{ p_j, p_c_inner }),
        .body = inner_cond,
        .remainder = set_j_0,
    } }, origin);
    const mul_rc = try store.addLowLevelStmt(row_c, .num_int_mul_proven_cannot_overflow, &.{ i_in, n_in }, inner_join, origin);
    const mul_rb = try store.addLowLevelStmt(row_b, .num_int_mul_proven_cannot_overflow, &.{ p_k, n_in }, mul_rc, origin);

    const ret_ok = try store.addCFStmt(.{ .ret = .{ .value = p_c_outer } }, origin);
    const outer_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond_k,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = mul_rb }}),
        .default_branch = ret_ok,
    } }, origin);
    const outer_cond = try store.addLowLevelStmt(cond_k, .num_is_lt, &.{ p_k, n_in }, outer_sw, origin);
    const outer_enter = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
    const set_co_0 = try store.addCFStmt(.{ .set_local = .{ .target = p_c_outer, .value = c_in, .mode = .initialize_join_param, .next = outer_enter } }, origin);
    const set_k_0 = try store.addCFStmt(.{ .set_local = .{ .target = p_k, .value = zero_u64, .mode = .initialize_join_param, .next = set_co_0 } }, origin);
    const outer_join = try store.addCFStmt(.{ .join = .{
        .id = j_outer,
        .params = try store.addLocalSpan(&.{ p_k, p_c_outer }),
        .body = outer_cond,
        .remainder = set_k_0,
    } }, origin);

    const ret_bail = try store.addCFStmt(.{ .ret = .{ .value = c_in } }, origin);
    const sw_c = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = ok_c,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = outer_join }}),
        .default_branch = ret_bail,
    } }, origin);
    const sw_b = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = ok_b,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = sw_c }}),
        .default_branch = ret_bail,
    } }, origin);
    const sw_i = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = ok_i,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = sw_b }}),
        .default_branch = ret_bail,
    } }, origin);
    var entry = try store.addLowLevelStmt(ok_c, .num_is_lte, &.{ nn, len_c }, sw_i, origin);
    entry = try store.addLowLevelStmt(ok_b, .num_is_lte, &.{ nn, len_b }, entry, origin);
    entry = try store.addLowLevelStmt(ok_i, .num_is_lt, &.{ i_in, n_in }, entry, origin);
    entry = try store.addLowLevelStmt(len_c, .list_len, &.{c_in}, entry, origin);
    entry = try store.addLowLevelStmt(len_b, .list_len, &.{b_in}, entry, origin);
    entry = try store.addLowLevelStmt(nn, .num_int_mul_proven_cannot_overflow, &.{ n_in, n_in }, entry, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one_u64, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = entry } }, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero_u64, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = entry } }, origin);
    const proc_id = try addTestProc(store, &.{ b_in, c_in, a_ik, n_in, i_in }, list_f64, entry);

    var plan = try analyzeProc(allocator, store, &env.layouts, proc_id);
    defer plan.deinit(allocator);
    try testing.expectEqual(@as(usize, 1), plan.candidates.len);
    const cand = plan.candidates[0];
    try testing.expectEqual(LoopKind.float_elemwise_map, cand.loop_kind);
    try testing.expect(cand.can_rewrite_now);
    try testing.expectEqual(@as(usize, 2), cand.loads.len);
    try testing.expectEqual(@as(?LocalId, row_b), cand.loads[0].base_local);
    try testing.expectEqual(@as(?LocalId, row_c), cand.loads[1].base_local);
    try testing.expectEqual(@as(usize, 1), cand.stores.len);
    try testing.expectEqual(@as(?LocalId, row_c), cand.stores[0].base_local);
    try testing.expect(cand.stores[0].same_index_inplace);
    try verifyPlan(allocator, store, &env.layouts, &plan);

    // Mutation: corrupting `base_local` on a load must be rejected by independent certifier.
    plan.candidates[0].loads[0].base_local = row_c;
    try testing.expectError(error.PlanMetadataMismatch, verifyPlan(allocator, store, &env.layouts, &plan));
    plan.candidates[0].loads[0].base_local = row_b;

    // Rewrite and verify `simd_load_16_unchecked`, `simd_fmul`, `simd_fadd`, `simd_store_16_in_place_unchecked`.
    const rewritten = try rewritePlan(allocator, store, &plan);
    try testing.expectEqual(@as(usize, 1), rewritten);
    var saw_load = false;
    var saw_fmul = false;
    var saw_fadd = false;
    var saw_store = false;
    for (0..store.cfStmtCount()) |idx| {
        const st = store.getCFStmt(@fromBackingInt(@as(u32, @intCast(idx))));
        if (st == .assign_low_level) {
            if (st.assign_low_level.op == .simd_load_16_unchecked) saw_load = true;
            if (st.assign_low_level.op == .simd_fmul) saw_fmul = true;
            if (st.assign_low_level.op == .simd_fadd) saw_fadd = true;
            if (st.assign_low_level.op == .simd_store_16_in_place_unchecked) saw_store = true;
        }
    }
    try testing.expect(saw_load);
    try testing.expect(saw_fmul);
    try testing.expect(saw_fadd);
    try testing.expect(saw_store);
}

test "Stage 2B.1c: mismatched self-aliasing affine bases reject both planner and certifier" {
    const allocator = testing.allocator;
    var env = try initTestEnv(allocator);
    defer env.store.deinit();
    defer env.layouts.deinit();
    const store = &env.store;
    const list_f64 = try makeListLayout(&env.layouts, .f64);
    const origin: StmtOrigin = .test_fixture;

    // `c[row_c + j] = c[row_b + j] + 1.0` where `row_b != row_c` reads and writes
    // the SAME list `c` at potentially overlapping shifted bases; vectorization MUST
    // reject because loading 2 lanes ahead could read elements updated in the prior lane.
    const c_in = try store.addLocal(.{ .layout_idx = list_f64 });
    const n_in = try store.addLocal(.{ .layout_idx = .u64 });
    const row_b = try store.addLocal(.{ .layout_idx = .u64 });
    const row_c = try store.addLocal(.{ .layout_idx = .u64 });
    const end_b = try store.addLocal(.{ .layout_idx = .u64 });
    const end_c = try store.addLocal(.{ .layout_idx = .u64 });
    const len_c = try store.addLocal(.{ .layout_idx = .u64 });
    const ok_b = try store.addLocal(.{ .layout_idx = .bool });
    const ok_c = try store.addLocal(.{ .layout_idx = .bool });
    const zero_u64 = try store.addLocal(.{ .layout_idx = .u64 });
    const one_u64 = try store.addLocal(.{ .layout_idx = .u64 });
    const one_f64 = try store.addLocal(.{ .layout_idx = .f64 });

    const p_j = try store.addLocal(.{ .layout_idx = .u64 });
    const p_c = try store.addLocal(.{ .layout_idx = list_f64 });
    const cond_j = try store.addLocal(.{ .layout_idx = .bool });
    const idx_b = try store.addLocal(.{ .layout_idx = .u64 });
    const idx_c = try store.addLocal(.{ .layout_idx = .u64 });
    const val = try store.addLocal(.{ .layout_idx = .f64 });
    const sum = try store.addLocal(.{ .layout_idx = .f64 });
    const c_next = try store.addLocal(.{ .layout_idx = list_f64 });
    const j_next = try store.addLocal(.{ .layout_idx = .u64 });

    const j_loop: JoinPointId = @fromBackingInt(1);
    const back = try store.addCFStmt(.{ .jump = .{ .target = j_loop } }, origin);
    const set_c_b = try store.addCFStmt(.{ .set_local = .{ .target = p_c, .value = c_next, .mode = .initialize_join_param, .next = back } }, origin);
    const set_j_b = try store.addCFStmt(.{ .set_local = .{ .target = p_j, .value = j_next, .mode = .initialize_join_param, .next = set_c_b } }, origin);
    const step_j = try store.addLowLevelStmt(j_next, .num_int_add_proven_cannot_overflow, &.{ p_j, one_u64 }, set_j_b, origin);
    const st_c = try store.addLowLevelStmt(c_next, .list_set_in_place_unsafe, &.{ p_c, idx_c, sum }, step_j, origin);
    const add_s = try store.addLowLevelStmt(sum, .num_float_add, &.{ val, one_f64 }, st_c, origin);
    const ld_c = try store.addLowLevelStmt(val, .list_get_unsafe, &.{ p_c, idx_b }, add_s, origin);
    const add_ic = try store.addLowLevelStmt(idx_c, .num_int_add_proven_cannot_overflow, &.{ row_c, p_j }, ld_c, origin);
    const add_ib = try store.addLowLevelStmt(idx_b, .num_int_add_proven_cannot_overflow, &.{ row_b, p_j }, add_ic, origin);

    const ret_ok = try store.addCFStmt(.{ .ret = .{ .value = p_c } }, origin);
    const loop_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond_j,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = add_ib }}),
        .default_branch = ret_ok,
    } }, origin);
    const loop_cond = try store.addLowLevelStmt(cond_j, .num_is_lt, &.{ p_j, n_in }, loop_sw, origin);
    const loop_enter = try store.addCFStmt(.{ .jump = .{ .target = j_loop } }, origin);
    const set_c_0 = try store.addCFStmt(.{ .set_local = .{ .target = p_c, .value = c_in, .mode = .initialize_join_param, .next = loop_enter } }, origin);
    const set_j_0 = try store.addCFStmt(.{ .set_local = .{ .target = p_j, .value = zero_u64, .mode = .initialize_join_param, .next = set_c_0 } }, origin);
    const loop_join = try store.addCFStmt(.{ .join = .{
        .id = j_loop,
        .params = try store.addLocalSpan(&.{ p_j, p_c }),
        .body = loop_cond,
        .remainder = set_j_0,
    } }, origin);

    const ret_bail = try store.addCFStmt(.{ .ret = .{ .value = c_in } }, origin);
    const sw_c = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = ok_c,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = loop_join }}),
        .default_branch = ret_bail,
    } }, origin);
    const sw_b = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = ok_b,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = sw_c }}),
        .default_branch = ret_bail,
    } }, origin);
    var entry = try store.addLowLevelStmt(ok_c, .num_is_lte, &.{ end_c, len_c }, sw_b, origin);
    entry = try store.addLowLevelStmt(ok_b, .num_is_lte, &.{ end_b, len_c }, entry, origin);
    entry = try store.addLowLevelStmt(end_c, .num_int_add_proven_cannot_overflow, &.{ row_c, n_in }, entry, origin);
    entry = try store.addLowLevelStmt(end_b, .num_int_add_proven_cannot_overflow, &.{ row_b, n_in }, entry, origin);
    entry = try store.addLowLevelStmt(len_c, .list_len, &.{c_in}, entry, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one_f64, .value = .{ .f64_literal = 1.0 }, .next = entry } }, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one_u64, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = entry } }, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero_u64, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = entry } }, origin);
    const proc_id = try addTestProc(store, &.{ c_in, n_in, row_b, row_c }, list_f64, entry);

    // Planner must reject the mismatched self-aliasing bases (`row_b != row_c`).
    var bad_plan = try analyzeProc(allocator, store, &env.layouts, proc_id);
    defer bad_plan.deinit(allocator);
    try testing.expectEqual(@as(usize, 0), bad_plan.candidates.len);

    // When `ld_c` uses the SAME base `idx_c`, Rule 1 (`end_c = row_c + n_in <= len_c`)
    // allows both planner and certifier to accept!
    var fixed_ld = store.getCFStmt(ld_c);
    fixed_ld.assign_low_level.args = try store.addLocalSpan(&.{ p_c, idx_c });
    try store.replaceCFStmt(ld_c, fixed_ld, origin);

    var good_plan = try analyzeProc(allocator, store, &env.layouts, proc_id);
    defer good_plan.deinit(allocator);
    try testing.expectEqual(@as(usize, 1), good_plan.candidates.len);
    try testing.expect(good_plan.candidates[0].can_rewrite_now);
    try verifyPlan(allocator, store, &env.layouts, &good_plan);
}

test "Stage 2B.1c: self-referential row = row + n and total = total * n are rejected" {
    const allocator = testing.allocator;

    // 1) Rule 1 counterexample: `row = 0; row = row + n; if row <= len(xs) { for j < n: xs[row + j] }`
    //    `row` is 10 after the self-referential add, so `row + j` accesses 10..19 on a len-10 list!
    {
        var env = try initTestEnv(allocator);
        defer env.store.deinit();
        defer env.layouts.deinit();
        const store = &env.store;
        const list_f64 = try makeListLayout(&env.layouts, .f64);
        const origin: StmtOrigin = .test_fixture;

        const xs = try store.addLocal(.{ .layout_idx = list_f64 });
        const n = try store.addLocal(.{ .layout_idx = .u64 });
        const row = try store.addLocal(.{ .layout_idx = .u64 });
        const len_xs = try store.addLocal(.{ .layout_idx = .u64 });
        const ok = try store.addLocal(.{ .layout_idx = .bool });
        const zero_u64 = try store.addLocal(.{ .layout_idx = .u64 });
        const one_u64 = try store.addLocal(.{ .layout_idx = .u64 });
        const one_f64 = try store.addLocal(.{ .layout_idx = .f64 });
        const p_j = try store.addLocal(.{ .layout_idx = .u64 });
        const p_xs = try store.addLocal(.{ .layout_idx = list_f64 });
        const cond_j = try store.addLocal(.{ .layout_idx = .bool });
        const idx = try store.addLocal(.{ .layout_idx = .u64 });
        const val = try store.addLocal(.{ .layout_idx = .f64 });
        const sum = try store.addLocal(.{ .layout_idx = .f64 });
        const xs_next = try store.addLocal(.{ .layout_idx = list_f64 });
        const j_next = try store.addLocal(.{ .layout_idx = .u64 });

        const j_loop: JoinPointId = @fromBackingInt(1);
        const back = try store.addCFStmt(.{ .jump = .{ .target = j_loop } }, origin);
        const set_xs_b = try store.addCFStmt(.{ .set_local = .{ .target = p_xs, .value = xs_next, .mode = .initialize_join_param, .next = back } }, origin);
        const set_j_b = try store.addCFStmt(.{ .set_local = .{ .target = p_j, .value = j_next, .mode = .initialize_join_param, .next = set_xs_b } }, origin);
        const step_j = try store.addLowLevelStmt(j_next, .num_int_add_proven_cannot_overflow, &.{ p_j, one_u64 }, set_j_b, origin);
        const st_xs = try store.addLowLevelStmt(xs_next, .list_set_in_place_unsafe, &.{ p_xs, idx, sum }, step_j, origin);
        const add_s = try store.addLowLevelStmt(sum, .num_float_add, &.{ val, one_f64 }, st_xs, origin);
        const ld_xs = try store.addLowLevelStmt(val, .list_get_unsafe, &.{ p_xs, idx }, add_s, origin);
        const add_idx = try store.addLowLevelStmt(idx, .num_int_add_proven_cannot_overflow, &.{ row, p_j }, ld_xs, origin);
        const ret_ok = try store.addCFStmt(.{ .ret = .{ .value = p_xs } }, origin);
        const loop_sw = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond_j,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = add_idx }}),
            .default_branch = ret_ok,
        } }, origin);
        const loop_cond = try store.addLowLevelStmt(cond_j, .num_is_lt, &.{ p_j, n }, loop_sw, origin);
        const loop_enter = try store.addCFStmt(.{ .jump = .{ .target = j_loop } }, origin);
        const set_xs_0 = try store.addCFStmt(.{ .set_local = .{ .target = p_xs, .value = xs, .mode = .initialize_join_param, .next = loop_enter } }, origin);
        const set_j_0 = try store.addCFStmt(.{ .set_local = .{ .target = p_j, .value = zero_u64, .mode = .initialize_join_param, .next = set_xs_0 } }, origin);
        const loop_join = try store.addCFStmt(.{ .join = .{
            .id = j_loop,
            .params = try store.addLocalSpan(&.{ p_j, p_xs }),
            .body = loop_cond,
            .remainder = set_j_0,
        } }, origin);

        const ret_bail = try store.addCFStmt(.{ .ret = .{ .value = xs } }, origin);
        const sw_ok = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = ok,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = loop_join }}),
            .default_branch = ret_bail,
        } }, origin);
        var entry = try store.addLowLevelStmt(ok, .num_is_lte, &.{ row, len_xs }, sw_ok, origin);
        entry = try store.addLowLevelStmt(len_xs, .list_len, &.{xs}, entry, origin);
        entry = try store.addLowLevelStmt(row, .num_int_add_proven_cannot_overflow, &.{ row, n }, entry, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = row, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = entry } }, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one_f64, .value = .{ .f64_literal = 1.0 }, .next = entry } }, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one_u64, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = entry } }, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero_u64, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = entry } }, origin);
        const proc_id = try addTestProc(store, &.{ xs, n }, list_f64, entry);

        var plan = try analyzeProc(allocator, store, &env.layouts, proc_id);
        defer plan.deinit(allocator);
        try testing.expectEqual(@as(usize, 0), plan.candidates.len);
    }

    // 2) Rule 2 counterexample: `total = 1; total = total * n; if total <= len(xs) && outer_iv < total { base = outer_iv * n; for j < n: xs[base + j] }`
    {
        var env = try initTestEnv(allocator);
        defer env.store.deinit();
        defer env.layouts.deinit();
        const store = &env.store;
        const list_f64 = try makeListLayout(&env.layouts, .f64);
        const origin: StmtOrigin = .test_fixture;

        const xs = try store.addLocal(.{ .layout_idx = list_f64 });
        const n = try store.addLocal(.{ .layout_idx = .u64 });
        const outer_iv = try store.addLocal(.{ .layout_idx = .u64 });
        const total = try store.addLocal(.{ .layout_idx = .u64 });
        const row_base = try store.addLocal(.{ .layout_idx = .u64 });
        const len_xs = try store.addLocal(.{ .layout_idx = .u64 });
        const ok1 = try store.addLocal(.{ .layout_idx = .bool });
        const ok2 = try store.addLocal(.{ .layout_idx = .bool });
        const zero_u64 = try store.addLocal(.{ .layout_idx = .u64 });
        const one_u64 = try store.addLocal(.{ .layout_idx = .u64 });
        const one_f64 = try store.addLocal(.{ .layout_idx = .f64 });
        const p_j = try store.addLocal(.{ .layout_idx = .u64 });
        const p_xs = try store.addLocal(.{ .layout_idx = list_f64 });
        const cond_j = try store.addLocal(.{ .layout_idx = .bool });
        const idx = try store.addLocal(.{ .layout_idx = .u64 });
        const val = try store.addLocal(.{ .layout_idx = .f64 });
        const sum = try store.addLocal(.{ .layout_idx = .f64 });
        const xs_next = try store.addLocal(.{ .layout_idx = list_f64 });
        const j_next = try store.addLocal(.{ .layout_idx = .u64 });

        const j_loop: JoinPointId = @fromBackingInt(1);
        const back = try store.addCFStmt(.{ .jump = .{ .target = j_loop } }, origin);
        const set_xs_b = try store.addCFStmt(.{ .set_local = .{ .target = p_xs, .value = xs_next, .mode = .initialize_join_param, .next = back } }, origin);
        const set_j_b = try store.addCFStmt(.{ .set_local = .{ .target = p_j, .value = j_next, .mode = .initialize_join_param, .next = set_xs_b } }, origin);
        const step_j = try store.addLowLevelStmt(j_next, .num_int_add_proven_cannot_overflow, &.{ p_j, one_u64 }, set_j_b, origin);
        const st_xs = try store.addLowLevelStmt(xs_next, .list_set_in_place_unsafe, &.{ p_xs, idx, sum }, step_j, origin);
        const add_s = try store.addLowLevelStmt(sum, .num_float_add, &.{ val, one_f64 }, st_xs, origin);
        const ld_xs = try store.addLowLevelStmt(val, .list_get_unsafe, &.{ p_xs, idx }, add_s, origin);
        const add_idx = try store.addLowLevelStmt(idx, .num_int_add_proven_cannot_overflow, &.{ row_base, p_j }, ld_xs, origin);
        const ret_ok = try store.addCFStmt(.{ .ret = .{ .value = p_xs } }, origin);
        const loop_sw = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond_j,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = add_idx }}),
            .default_branch = ret_ok,
        } }, origin);
        const loop_cond = try store.addLowLevelStmt(cond_j, .num_is_lt, &.{ p_j, n }, loop_sw, origin);
        const loop_enter = try store.addCFStmt(.{ .jump = .{ .target = j_loop } }, origin);
        const set_xs_0 = try store.addCFStmt(.{ .set_local = .{ .target = p_xs, .value = xs, .mode = .initialize_join_param, .next = loop_enter } }, origin);
        const set_j_0 = try store.addCFStmt(.{ .set_local = .{ .target = p_j, .value = zero_u64, .mode = .initialize_join_param, .next = set_xs_0 } }, origin);
        const loop_join = try store.addCFStmt(.{ .join = .{
            .id = j_loop,
            .params = try store.addLocalSpan(&.{ p_j, p_xs }),
            .body = loop_cond,
            .remainder = set_j_0,
        } }, origin);

        const ret_bail = try store.addCFStmt(.{ .ret = .{ .value = xs } }, origin);
        const mul_base = try store.addLowLevelStmt(row_base, .num_int_mul_proven_cannot_overflow, &.{ outer_iv, n }, loop_join, origin);
        const sw_ok2 = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = ok2,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = mul_base }}),
            .default_branch = ret_bail,
        } }, origin);
        const sw_ok1 = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = ok1,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = sw_ok2 }}),
            .default_branch = ret_bail,
        } }, origin);
        var entry = try store.addLowLevelStmt(ok2, .num_is_lt, &.{ outer_iv, total }, sw_ok1, origin);
        entry = try store.addLowLevelStmt(ok1, .num_is_lte, &.{ total, len_xs }, entry, origin);
        entry = try store.addLowLevelStmt(len_xs, .list_len, &.{xs}, entry, origin);
        entry = try store.addLowLevelStmt(total, .num_int_mul_proven_cannot_overflow, &.{ total, n }, entry, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = total, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = entry } }, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one_f64, .value = .{ .f64_literal = 1.0 }, .next = entry } }, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one_u64, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = entry } }, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero_u64, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = entry } }, origin);
        const proc_id = try addTestProc(store, &.{ xs, n, outer_iv }, list_f64, entry);

        var plan = try analyzeProc(allocator, store, &env.layouts, proc_id);
        defer plan.deinit(allocator);
        try testing.expectEqual(@as(usize, 0), plan.candidates.len);
    }
}
