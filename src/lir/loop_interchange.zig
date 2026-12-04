//! Exact 2-3 level perfect-nest loop interchange planner, independent
//! structural certifier, and ARC-clean LIR rewriter (Stage 3.1).
//!
//! Architecture:
//! - Zero heuristics, zero fallbacks, zero workarounds.
//! - Recognizes exact 2-level perfect counted loop nests `(iv_o, iv_i)` (including
//!   the inner `(j, k)` pair of a 3-level `(i, j, k)` matrix multiply or stencil)
//!   with strictly rectangular `.u64` bounds (`start_o < limit_o`, `start_i < limit_i`),
//!   pure non-trapping outer prefix + inner body, and exact affine 2D memory indices.
//! - Proves bit-exact interchange equivalence for three mathematically verified classes:
//!   1. `distinct_cell_map`: Injective 2D affine writes (`o * S + i` with `limit_i == S`
//!      or `i * S + o` with `limit_o == S`), non-aliasing or same-index in-place,
//!      sound for all integer and strict IEEE-754 `f32`/`f64` element types.
//!   2. `outer_slice_accumulate`: Per-outer-slice accumulation (`dst[base + iv_o] =
//!      f(dst[base + iv_o], ...)`) such as `C[row_c + j] += A[row_a + k] * B[k*N + j]`.
//!      Preserves the exact `iv_i` operation sequence on every output slot, guaranteeing
//!      bit-exact IEEE-754 `f32`/`f64` equivalence with zero floating-point reassociation.
//!   3. `int_2d_reduction`: Associative and commutative wrapping/bitwise integer
//!      reductions (`add_wrap`, `bit_xor`, `bit_or`, `bit_and`). Strictly rejects
//!      floating-point reductions, subtraction reductions, and checked-overflow ops.
//! - Uses an explicit deterministic spatial-locality score (`swapped_score > orig_score`)
//!   computed directly from parsed affine stride coefficients.
//! - Pairs `analyzeProc` with a genuinely independent structural certifier (`verifyPlan`)
//!   that re-derives every field of `InterchangeCandidate` directly from `LirStore`
//!   and `layout.Store` using an independent bitset dominator fixpoint.
//! - Rewrites LIR as a strict single-parent CFG tree with linear ARC ownership and
//!   sorted, unique `proc.frame_locals`.

const std = @import("std");
const builtin = @import("builtin");
const Allocator = std.mem.Allocator;
const base = @import("base");
const collections = @import("collections");
const layout_mod = @import("layout");
const core = @import("lir_core");
const BodyClone = @import("body_clone.zig");
const LoopVectorize = @import("loop_vectorize.zig");

const LIR = core.LIR;
const LirStore = core.LirStore;
const LowLevel = base.LowLevel;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;
const JoinPointId = LIR.JoinPointId;
const LirProcSpecId = LIR.LirProcSpecId;
const StmtOrigin = LIR.StmtOrigin;
const GuardedList = collections.GuardedList;

const ElemKind = LoopVectorize.ElemKind;
const ReductionOp = LoopVectorize.ReductionOp;

/// Coefficient of one induction variable in an exact affine 2D index expression.
pub const Coef = union(enum) {
    zero,
    one,
    stride: LocalId,

    /// Structural equality check between two affine coefficients.
    pub fn eql(a: Coef, b: Coef) bool {
        return switch (a) {
            .zero => b == .zero,
            .one => b == .one,
            .stride => |sa| b == .stride and @backingInt(sa) == @backingInt(b.stride),
        };
    }
};

/// Exact affine 2D index expression `base + coef_o * iv_o + coef_i * iv_i`.
pub const AffineIndex = struct {
    base: ?LocalId,
    coef_o: Coef,
    coef_i: Coef,
    /// True iff every arithmetic step forming this index used `.num_int_*_proven_cannot_overflow`,
    /// discharging the 64-bit non-wrapping hypothesis of Z3 theorem `I1`.
    proven_no_wrap: bool = true,

    /// Structural equality check between two affine indices.
    pub fn eql(a: AffineIndex, b: AffineIndex) bool {
        const base_eq = if (a.base == null and b.base == null)
            true
        else if (a.base != null and b.base != null)
            @backingInt(a.base.?) == @backingInt(b.base.?)
        else
            false;
        return base_eq and a.coef_o.eql(b.coef_o) and a.coef_i.eql(b.coef_i) and a.proven_no_wrap == b.proven_no_wrap;
    }
};

/// Verified semantic class justifying bit-exact interchange.
pub const InterchangeKind = enum(u8) {
    /// Distinct-cell injective 2D map or matrix transpose (exact for ints & IEEE-754 floats).
    distinct_cell_map,
    /// Per-outer-slice accumulation `dst[base + iv_o] = f(dst[base + iv_o], ...)`
    /// (preserves exact `iv_i` order per output slot; exact for ints & IEEE-754 floats).
    outer_slice_accumulate,
    /// Associative + commutative wrapping/bitwise 2D integer reduction.
    int_2d_reduction,
};

/// One load inside the inner loop body with its exact parsed affine index.
pub const LoadAccess = struct {
    stmt: CFStmtId,
    target: LocalId,
    list_local: LocalId,
    index_local: LocalId,
    addr: AffineIndex,
};

/// One carried destination list store across the 2-level nest.
pub const StoreAccess = struct {
    outer_param_index: u32,
    inner_param_index: u32,
    outer_param_local: LocalId,
    inner_param_local: LocalId,
    store_stmt: CFStmtId,
    index_local: LocalId,
    value_local: LocalId,
    result_local: LocalId,
    addr: AffineIndex,
    is_outer_slice_accum: bool,
    same_index_inplace: bool,
};

/// One carried associative+commutative integer reduction across the 2-level nest.
pub const ReductionCarry = struct {
    outer_param_index: u32,
    inner_param_index: u32,
    outer_param_local: LocalId,
    inner_param_local: LocalId,
    op: ReductionOp,
    elem_kind: ElemKind,
    update_stmt: CFStmtId,
    rhs_local: LocalId,
    result_local: LocalId,
};

/// Certified exact 2-level perfect-nest loop interchange candidate.
pub const InterchangeCandidate = struct {
    proc: LirProcSpecId,

    outer_join_stmt: CFStmtId,
    outer_join_id: JoinPointId,
    outer_cond_stmt: CFStmtId,
    outer_switch: CFStmtId,
    outer_true_is_branch: bool,
    outer_iv_param_index: u32,
    outer_iv_local: LocalId,
    outer_limit_local: LocalId,
    outer_start_local: LocalId,
    outer_step_stmt: CFStmtId,
    outer_step_result_local: LocalId,
    outer_entry_jump: CFStmtId,
    outer_backedge_jump: CFStmtId,
    outer_exit_head: CFStmtId,

    inner_join_stmt: CFStmtId,
    inner_join_id: JoinPointId,
    inner_cond_stmt: CFStmtId,
    inner_switch: CFStmtId,
    inner_true_is_branch: bool,
    inner_iv_param_index: u32,
    inner_iv_local: LocalId,
    inner_limit_local: LocalId,
    inner_start_local: LocalId,
    inner_step_stmt: CFStmtId,
    inner_step_result_local: LocalId,
    inner_body_head: CFStmtId,
    inner_exit_head: CFStmtId,
    inner_entry_jump: CFStmtId,
    inner_backedge_jump: CFStmtId,

    kind: InterchangeKind,
    orig_locality_score: u32,
    swapped_locality_score: u32,

    outer_prefix_stmts: []CFStmtId,
    inner_body_stmts: []CFStmtId,
    loads: []LoadAccess,
    stores: []StoreAccess,
    reductions: []ReductionCarry,
    outer_param_inits: []LocalId,
    inner_param_inits: []LocalId,

    /// Free all owned slices on this candidate.
    pub fn deinit(self: *InterchangeCandidate, allocator: Allocator) void {
        allocator.free(self.outer_prefix_stmts);
        allocator.free(self.inner_body_stmts);
        allocator.free(self.loads);
        allocator.free(self.stores);
        allocator.free(self.reductions);
        allocator.free(self.outer_param_inits);
        allocator.free(self.inner_param_inits);
    }
};

/// Complete interchange plan for a procedure or program.
pub const Plan = struct {
    candidates: []InterchangeCandidate,

    /// Release all memory owned by this plan.
    pub fn deinit(self: *Plan, allocator: Allocator) void {
        for (self.candidates) |*c| c.deinit(allocator);
        allocator.free(self.candidates);
    }
};

/// Explicit verification errors raised by the independent structural certifier `verifyPlan`.
pub const VerifyError = error{
    DuplicateOrOverlappingCandidate,
    InvalidProcBody,
    InvalidJoinStmt,
    InvalidIvParam,
    InvalidConditionStmt,
    InvalidHeaderSwitch,
    NonSingleEntryOrBackedge,
    InvalidInductionStep,
    NotPerfectNest,
    NonRectangularBounds,
    InvalidBodyStatement,
    NonAffineOrNonInjectiveAccess,
    AliasingOrHazardViolation,
    InvalidReductionOp,
    FloatReductionForbidden,
    LiveOutLoopLocal,
    UnprofitableInterchange,
    PlanMetadataMismatch,
};

const none_idx: u32 = std.math.maxInt(u32);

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

    /// Sound linear pre-filter: a profitable 2-level interchangeable nest requires at least
    /// two `.join` statements with `params.len >= 2` AND at least one `.list_get_unsafe`
    /// or `.list_set_in_place_unsafe` statement reachable from `root`. Early-exits as soon
    /// as both witnesses are observed.
    fn procMayContainPerfectNest(self: *ScanScratch, allocator: Allocator, store: *const LirStore, root: CFStmtId) Allocator.Error!bool {
        const g = self.nextGen();
        self.worklist.clearRetainingCapacity();
        try self.worklist.append(allocator, root);
        var param2_joins: u32 = 0;
        var has_list_access = false;
        while (self.worklist.pop()) |sid| {
            const raw = @backingInt(sid);
            std.debug.assert(raw < self.stamp.len);
            if (self.stamp[raw] == g) continue;
            self.stamp[raw] = g;
            const stmt = store.getCFStmt(sid);
            switch (stmt) {
                .join => |j| {
                    if (j.params.len >= 2) {
                        param2_joins +|= 1;
                        if (param2_joins >= 2 and has_list_access) return true;
                    }
                    try self.worklist.append(allocator, j.body);
                },
                .assign_low_level => |ll| {
                    if (ll.op == .list_get_unsafe or ll.op == .list_set_in_place_unsafe) {
                        has_list_access = true;
                        if (param2_joins >= 2) return true;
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

fn shapesAdmitPerfectNest(shapes: LIR.ProcShapes) bool {
    return shapes.join_param and shapes.switch_stmt;
}

/// Analyze all procedures in `store` and return a certified interchange `Plan`.
pub fn analyzeProgram(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
) Allocator.Error!Plan {
    var all: std.ArrayList(InterchangeCandidate) = .empty;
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
        if (!procEligible(spec)) continue;
        const root = spec.body.get() orelse continue;
        if (!shapesAdmitPerfectNest(spec.shapes.merged(store.shapes))) {
            if (builtin.mode == .debug) {
                var excluded = try analyzeProcBody(allocator, store, layouts, proc_id, root, &scratch);
                defer excluded.deinit(allocator);
                if (excluded.candidates.len != 0) {
                    base.invariant("LoopInterchange planned {d} nest(s) in procedure {d} whose shapes exclude a perfect nest", .{ excluded.candidates.len, @backingInt(proc_id) });
                }
            }
            continue;
        }
        if (!try scratch.procMayContainPerfectNest(allocator, store, root)) {
            if (builtin.mode == .debug) {
                var excluded = try analyzeProcBody(allocator, store, layouts, proc_id, root, &scratch);
                defer excluded.deinit(allocator);
                if (excluded.candidates.len != 0) {
                    base.invariant("LoopInterchange pre-scan skipped procedure {d} with {d} interchangeable nest(s)", .{ @backingInt(proc_id), excluded.candidates.len });
                }
            }
            continue;
        }
        const proc_plan = try analyzeProcBody(allocator, store, layouts, proc_id, root, &scratch);
        defer allocator.free(proc_plan.candidates);
        for (proc_plan.candidates) |cand| {
            try all.append(allocator, cand);
        }
    }

    return .{ .candidates = try all.toOwnedSlice(allocator) };
}

/// Analyze one procedure in `store` for profitable, bit-exact 2-level perfect-nest
/// loop interchanges (including inner `(j, k)` pairs inside 3-level `(i, j, k)` nests).
pub fn analyzeProc(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    proc_id: LirProcSpecId,
) Allocator.Error!Plan {
    const spec = store.getProcSpec(proc_id);
    if (!procEligible(spec)) {
        return .{ .candidates = try allocator.alloc(InterchangeCandidate, 0) };
    }
    const root = spec.body.get() orelse return .{ .candidates = try allocator.alloc(InterchangeCandidate, 0) };
    if (!shapesAdmitPerfectNest(spec.shapes.merged(store.shapes))) {
        if (builtin.mode == .debug) {
            var excluded = try analyzeProcBody(allocator, store, layouts, proc_id, root, null);
            defer excluded.deinit(allocator);
            if (excluded.candidates.len != 0) {
                base.invariant("LoopInterchange planned {d} nest(s) in procedure {d} whose shapes exclude a perfect nest", .{ excluded.candidates.len, @backingInt(proc_id) });
            }
        }
        return .{ .candidates = try allocator.alloc(InterchangeCandidate, 0) };
    }
    return analyzeProcBody(allocator, store, layouts, proc_id, root, null);
}

fn analyzeProcBody(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    proc_id: LirProcSpecId,
    root: CFStmtId,
    maybe_scratch: ?*ScanScratch,
) Allocator.Error!Plan {
    var joins: std.ArrayList(CFStmtId) = .empty;
    defer joins.deinit(allocator);
    var join_body_map = std.AutoHashMap(u32, CFStmtId).init(allocator);
    defer join_body_map.deinit();
    var jump_counts = std.AutoHashMap(u32, u32).init(allocator);
    defer jump_counts.deinit();

    var local_visited = std.AutoHashMap(u32, void).init(allocator);
    defer local_visited.deinit();
    var local_wl: std.ArrayList(CFStmtId) = .empty;
    defer local_wl.deinit(allocator);

    const wl: *std.ArrayList(CFStmtId) = if (maybe_scratch) |sc| &sc.worklist else &local_wl;
    wl.clearRetainingCapacity();
    const gen: u32 = if (maybe_scratch) |sc| sc.nextGen() else 0;

    try wl.append(allocator, root);
    while (wl.pop()) |sid| {
        const raw = @backingInt(sid);
        if (maybe_scratch) |sc| {
            std.debug.assert(raw < sc.stamp.len);
            if (sc.stamp[raw] == gen) continue;
            sc.stamp[raw] = gen;
        } else {
            if ((try local_visited.getOrPut(raw)).found_existing) continue;
        }
        const stmt = store.getCFStmt(sid);
        if (stmt == .join) {
            try joins.append(allocator, sid);
            try join_body_map.put(@backingInt(stmt.join.id), stmt.join.body);
            try wl.append(allocator, stmt.join.body);
        } else if (stmt == .jump) {
            const gop = try jump_counts.getOrPut(@backingInt(stmt.jump.target));
            if (gop.found_existing) {
                gop.value_ptr.* += 1;
            } else {
                gop.value_ptr.* = 1;
            }
        }
        const Ctx = struct {
            alloc: Allocator,
            wl_ptr: *std.ArrayList(CFStmtId),
            fn visit(ctx: @This(), succ: CFStmtId) Allocator.Error!void {
                try ctx.wl_ptr.append(ctx.alloc, succ);
            }
        };
        try BodyClone.forEachFlowSuccessor(store, stmt, Ctx{ .alloc = allocator, .wl_ptr = wl }, Ctx.visit);
    }

    if (joins.items.len < 2) {
        return .{ .candidates = try allocator.alloc(InterchangeCandidate, 0) };
    }

    var plan_proc = InterchangePlanProc.init(allocator, store, root, &join_body_map);
    defer plan_proc.deinit();

    var candidates: std.ArrayList(InterchangeCandidate) = .empty;
    errdefer {
        for (candidates.items) |*c| c.deinit(allocator);
        candidates.deinit(allocator);
    }
    var claimed_joins = std.AutoHashMap(u32, void).init(allocator);
    defer claimed_joins.deinit();

    // Scan from innermost candidate pairs outward so a 3-level `(i, j, k)` nest
    // claims `(j, k)` cleanly without overlapping `(i, j)`.
    var ji: usize = joins.items.len;
    while (ji > 0) {
        ji -= 1;
        const outer_join_stmt = joins.items[ji];
        if (claimed_joins.contains(@backingInt(outer_join_stmt))) continue;
        if (try recognizePerfectNest(
            allocator,
            store,
            layouts,
            proc_id,
            &plan_proc,
            outer_join_stmt,
            &jump_counts,
            &join_body_map,
        )) |cand| {
            if (claimed_joins.contains(@backingInt(cand.inner_join_stmt))) {
                var drop = cand;
                drop.deinit(allocator);
                continue;
            }
            try claimed_joins.put(@backingInt(cand.outer_join_stmt), {});
            try claimed_joins.put(@backingInt(cand.inner_join_stmt), {});
            try candidates.append(allocator, cand);
        }
    }

    return .{ .candidates = try candidates.toOwnedSlice(allocator) };
}

fn procEligible(spec: LIR.LirProcSpec) bool {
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
    alias_of: std.AutoHashMap(u32, LocalId),
    int_literals: std.AutoHashMap(u32, i64),

    fn init(allocator: Allocator) DomFacts {
        return .{
            .alias_of = std.AutoHashMap(u32, LocalId).init(allocator),
            .int_literals = std.AutoHashMap(u32, i64).init(allocator),
        };
    }

    fn deinit(self: *DomFacts) void {
        self.alias_of.deinit();
        self.int_literals.deinit();
    }

    fn killLocal(self: *DomFacts, allocator: Allocator, local: LocalId) Allocator.Error!void {
        const raw = @backingInt(local);
        _ = self.alias_of.remove(raw);
        _ = self.int_literals.remove(raw);
        var dead: std.ArrayList(u32) = .empty;
        defer dead.deinit(allocator);
        var it = self.alias_of.iterator();
        while (it.next()) |e| {
            if (@backingInt(e.value_ptr.*) == raw) try dead.append(allocator, e.key_ptr.*);
        }
        for (dead.items) |k| _ = self.alias_of.remove(k);
    }

    fn resolveRoot(self: *const DomFacts, local: LocalId) LocalId {
        var cur = local;
        const max_steps = self.alias_of.count();
        var steps: usize = 0;
        while (steps < max_steps) : (steps += 1) {
            const next = self.alias_of.get(@backingInt(cur)) orelse break;
            if (@backingInt(next) == @backingInt(cur)) break;
            cur = next;
        }
        return cur;
    }

    fn sameValue(self: *const DomFacts, a: LocalId, b: LocalId) bool {
        if (@backingInt(self.resolveRoot(a)) == @backingInt(self.resolveRoot(b))) return true;
        if (self.int_literals.get(@backingInt(self.resolveRoot(a)))) |la| {
            if (self.int_literals.get(@backingInt(self.resolveRoot(b)))) |lb| {
                return la == lb;
            }
        }
        return false;
    }
};

/// Compressed adjacency lists over dense flow-reachable statement indices.
const Csr = struct {
    off: []u32 = &.{},
    items: []u32 = &.{},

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

/// Cooper-Harvey-Kennedy iterative RPO-intersection immediate dominators rooted at node 0.
fn idomByRpoIntersection(allocator: Allocator, n: usize, succ: *const Csr, pred: *const Csr) Allocator.Error![]u32 {
    const idom = try allocator.alloc(u32, n);
    errdefer allocator.free(idom);
    @memset(idom, none_idx);
    if (n == 0) return idom;

    const po_num = try allocator.alloc(u32, n);
    defer allocator.free(po_num);
    @memset(po_num, none_idx);
    const seen = try allocator.alloc(bool, n);
    defer allocator.free(seen);
    @memset(seen, false);
    var postorder: std.ArrayList(u32) = .empty;
    defer postorder.deinit(allocator);
    try postorder.ensureTotalCapacity(allocator, n);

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
            postorder.appendAssumeCapacity(node);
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

/// Lazy per-procedure flow-reachable CFG, Cooper immediate dominators, and statement-def
/// index, built at most once per procedure and only when a candidate nest survives all
/// O(1) structural checks. Replaces O(N^2) per-dominator BFSes with O(N + E).
const InterchangePlanProc = struct {
    allocator: Allocator,
    store: *const LirStore,
    proc_root: CFStmtId,
    join_body_map: *const std.AutoHashMap(u32, CFStmtId),
    built: bool = false,
    nodes: std.ArrayList(CFStmtId) = .empty,
    id_to_idx: std.AutoHashMap(u32, u32),
    succ: Csr = .{},
    pred: Csr = .{},
    idom: []u32 = &.{},
    /// For each defined local id -> defining node index if defined in one node, or `none_idx` if multi-def.
    def_node: std.AutoHashMap(u32, u32),
    marks: []u32 = &.{},
    mark_gen: u32 = 0,
    dfs_stack: std.ArrayList(u32) = .empty,

    fn init(
        allocator: Allocator,
        store: *const LirStore,
        proc_root: CFStmtId,
        join_body_map: *const std.AutoHashMap(u32, CFStmtId),
    ) InterchangePlanProc {
        return .{
            .allocator = allocator,
            .store = store,
            .proc_root = proc_root,
            .join_body_map = join_body_map,
            .id_to_idx = std.AutoHashMap(u32, u32).init(allocator),
            .def_node = std.AutoHashMap(u32, u32).init(allocator),
        };
    }

    fn deinit(self: *InterchangePlanProc) void {
        self.nodes.deinit(self.allocator);
        self.id_to_idx.deinit();
        self.succ.deinit(self.allocator);
        self.pred.deinit(self.allocator);
        self.allocator.free(self.idom);
        self.def_node.deinit();
        self.allocator.free(self.marks);
        self.dfs_stack.deinit(self.allocator);
    }

    fn ensureBuilt(self: *InterchangePlanProc) Allocator.Error!void {
        if (self.built) return;
        self.nodes.clearRetainingCapacity();
        self.id_to_idx.clearRetainingCapacity();
        self.def_node.clearRetainingCapacity();

        var work: std.ArrayList(CFStmtId) = .empty;
        defer work.deinit(self.allocator);
        try work.append(self.allocator, self.proc_root);

        while (work.pop()) |sid| {
            const gop = try self.id_to_idx.getOrPut(@backingInt(sid));
            if (gop.found_existing) continue;
            gop.value_ptr.* = @intCast(self.nodes.items.len);
            try self.nodes.append(self.allocator, sid);
            const stmt = self.store.getCFStmt(sid);
            // Only enter a join's body via an actual flow-reachable `.jump` so dead
            // unreachable joins never pollute dominator facts (P1-3).
            if (stmt == .jump) {
                if (self.join_body_map.get(@backingInt(stmt.jump.target))) |jb| {
                    try work.append(self.allocator, jb);
                }
            }
            const Ctx = struct {
                alloc: Allocator,
                wl: *std.ArrayList(CFStmtId),
                fn visit(ctx: @This(), succ: CFStmtId) Allocator.Error!void {
                    try ctx.wl.append(ctx.alloc, succ);
                }
            };
            try BodyClone.forEachFlowSuccessor(self.store, stmt, Ctx{ .alloc = self.allocator, .wl = &work }, Ctx.visit);
        }

        const n = self.nodes.items.len;
        var edges: std.ArrayList([2]u32) = .empty;
        defer edges.deinit(self.allocator);
        try edges.ensureTotalCapacity(self.allocator, n);

        const DefRecorder = struct {
            def_node: *std.AutoHashMap(u32, u32),
            node: u32,
            oom: *bool,
            fn note(ctx: @This(), dl: LocalId) void {
                if (ctx.oom.*) return;
                const raw = @backingInt(dl);
                const gop = ctx.def_node.getOrPut(raw) catch {
                    ctx.oom.* = true;
                    return;
                };
                if (!gop.found_existing) {
                    gop.value_ptr.* = ctx.node;
                } else if (gop.value_ptr.* != ctx.node) {
                    gop.value_ptr.* = none_idx;
                }
            }
        };
        var def_oom = false;

        for (self.nodes.items, 0..) |sid, u_usize| {
            const u: u32 = @intCast(u_usize);
            const stmt = self.store.getCFStmt(sid);
            BodyClone.forEachStmtDef(self.store, stmt, DefRecorder{
                .def_node = &self.def_node,
                .node = u,
                .oom = &def_oom,
            }, DefRecorder.note);
            if (def_oom) return error.OutOfMemory;

            if (stmt == .jump) {
                if (self.join_body_map.get(@backingInt(stmt.jump.target))) |jb| {
                    if (self.id_to_idx.get(@backingInt(jb))) |v| {
                        try edges.append(self.allocator, .{ u, v });
                    }
                }
            }
            const EdgeCtx = struct {
                alloc: Allocator,
                u_idx: u32,
                map: *const std.AutoHashMap(u32, u32),
                e_list: *std.ArrayList([2]u32),
                fn visit(ctx: @This(), succ_sid: CFStmtId) Allocator.Error!void {
                    if (ctx.map.get(@backingInt(succ_sid))) |v| {
                        try ctx.e_list.append(ctx.alloc, .{ ctx.u_idx, v });
                    }
                }
            };
            try BodyClone.forEachFlowSuccessor(
                self.store,
                stmt,
                EdgeCtx{ .alloc = self.allocator, .u_idx = u, .map = &self.id_to_idx, .e_list = &edges },
                EdgeCtx.visit,
            );
        }

        var succ = try Csr.fromEdges(self.allocator, n, edges.items, 0);
        errdefer succ.deinit(self.allocator);
        var pred = try Csr.fromEdges(self.allocator, n, edges.items, 1);
        errdefer pred.deinit(self.allocator);
        const idom = try idomByRpoIntersection(self.allocator, n, &succ, &pred);
        errdefer self.allocator.free(idom);
        const marks = try self.allocator.alloc(u32, n);
        @memset(marks, 0);

        self.succ = succ;
        self.pred = pred;
        self.idom = idom;
        self.marks = marks;
        self.built = true;
    }

    fn hasOtherDef(self: *const InterchangePlanProc, local: LocalId, d_idx: u32, target_idx: u32) bool {
        const only_or_multi = self.def_node.get(@backingInt(local)) orelse return false;
        if (only_or_multi == none_idx) return true;
        return only_or_multi != d_idx and only_or_multi != target_idx;
    }

    /// True iff some flow-reachable node `u != d_idx, target_idx` with a `d_idx`-free path
    /// `u ->* target_idx` defines `fkey` or `fval_local`. Because `d_idx` strictly dominates
    /// `target_idx` in this flow-reachable graph, every such `u` is strictly dominated by `d_idx`
    /// and therefore lies on a `d_idx`-free path `d_idx ->+ u ->* target_idx`.
    fn redefinedBetween(
        self: *InterchangePlanProc,
        d_idx: u32,
        target_idx: u32,
        fkey: LocalId,
        fval_local: ?LocalId,
    ) Allocator.Error!bool {
        const key_other = self.hasOtherDef(fkey, d_idx, target_idx);
        const val_other = if (fval_local) |vl| self.hasOtherDef(vl, d_idx, target_idx) else false;
        if (!key_other and !val_other) return false;

        self.mark_gen +%= 1;
        if (self.mark_gen == 0) {
            @memset(self.marks, 0);
            self.mark_gen = 1;
        }
        const g = self.mark_gen;
        self.dfs_stack.clearRetainingCapacity();
        self.marks[target_idx] = g;
        try self.dfs_stack.append(self.allocator, target_idx);

        while (self.dfs_stack.pop()) |u| {
            if (u != target_idx) {
                var hit = false;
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
                    self.store,
                    self.store.getCFStmt(self.nodes.items[u]),
                    KC{ .k = @backingInt(fkey), .v = if (fval_local) |vl| @backingInt(vl) else null, .hit = &hit },
                    KC.note,
                );
                if (hit) return true;
            }
            for (self.pred.of(u)) |p| {
                if (p == d_idx or self.marks[p] == g) continue;
                self.marks[p] = g;
                try self.dfs_stack.append(self.allocator, p);
            }
        }
        return false;
    }

    /// Collect all unkilled strictly-dominating alias/literal facts at `target_stmt`, then
    /// replay `outer_remainder` straight-line updates into `facts`.
    fn collectDomFactsWithRemainder(
        self: *InterchangePlanProc,
        target_stmt: CFStmtId,
        outer_remainder: CFStmtId,
        facts: *DomFacts,
    ) Allocator.Error!bool {
        try self.ensureBuilt();
        const target_idx = self.id_to_idx.get(@backingInt(target_stmt)) orelse return false;
        std.debug.assert(target_idx < self.idom.len and self.idom[target_idx] != none_idx);

        var cur_d: u32 = self.idom[target_idx];
        while (cur_d != target_idx) {
            std.debug.assert(cur_d != none_idx);
            const stmt = self.store.getCFStmt(self.nodes.items[cur_d]);
            const FK = enum { none, alias, int_lit };
            var fk: FK = .none;
            var fkey: LocalId = undefined; // overwritten whenever fk != .none
            var fval_local: ?LocalId = null;
            var fval_int: i64 = 0;

            switch (stmt) {
                .assign_literal => |lit| {
                    if (literalAsI64(self.store, lit.value)) |v| {
                        fk = .int_lit;
                        fkey = lit.target;
                        fval_int = v;
                    }
                },
                .assign_ref => |ar| {
                    if (ar.op.kind == .local) {
                        fk = .alias;
                        fkey = ar.target;
                        fval_local = ar.op.source;
                    }
                },
                .set_local => |sl| {
                    fk = .alias;
                    fkey = sl.target;
                    fval_local = sl.value;
                },
                .assign_low_level,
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
            if (fk != .none) {
                if (!try self.redefinedBetween(cur_d, target_idx, fkey, fval_local)) {
                    switch (fk) {
                        .alias => try facts.alias_of.put(@backingInt(fkey), fval_local.?),
                        .int_lit => try facts.int_literals.put(@backingInt(fkey), fval_int),
                        .none => unreachable, // guarded by `if (fk != .none)` above
                    }
                }
            }
            if (cur_d == 0) break;
            cur_d = self.idom[cur_d];
        }

        // Replay the validated straight-line `outer_remainder` updates into `facts`.
        var cur = outer_remainder;
        var steps: u32 = 0;
        while (steps < 256) : (steps += 1) {
            const s = self.store.getCFStmt(cur);
            switch (s) {
                .set_local => |sl| {
                    try facts.killLocal(self.allocator, sl.target);
                    try facts.alias_of.put(@backingInt(sl.target), sl.value);
                    cur = sl.next;
                },
                .assign_literal => |lit| {
                    try facts.killLocal(self.allocator, lit.target);
                    if (literalAsI64(self.store, lit.value)) |v| {
                        try facts.int_literals.put(@backingInt(lit.target), v);
                    }
                    cur = lit.next;
                },
                .assign_ref => |ar| {
                    try facts.killLocal(self.allocator, ar.target);
                    try facts.alias_of.put(@backingInt(ar.target), ar.op.source);
                    cur = ar.next;
                },
                .jump => break,
                .assign_low_level,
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
                => unreachable, // `outer_remainder` was already validated straight-line above
            }
        }
        return true;
    }
};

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

fn isU64Local(store: *const LirStore, layouts: *const layout_mod.Store, local: LocalId) bool {
    const lay = layouts.getLayout(store.getLocal(local).layout_idx);
    return lay.tag == .scalar and lay.getScalar().tag == .int and lay.getScalar().getInt() == .u64;
}

fn isNonTrappingStepOp(op: LowLevel) bool {
    return op == .num_int_add_proven_cannot_overflow or op == .num_int_add_wrap;
}

fn isNonTrappingIndexAddOp(op: LowLevel) bool {
    return op == .num_int_add_proven_cannot_overflow or op == .num_int_add_wrap;
}

fn isNonTrappingIndexMulOp(op: LowLevel) bool {
    return op == .num_int_mul_proven_cannot_overflow or op == .num_int_mul_wrap;
}

fn isPureNonTrappingBinaryOp(op: LowLevel, ek: ElemKind) bool {
    if (ek.isFloat()) {
        return op == .num_float_add or op == .num_float_sub or op == .num_float_mul or op == .num_div_by;
    }
    // Strictly forbid all `*_crash_on_overflow` and integer division/mod (trapping).
    return op == .num_int_add_wrap or
        op == .num_int_add_proven_cannot_overflow or
        op == .num_int_sub_wrap or
        op == .num_int_sub_proven_cannot_overflow or
        op == .num_int_mul_wrap or
        op == .num_int_mul_proven_cannot_overflow or
        op == .num_bitwise_and or
        op == .num_bitwise_or or
        op == .num_bitwise_xor;
}

fn isPureNonTrappingUnaryOp(op: LowLevel, ek: ElemKind) bool {
    if (ek.isFloat()) {
        return op == .num_sqrt or op == .num_negate or op == .num_abs;
    }
    return op == .num_bitwise_not or op == .num_negate or op == .num_abs;
}

fn classifyNonTrappingReduction(op: LowLevel, ek: ElemKind) ?ReductionOp {
    // Strictly forbid float reductions (M4), checked-overflow reductions (M6), and
    // signed `num_int_add_proven_cannot_overflow` (M9 / P0-1: LLVM `add nsw` poison UB
    // when partial-sum permutation crosses signed bounds).
    if (ek.isFloat()) return null;
    if (op == .num_int_add_wrap) return .add_wrap;
    if (op == .num_int_add_proven_cannot_overflow and ek.isUnsignedInt()) return .add_wrap;
    if (op == .num_bitwise_xor) return .bit_xor;
    if (op == .num_bitwise_or) return .bit_or;
    if (op == .num_bitwise_and) return .bit_and;
    return null;
}

fn mergeAffineAdd(a: AffineIndex, b: AffineIndex, step_no_wrap: bool) ?AffineIndex {
    const base_res: ?LocalId = if (a.base == null)
        b.base
    else if (b.base == null)
        a.base
    else
        return null;

    const co_res: Coef = if (a.coef_o == .zero)
        b.coef_o
    else if (b.coef_o == .zero)
        a.coef_o
    else
        return null;

    const ci_res: Coef = if (a.coef_i == .zero)
        b.coef_i
    else if (b.coef_i == .zero)
        a.coef_i
    else
        return null;

    return .{
        .base = base_res,
        .coef_o = co_res,
        .coef_i = ci_res,
        .proven_no_wrap = a.proven_no_wrap and b.proven_no_wrap and step_no_wrap,
    };
}

fn mergeAffineMul(a: AffineIndex, b: AffineIndex, step_no_wrap: bool) ?AffineIndex {
    const nw = a.proven_no_wrap and b.proven_no_wrap and step_no_wrap;
    // Allow `iv_o * stride_inv` or `stride_inv * iv_o` (and same for `iv_i`).
    if (a.base == null and a.coef_o == .one and a.coef_i == .zero and
        b.base != null and b.coef_o == .zero and b.coef_i == .zero)
    {
        return .{ .base = null, .coef_o = .{ .stride = b.base.? }, .coef_i = .zero, .proven_no_wrap = nw };
    }
    if (b.base == null and b.coef_o == .one and b.coef_i == .zero and
        a.base != null and a.coef_o == .zero and a.coef_i == .zero)
    {
        return .{ .base = null, .coef_o = .{ .stride = a.base.? }, .coef_i = .zero, .proven_no_wrap = nw };
    }
    if (a.base == null and a.coef_o == .zero and a.coef_i == .one and
        b.base != null and b.coef_o == .zero and b.coef_i == .zero)
    {
        return .{ .base = null, .coef_o = .zero, .coef_i = .{ .stride = b.base.? }, .proven_no_wrap = nw };
    }
    if (b.base == null and b.coef_o == .zero and b.coef_i == .one and
        a.base != null and a.coef_o == .zero and a.coef_i == .zero)
    {
        return .{ .base = null, .coef_o = .zero, .coef_i = .{ .stride = a.base.? }, .proven_no_wrap = nw };
    }
    return null;
}

fn resolveAffineOperand(
    local: LocalId,
    iv_o: LocalId,
    iv_i: LocalId,
    affine_map: *const std.AutoHashMap(u32, AffineIndex),
    nest_defs: *const std.AutoHashMap(u32, void),
    exit_defs: *const std.AutoHashMap(u32, void),
    carried_set: *const std.AutoHashMap(u32, void),
    dom: *const DomFacts,
) ?AffineIndex {
    const raw = @backingInt(local);
    if (raw == @backingInt(iv_o)) return .{ .base = null, .coef_o = .one, .coef_i = .zero, .proven_no_wrap = true };
    if (raw == @backingInt(iv_i)) return .{ .base = null, .coef_o = .zero, .coef_i = .one, .proven_no_wrap = true };
    if (affine_map.get(raw)) |af| return af;
    if (nest_defs.contains(raw) or exit_defs.contains(raw) or carried_set.contains(raw)) return null;
    // Loop-invariant `.u64` local: literal `0` resolves to `base = null`; otherwise `base = local`.
    if (dom.int_literals.get(raw)) |lv| {
        if (lv == 0) return .{ .base = null, .coef_o = .zero, .coef_i = .zero, .proven_no_wrap = true };
    }
    return .{ .base = local, .coef_o = .zero, .coef_i = .zero, .proven_no_wrap = true };
}

fn updateAffineMapForStmt(
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    stmt: LIR.CFStmt,
    iv_o: LocalId,
    iv_i: LocalId,
    affine_map: *std.AutoHashMap(u32, AffineIndex),
    nest_defs: *const std.AutoHashMap(u32, void),
    exit_defs: *const std.AutoHashMap(u32, void),
    carried_set: *const std.AutoHashMap(u32, void),
    dom: *const DomFacts,
) Allocator.Error!void {
    switch (stmt) {
        .assign_literal => |lit| {
            if (isU64Local(store, layouts, lit.target) and literalAsI64(store, lit.value) == 0) {
                try affine_map.put(@backingInt(lit.target), .{ .base = null, .coef_o = .zero, .coef_i = .zero, .proven_no_wrap = true });
            }
        },
        .assign_ref => |ar| {
            if (ar.op.kind == .local and isU64Local(store, layouts, ar.target)) {
                if (resolveAffineOperand(ar.op.source, iv_o, iv_i, affine_map, nest_defs, exit_defs, carried_set, dom)) |af| {
                    try affine_map.put(@backingInt(ar.target), af);
                }
            }
        },
        .assign_low_level => |ll| {
            if (!isU64Local(store, layouts, ll.target)) return;
            const args = store.getLocalSpan(ll.args);
            if (args.len != 2) return;
            const a0 = GuardedList.at(args, 0);
            const a1 = GuardedList.at(args, 1);
            if (!isU64Local(store, layouts, a0) or !isU64Local(store, layouts, a1)) return;
            const af0 = resolveAffineOperand(a0, iv_o, iv_i, affine_map, nest_defs, exit_defs, carried_set, dom) orelse return;
            const af1 = resolveAffineOperand(a1, iv_o, iv_i, affine_map, nest_defs, exit_defs, carried_set, dom) orelse return;
            if (isNonTrappingIndexAddOp(ll.op)) {
                const nw = (ll.op == .num_int_add_proven_cannot_overflow);
                if (mergeAffineAdd(af0, af1, nw)) |res| {
                    try affine_map.put(@backingInt(ll.target), res);
                }
            } else if (isNonTrappingIndexMulOp(ll.op)) {
                const nw = (ll.op == .num_int_mul_proven_cannot_overflow);
                if (mergeAffineMul(af0, af1, nw)) |res| {
                    try affine_map.put(@backingInt(ll.target), res);
                }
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
        .join,
        .jump,
        .ret,
        .crash,
        => {},
    }
}

/// Deterministic locality score for making `for_outer` (true = `iv_o`, false = `iv_i`)
/// the innermost loop induction variable.
fn computeLocalityScore(loads: []const LoadAccess, stores: []const StoreAccess, inner_is_outer_iv: bool) u32 {
    var score: u32 = 0;
    for (stores) |st| {
        const c = if (inner_is_outer_iv) st.addr.coef_o else st.addr.coef_i;
        if (c == .one) score += 2;
    }
    for (loads) |ld| {
        const c = if (inner_is_outer_iv) ld.addr.coef_o else ld.addr.coef_i;
        if (c == .one or c == .zero) score += 1;
    }
    return score;
}

/// Returns true if any statement reachable from `outer_exit_head` (without re-entering
/// `outer_join_stmt` on an enclosing 3rd-level loop backedge) reads any local in `forbidden`.
fn exitRegionReadsAny(
    allocator: Allocator,
    store: *const LirStore,
    outer_exit_head: CFStmtId,
    outer_join_stmt: CFStmtId,
    join_body_map: *const std.AutoHashMap(u32, CFStmtId),
    forbidden: *const std.AutoHashMap(u32, void),
) Allocator.Error!bool {
    var visited = std.AutoHashMap(u32, void).init(allocator);
    defer visited.deinit();
    var stack: std.ArrayList(CFStmtId) = .empty;
    defer stack.deinit(allocator);
    try stack.append(allocator, outer_exit_head);

    while (stack.pop()) |sid| {
        if (@backingInt(sid) == @backingInt(outer_join_stmt)) continue;
        if ((try visited.getOrPut(@backingInt(sid))).found_existing) continue;
        const stmt = store.getCFStmt(sid);

        var hit = false;
        const RC = struct {
            bad: *const std.AutoHashMap(u32, void),
            found: *bool,
            fn note(ctx: @This(), local: LocalId) void {
                if (ctx.bad.contains(@backingInt(local))) ctx.found.* = true;
            }
        };
        BodyClone.forEachStmtRead(store, stmt, RC{ .bad = forbidden, .found = &hit }, RC.note);
        if (hit) return true;

        if (stmt == .join) try stack.append(allocator, stmt.join.body);
        if (stmt == .jump) {
            if (join_body_map.get(@backingInt(stmt.jump.target))) |jb| {
                try stack.append(allocator, jb);
            }
        }
        const SC = struct {
            alloc: Allocator,
            st: *std.ArrayList(CFStmtId),
            fn visit(ctx: @This(), succ: CFStmtId) Allocator.Error!void {
                try ctx.st.append(ctx.alloc, succ);
            }
        };
        try BodyClone.forEachFlowSuccessor(store, stmt, SC{ .alloc = allocator, .st = &stack }, SC.visit);
    }
    return false;
}

const HeaderInfo = struct {
    cond_stmt: CFStmtId,
    cond_local: LocalId,
    switch_stmt: CFStmtId,
    true_is_branch: bool,
    iv_param_index: u32,
    iv_local: LocalId,
    limit_local: LocalId,
    body_head: CFStmtId,
    exit_head: CFStmtId,
};

fn parseLoopHeader(
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    body: CFStmtId,
    param_map: *const std.AutoHashMap(u32, u32),
) ?HeaderInfo {
    const c_cf = store.getCFStmt(body);
    if (c_cf != .assign_low_level) return null;
    const c_ll = c_cf.assign_low_level;
    if (c_ll.op != .num_is_lt or c_ll.extra != .none) return null;
    if (store.getLocal(c_ll.target).layout_idx != .bool) return null;
    const c_args = store.getLocalSpan(c_ll.args);
    if (c_args.len != 2) return null;
    const iv_local = GuardedList.at(c_args, 0);
    const limit_local = GuardedList.at(c_args, 1);

    const iv_idx = param_map.get(@backingInt(iv_local)) orelse return null;
    if (param_map.contains(@backingInt(limit_local))) return null;
    if (param_map.contains(@backingInt(c_ll.target)) or @backingInt(c_ll.target) == @backingInt(limit_local)) {
        return null;
    }
    if (!isU64Local(store, layouts, iv_local) or !isU64Local(store, layouts, limit_local)) return null;

    const sw_id = c_ll.next;
    const sw_cf = store.getCFStmt(sw_id);
    if (sw_cf != .switch_stmt) return null;
    const sw = sw_cf.switch_stmt;
    if (sw.continuation != null) return null;
    if (@backingInt(sw.cond) != @backingInt(c_ll.target)) return null;
    const brs = store.getCFSwitchBranches(sw.branches);
    if (brs.len != 1) return null;
    const br0 = GuardedList.at(brs, 0);

    if (br0.value == 1) {
        return .{
            .cond_stmt = body,
            .cond_local = c_ll.target,
            .switch_stmt = sw_id,
            .true_is_branch = true,
            .iv_param_index = iv_idx,
            .iv_local = iv_local,
            .limit_local = limit_local,
            .body_head = br0.body,
            .exit_head = sw.default_branch,
        };
    }
    if (br0.value == 0) {
        return .{
            .cond_stmt = body,
            .cond_local = c_ll.target,
            .switch_stmt = sw_id,
            .true_is_branch = false,
            .iv_param_index = iv_idx,
            .iv_local = iv_local,
            .limit_local = limit_local,
            .body_head = sw.default_branch,
            .exit_head = br0.body,
        };
    }
    return null;
}

fn recognizePerfectNest(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    proc_id: LirProcSpecId,
    plan_proc: *InterchangePlanProc,
    outer_join_stmt: CFStmtId,
    jump_counts: *const std.AutoHashMap(u32, u32),
    join_body_map: *const std.AutoHashMap(u32, CFStmtId),
) Allocator.Error!?InterchangeCandidate {
    const oj_cf = store.getCFStmt(outer_join_stmt);
    if (oj_cf != .join) return null;
    const oj = oj_cf.join;
    if ((jump_counts.get(@backingInt(oj.id)) orelse 0) != 2) return null;

    const outer_params = store.getLocalSpan(oj.params);
    if (outer_params.len < 2) return null; // Must carry iv_o + at least one dst list or reduction acc.

    var outer_param_map = std.AutoHashMap(u32, u32).init(allocator);
    defer outer_param_map.deinit();
    for (0..outer_params.len) |i| {
        const p = GuardedList.at(outer_params, i);
        if ((try outer_param_map.getOrPut(@backingInt(p))).found_existing) return null;
        outer_param_map.putAssumeCapacity(@backingInt(p), @intCast(i));
    }

    // O(1) header check before walking `oj.remainder` or building dominator facts.
    const ohdr = parseLoopHeader(store, layouts, oj.body, &outer_param_map) orelse return null;

    // Walk `oj.remainder` with strict `captured_inits` discipline; dominating facts are
    // collected lazily only after the full 2-level nest structure is verified.
    const o_inits_opt = try allocator.alloc(?LocalId, outer_params.len);
    defer allocator.free(o_inits_opt);
    @memset(o_inits_opt, null);
    var o_captured = std.AutoHashMap(u32, void).init(allocator);
    defer o_captured.deinit();
    var outer_entry_jump: ?CFStmtId = null;
    {
        var cur = oj.remainder;
        var steps: u32 = 0;
        while (steps < 256) : (steps += 1) {
            const s = store.getCFStmt(cur);
            switch (s) {
                .set_local => |sl| {
                    const pidx = outer_param_map.get(@backingInt(sl.target)) orelse return null;
                    if (o_inits_opt[pidx] != null) return null;
                    if (outer_param_map.contains(@backingInt(sl.value))) return null;
                    o_inits_opt[pidx] = sl.value;
                    try o_captured.put(@backingInt(sl.value), {});
                    cur = sl.next;
                },
                .assign_literal => |lit| {
                    if (outer_param_map.contains(@backingInt(lit.target)) or o_captured.contains(@backingInt(lit.target))) {
                        return null;
                    }
                    cur = lit.next;
                },
                .assign_ref => |ar| {
                    if (ar.op.kind != .local or ar.extra != .none) return null;
                    if (outer_param_map.contains(@backingInt(ar.target)) or o_captured.contains(@backingInt(ar.target))) {
                        return null;
                    }
                    // Record every local read in `oj.remainder` so enclosing 3-level loops
                    // cannot see `ar.op.source` mutated inside `nest_defs` / `exit_defs` (P0-7).
                    try o_captured.put(@backingInt(ar.op.source), {});
                    cur = ar.next;
                },
                .jump => |jp| {
                    if (@backingInt(jp.target) != @backingInt(oj.id)) return null;
                    outer_entry_jump = cur;
                    break;
                },
                .assign_low_level,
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
    const valid_outer_entry = outer_entry_jump orelse return null;
    var outer_param_inits_owned: ?[]LocalId = try allocator.alloc(LocalId, outer_params.len);
    defer if (outer_param_inits_owned) |sl| allocator.free(sl);
    const outer_param_inits = outer_param_inits_owned.?;
    for (o_inits_opt, 0..) |mi, i| {
        outer_param_inits[i] = mi orelse return null;
    }

    const outer_start_local = outer_param_inits[ohdr.iv_param_index];
    if (!isU64Local(store, layouts, outer_start_local)) return null;

    // Walk `ohdr.body_head` straight-line through pure non-trapping outer prefix until `inner_join_stmt`.
    var outer_prefix: std.ArrayList(CFStmtId) = .empty;
    defer outer_prefix.deinit(allocator);
    var nest_defs = std.AutoHashMap(u32, void).init(allocator);
    defer nest_defs.deinit();
    var prefix_literals = std.AutoHashMap(u32, i64).init(allocator);
    defer prefix_literals.deinit();

    var inner_join_stmt_opt: ?CFStmtId = null;
    {
        var cur = ohdr.body_head;
        var steps: u32 = 0;
        while (steps < 128) : (steps += 1) {
            const s = store.getCFStmt(cur);
            switch (s) {
                .join => {
                    inner_join_stmt_opt = cur;
                    break;
                },
                .assign_literal => |lit| {
                    if (outer_param_map.contains(@backingInt(lit.target)) or
                        @backingInt(lit.target) == @backingInt(ohdr.limit_local) or
                        @backingInt(lit.target) == @backingInt(ohdr.cond_local) or
                        o_captured.contains(@backingInt(lit.target)))
                    {
                        return null;
                    }
                    if ((try nest_defs.getOrPut(@backingInt(lit.target))).found_existing) return null;
                    if (literalAsI64(store, lit.value)) |v| {
                        try prefix_literals.put(@backingInt(lit.target), v);
                    }
                    try outer_prefix.append(allocator, cur);
                    cur = lit.next;
                },
                .assign_ref => |ar| {
                    if (ar.op.kind != .local or ar.extra != .none) return null;
                    if (outer_param_map.contains(@backingInt(ar.target)) or
                        @backingInt(ar.target) == @backingInt(ohdr.limit_local) or
                        @backingInt(ar.target) == @backingInt(ohdr.cond_local) or
                        o_captured.contains(@backingInt(ar.target)))
                    {
                        return null;
                    }
                    // Forbid copying a carried list/acc param inside outer prefix.
                    if (outer_param_map.contains(@backingInt(ar.op.source)) and
                        @backingInt(ar.op.source) != @backingInt(ohdr.iv_local))
                    {
                        return null;
                    }
                    if ((try nest_defs.getOrPut(@backingInt(ar.target))).found_existing) return null;
                    try outer_prefix.append(allocator, cur);
                    cur = ar.next;
                },
                .assign_low_level => |ll| {
                    if (ll.extra != .none) return null;
                    if (outer_param_map.contains(@backingInt(ll.target)) or
                        @backingInt(ll.target) == @backingInt(ohdr.limit_local) or
                        @backingInt(ll.target) == @backingInt(ohdr.cond_local) or
                        o_captured.contains(@backingInt(ll.target)))
                    {
                        return null;
                    }
                    // Outer prefix permits ONLY pure non-trapping `.u64` index arithmetic (no loads/stores/traps).
                    if (!isU64Local(store, layouts, ll.target)) return null;
                    if (!isNonTrappingIndexAddOp(ll.op) and !isNonTrappingIndexMulOp(ll.op)) return null;
                    const args = store.getLocalSpan(ll.args);
                    if (args.len != 2) return null;
                    for (0..2) |ai| {
                        const a = GuardedList.at(args, ai);
                        if (!isU64Local(store, layouts, a)) return null;
                        if (outer_param_map.contains(@backingInt(a)) and @backingInt(a) != @backingInt(ohdr.iv_local)) {
                            return null;
                        }
                    }
                    if ((try nest_defs.getOrPut(@backingInt(ll.target))).found_existing) return null;
                    try outer_prefix.append(allocator, cur);
                    cur = ll.next;
                },
                .set_local,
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
                .jump,
                .ret,
                .crash,
                .arena_enter,
                .arena_exit,
                => return null,
            }
        }
    }
    const inner_join_stmt = inner_join_stmt_opt orelse return null;
    const ij = store.getCFStmt(inner_join_stmt).join;
    if (@backingInt(ij.id) == @backingInt(oj.id)) return null;
    if ((jump_counts.get(@backingInt(ij.id)) orelse 0) != 2) return null;

    const inner_params = store.getLocalSpan(ij.params);
    if (inner_params.len != outer_params.len) return null;

    var inner_param_map = std.AutoHashMap(u32, u32).init(allocator);
    defer inner_param_map.deinit();
    for (0..inner_params.len) |i| {
        const p = GuardedList.at(inner_params, i);
        if (outer_param_map.contains(@backingInt(p)) or
            nest_defs.contains(@backingInt(p)) or
            o_captured.contains(@backingInt(p)))
        {
            return null;
        }
        if ((try inner_param_map.getOrPut(@backingInt(p))).found_existing) return null;
        inner_param_map.putAssumeCapacity(@backingInt(p), @intCast(i));
    }

    // Walk `ij.remainder` straight-line to `inner_entry_jump`: ONLY `set_local` to `inner_params`!
    const i_inits_opt = try allocator.alloc(?LocalId, inner_params.len);
    defer allocator.free(i_inits_opt);
    @memset(i_inits_opt, null);
    var inner_entry_jump: ?CFStmtId = null;
    {
        var cur = ij.remainder;
        var steps: u32 = 0;
        while (steps < 128) : (steps += 1) {
            const s = store.getCFStmt(cur);
            switch (s) {
                .set_local => |sl| {
                    const pidx = inner_param_map.get(@backingInt(sl.target)) orelse return null;
                    if (i_inits_opt[pidx] != null) return null;
                    if (inner_param_map.contains(@backingInt(sl.value))) return null;
                    i_inits_opt[pidx] = sl.value;
                    cur = sl.next;
                },
                .jump => |jp| {
                    if (@backingInt(jp.target) != @backingInt(ij.id)) return null;
                    inner_entry_jump = cur;
                    break;
                },
                .assign_literal,
                .assign_ref,
                .assign_low_level,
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
    const valid_inner_entry = inner_entry_jump orelse return null;
    var inner_param_inits_owned: ?[]LocalId = try allocator.alloc(LocalId, inner_params.len);
    defer if (inner_param_inits_owned) |sl| allocator.free(sl);
    const inner_param_inits = inner_param_inits_owned.?;
    for (i_inits_opt, 0..) |mi, i| {
        inner_param_inits[i] = mi orelse return null;
    }

    const ihdr = parseLoopHeader(store, layouts, ij.body, &inner_param_map) orelse return null;
    const inner_start_local = inner_param_inits[ihdr.iv_param_index];
    if (!isU64Local(store, layouts, inner_start_local)) return null;

    // Rectangular bounds & header condition disjointness checks (M1, P0-5, P0-6):
    if (outer_param_map.contains(@backingInt(inner_start_local)) or
        inner_param_map.contains(@backingInt(inner_start_local)) or
        nest_defs.contains(@backingInt(inner_start_local)))
    {
        return null;
    }
    if (outer_param_map.contains(@backingInt(ihdr.limit_local)) or
        inner_param_map.contains(@backingInt(ihdr.limit_local)) or
        nest_defs.contains(@backingInt(ihdr.limit_local)))
    {
        return null;
    }
    // Forbid `ohdr.limit_local` and `outer_start_local` from colliding with ANY `inner_param` (P0-5).
    if (inner_param_map.contains(@backingInt(ohdr.limit_local)) or
        inner_param_map.contains(@backingInt(outer_start_local)))
    {
        return null;
    }
    // Header conditions `cond_o` / `cond_i` must be distinct and disjoint from params/bounds/starts/prefix (P0-6).
    if (@backingInt(ohdr.cond_local) == @backingInt(ihdr.cond_local)) return null;
    for ([_]LocalId{ ohdr.cond_local, ihdr.cond_local }) |cl| {
        const cr = @backingInt(cl);
        if (outer_param_map.contains(cr) or inner_param_map.contains(cr) or
            o_captured.contains(cr) or nest_defs.contains(cr) or
            cr == @backingInt(ohdr.limit_local) or cr == @backingInt(ihdr.limit_local) or
            cr == @backingInt(outer_start_local) or cr == @backingInt(inner_start_local))
        {
            return null;
        }
    }

    // Verify exact 1-to-1 pairing between carried non-IV params of `L_outer` and `L_inner`.
    const outer_to_inner_carried = try allocator.alloc(?u32, outer_params.len);
    defer allocator.free(outer_to_inner_carried);
    @memset(outer_to_inner_carried, null);
    const inner_to_outer_carried = try allocator.alloc(?u32, inner_params.len);
    defer allocator.free(inner_to_outer_carried);
    @memset(inner_to_outer_carried, null);

    var carried_inner_set = std.AutoHashMap(u32, void).init(allocator);
    defer carried_inner_set.deinit();

    for (0..inner_params.len) |i_idx| {
        if (i_idx == ihdr.iv_param_index) continue;
        const init_src = inner_param_inits[i_idx];
        const o_idx = outer_param_map.get(@backingInt(init_src)) orelse return null;
        if (o_idx == ohdr.iv_param_index) return null;
        if (outer_to_inner_carried[o_idx] != null) return null;
        outer_to_inner_carried[o_idx] = @intCast(i_idx);
        inner_to_outer_carried[i_idx] = o_idx;
        try carried_inner_set.put(@backingInt(GuardedList.at(inner_params, i_idx)), {});
    }

    // Walk `ihdr.exit_head` straight-line to `outer_backedge_jump`:
    // MUST contain ONLY `outer_step_stmt` (+ at most one `.u64` literal `1` exclusively
    // used by `outer_step_stmt`) and `set_local`s writing back `outer_p = inner_p` for
    // every carried param and `iv_o = iv_o_next` in strict execution order (P0-2, P0-3, P0-4).
    var outer_backedge_jump: ?CFStmtId = null;
    var outer_step_stmt_opt: ?CFStmtId = null;
    var outer_step_res_opt: ?LocalId = null;
    var outer_step_one_cand_opt: ?LocalId = null;
    var exit_defs = std.AutoHashMap(u32, void).init(allocator);
    defer exit_defs.deinit();
    var exit_lits = std.AutoHashMap(u32, i64).init(allocator);
    defer exit_lits.deinit();
    var exit_def_pos = std.AutoHashMap(u32, usize).init(allocator);
    defer exit_def_pos.deinit();
    var outer_step_pos: usize = 0;
    {
        const o_next_opt = try allocator.alloc(?LocalId, outer_params.len);
        defer allocator.free(o_next_opt);
        @memset(o_next_opt, null);
        const o_set_pos = try allocator.alloc(?usize, outer_params.len);
        defer allocator.free(o_set_pos);
        @memset(o_set_pos, null);
        var exit_lit_local: ?LocalId = null;

        var cur = ihdr.exit_head;
        var pos: usize = 0;
        var steps: u32 = 0;
        while (steps < 128) : (steps += 1) {
            const s = store.getCFStmt(cur);
            switch (s) {
                .assign_literal => |lit| {
                    // Only one `.u64` literal `1` (used strictly by `outer_step_stmt`) is allowed (P0-2).
                    if (exit_lit_local != null) return null;
                    if (!isU64Local(store, layouts, lit.target)) return null;
                    if (literalAsI64(store, lit.value) != 1) return null;
                    const tr = @backingInt(lit.target);
                    if (outer_param_map.contains(tr) or inner_param_map.contains(tr) or
                        nest_defs.contains(tr) or o_captured.contains(tr) or
                        tr == @backingInt(ohdr.limit_local) or tr == @backingInt(ihdr.limit_local) or
                        tr == @backingInt(outer_start_local) or tr == @backingInt(inner_start_local) or
                        tr == @backingInt(ohdr.cond_local) or tr == @backingInt(ihdr.cond_local))
                    {
                        return null;
                    }
                    if ((try exit_defs.getOrPut(tr)).found_existing) return null;
                    try exit_lits.put(tr, 1);
                    try exit_def_pos.put(tr, pos);
                    exit_lit_local = lit.target;
                    pos += 1;
                    cur = lit.next;
                },
                .assign_low_level => |ll| {
                    if (outer_step_stmt_opt != null) return null;
                    if (!isNonTrappingStepOp(ll.op) or ll.extra != .none) return null;
                    const tr = @backingInt(ll.target);
                    if (outer_param_map.contains(tr) or inner_param_map.contains(tr) or
                        nest_defs.contains(tr) or o_captured.contains(tr) or
                        tr == @backingInt(ohdr.limit_local) or tr == @backingInt(ihdr.limit_local) or
                        tr == @backingInt(outer_start_local) or tr == @backingInt(inner_start_local) or
                        tr == @backingInt(ohdr.cond_local) or tr == @backingInt(ihdr.cond_local))
                    {
                        return null;
                    }
                    if (!isU64Local(store, layouts, ll.target)) return null;
                    const args = store.getLocalSpan(ll.args);
                    if (args.len != 2) return null;
                    const a0 = GuardedList.at(args, 0);
                    const a1 = GuardedList.at(args, 1);
                    const one_cand = if (@backingInt(a0) == @backingInt(ohdr.iv_local) and @backingInt(a1) != @backingInt(ohdr.iv_local))
                        a1
                    else if (@backingInt(a1) == @backingInt(ohdr.iv_local) and @backingInt(a0) != @backingInt(ohdr.iv_local))
                        a0
                    else
                        return null;
                    if (!isU64Local(store, layouts, one_cand)) return null;
                    if ((try exit_defs.getOrPut(tr)).found_existing) return null;
                    try exit_def_pos.put(tr, pos);
                    outer_step_stmt_opt = cur;
                    outer_step_res_opt = ll.target;
                    outer_step_one_cand_opt = one_cand;
                    outer_step_pos = pos;
                    pos += 1;
                    cur = ll.next;
                },
                .set_local => |sl| {
                    const o_idx = outer_param_map.get(@backingInt(sl.target)) orelse return null;
                    if (o_next_opt[o_idx] != null) return null;
                    o_next_opt[o_idx] = sl.value;
                    o_set_pos[o_idx] = pos;
                    pos += 1;
                    cur = sl.next;
                },
                .jump => |jp| {
                    if (@backingInt(jp.target) != @backingInt(oj.id)) return null;
                    outer_backedge_jump = cur;
                    break;
                },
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
        if (outer_backedge_jump == null or outer_step_stmt_opt == null or outer_step_res_opt == null) return null;
        // Strict statement ordering in `inner_exit` (P0-3):
        // - If `exit_lit_local` was defined in `inner_exit`, it must be `outer_step_one_cand_opt`
        //   and defined strictly before `outer_step_stmt`.
        // - `outer_step_stmt` must happen strictly before `set_local iv_o = iv_o_next`.
        if (exit_lit_local) |el| {
            if (@backingInt(el) != @backingInt(outer_step_one_cand_opt.?)) return null;
            if (exit_def_pos.get(@backingInt(el)).? >= outer_step_pos) return null;
        }
        for (o_next_opt, 0..) |mn, o_idx| {
            const val = mn orelse return null;
            if (o_idx == ohdr.iv_param_index) {
                if (@backingInt(val) != @backingInt(outer_step_res_opt.?)) return null;
                if (outer_step_pos >= o_set_pos[o_idx].?) return null;
            } else {
                const i_idx = outer_to_inner_carried[o_idx] orelse return null;
                if (@backingInt(val) != @backingInt(GuardedList.at(inner_params, i_idx))) return null;
            }
        }
    }
    const valid_outer_backedge = outer_backedge_jump.?;
    const valid_outer_step_stmt = outer_step_stmt_opt.?;
    const valid_outer_step_res = outer_step_res_opt.?;
    const outer_step_one_cand = outer_step_one_cand_opt.?;

    // Walk `ihdr.body_head` straight-line to `inner_backedge_jump`.
    var inner_body_all: std.ArrayList(CFStmtId) = .empty;
    defer inner_body_all.deinit(allocator);
    var inner_body_def_pos = std.AutoHashMap(u32, usize).init(allocator);
    defer inner_body_def_pos.deinit();
    var inner_body_lits = std.AutoHashMap(u32, i64).init(allocator);
    defer inner_body_lits.deinit();

    const inner_param_next = try allocator.alloc(?LocalId, inner_params.len);
    defer allocator.free(inner_param_next);
    @memset(inner_param_next, null);
    const inner_param_set_pos = try allocator.alloc(?usize, inner_params.len);
    defer allocator.free(inner_param_set_pos);
    @memset(inner_param_set_pos, null);

    var inner_backedge_jump: ?CFStmtId = null;
    {
        var cur = ihdr.body_head;
        var steps: u32 = 0;
        while (steps < 512) : (steps += 1) {
            const s = store.getCFStmt(cur);
            const pos = inner_body_all.items.len;
            switch (s) {
                .assign_low_level => |ll| {
                    if (ll.extra != .none) return null;
                    if (outer_param_map.contains(@backingInt(ll.target)) or
                        inner_param_map.contains(@backingInt(ll.target)) or
                        @backingInt(ll.target) == @backingInt(ohdr.limit_local) or
                        @backingInt(ll.target) == @backingInt(ihdr.limit_local) or
                        @backingInt(ll.target) == @backingInt(outer_start_local) or
                        @backingInt(ll.target) == @backingInt(inner_start_local) or
                        @backingInt(ll.target) == @backingInt(ohdr.cond_local) or
                        @backingInt(ll.target) == @backingInt(ihdr.cond_local) or
                        o_captured.contains(@backingInt(ll.target)) or
                        nest_defs.contains(@backingInt(ll.target)) or
                        exit_defs.contains(@backingInt(ll.target)))
                    {
                        return null;
                    }
                    try nest_defs.put(@backingInt(ll.target), {});
                    try inner_body_def_pos.put(@backingInt(ll.target), pos);
                    try inner_body_all.append(allocator, cur);
                    cur = ll.next;
                },
                .assign_literal => |lit| {
                    if (outer_param_map.contains(@backingInt(lit.target)) or
                        inner_param_map.contains(@backingInt(lit.target)) or
                        @backingInt(lit.target) == @backingInt(ohdr.limit_local) or
                        @backingInt(lit.target) == @backingInt(ihdr.limit_local) or
                        @backingInt(lit.target) == @backingInt(outer_start_local) or
                        @backingInt(lit.target) == @backingInt(inner_start_local) or
                        @backingInt(lit.target) == @backingInt(ohdr.cond_local) or
                        @backingInt(lit.target) == @backingInt(ihdr.cond_local) or
                        o_captured.contains(@backingInt(lit.target)) or
                        nest_defs.contains(@backingInt(lit.target)) or
                        exit_defs.contains(@backingInt(lit.target)))
                    {
                        return null;
                    }
                    try nest_defs.put(@backingInt(lit.target), {});
                    try inner_body_def_pos.put(@backingInt(lit.target), pos);
                    if (literalAsI64(store, lit.value)) |v| {
                        try inner_body_lits.put(@backingInt(lit.target), v);
                    }
                    try inner_body_all.append(allocator, cur);
                    cur = lit.next;
                },
                .assign_ref => |ar| {
                    if (ar.op.kind != .local or ar.extra != .none) return null;
                    if (outer_param_map.contains(@backingInt(ar.target)) or
                        inner_param_map.contains(@backingInt(ar.target)) or
                        @backingInt(ar.target) == @backingInt(ohdr.limit_local) or
                        @backingInt(ar.target) == @backingInt(ihdr.limit_local) or
                        @backingInt(ar.target) == @backingInt(outer_start_local) or
                        @backingInt(ar.target) == @backingInt(inner_start_local) or
                        @backingInt(ar.target) == @backingInt(ohdr.cond_local) or
                        @backingInt(ar.target) == @backingInt(ihdr.cond_local) or
                        o_captured.contains(@backingInt(ar.target)) or
                        nest_defs.contains(@backingInt(ar.target)) or
                        exit_defs.contains(@backingInt(ar.target)))
                    {
                        return null;
                    }
                    try nest_defs.put(@backingInt(ar.target), {});
                    try inner_body_def_pos.put(@backingInt(ar.target), pos);
                    try inner_body_all.append(allocator, cur);
                    cur = ar.next;
                },
                .set_local => |sl| {
                    const pidx = inner_param_map.get(@backingInt(sl.target)) orelse return null;
                    if (inner_param_next[pidx] != null) return null;
                    if (inner_param_map.contains(@backingInt(sl.value)) or outer_param_map.contains(@backingInt(sl.value))) {
                        return null;
                    }
                    inner_param_next[pidx] = sl.value;
                    inner_param_set_pos[pidx] = pos;
                    try inner_body_all.append(allocator, cur);
                    cur = sl.next;
                },
                .jump => |jp| {
                    if (@backingInt(jp.target) != @backingInt(ij.id)) return null;
                    inner_backedge_jump = cur;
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
    const valid_inner_backedge = inner_backedge_jump orelse return null;
    for (inner_param_next) |pn| {
        if (pn == null) return null;
    }
    const inner_step_res = inner_param_next[ihdr.iv_param_index].?;
    if (!isU64Local(store, layouts, inner_step_res)) return null;

    // Only now that the full 2-level perfect nest structure is verified, lazily build
    // the procedure's flow-reachable CFG + Cooper dominators and collect unkilled facts
    // at `outer_join_stmt` (plus `oj.remainder` updates).
    var dom = DomFacts.init(allocator);
    defer dom.deinit();
    if (!try plan_proc.collectDomFactsWithRemainder(outer_join_stmt, oj.remainder, &dom)) {
        return null;
    }

    // Validate `outer_step_one_cand` AFTER collecting ALL `nest_defs` (outer_prefix + inner_body)
    // and `exit_defs` so inner-body redefinitions or inner-param collisions cannot slip through (P0-4).
    {
        const oraw = @backingInt(outer_step_one_cand);
        if (outer_param_map.contains(oraw) or inner_param_map.contains(oraw)) return null;
        const olv = if (exit_defs.contains(oraw))
            (exit_lits.get(oraw) orelse return null)
        else if (prefix_literals.get(oraw)) |pl|
            pl
        else if (!nest_defs.contains(oraw))
            (dom.int_literals.get(oraw) orelse return null)
        else
            return null;
        if (olv != 1) return null;
    }

    // Identify unique `inner_step_stmt` (`inner_step_res = ihdr.iv_local + 1`).
    var inner_step_stmt_opt: ?CFStmtId = null;
    var inner_step_pos: usize = 0;
    var inner_step_one_local: ?LocalId = null;
    for (inner_body_all.items, 0..) |sid, pos| {
        const s = store.getCFStmt(sid);
        if (s != .assign_low_level) continue;
        const ll = s.assign_low_level;
        if (@backingInt(ll.target) != @backingInt(inner_step_res)) continue;
        if (!isNonTrappingStepOp(ll.op)) return null;
        const args = store.getLocalSpan(ll.args);
        if (args.len != 2) return null;
        const a0 = GuardedList.at(args, 0);
        const a1 = GuardedList.at(args, 1);
        const one_cand = if (@backingInt(a0) == @backingInt(ihdr.iv_local) and @backingInt(a1) != @backingInt(ihdr.iv_local))
            a1
        else if (@backingInt(a1) == @backingInt(ihdr.iv_local) and @backingInt(a0) != @backingInt(ihdr.iv_local))
            a0
        else
            return null;
        if (!isU64Local(store, layouts, one_cand)) return null;
        const iraw = @backingInt(one_cand);
        if (outer_param_map.contains(iraw) or inner_param_map.contains(iraw) or exit_defs.contains(iraw)) {
            return null;
        }
        const lv = if (inner_body_def_pos.get(iraw)) |dp| blk: {
            if (dp >= pos) return null;
            break :blk inner_body_lits.get(iraw) orelse return null;
        } else if (prefix_literals.get(iraw)) |pl|
            pl
        else if (!nest_defs.contains(iraw))
            (dom.int_literals.get(iraw) orelse return null)
        else
            return null;
        if (lv != 1) return null;
        inner_step_stmt_opt = sid;
        inner_step_pos = pos;
        inner_step_one_local = one_cand;
        break;
    }
    const valid_inner_step_stmt = inner_step_stmt_opt orelse return null;
    if (inner_step_pos >= inner_param_set_pos[ihdr.iv_param_index].?) return null;

    // Check execution-order def-before-use across `outer_prefix` + `inner_body_all`,
    // forbid reading `exit_defs`, `cond_o`, `cond_i`, carried `outer_param_local` inside inner body,
    // forbid reading `inner_step_res` in non-`set_local` ops, and forbid clobber-before-read (P0-2, P0-6).
    var seen_def = std.AutoHashMap(u32, void).init(allocator);
    defer seen_def.deinit();
    for (outer_prefix.items) |sid| {
        const s = store.getCFStmt(sid);
        var bad = false;
        const PC = struct {
            all: *const std.AutoHashMap(u32, void),
            ex: *const std.AutoHashMap(u32, void),
            now: *const std.AutoHashMap(u32, void),
            im: *const std.AutoHashMap(u32, u32),
            co: u32,
            ci: u32,
            b: *bool,
            fn note(ctx: @This(), l: LocalId) void {
                const r = @backingInt(l);
                if (ctx.im.contains(r) or ctx.ex.contains(r) or r == ctx.co or r == ctx.ci) ctx.b.* = true;
                if (ctx.all.contains(r) and !ctx.now.contains(r)) ctx.b.* = true;
            }
        };
        BodyClone.forEachStmtRead(store, s, PC{
            .all = &nest_defs,
            .ex = &exit_defs,
            .now = &seen_def,
            .im = &inner_param_map,
            .co = @backingInt(ohdr.cond_local),
            .ci = @backingInt(ihdr.cond_local),
            .b = &bad,
        }, PC.note);
        if (bad) return null;
        if (BodyClone.definedTarget(s)) |t| try seen_def.put(@backingInt(t), {});
    }
    {
        const clob = try allocator.alloc(bool, inner_params.len);
        defer allocator.free(clob);
        @memset(clob, false);
        for (inner_body_all.items) |sid| {
            const s = store.getCFStmt(sid);
            var bad = false;
            const IC = struct {
                all: *const std.AutoHashMap(u32, void),
                ex: *const std.AutoHashMap(u32, void),
                now: *const std.AutoHashMap(u32, void),
                om: *const std.AutoHashMap(u32, u32),
                im: *const std.AutoHashMap(u32, u32),
                iv_o_raw: u32,
                co: u32,
                ci: u32,
                cl: []const bool,
                step_r: u32,
                is_sl: bool,
                b: *bool,
                fn note(ctx: @This(), l: LocalId) void {
                    const r = @backingInt(l);
                    if (ctx.om.contains(r) and r != ctx.iv_o_raw) ctx.b.* = true;
                    if (ctx.ex.contains(r) or r == ctx.co or r == ctx.ci) ctx.b.* = true;
                    if (ctx.im.get(r)) |pi| {
                        if (ctx.cl[pi]) ctx.b.* = true;
                    }
                    if (ctx.all.contains(r) and !ctx.now.contains(r)) ctx.b.* = true;
                    if (!ctx.is_sl and r == ctx.step_r) ctx.b.* = true;
                }
            };
            BodyClone.forEachStmtRead(
                store,
                s,
                IC{
                    .all = &nest_defs,
                    .ex = &exit_defs,
                    .now = &seen_def,
                    .om = &outer_param_map,
                    .im = &inner_param_map,
                    .iv_o_raw = @backingInt(ohdr.iv_local),
                    .co = @backingInt(ohdr.cond_local),
                    .ci = @backingInt(ihdr.cond_local),
                    .cl = clob,
                    .step_r = @backingInt(inner_step_res),
                    .is_sl = (s == .set_local),
                    .b = &bad,
                },
                IC.note,
            );
            if (bad) return null;
            if (s == .set_local) {
                clob[inner_param_map.get(@backingInt(s.set_local.target)).?] = true;
            } else if (BodyClone.definedTarget(s)) |t| {
                try seen_def.put(@backingInt(t), {});
            }
        }
    }

    // Strict exit-region liveness check: forbid reading `iv_o`, `cond_o`, `cond_i`, `iv_i`,
    // any `inner_param`, or any local defined in `outer_prefix`, `inner_body`, or `inner_exit` (P0-6).
    {
        var forbidden = std.AutoHashMap(u32, void).init(allocator);
        defer forbidden.deinit();
        try forbidden.put(@backingInt(ohdr.iv_local), {});
        try forbidden.put(@backingInt(ohdr.cond_local), {});
        try forbidden.put(@backingInt(ihdr.cond_local), {});
        for (0..inner_params.len) |i| {
            try forbidden.put(@backingInt(GuardedList.at(inner_params, i)), {});
        }
        var nit = nest_defs.keyIterator();
        while (nit.next()) |kp| try forbidden.put(kp.*, {});
        var eit = exit_defs.keyIterator();
        while (eit.next()) |kp| try forbidden.put(kp.*, {});
        if (try exitRegionReadsAny(allocator, store, ohdr.exit_head, outer_join_stmt, join_body_map, &forbidden)) {
            return null;
        }
    }

    // Build exact affine index map across `outer_prefix` + `inner_body_all`.
    var affine_map = std.AutoHashMap(u32, AffineIndex).init(allocator);
    defer affine_map.deinit();
    for (outer_prefix.items) |sid| {
        try updateAffineMapForStmt(store, layouts, store.getCFStmt(sid), ohdr.iv_local, ihdr.iv_local, &affine_map, &nest_defs, &exit_defs, &carried_inner_set, &dom);
    }

    // Classify carried params (`dst` list vs scalar reduction accumulator).
    var dst_inner_map = std.AutoHashMap(u32, u32).init(allocator);
    defer dst_inner_map.deinit();
    var acc_inner_map = std.AutoHashMap(u32, u32).init(allocator);
    defer acc_inner_map.deinit();
    for (0..inner_params.len) |i_idx| {
        if (i_idx == ihdr.iv_param_index) continue;
        const ip = GuardedList.at(inner_params, i_idx);
        const op_l = GuardedList.at(outer_params, inner_to_outer_carried[i_idx].?);
        const ilay = store.getLocal(ip).layout_idx;
        if (ilay != store.getLocal(op_l).layout_idx) return null;
        if (ElemKind.fromListLayout(layouts, ilay) != null) {
            try dst_inner_map.put(@backingInt(ip), @intCast(i_idx));
        } else if (ElemKind.fromScalarLayout(layouts, ilay) != null) {
            try acc_inner_map.put(@backingInt(ip), @intCast(i_idx));
        } else {
            return null;
        }
    }

    var loads: std.ArrayList(LoadAccess) = .empty;
    defer loads.deinit(allocator);
    var stores: std.ArrayList(StoreAccess) = .empty;
    defer stores.deinit(allocator);
    var reductions: std.ArrayList(ReductionCarry) = .empty;
    defer reductions.deinit(allocator);
    var inner_body_cloneable: std.ArrayList(CFStmtId) = .empty;
    defer inner_body_cloneable.deinit(allocator);

    const param_handled = try allocator.alloc(bool, inner_params.len);
    defer allocator.free(param_handled);
    @memset(param_handled, false);
    param_handled[ihdr.iv_param_index] = true;

    var dst_written = std.AutoHashMap(u32, void).init(allocator);
    defer dst_written.deinit();
    var dst_load_addrs = std.AutoHashMap(u32, AffineIndex).init(allocator);
    defer dst_load_addrs.deinit();
    var acc_used = std.AutoHashMap(u32, void).init(allocator);
    defer acc_used.deinit();

    // Determine whether `inner_step_one_local` is exclusively used by `valid_inner_step_stmt`.
    var skip_inner_one = false;
    if (inner_step_one_local) |ol| {
        if (inner_body_def_pos.contains(@backingInt(ol))) {
            var used_other = false;
            for (inner_body_all.items) |sid| {
                if (@backingInt(sid) == @backingInt(valid_inner_step_stmt)) continue;
                const UC = struct {
                    n: u32,
                    h: *bool,
                    fn note(ctx: @This(), l: LocalId) void {
                        if (@backingInt(l) == ctx.n) ctx.h.* = true;
                    }
                };
                BodyClone.forEachStmtRead(store, store.getCFStmt(sid), UC{ .n = @backingInt(ol), .h = &used_other }, UC.note);
                if (used_other) break;
            }
            skip_inner_one = !used_other;
        }
    }

    for (inner_body_all.items) |sid| {
        if (@backingInt(sid) == @backingInt(valid_inner_step_stmt)) continue;
        const s = store.getCFStmt(sid);
        if (s == .set_local) continue;
        if (s == .assign_literal and skip_inner_one) {
            if (inner_step_one_local) |ol| {
                if (@backingInt(s.assign_literal.target) == @backingInt(ol)) continue;
            }
        }

        try updateAffineMapForStmt(store, layouts, s, ohdr.iv_local, ihdr.iv_local, &affine_map, &nest_defs, &exit_defs, &carried_inner_set, &dom);

        switch (s) {
            .assign_literal => try inner_body_cloneable.append(allocator, sid),
            .assign_ref => |ar| {
                if (acc_inner_map.contains(@backingInt(ar.op.source)) or dst_inner_map.contains(@backingInt(ar.op.source))) {
                    return null;
                }
                try inner_body_cloneable.append(allocator, sid);
            },
            .assign_low_level => |ll| {
                const args = store.getLocalSpan(ll.args);
                if (ll.op == .list_get_unsafe) {
                    if (args.len != 2) return null;
                    const list_l = GuardedList.at(args, 0);
                    const idx_l = GuardedList.at(args, 1);
                    if (dst_written.contains(@backingInt(list_l)) or nest_defs.contains(@backingInt(list_l))) {
                        return null;
                    }
                    if (!isU64Local(store, layouts, idx_l)) return null;
                    const addr = resolveAffineOperand(idx_l, ohdr.iv_local, ihdr.iv_local, &affine_map, &nest_defs, &exit_defs, &carried_inner_set, &dom) orelse return null;
                    if (ElemKind.fromListLayout(layouts, store.getLocal(list_l).layout_idx) == null) return null;
                    if (dst_inner_map.contains(@backingInt(list_l))) {
                        if (dst_load_addrs.get(@backingInt(list_l))) |prev_addr| {
                            if (!prev_addr.eql(addr)) return null;
                        } else {
                            try dst_load_addrs.put(@backingInt(list_l), addr);
                        }
                    }
                    try loads.append(allocator, .{
                        .stmt = sid,
                        .target = ll.target,
                        .list_local = list_l,
                        .index_local = idx_l,
                        .addr = addr,
                    });
                    try inner_body_cloneable.append(allocator, sid);
                } else if (ll.op == .list_set_in_place_unsafe) {
                    if (args.len != 3) return null;
                    const dst_l = GuardedList.at(args, 0);
                    const idx_l = GuardedList.at(args, 1);
                    const val_l = GuardedList.at(args, 2);
                    if (acc_inner_map.contains(@backingInt(val_l)) or dst_inner_map.contains(@backingInt(val_l))) {
                        return null;
                    }
                    const i_pidx = dst_inner_map.get(@backingInt(dst_l)) orelse return null;
                    const o_pidx = inner_to_outer_carried[i_pidx].?;
                    if (param_handled[i_pidx] or @backingInt(inner_param_next[i_pidx].?) != @backingInt(ll.target)) {
                        return null;
                    }
                    if (!isU64Local(store, layouts, idx_l)) return null;
                    const addr = resolveAffineOperand(idx_l, ohdr.iv_local, ihdr.iv_local, &affine_map, &nest_defs, &exit_defs, &carried_inner_set, &dom) orelse return null;

                    // Classify store address safety:
                    // (a) Row-major injective: `coef_o = stride(S), coef_i = one` with `limit_i == S` and `proven_no_wrap` (I1, P1-1)
                    // (b) Col-major injective: `coef_o = one, coef_i = stride(S)` with `limit_o == S` and `proven_no_wrap` (I1, P1-1)
                    // (c) Per-outer-slice accumulation: `coef_o = one, coef_i = zero` (unconditionally injective in BV64!)
                    var is_slice_accum = false;
                    if (addr.coef_o == .one and addr.coef_i == .zero) {
                        is_slice_accum = true;
                    } else if (addr.coef_o == .stride and addr.coef_i == .one) {
                        if (!addr.proven_no_wrap or !dom.sameValue(addr.coef_o.stride, ihdr.limit_local)) return null;
                    } else if (addr.coef_o == .one and addr.coef_i == .stride) {
                        if (!addr.proven_no_wrap or !dom.sameValue(addr.coef_i.stride, ohdr.limit_local)) return null;
                    } else {
                        return null;
                    }

                    // If `dst_l` was loaded before this store, its load address MUST exactly match `addr`
                    // (rejects in-place transpose M7 and wavefront/stencil M3!).
                    var same_inplace = false;
                    if (dst_load_addrs.get(@backingInt(dst_l))) |laddr| {
                        if (!laddr.eql(addr)) return null;
                        same_inplace = true;
                    }

                    param_handled[i_pidx] = true;
                    try dst_written.put(@backingInt(dst_l), {});
                    try stores.append(allocator, .{
                        .outer_param_index = o_pidx,
                        .inner_param_index = i_pidx,
                        .outer_param_local = GuardedList.at(outer_params, o_pidx),
                        .inner_param_local = dst_l,
                        .store_stmt = sid,
                        .index_local = idx_l,
                        .value_local = val_l,
                        .result_local = ll.target,
                        .addr = addr,
                        .is_outer_slice_accum = is_slice_accum,
                        .same_index_inplace = same_inplace,
                    });
                    try inner_body_cloneable.append(allocator, sid);
                } else if (args.len == 2) {
                    const a0 = GuardedList.at(args, 0);
                    const a1 = GuardedList.at(args, 1);
                    const a0_acc = acc_inner_map.get(@backingInt(a0));
                    const a1_acc = acc_inner_map.get(@backingInt(a1));
                    if (a0_acc != null and a1_acc != null) return null;
                    const tek = ElemKind.fromScalarLayout(layouts, store.getLocal(ll.target).layout_idx) orelse return null;
                    const e0 = ElemKind.fromScalarLayout(layouts, store.getLocal(a0).layout_idx) orelse return null;
                    const e1 = ElemKind.fromScalarLayout(layouts, store.getLocal(a1).layout_idx) orelse return null;
                    if (tek != e0 or tek != e1) return null;

                    if (a0_acc != null or a1_acc != null) {
                        const i_pidx = a0_acc orelse a1_acc.?;
                        const o_pidx = inner_to_outer_carried[i_pidx].?;
                        const acc_l = if (a0_acc != null) a0 else a1;
                        const rhs_l = if (a0_acc != null) a1 else a0;
                        if ((try acc_used.getOrPut(@backingInt(acc_l))).found_existing) return null;
                        if (param_handled[i_pidx] or @backingInt(inner_param_next[i_pidx].?) != @backingInt(ll.target)) {
                            return null;
                        }
                        const red_op = classifyNonTrappingReduction(ll.op, tek) orelse return null;
                        param_handled[i_pidx] = true;
                        try reductions.append(allocator, .{
                            .outer_param_index = o_pidx,
                            .inner_param_index = i_pidx,
                            .outer_param_local = GuardedList.at(outer_params, o_pidx),
                            .inner_param_local = acc_l,
                            .op = red_op,
                            .elem_kind = tek,
                            .update_stmt = sid,
                            .rhs_local = rhs_l,
                            .result_local = ll.target,
                        });
                        try inner_body_cloneable.append(allocator, sid);
                    } else {
                        if (!isPureNonTrappingBinaryOp(ll.op, tek)) return null;
                        try inner_body_cloneable.append(allocator, sid);
                    }
                } else if (args.len == 1) {
                    const a0 = GuardedList.at(args, 0);
                    if (acc_inner_map.contains(@backingInt(a0))) return null;
                    const tek = ElemKind.fromScalarLayout(layouts, store.getLocal(ll.target).layout_idx) orelse return null;
                    const e0 = ElemKind.fromScalarLayout(layouts, store.getLocal(a0).layout_idx) orelse return null;
                    if (tek != e0) return null;
                    if (!isPureNonTrappingUnaryOp(ll.op, tek)) return null;
                    try inner_body_cloneable.append(allocator, sid);
                } else {
                    return null;
                }
            },
            .set_local,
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
    if (stores.items.len == 0 and reductions.items.len == 0) return null;
    if (loads.items.len == 0 and stores.items.len == 0) return null;

    // Forbid consuming any reduction result local inside the inner body.
    for (reductions.items) |red| {
        for (inner_body_cloneable.items) |sid| {
            if (@backingInt(sid) == @backingInt(red.update_stmt)) continue;
            var used = false;
            const RU = struct {
                n: u32,
                h: *bool,
                fn note(ctx: @This(), l: LocalId) void {
                    if (@backingInt(l) == ctx.n) ctx.h.* = true;
                }
            };
            BodyClone.forEachStmtRead(store, store.getCFStmt(sid), RU{ .n = @backingInt(red.result_local), .h = &used }, RU.note);
            if (used) return null;
        }
    }

    // Non-aliasing checks between carried destination lists and read-only / other-store lists.
    for (stores.items) |st| {
        const dst_root = dom.resolveRoot(st.outer_param_local);
        for (loads.items) |ld| {
            if (@backingInt(ld.list_local) == @backingInt(st.inner_param_local)) continue;
            if (@backingInt(dom.resolveRoot(ld.list_local)) == @backingInt(dst_root)) return null;
        }
        for (stores.items) |ost| {
            if (ost.outer_param_index == st.outer_param_index) continue;
            if (@backingInt(dom.resolveRoot(ost.outer_param_local)) == @backingInt(dst_root)) return null;
        }
    }

    // Explicit deterministic locality profitability criterion.
    const orig_score = computeLocalityScore(loads.items, stores.items, false);
    const swapped_score = computeLocalityScore(loads.items, stores.items, true);
    if (swapped_score <= orig_score) return null;

    var has_slice_accum = false;
    for (stores.items) |st| {
        if (st.is_outer_slice_accum) has_slice_accum = true;
    }
    const kind: InterchangeKind = if (has_slice_accum)
        .outer_slice_accumulate
    else if (stores.items.len > 0)
        .distinct_cell_map
    else
        .int_2d_reduction;

    const owned_prefix = try outer_prefix.toOwnedSlice(allocator);
    errdefer allocator.free(owned_prefix);
    const owned_body = try inner_body_cloneable.toOwnedSlice(allocator);
    errdefer allocator.free(owned_body);
    const owned_loads = try loads.toOwnedSlice(allocator);
    errdefer allocator.free(owned_loads);
    const owned_stores = try stores.toOwnedSlice(allocator);
    errdefer allocator.free(owned_stores);
    const owned_reds = try reductions.toOwnedSlice(allocator);
    errdefer allocator.free(owned_reds);

    const owned_o_inits = outer_param_inits_owned.?;
    outer_param_inits_owned = null;
    errdefer allocator.free(owned_o_inits);
    const owned_i_inits = inner_param_inits_owned.?;
    inner_param_inits_owned = null;

    return .{
        .proc = proc_id,
        .outer_join_stmt = outer_join_stmt,
        .outer_join_id = oj.id,
        .outer_cond_stmt = ohdr.cond_stmt,
        .outer_switch = ohdr.switch_stmt,
        .outer_true_is_branch = ohdr.true_is_branch,
        .outer_iv_param_index = ohdr.iv_param_index,
        .outer_iv_local = ohdr.iv_local,
        .outer_limit_local = ohdr.limit_local,
        .outer_start_local = outer_start_local,
        .outer_step_stmt = valid_outer_step_stmt,
        .outer_step_result_local = valid_outer_step_res,
        .outer_entry_jump = valid_outer_entry,
        .outer_backedge_jump = valid_outer_backedge,
        .outer_exit_head = ohdr.exit_head,
        .inner_join_stmt = inner_join_stmt,
        .inner_join_id = ij.id,
        .inner_cond_stmt = ihdr.cond_stmt,
        .inner_switch = ihdr.switch_stmt,
        .inner_true_is_branch = ihdr.true_is_branch,
        .inner_iv_param_index = ihdr.iv_param_index,
        .inner_iv_local = ihdr.iv_local,
        .inner_limit_local = ihdr.limit_local,
        .inner_start_local = inner_start_local,
        .inner_step_stmt = valid_inner_step_stmt,
        .inner_step_result_local = inner_step_res,
        .inner_body_head = ihdr.body_head,
        .inner_exit_head = ihdr.exit_head,
        .inner_entry_jump = valid_inner_entry,
        .inner_backedge_jump = valid_inner_backedge,
        .kind = kind,
        .orig_locality_score = orig_score,
        .swapped_locality_score = swapped_score,
        .outer_prefix_stmts = owned_prefix,
        .inner_body_stmts = owned_body,
        .loads = owned_loads,
        .stores = owned_stores,
        .reductions = owned_reds,
        .outer_param_inits = owned_o_inits,
        .inner_param_inits = owned_i_inits,
    };
}

/// Genuinely independent structural certifier for an interchange `Plan`.
///
/// Re-verifies every candidate directly from `LirStore` and `layout.Store`
/// using an independent iterative bitset dominator fixpoint, without calling
/// `analyzeProc` or `recognizePerfectNest`, and asserts exact structural equality
/// across all fields of `InterchangeCandidate`.
pub fn verifyPlan(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    plan: *const Plan,
) (Allocator.Error || VerifyError)!void {
    var seen_joins = std.AutoHashMap(u64, void).init(allocator);
    defer seen_joins.deinit();

    for (plan.candidates) |cand| {
        const ok_key = (@as(u64, @backingInt(cand.proc)) << 32) | @as(u64, @backingInt(cand.outer_join_stmt));
        const ik_key = (@as(u64, @backingInt(cand.proc)) << 32) | @as(u64, @backingInt(cand.inner_join_stmt));
        if (ok_key == ik_key) return error.DuplicateOrOverlappingCandidate;
        if ((try seen_joins.getOrPut(ok_key)).found_existing) return error.DuplicateOrOverlappingCandidate;
        if ((try seen_joins.getOrPut(ik_key)).found_existing) return error.DuplicateOrOverlappingCandidate;

        try verifyCandidateIndependent(allocator, store, layouts, &cand);
    }
}

fn verifyCandidateIndependent(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    cand: *const InterchangeCandidate,
) (Allocator.Error || VerifyError)!void {
    if (@backingInt(cand.proc) >= store.getProcSpecs().len) return error.InvalidProcBody;
    const sc = store.cfStmtCount();
    const lc = store.getLocals().len;
    const stmt_ids = [_]CFStmtId{
        cand.outer_join_stmt,
        cand.outer_cond_stmt,
        cand.outer_switch,
        cand.outer_step_stmt,
        cand.outer_entry_jump,
        cand.outer_backedge_jump,
        cand.outer_exit_head,
        cand.inner_join_stmt,
        cand.inner_cond_stmt,
        cand.inner_switch,
        cand.inner_step_stmt,
        cand.inner_body_head,
        cand.inner_exit_head,
        cand.inner_entry_jump,
        cand.inner_backedge_jump,
    };
    for (stmt_ids) |sid| {
        if (@backingInt(sid) >= sc) return error.InvalidJoinStmt;
    }
    const local_ids = [_]LocalId{
        cand.outer_iv_local,
        cand.outer_limit_local,
        cand.outer_start_local,
        cand.outer_step_result_local,
        cand.inner_iv_local,
        cand.inner_limit_local,
        cand.inner_start_local,
        cand.inner_step_result_local,
    };
    for (local_ids) |lid| {
        if (@backingInt(lid) >= lc) return error.InvalidIvParam;
    }

    const spec = store.getProcSpec(cand.proc);
    if (!procEligible(spec)) return error.InvalidProcBody;
    const root = spec.body.get() orelse return error.InvalidProcBody;

    const oj_cf = store.getCFStmt(cand.outer_join_stmt);
    if (oj_cf != .join) return error.InvalidJoinStmt;
    const oj = oj_cf.join;
    if (@backingInt(oj.id) != @backingInt(cand.outer_join_id)) return error.InvalidJoinStmt;

    const ij_cf = store.getCFStmt(cand.inner_join_stmt);
    if (ij_cf != .join) return error.InvalidJoinStmt;
    const ij = ij_cf.join;
    if (@backingInt(ij.id) != @backingInt(cand.inner_join_id)) return error.InvalidJoinStmt;
    if (@backingInt(oj.id) == @backingInt(ij.id)) return error.InvalidJoinStmt;

    const o_params = store.getLocalSpan(oj.params);
    const i_params = store.getLocalSpan(ij.params);
    if (o_params.len < 2 or i_params.len != o_params.len) return error.InvalidJoinStmt;
    if (cand.outer_param_inits.len != o_params.len or cand.inner_param_inits.len != i_params.len) {
        return error.PlanMetadataMismatch;
    }
    if (cand.outer_iv_param_index >= o_params.len or cand.inner_iv_param_index >= i_params.len) {
        return error.InvalidIvParam;
    }
    if (@backingInt(GuardedList.at(o_params, cand.outer_iv_param_index)) != @backingInt(cand.outer_iv_local) or
        @backingInt(GuardedList.at(i_params, cand.inner_iv_param_index)) != @backingInt(cand.inner_iv_local))
    {
        return error.InvalidIvParam;
    }

    var o_pmap = std.AutoHashMap(u32, u32).init(allocator);
    defer o_pmap.deinit();
    var i_pmap = std.AutoHashMap(u32, u32).init(allocator);
    defer i_pmap.deinit();
    for (0..o_params.len) |i| {
        const op_l = GuardedList.at(o_params, i);
        if ((try o_pmap.getOrPut(@backingInt(op_l))).found_existing) return error.InvalidJoinStmt;
        o_pmap.putAssumeCapacity(@backingInt(op_l), @intCast(i));
    }
    for (0..i_params.len) |i| {
        const ip_l = GuardedList.at(i_params, i);
        if (o_pmap.contains(@backingInt(ip_l))) return error.InvalidJoinStmt;
        if ((try i_pmap.getOrPut(@backingInt(ip_l))).found_existing) return error.InvalidJoinStmt;
        i_pmap.putAssumeCapacity(@backingInt(ip_l), @intCast(i));
    }

    for (local_ids) |lid| {
        if (!isU64Local(store, layouts, lid)) return error.InvalidIvParam;
    }

    // 1) Independent procedure structural join scan + exact 2 jumps to outer and 2 jumps to inner,
    //    followed by a strictly flow-reachable CFG walk (never entering dead unreachable joins, P1-3).
    var proc_join_bodies = std.AutoHashMap(u32, CFStmtId).init(allocator);
    defer proc_join_bodies.deinit();
    var o_jumps: u32 = 0;
    var i_jumps: u32 = 0;
    {
        var seen_all = std.AutoHashMap(u32, void).init(allocator);
        defer seen_all.deinit();
        var stk: std.ArrayList(CFStmtId) = .empty;
        defer stk.deinit(allocator);
        try stk.append(allocator, root);
        while (stk.pop()) |sid| {
            if ((try seen_all.getOrPut(@backingInt(sid))).found_existing) continue;
            const cf = store.getCFStmt(sid);
            if (cf == .join) {
                try proc_join_bodies.put(@backingInt(cf.join.id), cf.join.body);
                try stk.append(allocator, cf.join.body);
            } else if (cf == .jump) {
                if (@backingInt(cf.jump.target) == @backingInt(oj.id)) o_jumps += 1;
                if (@backingInt(cf.jump.target) == @backingInt(ij.id)) i_jumps += 1;
            }
            const S = struct {
                alloc: Allocator,
                s: *std.ArrayList(CFStmtId),
                fn visit(ctx: @This(), succ: CFStmtId) Allocator.Error!void {
                    try ctx.s.append(ctx.alloc, succ);
                }
            };
            try BodyClone.forEachFlowSuccessor(store, cf, S{ .alloc = allocator, .s = &stk }, S.visit);
        }
    }
    if (o_jumps != 2 or i_jumps != 2) return error.NonSingleEntryOrBackedge;

    var proc_nodes: std.ArrayList(CFStmtId) = .empty;
    defer proc_nodes.deinit(allocator);
    var node_idx = std.AutoHashMap(u32, usize).init(allocator);
    defer node_idx.deinit();
    {
        var stk: std.ArrayList(CFStmtId) = .empty;
        defer stk.deinit(allocator);
        try stk.append(allocator, root);
        while (stk.pop()) |sid| {
            const gop = try node_idx.getOrPut(@backingInt(sid));
            if (gop.found_existing) continue;
            gop.value_ptr.* = proc_nodes.items.len;
            try proc_nodes.append(allocator, sid);
            const cf = store.getCFStmt(sid);
            // Follow ONLY real flow edges + `.jump` targets so unreachable dead joins
            // never enter the CFG or pollute dominators (P1-3).
            if (cf == .jump) {
                if (proc_join_bodies.get(@backingInt(cf.jump.target))) |jb| {
                    try stk.append(allocator, jb);
                }
            }
            const S = struct {
                alloc: Allocator,
                s: *std.ArrayList(CFStmtId),
                fn visit(ctx: @This(), succ: CFStmtId) Allocator.Error!void {
                    try ctx.s.append(ctx.alloc, succ);
                }
            };
            try BodyClone.forEachFlowSuccessor(store, cf, S{ .alloc = allocator, .s = &stk }, S.visit);
        }
    }
    const oj_idx = node_idx.get(@backingInt(cand.outer_join_stmt)) orelse return error.InvalidJoinStmt;
    const r_idx = node_idx.get(@backingInt(root)) orelse return error.InvalidProcBody;
    if (!node_idx.contains(@backingInt(cand.inner_join_stmt))) return error.InvalidJoinStmt;

    // 2) Independent iterative bitset dominator fixpoint + exact `d`-free kill scan at `oj_idx`.
    var dom = DomFacts.init(allocator);
    defer dom.deinit();
    {
        const n = proc_nodes.items.len;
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
        for (proc_nodes.items, 0..) |sid, u| {
            const cf = store.getCFStmt(sid);
            if (cf == .jump) {
                if (proc_join_bodies.get(@backingInt(cf.jump.target))) |jb| {
                    if (node_idx.get(@backingInt(jb))) |v| {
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
            try BodyClone.forEachFlowSuccessor(store, cf, E{ .alloc = allocator, .u = u, .m = &node_idx, .a = adj, .ra = radj }, E.visit);
        }

        const words = (n + 63) / 64;
        const dom_bits = try allocator.alloc(u64, n * words);
        defer allocator.free(dom_bits);
        @memset(dom_bits, ~@as(u64, 0));
        @memset(dom_bits[r_idx * words .. (r_idx + 1) * words], 0);
        dom_bits[r_idx * words + (r_idx / 64)] = @as(u64, 1) << @intCast(r_idx % 64);

        const tmp_row = try allocator.alloc(u64, words);
        defer allocator.free(tmp_row);
        var changed = true;
        while (changed) {
            changed = false;
            for (0..n) |u| {
                if (u == r_idx or radj[u].items.len == 0) continue;
                @memset(tmp_row, ~@as(u64, 0));
                for (radj[u].items) |p| {
                    const po = p * words;
                    for (0..words) |w| tmp_row[w] &= dom_bits[po + w];
                }
                tmp_row[u / 64] |= @as(u64, 1) << @intCast(u % 64);
                const uo = u * words;
                for (0..words) |w| {
                    if (dom_bits[uo + w] != tmp_row[w]) {
                        dom_bits[uo + w] = tmp_row[w];
                        changed = true;
                    }
                }
            }
        }

        const reaches = try allocator.alloc(bool, n);
        defer allocator.free(reaches);
        const kvis = try allocator.alloc(bool, n);
        defer allocator.free(kvis);
        var stk: std.ArrayList(usize) = .empty;
        defer stk.deinit(allocator);

        for (0..n) |d| {
            if (d == oj_idx) continue;
            if ((dom_bits[oj_idx * words + (d / 64)] & (@as(u64, 1) << @intCast(d % 64))) == 0) continue;
            const cf = store.getCFStmt(proc_nodes.items[d]);
            const FK = enum { none, alias, lit };
            var fk: FK = .none;
            var fkey: LocalId = undefined; // overwritten whenever fk != .none
            var fval: ?LocalId = null;
            var flit: i64 = 0;
            switch (cf) {
                .assign_literal => |lit| {
                    if (literalAsI64(store, lit.value)) |v| {
                        fk = .lit;
                        fkey = lit.target;
                        flit = v;
                    }
                },
                .assign_ref => |ar| {
                    if (ar.op.kind == .local) {
                        fk = .alias;
                        fkey = ar.target;
                        fval = ar.op.source;
                    }
                },
                .set_local => |sl| {
                    fk = .alias;
                    fkey = sl.target;
                    fval = sl.value;
                },
                .assign_low_level,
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

            @memset(reaches, false);
            stk.clearRetainingCapacity();
            reaches[oj_idx] = true;
            try stk.append(allocator, oj_idx);
            while (stk.pop()) |u| {
                for (radj[u].items) |p| {
                    if (p == d or reaches[p]) continue;
                    reaches[p] = true;
                    try stk.append(allocator, p);
                }
            }

            @memset(kvis, false);
            stk.clearRetainingCapacity();
            for (adj[d].items) |v| {
                if (v != d and reaches[v] and !kvis[v]) {
                    kvis[v] = true;
                    try stk.append(allocator, v);
                }
            }
            var killed = false;
            while (stk.pop()) |u| {
                if (u != oj_idx) {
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
                    BodyClone.forEachStmtDef(store, store.getCFStmt(proc_nodes.items[u]), KC{ .k = @backingInt(fkey), .v = if (fval) |vl| @backingInt(vl) else null, .hit = &killed }, KC.note);
                    if (killed) break;
                }
                for (adj[u].items) |v| {
                    if (v != d and reaches[v] and !kvis[v]) {
                        kvis[v] = true;
                        try stk.append(allocator, v);
                    }
                }
            }
            if (killed) continue;

            switch (fk) {
                .alias => try dom.alias_of.put(@backingInt(fkey), fval.?),
                .lit => try dom.int_literals.put(@backingInt(fkey), flit),
                .none => unreachable, // guarded by `if (fk == .none) continue` above
            }
        }
    }

    // 3) Verify `oj.remainder` -> `outer_entry_jump` and exact `outer_param_inits`.
    var o_captured = std.AutoHashMap(u32, void).init(allocator);
    defer o_captured.deinit();
    const d_o_inits = try allocator.alloc(?LocalId, o_params.len);
    defer allocator.free(d_o_inits);
    @memset(d_o_inits, null);
    {
        var cur = oj.remainder;
        var found = false;
        var step: u32 = 0;
        while (step < 256) : (step += 1) {
            const cf = store.getCFStmt(cur);
            switch (cf) {
                .set_local => |sl| {
                    const pidx = o_pmap.get(@backingInt(sl.target)) orelse return error.NonSingleEntryOrBackedge;
                    if (d_o_inits[pidx] != null or o_pmap.contains(@backingInt(sl.value))) return error.NonSingleEntryOrBackedge;
                    d_o_inits[pidx] = sl.value;
                    try o_captured.put(@backingInt(sl.value), {});
                    try dom.killLocal(allocator, sl.target);
                    try dom.alias_of.put(@backingInt(sl.target), sl.value);
                    cur = sl.next;
                },
                .assign_literal => |lit| {
                    if (o_pmap.contains(@backingInt(lit.target)) or o_captured.contains(@backingInt(lit.target))) {
                        return error.NonSingleEntryOrBackedge;
                    }
                    try dom.killLocal(allocator, lit.target);
                    if (literalAsI64(store, lit.value)) |v| try dom.int_literals.put(@backingInt(lit.target), v);
                    cur = lit.next;
                },
                .assign_ref => |ar| {
                    if (ar.op.kind != .local or ar.extra != .none) return error.NonSingleEntryOrBackedge;
                    if (o_pmap.contains(@backingInt(ar.target)) or o_captured.contains(@backingInt(ar.target))) {
                        return error.NonSingleEntryOrBackedge;
                    }
                    // Capture `ar.op.source` so `inner_body` cannot clobber it across 3-level outer iterations (P0-7).
                    try o_captured.put(@backingInt(ar.op.source), {});
                    try dom.killLocal(allocator, ar.target);
                    try dom.alias_of.put(@backingInt(ar.target), ar.op.source);
                    cur = ar.next;
                },
                .jump => |jp| {
                    if (@backingInt(jp.target) != @backingInt(oj.id) or @backingInt(cur) != @backingInt(cand.outer_entry_jump)) {
                        return error.NonSingleEntryOrBackedge;
                    }
                    found = true;
                    break;
                },
                .assign_low_level,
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
                => return error.NonSingleEntryOrBackedge,
            }
        }
        if (!found) return error.NonSingleEntryOrBackedge;
    }
    for (d_o_inits, 0..) |mi, idx| {
        const v = mi orelse return error.NonSingleEntryOrBackedge;
        if (@backingInt(v) != @backingInt(cand.outer_param_inits[idx])) return error.PlanMetadataMismatch;
    }
    if (@backingInt(cand.outer_param_inits[cand.outer_iv_param_index]) != @backingInt(cand.outer_start_local)) {
        return error.PlanMetadataMismatch;
    }

    for (0..i_params.len) |i| {
        if (o_captured.contains(@backingInt(GuardedList.at(i_params, i)))) return error.InvalidJoinStmt;
    }

    // 4) Verify outer and inner headers independently.
    const ohdr = parseLoopHeader(store, layouts, oj.body, &o_pmap) orelse return error.InvalidConditionStmt;
    if (@backingInt(ohdr.cond_stmt) != @backingInt(cand.outer_cond_stmt) or
        @backingInt(ohdr.switch_stmt) != @backingInt(cand.outer_switch) or
        ohdr.true_is_branch != cand.outer_true_is_branch or
        ohdr.iv_param_index != cand.outer_iv_param_index or
        @backingInt(ohdr.iv_local) != @backingInt(cand.outer_iv_local) or
        @backingInt(ohdr.limit_local) != @backingInt(cand.outer_limit_local) or
        @backingInt(ohdr.exit_head) != @backingInt(cand.outer_exit_head))
    {
        return error.InvalidHeaderSwitch;
    }

    // 5) Independently walk outer prefix up to `cand.inner_join_stmt`.
    var d_prefix: std.ArrayList(CFStmtId) = .empty;
    defer d_prefix.deinit(allocator);
    var nest_defs = std.AutoHashMap(u32, void).init(allocator);
    defer nest_defs.deinit();
    var pref_lits = std.AutoHashMap(u32, i64).init(allocator);
    defer pref_lits.deinit();
    {
        var cur = ohdr.body_head;
        var reached_inner = false;
        var step: u32 = 0;
        while (step < 128) : (step += 1) {
            if (@backingInt(cur) == @backingInt(cand.inner_join_stmt)) {
                reached_inner = true;
                break;
            }
            const cf = store.getCFStmt(cur);
            switch (cf) {
                .assign_literal => |lit| {
                    if (o_pmap.contains(@backingInt(lit.target)) or
                        i_pmap.contains(@backingInt(lit.target)) or
                        @backingInt(lit.target) == @backingInt(cand.outer_limit_local) or
                        @backingInt(lit.target) == @backingInt(ohdr.cond_local) or
                        o_captured.contains(@backingInt(lit.target)))
                    {
                        return error.InvalidBodyStatement;
                    }
                    if ((try nest_defs.getOrPut(@backingInt(lit.target))).found_existing) return error.InvalidBodyStatement;
                    if (literalAsI64(store, lit.value)) |v| try pref_lits.put(@backingInt(lit.target), v);
                    try d_prefix.append(allocator, cur);
                    cur = lit.next;
                },
                .assign_ref => |ar| {
                    if (ar.op.kind != .local or ar.extra != .none) return error.InvalidBodyStatement;
                    if (o_pmap.contains(@backingInt(ar.target)) or
                        i_pmap.contains(@backingInt(ar.target)) or
                        @backingInt(ar.target) == @backingInt(cand.outer_limit_local) or
                        @backingInt(ar.target) == @backingInt(ohdr.cond_local) or
                        o_captured.contains(@backingInt(ar.target)))
                    {
                        return error.InvalidBodyStatement;
                    }
                    if (o_pmap.contains(@backingInt(ar.op.source)) and @backingInt(ar.op.source) != @backingInt(cand.outer_iv_local)) {
                        return error.InvalidBodyStatement;
                    }
                    if ((try nest_defs.getOrPut(@backingInt(ar.target))).found_existing) return error.InvalidBodyStatement;
                    try d_prefix.append(allocator, cur);
                    cur = ar.next;
                },
                .assign_low_level => |ll| {
                    if (ll.extra != .none) return error.InvalidBodyStatement;
                    if (o_pmap.contains(@backingInt(ll.target)) or
                        i_pmap.contains(@backingInt(ll.target)) or
                        @backingInt(ll.target) == @backingInt(cand.outer_limit_local) or
                        @backingInt(ll.target) == @backingInt(ohdr.cond_local) or
                        o_captured.contains(@backingInt(ll.target)))
                    {
                        return error.InvalidBodyStatement;
                    }
                    if (!isU64Local(store, layouts, ll.target) or (!isNonTrappingIndexAddOp(ll.op) and !isNonTrappingIndexMulOp(ll.op))) {
                        return error.InvalidBodyStatement;
                    }
                    const args = store.getLocalSpan(ll.args);
                    if (args.len != 2) return error.InvalidBodyStatement;
                    for (0..2) |ai| {
                        const a = GuardedList.at(args, ai);
                        if (!isU64Local(store, layouts, a)) return error.InvalidBodyStatement;
                        if (o_pmap.contains(@backingInt(a)) and @backingInt(a) != @backingInt(cand.outer_iv_local)) return error.InvalidBodyStatement;
                    }
                    if ((try nest_defs.getOrPut(@backingInt(ll.target))).found_existing) return error.InvalidBodyStatement;
                    try d_prefix.append(allocator, cur);
                    cur = ll.next;
                },
                .set_local,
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
                => return error.NotPerfectNest,
            }
        }
        if (!reached_inner) return error.NotPerfectNest;
    }

    // 6) Verify `ij.remainder` -> `inner_entry_jump` and exact `inner_param_inits`.
    const d_i_inits = try allocator.alloc(?LocalId, i_params.len);
    defer allocator.free(d_i_inits);
    @memset(d_i_inits, null);
    {
        var cur = ij.remainder;
        var found = false;
        var step: u32 = 0;
        while (step < 128) : (step += 1) {
            const cf = store.getCFStmt(cur);
            switch (cf) {
                .set_local => |sl| {
                    const pidx = i_pmap.get(@backingInt(sl.target)) orelse return error.NotPerfectNest;
                    if (d_i_inits[pidx] != null or i_pmap.contains(@backingInt(sl.value))) return error.NotPerfectNest;
                    d_i_inits[pidx] = sl.value;
                    cur = sl.next;
                },
                .jump => |jp| {
                    if (@backingInt(jp.target) != @backingInt(ij.id) or @backingInt(cur) != @backingInt(cand.inner_entry_jump)) {
                        return error.NonSingleEntryOrBackedge;
                    }
                    found = true;
                    break;
                },
                .assign_literal,
                .assign_ref,
                .assign_low_level,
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
                => return error.NotPerfectNest,
            }
        }
        if (!found) return error.NonSingleEntryOrBackedge;
    }
    for (d_i_inits, 0..) |mi, idx| {
        const v = mi orelse return error.NotPerfectNest;
        if (@backingInt(v) != @backingInt(cand.inner_param_inits[idx])) return error.PlanMetadataMismatch;
    }
    if (@backingInt(cand.inner_param_inits[cand.inner_iv_param_index]) != @backingInt(cand.inner_start_local)) {
        return error.PlanMetadataMismatch;
    }

    const ihdr = parseLoopHeader(store, layouts, ij.body, &i_pmap) orelse return error.InvalidConditionStmt;
    if (@backingInt(ihdr.cond_stmt) != @backingInt(cand.inner_cond_stmt) or
        @backingInt(ihdr.switch_stmt) != @backingInt(cand.inner_switch) or
        ihdr.true_is_branch != cand.inner_true_is_branch or
        ihdr.iv_param_index != cand.inner_iv_param_index or
        @backingInt(ihdr.iv_local) != @backingInt(cand.inner_iv_local) or
        @backingInt(ihdr.limit_local) != @backingInt(cand.inner_limit_local) or
        @backingInt(ihdr.body_head) != @backingInt(cand.inner_body_head) or
        @backingInt(ihdr.exit_head) != @backingInt(cand.inner_exit_head))
    {
        return error.InvalidHeaderSwitch;
    }

    // Rectangular bounds & header condition disjointness checks (M1, P0-5, P0-6).
    if (o_pmap.contains(@backingInt(cand.inner_start_local)) or i_pmap.contains(@backingInt(cand.inner_start_local)) or nest_defs.contains(@backingInt(cand.inner_start_local)) or
        o_pmap.contains(@backingInt(cand.inner_limit_local)) or i_pmap.contains(@backingInt(cand.inner_limit_local)) or nest_defs.contains(@backingInt(cand.inner_limit_local)))
    {
        return error.NonRectangularBounds;
    }
    if (i_pmap.contains(@backingInt(cand.outer_limit_local)) or i_pmap.contains(@backingInt(cand.outer_start_local))) {
        return error.NonRectangularBounds;
    }
    if (@backingInt(ohdr.cond_local) == @backingInt(ihdr.cond_local)) return error.InvalidHeaderSwitch;
    for ([_]LocalId{ ohdr.cond_local, ihdr.cond_local }) |cl| {
        const cr = @backingInt(cl);
        if (o_pmap.contains(cr) or i_pmap.contains(cr) or
            o_captured.contains(cr) or nest_defs.contains(cr) or
            cr == @backingInt(cand.outer_limit_local) or cr == @backingInt(cand.inner_limit_local) or
            cr == @backingInt(cand.outer_start_local) or cr == @backingInt(cand.inner_start_local))
        {
            return error.InvalidHeaderSwitch;
        }
    }

    // Verify 1-to-1 carried param pairing.
    const o2i = try allocator.alloc(?u32, o_params.len);
    defer allocator.free(o2i);
    @memset(o2i, null);
    const i2o = try allocator.alloc(?u32, i_params.len);
    defer allocator.free(i2o);
    @memset(i2o, null);
    var carried_inner = std.AutoHashMap(u32, void).init(allocator);
    defer carried_inner.deinit();
    for (0..i_params.len) |i_idx| {
        if (i_idx == cand.inner_iv_param_index) continue;
        const o_idx = o_pmap.get(@backingInt(cand.inner_param_inits[i_idx])) orelse return error.NotPerfectNest;
        if (o_idx == cand.outer_iv_param_index or o2i[o_idx] != null) return error.NotPerfectNest;
        o2i[o_idx] = @intCast(i_idx);
        i2o[i_idx] = o_idx;
        try carried_inner.put(@backingInt(GuardedList.at(i_params, i_idx)), {});
    }

    // 7) Verify `inner_exit_head` -> `outer_backedge_jump` and `outer_step_stmt` in strict order (P0-2, P0-3, P0-4).
    var exit_defs = std.AutoHashMap(u32, void).init(allocator);
    defer exit_defs.deinit();
    var exit_lits = std.AutoHashMap(u32, i64).init(allocator);
    defer exit_lits.deinit();
    var exit_def_pos = std.AutoHashMap(u32, usize).init(allocator);
    defer exit_def_pos.deinit();
    var ostep_one_cand_opt: ?LocalId = null;
    {
        const o_next = try allocator.alloc(?LocalId, o_params.len);
        defer allocator.free(o_next);
        @memset(o_next, null);
        const o_set_pos = try allocator.alloc(?usize, o_params.len);
        defer allocator.free(o_set_pos);
        @memset(o_set_pos, null);
        var exit_lit_local: ?LocalId = null;
        var ostep_pos: usize = 0;

        var cur = cand.inner_exit_head;
        var pos: usize = 0;
        var found_ob = false;
        var found_ostep = false;
        var step: u32 = 0;
        while (step < 128) : (step += 1) {
            const cf = store.getCFStmt(cur);
            switch (cf) {
                .assign_literal => |lit| {
                    if (exit_lit_local != null) return error.NotPerfectNest;
                    if (!isU64Local(store, layouts, lit.target)) return error.NotPerfectNest;
                    if (literalAsI64(store, lit.value) != 1) return error.NotPerfectNest;
                    const tr = @backingInt(lit.target);
                    if (o_pmap.contains(tr) or i_pmap.contains(tr) or
                        nest_defs.contains(tr) or o_captured.contains(tr) or
                        tr == @backingInt(cand.outer_limit_local) or tr == @backingInt(cand.inner_limit_local) or
                        tr == @backingInt(cand.outer_start_local) or tr == @backingInt(cand.inner_start_local) or
                        tr == @backingInt(ohdr.cond_local) or tr == @backingInt(ihdr.cond_local))
                    {
                        return error.NotPerfectNest;
                    }
                    if ((try exit_defs.getOrPut(tr)).found_existing) return error.NotPerfectNest;
                    try exit_lits.put(tr, 1);
                    try exit_def_pos.put(tr, pos);
                    exit_lit_local = lit.target;
                    pos += 1;
                    cur = lit.next;
                },
                .assign_low_level => |ll| {
                    if (found_ostep or @backingInt(cur) != @backingInt(cand.outer_step_stmt)) return error.InvalidInductionStep;
                    if (!isNonTrappingStepOp(ll.op) or ll.extra != .none or @backingInt(ll.target) != @backingInt(cand.outer_step_result_local)) {
                        return error.InvalidInductionStep;
                    }
                    const tr = @backingInt(ll.target);
                    if (o_pmap.contains(tr) or i_pmap.contains(tr) or
                        nest_defs.contains(tr) or o_captured.contains(tr) or
                        tr == @backingInt(cand.outer_limit_local) or tr == @backingInt(cand.inner_limit_local) or
                        tr == @backingInt(cand.outer_start_local) or tr == @backingInt(cand.inner_start_local) or
                        tr == @backingInt(ohdr.cond_local) or tr == @backingInt(ihdr.cond_local))
                    {
                        return error.InvalidInductionStep;
                    }
                    const args = store.getLocalSpan(ll.args);
                    if (args.len != 2) return error.InvalidInductionStep;
                    const a0 = GuardedList.at(args, 0);
                    const a1 = GuardedList.at(args, 1);
                    const oc = if (@backingInt(a0) == @backingInt(cand.outer_iv_local) and @backingInt(a1) != @backingInt(cand.outer_iv_local))
                        a1
                    else if (@backingInt(a1) == @backingInt(cand.outer_iv_local) and @backingInt(a0) != @backingInt(cand.outer_iv_local))
                        a0
                    else
                        return error.InvalidInductionStep;
                    if (!isU64Local(store, layouts, oc)) return error.InvalidInductionStep;
                    if ((try exit_defs.getOrPut(tr)).found_existing) return error.InvalidInductionStep;
                    try exit_def_pos.put(tr, pos);
                    found_ostep = true;
                    ostep_pos = pos;
                    ostep_one_cand_opt = oc;
                    pos += 1;
                    cur = ll.next;
                },
                .set_local => |sl| {
                    const oi = o_pmap.get(@backingInt(sl.target)) orelse return error.NotPerfectNest;
                    if (o_next[oi] != null) return error.NotPerfectNest;
                    o_next[oi] = sl.value;
                    o_set_pos[oi] = pos;
                    pos += 1;
                    cur = sl.next;
                },
                .jump => |jp| {
                    if (@backingInt(jp.target) != @backingInt(oj.id) or @backingInt(cur) != @backingInt(cand.outer_backedge_jump)) {
                        return error.NonSingleEntryOrBackedge;
                    }
                    found_ob = true;
                    break;
                },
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
                => return error.NotPerfectNest,
            }
        }
        if (!found_ob or !found_ostep) return error.InvalidInductionStep;
        if (exit_lit_local) |el| {
            if (@backingInt(el) != @backingInt(ostep_one_cand_opt.?)) return error.InvalidInductionStep;
            if (exit_def_pos.get(@backingInt(el)).? >= ostep_pos) return error.InvalidInductionStep;
        }
        for (o_next, 0..) |mn, oi| {
            const v = mn orelse return error.NotPerfectNest;
            if (oi == cand.outer_iv_param_index) {
                if (@backingInt(v) != @backingInt(cand.outer_step_result_local)) return error.InvalidInductionStep;
                if (ostep_pos >= o_set_pos[oi].?) return error.InvalidInductionStep;
            } else {
                const ii = o2i[oi] orelse return error.NotPerfectNest;
                if (@backingInt(v) != @backingInt(GuardedList.at(i_params, ii))) return error.NotPerfectNest;
            }
        }
    }
    const ostep_one_cand = ostep_one_cand_opt.?;

    // 8) Independently walk `inner_body_head` -> `inner_backedge_jump`, verifying all ops,
    //    def-before-use, exit liveness, affine indices, injectivity, non-aliasing, and profitability.
    var ib_all: std.ArrayList(CFStmtId) = .empty;
    defer ib_all.deinit(allocator);
    var ib_def_pos = std.AutoHashMap(u32, usize).init(allocator);
    defer ib_def_pos.deinit();
    var ib_lits = std.AutoHashMap(u32, i64).init(allocator);
    defer ib_lits.deinit();
    const i_next = try allocator.alloc(?LocalId, i_params.len);
    defer allocator.free(i_next);
    @memset(i_next, null);
    const i_set_pos = try allocator.alloc(?usize, i_params.len);
    defer allocator.free(i_set_pos);
    @memset(i_set_pos, null);
    var found_ib = false;
    {
        var cur = cand.inner_body_head;
        var step: u32 = 0;
        while (step < 512) : (step += 1) {
            const cf = store.getCFStmt(cur);
            const pos = ib_all.items.len;
            switch (cf) {
                .assign_low_level => |ll| {
                    if (ll.extra != .none) return error.InvalidBodyStatement;
                    if (o_pmap.contains(@backingInt(ll.target)) or i_pmap.contains(@backingInt(ll.target)) or
                        @backingInt(ll.target) == @backingInt(cand.outer_limit_local) or @backingInt(ll.target) == @backingInt(cand.inner_limit_local) or
                        @backingInt(ll.target) == @backingInt(cand.outer_start_local) or @backingInt(ll.target) == @backingInt(cand.inner_start_local) or
                        @backingInt(ll.target) == @backingInt(ohdr.cond_local) or @backingInt(ll.target) == @backingInt(ihdr.cond_local) or
                        o_captured.contains(@backingInt(ll.target)) or nest_defs.contains(@backingInt(ll.target)) or exit_defs.contains(@backingInt(ll.target)))
                    {
                        return error.InvalidBodyStatement;
                    }
                    try nest_defs.put(@backingInt(ll.target), {});
                    try ib_def_pos.put(@backingInt(ll.target), pos);
                    try ib_all.append(allocator, cur);
                    cur = ll.next;
                },
                .assign_literal => |lit| {
                    if (o_pmap.contains(@backingInt(lit.target)) or i_pmap.contains(@backingInt(lit.target)) or
                        @backingInt(lit.target) == @backingInt(cand.outer_limit_local) or @backingInt(lit.target) == @backingInt(cand.inner_limit_local) or
                        @backingInt(lit.target) == @backingInt(cand.outer_start_local) or @backingInt(lit.target) == @backingInt(cand.inner_start_local) or
                        @backingInt(lit.target) == @backingInt(ohdr.cond_local) or @backingInt(lit.target) == @backingInt(ihdr.cond_local) or
                        o_captured.contains(@backingInt(lit.target)) or nest_defs.contains(@backingInt(lit.target)) or exit_defs.contains(@backingInt(lit.target)))
                    {
                        return error.InvalidBodyStatement;
                    }
                    try nest_defs.put(@backingInt(lit.target), {});
                    try ib_def_pos.put(@backingInt(lit.target), pos);
                    if (literalAsI64(store, lit.value)) |v| try ib_lits.put(@backingInt(lit.target), v);
                    try ib_all.append(allocator, cur);
                    cur = lit.next;
                },
                .assign_ref => |ar| {
                    if (ar.op.kind != .local or ar.extra != .none) return error.InvalidBodyStatement;
                    if (o_pmap.contains(@backingInt(ar.target)) or i_pmap.contains(@backingInt(ar.target)) or
                        @backingInt(ar.target) == @backingInt(cand.outer_limit_local) or @backingInt(ar.target) == @backingInt(cand.inner_limit_local) or
                        @backingInt(ar.target) == @backingInt(cand.outer_start_local) or @backingInt(ar.target) == @backingInt(cand.inner_start_local) or
                        @backingInt(ar.target) == @backingInt(ohdr.cond_local) or @backingInt(ar.target) == @backingInt(ihdr.cond_local) or
                        o_captured.contains(@backingInt(ar.target)) or nest_defs.contains(@backingInt(ar.target)) or exit_defs.contains(@backingInt(ar.target)))
                    {
                        return error.InvalidBodyStatement;
                    }
                    try nest_defs.put(@backingInt(ar.target), {});
                    try ib_def_pos.put(@backingInt(ar.target), pos);
                    try ib_all.append(allocator, cur);
                    cur = ar.next;
                },
                .set_local => |sl| {
                    const pi = i_pmap.get(@backingInt(sl.target)) orelse return error.InvalidBodyStatement;
                    if (i_next[pi] != null or i_pmap.contains(@backingInt(sl.value)) or o_pmap.contains(@backingInt(sl.value))) {
                        return error.InvalidBodyStatement;
                    }
                    i_next[pi] = sl.value;
                    i_set_pos[pi] = pos;
                    try ib_all.append(allocator, cur);
                    cur = sl.next;
                },
                .jump => |jp| {
                    if (@backingInt(jp.target) != @backingInt(ij.id) or @backingInt(cur) != @backingInt(cand.inner_backedge_jump)) {
                        return error.NonSingleEntryOrBackedge;
                    }
                    found_ib = true;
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
    if (!found_ib) return error.NonSingleEntryOrBackedge;
    for (i_next) |mn| {
        if (mn == null) return error.InvalidBodyStatement;
    }
    if (@backingInt(i_next[cand.inner_iv_param_index].?) != @backingInt(cand.inner_step_result_local)) {
        return error.InvalidInductionStep;
    }

    // Validate `ostep_one_cand` AFTER collecting ALL `nest_defs` (outer_prefix + inner_body) (P0-4).
    {
        const oraw = @backingInt(ostep_one_cand);
        if (o_pmap.contains(oraw) or i_pmap.contains(oraw)) return error.InvalidInductionStep;
        const olv = if (exit_defs.contains(oraw))
            (exit_lits.get(oraw) orelse return error.InvalidInductionStep)
        else if (pref_lits.get(oraw)) |pl|
            pl
        else if (!nest_defs.contains(oraw))
            (dom.int_literals.get(oraw) orelse return error.InvalidInductionStep)
        else
            return error.InvalidInductionStep;
        if (olv != 1) return error.InvalidInductionStep;
    }

    var istep_pos: ?usize = null;
    var istep_one: ?LocalId = null;
    for (ib_all.items, 0..) |sid, pos| {
        if (@backingInt(sid) != @backingInt(cand.inner_step_stmt)) continue;
        const cf = store.getCFStmt(sid);
        if (cf != .assign_low_level) return error.InvalidInductionStep;
        const ll = cf.assign_low_level;
        if (!isNonTrappingStepOp(ll.op) or @backingInt(ll.target) != @backingInt(cand.inner_step_result_local)) {
            return error.InvalidInductionStep;
        }
        const args = store.getLocalSpan(ll.args);
        if (args.len != 2) return error.InvalidInductionStep;
        const a0 = GuardedList.at(args, 0);
        const a1 = GuardedList.at(args, 1);
        const oc = if (@backingInt(a0) == @backingInt(cand.inner_iv_local) and @backingInt(a1) != @backingInt(cand.inner_iv_local))
            a1
        else if (@backingInt(a1) == @backingInt(cand.inner_iv_local) and @backingInt(a0) != @backingInt(cand.inner_iv_local))
            a0
        else
            return error.InvalidInductionStep;
        if (!isU64Local(store, layouts, oc)) return error.InvalidInductionStep;
        const iraw = @backingInt(oc);
        if (o_pmap.contains(iraw) or i_pmap.contains(iraw) or exit_defs.contains(iraw)) {
            return error.InvalidInductionStep;
        }
        const lv = if (ib_def_pos.get(iraw)) |dp| blk: {
            if (dp >= pos) return error.InvalidInductionStep;
            break :blk ib_lits.get(iraw) orelse return error.InvalidInductionStep;
        } else if (pref_lits.get(iraw)) |pl|
            pl
        else if (!nest_defs.contains(iraw))
            (dom.int_literals.get(iraw) orelse return error.InvalidInductionStep)
        else
            return error.InvalidInductionStep;
        if (lv != 1) return error.InvalidInductionStep;
        istep_pos = pos;
        istep_one = oc;
        break;
    }
    const valid_istep_pos = istep_pos orelse return error.InvalidInductionStep;
    if (valid_istep_pos >= i_set_pos[cand.inner_iv_param_index].?) return error.InvalidInductionStep;

    // Execution-order def-before-use check (forbidding reads of `exit_defs`, `cond_o`, `cond_i`, P0-2, P0-6).
    {
        var seen = std.AutoHashMap(u32, void).init(allocator);
        defer seen.deinit();
        for (d_prefix.items) |sid| {
            const cf = store.getCFStmt(sid);
            var bad = false;
            const PC = struct {
                all: *const std.AutoHashMap(u32, void),
                ex: *const std.AutoHashMap(u32, void),
                now: *const std.AutoHashMap(u32, void),
                im: *const std.AutoHashMap(u32, u32),
                co: u32,
                ci: u32,
                b: *bool,
                fn note(ctx: @This(), l: LocalId) void {
                    const r = @backingInt(l);
                    if (ctx.im.contains(r) or ctx.ex.contains(r) or r == ctx.co or r == ctx.ci) ctx.b.* = true;
                    if (ctx.all.contains(r) and !ctx.now.contains(r)) ctx.b.* = true;
                }
            };
            BodyClone.forEachStmtRead(store, cf, PC{
                .all = &nest_defs,
                .ex = &exit_defs,
                .now = &seen,
                .im = &i_pmap,
                .co = @backingInt(ohdr.cond_local),
                .ci = @backingInt(ihdr.cond_local),
                .b = &bad,
            }, PC.note);
            if (bad) return error.AliasingOrHazardViolation;
            if (BodyClone.definedTarget(cf)) |t| try seen.put(@backingInt(t), {});
        }
        const clob = try allocator.alloc(bool, i_params.len);
        defer allocator.free(clob);
        @memset(clob, false);
        for (ib_all.items) |sid| {
            const cf = store.getCFStmt(sid);
            var bad = false;
            const IC = struct {
                all: *const std.AutoHashMap(u32, void),
                ex: *const std.AutoHashMap(u32, void),
                now: *const std.AutoHashMap(u32, void),
                om: *const std.AutoHashMap(u32, u32),
                im: *const std.AutoHashMap(u32, u32),
                ivo: u32,
                co: u32,
                ci: u32,
                cl: []const bool,
                sr: u32,
                sl: bool,
                b: *bool,
                fn note(ctx: @This(), l: LocalId) void {
                    const r = @backingInt(l);
                    if (ctx.om.contains(r) and r != ctx.ivo) ctx.b.* = true;
                    if (ctx.ex.contains(r) or r == ctx.co or r == ctx.ci) ctx.b.* = true;
                    if (ctx.im.get(r)) |pi| {
                        if (ctx.cl[pi]) ctx.b.* = true;
                    }
                    if (ctx.all.contains(r) and !ctx.now.contains(r)) ctx.b.* = true;
                    if (!ctx.sl and r == ctx.sr) ctx.b.* = true;
                }
            };
            BodyClone.forEachStmtRead(store, cf, IC{
                .all = &nest_defs,
                .ex = &exit_defs,
                .now = &seen,
                .om = &o_pmap,
                .im = &i_pmap,
                .ivo = @backingInt(cand.outer_iv_local),
                .co = @backingInt(ohdr.cond_local),
                .ci = @backingInt(ihdr.cond_local),
                .cl = clob,
                .sr = @backingInt(cand.inner_step_result_local),
                .sl = (cf == .set_local),
                .b = &bad,
            }, IC.note);
            if (bad) return error.AliasingOrHazardViolation;
            if (cf == .set_local) {
                clob[i_pmap.get(@backingInt(cf.set_local.target)).?] = true;
            } else if (BodyClone.definedTarget(cf)) |t| {
                try seen.put(@backingInt(t), {});
            }
        }
    }

    // Exit-region liveness check (including `cond_o` and `cond_i`, P0-6).
    {
        var forb = std.AutoHashMap(u32, void).init(allocator);
        defer forb.deinit();
        try forb.put(@backingInt(cand.outer_iv_local), {});
        try forb.put(@backingInt(ohdr.cond_local), {});
        try forb.put(@backingInt(ihdr.cond_local), {});
        for (0..i_params.len) |i| try forb.put(@backingInt(GuardedList.at(i_params, i)), {});
        var nit = nest_defs.keyIterator();
        while (nit.next()) |kp| try forb.put(kp.*, {});
        var eit = exit_defs.keyIterator();
        while (eit.next()) |kp| try forb.put(kp.*, {});
        if (try exitRegionReadsAny(allocator, store, cand.outer_exit_head, cand.outer_join_stmt, &proc_join_bodies, &forb)) {
            return error.LiveOutLoopLocal;
        }
    }

    // Re-derive affine accesses, stores, reductions, scores, kind, and assert exact equality!
    var af_map = std.AutoHashMap(u32, AffineIndex).init(allocator);
    defer af_map.deinit();
    for (d_prefix.items) |sid| {
        try updateAffineMapForStmt(store, layouts, store.getCFStmt(sid), cand.outer_iv_local, cand.inner_iv_local, &af_map, &nest_defs, &exit_defs, &carried_inner, &dom);
    }

    var dst_im = std.AutoHashMap(u32, u32).init(allocator);
    defer dst_im.deinit();
    var acc_im = std.AutoHashMap(u32, u32).init(allocator);
    defer acc_im.deinit();
    for (0..i_params.len) |ii| {
        if (ii == cand.inner_iv_param_index) continue;
        const ip = GuardedList.at(i_params, ii);
        const op_l = GuardedList.at(o_params, i2o[ii].?);
        const ilay = store.getLocal(ip).layout_idx;
        if (ilay != store.getLocal(op_l).layout_idx) return error.NotPerfectNest;
        if (ElemKind.fromListLayout(layouts, ilay) != null) {
            try dst_im.put(@backingInt(ip), @intCast(ii));
        } else if (ElemKind.fromScalarLayout(layouts, ilay) != null) {
            try acc_im.put(@backingInt(ip), @intCast(ii));
        } else {
            return error.InvalidBodyStatement;
        }
    }

    var skip_i1 = false;
    if (istep_one) |ol| {
        if (ib_def_pos.contains(@backingInt(ol))) {
            var uo = false;
            for (ib_all.items) |sid| {
                if (@backingInt(sid) == @backingInt(cand.inner_step_stmt)) continue;
                const UC = struct {
                    n: u32,
                    h: *bool,
                    fn note(ctx: @This(), l: LocalId) void {
                        if (@backingInt(l) == ctx.n) ctx.h.* = true;
                    }
                };
                BodyClone.forEachStmtRead(store, store.getCFStmt(sid), UC{ .n = @backingInt(ol), .h = &uo }, UC.note);
                if (uo) break;
            }
            skip_i1 = !uo;
        }
    }

    var d_loads: std.ArrayList(LoadAccess) = .empty;
    defer d_loads.deinit(allocator);
    var d_stores: std.ArrayList(StoreAccess) = .empty;
    defer d_stores.deinit(allocator);
    var d_reds: std.ArrayList(ReductionCarry) = .empty;
    defer d_reds.deinit(allocator);
    var d_body: std.ArrayList(CFStmtId) = .empty;
    defer d_body.deinit(allocator);
    const d_handled = try allocator.alloc(bool, i_params.len);
    defer allocator.free(d_handled);
    @memset(d_handled, false);
    d_handled[cand.inner_iv_param_index] = true;

    var d_dst_wr = std.AutoHashMap(u32, void).init(allocator);
    defer d_dst_wr.deinit();
    var d_dst_la = std.AutoHashMap(u32, AffineIndex).init(allocator);
    defer d_dst_la.deinit();
    var d_acc_used = std.AutoHashMap(u32, void).init(allocator);
    defer d_acc_used.deinit();

    for (ib_all.items) |sid| {
        if (@backingInt(sid) == @backingInt(cand.inner_step_stmt)) continue;
        const cf = store.getCFStmt(sid);
        if (cf == .set_local) continue;
        if (cf == .assign_literal and skip_i1) {
            if (istep_one) |ol| {
                if (@backingInt(cf.assign_literal.target) == @backingInt(ol)) continue;
            }
        }
        try updateAffineMapForStmt(store, layouts, cf, cand.outer_iv_local, cand.inner_iv_local, &af_map, &nest_defs, &exit_defs, &carried_inner, &dom);
        switch (cf) {
            .assign_literal => try d_body.append(allocator, sid),
            .assign_ref => |ar| {
                if (acc_im.contains(@backingInt(ar.op.source)) or dst_im.contains(@backingInt(ar.op.source))) return error.InvalidBodyStatement;
                try d_body.append(allocator, sid);
            },
            .assign_low_level => |ll| {
                const args = store.getLocalSpan(ll.args);
                if (ll.op == .list_get_unsafe) {
                    if (args.len != 2) return error.NonAffineOrNonInjectiveAccess;
                    const list_l = GuardedList.at(args, 0);
                    const idx_l = GuardedList.at(args, 1);
                    if (d_dst_wr.contains(@backingInt(list_l)) or nest_defs.contains(@backingInt(list_l))) return error.AliasingOrHazardViolation;
                    if (!isU64Local(store, layouts, idx_l)) return error.NonAffineOrNonInjectiveAccess;
                    const addr = resolveAffineOperand(idx_l, cand.outer_iv_local, cand.inner_iv_local, &af_map, &nest_defs, &exit_defs, &carried_inner, &dom) orelse return error.NonAffineOrNonInjectiveAccess;
                    if (ElemKind.fromListLayout(layouts, store.getLocal(list_l).layout_idx) == null) return error.InvalidBodyStatement;
                    if (dst_im.contains(@backingInt(list_l))) {
                        if (d_dst_la.get(@backingInt(list_l))) |pa| {
                            if (!pa.eql(addr)) return error.AliasingOrHazardViolation;
                        } else {
                            try d_dst_la.put(@backingInt(list_l), addr);
                        }
                    }
                    try d_loads.append(allocator, .{ .stmt = sid, .target = ll.target, .list_local = list_l, .index_local = idx_l, .addr = addr });
                    try d_body.append(allocator, sid);
                } else if (ll.op == .list_set_in_place_unsafe) {
                    if (args.len != 3) return error.NonAffineOrNonInjectiveAccess;
                    const dst_l = GuardedList.at(args, 0);
                    const idx_l = GuardedList.at(args, 1);
                    const val_l = GuardedList.at(args, 2);
                    if (acc_im.contains(@backingInt(val_l)) or dst_im.contains(@backingInt(val_l))) return error.InvalidBodyStatement;
                    const i_pi = dst_im.get(@backingInt(dst_l)) orelse return error.InvalidBodyStatement;
                    const o_pi = i2o[i_pi].?;
                    if (d_handled[i_pi] or @backingInt(i_next[i_pi].?) != @backingInt(ll.target)) return error.InvalidBodyStatement;
                    if (!isU64Local(store, layouts, idx_l)) return error.NonAffineOrNonInjectiveAccess;
                    const addr = resolveAffineOperand(idx_l, cand.outer_iv_local, cand.inner_iv_local, &af_map, &nest_defs, &exit_defs, &carried_inner, &dom) orelse return error.NonAffineOrNonInjectiveAccess;
                    var is_slice = false;
                    if (addr.coef_o == .one and addr.coef_i == .zero) {
                        is_slice = true;
                    } else if (addr.coef_o == .stride and addr.coef_i == .one) {
                        if (!addr.proven_no_wrap or !dom.sameValue(addr.coef_o.stride, cand.inner_limit_local)) return error.NonAffineOrNonInjectiveAccess;
                    } else if (addr.coef_o == .one and addr.coef_i == .stride) {
                        if (!addr.proven_no_wrap or !dom.sameValue(addr.coef_i.stride, cand.outer_limit_local)) return error.NonAffineOrNonInjectiveAccess;
                    } else {
                        return error.NonAffineOrNonInjectiveAccess;
                    }
                    var same_ip = false;
                    if (d_dst_la.get(@backingInt(dst_l))) |la| {
                        if (!la.eql(addr)) return error.AliasingOrHazardViolation;
                        same_ip = true;
                    }
                    d_handled[i_pi] = true;
                    try d_dst_wr.put(@backingInt(dst_l), {});
                    try d_stores.append(allocator, .{
                        .outer_param_index = o_pi,
                        .inner_param_index = i_pi,
                        .outer_param_local = GuardedList.at(o_params, o_pi),
                        .inner_param_local = dst_l,
                        .store_stmt = sid,
                        .index_local = idx_l,
                        .value_local = val_l,
                        .result_local = ll.target,
                        .addr = addr,
                        .is_outer_slice_accum = is_slice,
                        .same_index_inplace = same_ip,
                    });
                    try d_body.append(allocator, sid);
                } else if (args.len == 2) {
                    const a0 = GuardedList.at(args, 0);
                    const a1 = GuardedList.at(args, 1);
                    const a0_a = acc_im.get(@backingInt(a0));
                    const a1_a = acc_im.get(@backingInt(a1));
                    if (a0_a != null and a1_a != null) return error.InvalidReductionOp;
                    const tek = ElemKind.fromScalarLayout(layouts, store.getLocal(ll.target).layout_idx) orelse return error.InvalidBodyStatement;
                    const e0 = ElemKind.fromScalarLayout(layouts, store.getLocal(a0).layout_idx) orelse return error.InvalidBodyStatement;
                    const e1 = ElemKind.fromScalarLayout(layouts, store.getLocal(a1).layout_idx) orelse return error.InvalidBodyStatement;
                    if (tek != e0 or tek != e1) return error.InvalidBodyStatement;
                    if (a0_a != null or a1_a != null) {
                        if (tek.isFloat()) return error.FloatReductionForbidden;
                        const i_pi = a0_a orelse a1_a.?;
                        const o_pi = i2o[i_pi].?;
                        const acc_l = if (a0_a != null) a0 else a1;
                        const rhs_l = if (a0_a != null) a1 else a0;
                        if ((try d_acc_used.getOrPut(@backingInt(acc_l))).found_existing) return error.InvalidReductionOp;
                        if (d_handled[i_pi] or @backingInt(i_next[i_pi].?) != @backingInt(ll.target)) return error.InvalidReductionOp;
                        const rop = classifyNonTrappingReduction(ll.op, tek) orelse return error.InvalidReductionOp;
                        d_handled[i_pi] = true;
                        try d_reds.append(allocator, .{
                            .outer_param_index = o_pi,
                            .inner_param_index = i_pi,
                            .outer_param_local = GuardedList.at(o_params, o_pi),
                            .inner_param_local = acc_l,
                            .op = rop,
                            .elem_kind = tek,
                            .update_stmt = sid,
                            .rhs_local = rhs_l,
                            .result_local = ll.target,
                        });
                        try d_body.append(allocator, sid);
                    } else {
                        if (!isPureNonTrappingBinaryOp(ll.op, tek)) return error.InvalidBodyStatement;
                        try d_body.append(allocator, sid);
                    }
                } else if (args.len == 1) {
                    const a0 = GuardedList.at(args, 0);
                    if (acc_im.contains(@backingInt(a0))) return error.InvalidBodyStatement;
                    const tek = ElemKind.fromScalarLayout(layouts, store.getLocal(ll.target).layout_idx) orelse return error.InvalidBodyStatement;
                    const e0 = ElemKind.fromScalarLayout(layouts, store.getLocal(a0).layout_idx) orelse return error.InvalidBodyStatement;
                    if (tek != e0 or !isPureNonTrappingUnaryOp(ll.op, tek)) return error.InvalidBodyStatement;
                    try d_body.append(allocator, sid);
                } else {
                    return error.InvalidBodyStatement;
                }
            },
            .set_local,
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
    if ((d_stores.items.len == 0 and d_reds.items.len == 0) or (d_loads.items.len == 0 and d_stores.items.len == 0)) {
        return error.InvalidBodyStatement;
    }

    for (d_reds.items) |red| {
        for (d_body.items) |sid| {
            if (@backingInt(sid) == @backingInt(red.update_stmt)) continue;
            var used = false;
            const RU = struct {
                n: u32,
                h: *bool,
                fn note(ctx: @This(), l: LocalId) void {
                    if (@backingInt(l) == ctx.n) ctx.h.* = true;
                }
            };
            BodyClone.forEachStmtRead(store, store.getCFStmt(sid), RU{ .n = @backingInt(red.result_local), .h = &used }, RU.note);
            if (used) return error.AliasingOrHazardViolation;
        }
    }

    for (d_stores.items) |st| {
        const dst_root = dom.resolveRoot(st.outer_param_local);
        for (d_loads.items) |ld| {
            if (@backingInt(ld.list_local) == @backingInt(st.inner_param_local)) continue;
            if (@backingInt(dom.resolveRoot(ld.list_local)) == @backingInt(dst_root)) return error.AliasingOrHazardViolation;
        }
        for (d_stores.items) |ost| {
            if (ost.outer_param_index == st.outer_param_index) continue;
            if (@backingInt(dom.resolveRoot(ost.outer_param_local)) == @backingInt(dst_root)) return error.AliasingOrHazardViolation;
        }
    }

    const d_orig_score = computeLocalityScore(d_loads.items, d_stores.items, false);
    const d_swap_score = computeLocalityScore(d_loads.items, d_stores.items, true);
    if (d_swap_score <= d_orig_score) return error.UnprofitableInterchange;

    var has_slice = false;
    for (d_stores.items) |st| {
        if (st.is_outer_slice_accum) has_slice = true;
    }
    const d_kind: InterchangeKind = if (has_slice)
        .outer_slice_accumulate
    else if (d_stores.items.len > 0)
        .distinct_cell_map
    else
        .int_2d_reduction;

    // Exact structural equality across all fields of `cand`.
    if (cand.kind != d_kind or
        cand.orig_locality_score != d_orig_score or
        cand.swapped_locality_score != d_swap_score)
    {
        return error.PlanMetadataMismatch;
    }
    if (cand.outer_prefix_stmts.len != d_prefix.items.len) return error.PlanMetadataMismatch;
    for (cand.outer_prefix_stmts, d_prefix.items) |a, b| {
        if (@backingInt(a) != @backingInt(b)) return error.PlanMetadataMismatch;
    }
    if (cand.inner_body_stmts.len != d_body.items.len) return error.PlanMetadataMismatch;
    for (cand.inner_body_stmts, d_body.items) |a, b| {
        if (@backingInt(a) != @backingInt(b)) return error.PlanMetadataMismatch;
    }
    if (cand.loads.len != d_loads.items.len) return error.PlanMetadataMismatch;
    for (cand.loads, d_loads.items) |a, b| {
        if (@backingInt(a.stmt) != @backingInt(b.stmt) or
            @backingInt(a.target) != @backingInt(b.target) or
            @backingInt(a.list_local) != @backingInt(b.list_local) or
            @backingInt(a.index_local) != @backingInt(b.index_local) or
            !a.addr.eql(b.addr))
        {
            return error.PlanMetadataMismatch;
        }
    }
    if (cand.stores.len != d_stores.items.len) return error.PlanMetadataMismatch;
    for (cand.stores, d_stores.items) |a, b| {
        if (a.outer_param_index != b.outer_param_index or
            a.inner_param_index != b.inner_param_index or
            @backingInt(a.outer_param_local) != @backingInt(b.outer_param_local) or
            @backingInt(a.inner_param_local) != @backingInt(b.inner_param_local) or
            @backingInt(a.store_stmt) != @backingInt(b.store_stmt) or
            @backingInt(a.index_local) != @backingInt(b.index_local) or
            @backingInt(a.value_local) != @backingInt(b.value_local) or
            @backingInt(a.result_local) != @backingInt(b.result_local) or
            !a.addr.eql(b.addr) or
            a.is_outer_slice_accum != b.is_outer_slice_accum or
            a.same_index_inplace != b.same_index_inplace)
        {
            return error.PlanMetadataMismatch;
        }
    }
    if (cand.reductions.len != d_reds.items.len) return error.PlanMetadataMismatch;
    for (cand.reductions, d_reds.items) |a, b| {
        if (a.outer_param_index != b.outer_param_index or
            a.inner_param_index != b.inner_param_index or
            @backingInt(a.outer_param_local) != @backingInt(b.outer_param_local) or
            @backingInt(a.inner_param_local) != @backingInt(b.inner_param_local) or
            a.op != b.op or
            a.elem_kind != b.elem_kind or
            @backingInt(a.update_stmt) != @backingInt(b.update_stmt) or
            @backingInt(a.rhs_local) != @backingInt(b.rhs_local) or
            @backingInt(a.result_local) != @backingInt(b.result_local))
        {
            return error.PlanMetadataMismatch;
        }
    }
}

/// Rewrite all certified loop interchanges in `plan` directly inside `store`,
/// preserving a strict single-parent LIR tree, linear ARC ownership, and sorted
/// unique `proc.frame_locals`.
pub fn rewritePlan(
    allocator: Allocator,
    store: *LirStore,
    plan: *const Plan,
) Allocator.Error!usize {
    var rewritten: usize = 0;
    for (plan.candidates) |cand| {
        try rewriteNest(allocator, store, &cand);
        try rebuildProcJoinPoints(allocator, store, cand.proc);
        rewritten += 1;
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
        const V = struct {
            alloc: Allocator,
            st: *std.ArrayList(CFStmtId),
            fn visit(ctx: @This(), succ: CFStmtId) Allocator.Error!void {
                try ctx.st.append(ctx.alloc, succ);
            }
        };
        try BodyClone.forEachFlowSuccessor(store, cf, V{ .alloc = allocator, .st = &stack }, V.visit);
    }
    return max_id;
}

fn remapLocal(map: *const std.AutoHashMap(u32, LocalId), l: LocalId) LocalId {
    return map.get(@backingInt(l)) orelse l;
}

fn rewriteNest(
    allocator: Allocator,
    store: *LirStore,
    cand: *const InterchangeCandidate,
) Allocator.Error!void {
    const origin = store.stmtOrigin(cand.outer_join_stmt);
    const first_new_local = store.getLocals().len;
    const max_join = try findMaxJoinId(allocator, store, cand.proc);
    const new_outer_join_id: JoinPointId = @fromBackingInt(max_join + 1);
    const new_inner_join_id: JoinPointId = @fromBackingInt(max_join + 2);

    const old_outer_rem = store.getCFStmt(cand.outer_join_stmt).join.remainder;

    // Gather carried params in deterministic order: stores then reductions.
    const CarriedPair = struct {
        outer_local: LocalId,
        old_inner_local: LocalId,
        old_inner_result: LocalId,
        new_inner_local: LocalId,
    };
    var carried: std.ArrayList(CarriedPair) = .empty;
    defer carried.deinit(allocator);

    for (cand.stores) |st| {
        const lay = store.getLocal(st.outer_param_local).layout_idx;
        const new_in = try store.addLocal(.{ .layout_idx = lay });
        try carried.append(allocator, .{
            .outer_local = st.outer_param_local,
            .old_inner_local = st.inner_param_local,
            .old_inner_result = st.result_local,
            .new_inner_local = new_in,
        });
    }
    for (cand.reductions) |red| {
        const lay = store.getLocal(red.outer_param_local).layout_idx;
        const new_in = try store.addLocal(.{ .layout_idx = lay });
        try carried.append(allocator, .{
            .outer_local = red.outer_param_local,
            .old_inner_local = red.inner_param_local,
            .old_inner_result = red.result_local,
            .new_inner_local = new_in,
        });
    }

    const new_iv_i = try store.addLocal(.{ .layout_idx = .u64 });
    const new_iv_o = try store.addLocal(.{ .layout_idx = .u64 });

    var local_map = std.AutoHashMap(u32, LocalId).init(allocator);
    defer local_map.deinit();
    try local_map.put(@backingInt(cand.outer_iv_local), new_iv_o);
    try local_map.put(@backingInt(cand.inner_iv_local), new_iv_i);
    for (carried.items) |cp| {
        try local_map.put(@backingInt(cp.old_inner_local), cp.new_inner_local);
    }

    // Allocate fresh locals for every cloned statement target in `outer_prefix_stmts` + `inner_body_stmts`.
    for (cand.outer_prefix_stmts) |sid| {
        if (BodyClone.definedTarget(store.getCFStmt(sid))) |t| {
            const fresh = try store.addLocal(.{ .layout_idx = store.getLocal(t).layout_idx });
            try local_map.put(@backingInt(t), fresh);
        }
    }
    for (cand.inner_body_stmts) |sid| {
        if (BodyClone.definedTarget(store.getCFStmt(sid))) |t| {
            const fresh = try store.addLocal(.{ .layout_idx = store.getLocal(t).layout_idx });
            try local_map.put(@backingInt(t), fresh);
        }
    }

    // 1) Build NEW INNER loop body (`new_iv_o < cand.outer_limit_local`).
    const new_iv_o_one = try store.addLocal(.{ .layout_idx = .u64 });
    const new_iv_o_next = try store.addLocal(.{ .layout_idx = .u64 });
    var new_inner_body: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = new_inner_join_id } }, origin);
    for (carried.items) |cp| {
        new_inner_body = try store.addCFStmt(.{ .set_local = .{
            .target = cp.new_inner_local,
            .value = remapLocal(&local_map, cp.old_inner_result),
            .mode = .initialize_join_param,
            .next = new_inner_body,
        } }, origin);
    }
    new_inner_body = try store.addCFStmt(.{ .set_local = .{
        .target = new_iv_o,
        .value = new_iv_o_next,
        .mode = .initialize_join_param,
        .next = new_inner_body,
    } }, origin);
    new_inner_body = try store.addLowLevelStmt(
        new_iv_o_next,
        .num_int_add_proven_cannot_overflow,
        &.{ new_iv_o, new_iv_o_one },
        new_inner_body,
        origin,
    );
    new_inner_body = try store.addCFStmt(.{ .assign_literal = .{
        .target = new_iv_o_one,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = new_inner_body,
    } }, origin);

    // Clone `inner_body_stmts` in reverse order, then `outer_prefix_stmts` in reverse order.
    var cloned_lists = [_][]const CFStmtId{ cand.inner_body_stmts, cand.outer_prefix_stmts };
    for (cloned_lists[0..]) |stmt_slice| {
        var idx: usize = stmt_slice.len;
        while (idx > 0) {
            idx -= 1;
            const cf = store.getCFStmt(stmt_slice[idx]);
            switch (cf) {
                .assign_literal => |lit| {
                    new_inner_body = try store.addCFStmt(.{ .assign_literal = .{
                        .target = remapLocal(&local_map, lit.target),
                        .value = lit.value,
                        .next = new_inner_body,
                    } }, origin);
                },
                .assign_ref => |ar| {
                    new_inner_body = try store.addCFStmt(.{ .assign_ref = .{
                        .target = remapLocal(&local_map, ar.target),
                        .op = .{ .kind = .local, .source = remapLocal(&local_map, ar.op.source) },
                        .extra = ar.extra,
                        .next = new_inner_body,
                    } }, origin);
                },
                .assign_low_level => |ll| {
                    const old_args = store.getLocalSpan(ll.args);
                    var mapped_args: [4]LocalId = undefined;
                    std.debug.assert(old_args.len <= mapped_args.len);
                    for (0..old_args.len) |ai| {
                        mapped_args[ai] = remapLocal(&local_map, GuardedList.at(old_args, ai));
                    }
                    new_inner_body = try store.addCFStmt(.{ .assign_low_level = .{
                        .target = remapLocal(&local_map, ll.target),
                        .op = ll.op,
                        .rc_effect = ll.rc_effect,
                        .args = try store.addLocalSpan(mapped_args[0..old_args.len]),
                        .extra = ll.extra,
                        .next = new_inner_body,
                    } }, origin);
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
                .join,
                .jump,
                .ret,
                .crash,
                => unreachable, // certified candidate only contains literal, ref, or low-level in prefix/body
            }
        }
    }

    // 2) Build NEW INNER exit: step `new_iv_i`, move carried params linearly back to `outer_local`, jump `new_outer_join_id`.
    const new_iv_i_one = try store.addLocal(.{ .layout_idx = .u64 });
    const new_iv_i_next = try store.addLocal(.{ .layout_idx = .u64 });
    var new_inner_exit: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = new_outer_join_id } }, origin);
    for (carried.items) |cp| {
        new_inner_exit = try store.addCFStmt(.{ .set_local = .{
            .target = cp.outer_local,
            .value = cp.new_inner_local,
            .mode = .initialize_join_param,
            .next = new_inner_exit,
        } }, origin);
    }
    new_inner_exit = try store.addCFStmt(.{ .set_local = .{
        .target = new_iv_i,
        .value = new_iv_i_next,
        .mode = .initialize_join_param,
        .next = new_inner_exit,
    } }, origin);
    new_inner_exit = try store.addLowLevelStmt(
        new_iv_i_next,
        .num_int_add_proven_cannot_overflow,
        &.{ new_iv_i, new_iv_i_one },
        new_inner_exit,
        origin,
    );
    new_inner_exit = try store.addCFStmt(.{ .assign_literal = .{
        .target = new_iv_i_one,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = new_inner_exit,
    } }, origin);

    // 3) Build NEW INNER join (`new_iv_o` in `[cand.outer_iv_local, cand.outer_limit_local)`).
    const new_inner_cond = try store.addLocal(.{ .layout_idx = .bool });
    const new_inner_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = new_inner_cond,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = new_inner_body }}),
        .default_branch = new_inner_exit,
    } }, origin);
    const new_inner_header = try store.addLowLevelStmt(
        new_inner_cond,
        .num_is_lt,
        &.{ new_iv_o, cand.outer_limit_local },
        new_inner_sw,
        origin,
    );

    var new_inner_params: std.ArrayList(LocalId) = .empty;
    defer new_inner_params.deinit(allocator);
    try new_inner_params.append(allocator, new_iv_o);
    for (carried.items) |cp| try new_inner_params.append(allocator, cp.new_inner_local);

    var new_inner_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = new_inner_join_id } }, origin);
    for (carried.items) |cp| {
        new_inner_rem = try store.addCFStmt(.{ .set_local = .{
            .target = cp.new_inner_local,
            .value = cp.outer_local,
            .mode = .initialize_join_param,
            .next = new_inner_rem,
        } }, origin);
    }
    new_inner_rem = try store.addCFStmt(.{ .set_local = .{
        .target = new_iv_o,
        .value = cand.outer_iv_local,
        .mode = .initialize_join_param,
        .next = new_inner_rem,
    } }, origin);

    const new_inner_join_node = try store.addCFStmt(.{ .join = .{
        .id = new_inner_join_id,
        .params = try store.addLocalSpan(new_inner_params.items),
        .body = new_inner_header,
        .remainder = new_inner_rem,
    } }, origin);

    // 4) Build NEW OUTER header (`new_iv_i < cand.inner_limit_local`), preserving
    //    `cand.outer_exit_head` with a single unique parent!
    const new_outer_cond = try store.addLocal(.{ .layout_idx = .bool });
    const new_outer_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = new_outer_cond,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = new_inner_join_node }}),
        .default_branch = cand.outer_exit_head,
    } }, origin);
    const new_outer_header = try store.addLowLevelStmt(
        new_outer_cond,
        .num_is_lt,
        &.{ new_iv_i, cand.inner_limit_local },
        new_outer_sw,
        origin,
    );

    var new_outer_params: std.ArrayList(LocalId) = .empty;
    defer new_outer_params.deinit(allocator);
    try new_outer_params.append(allocator, new_iv_i);
    for (carried.items) |cp| try new_outer_params.append(allocator, cp.outer_local);

    // 5) Replace `cand.outer_entry_jump` with an O(1) zero-trip guard:
    //    if `cand.outer_iv_local < cand.outer_limit_local`, enter `new_outer_join_id` with
    //    `new_iv_i = cand.inner_start_local`; otherwise enter with `new_iv_i = cand.inner_limit_local`
    //    so `new_outer_header` exits immediately to `cand.outer_exit_head` without duplicating it!
    const jump_normal = try store.addCFStmt(.{ .jump = .{ .target = new_outer_join_id } }, origin);
    const enter_normal = try store.addCFStmt(.{ .set_local = .{
        .target = new_iv_i,
        .value = cand.inner_start_local,
        .mode = .initialize_join_param,
        .next = jump_normal,
    } }, origin);

    const jump_empty = try store.addCFStmt(.{ .jump = .{ .target = new_outer_join_id } }, origin);
    const enter_empty = try store.addCFStmt(.{ .set_local = .{
        .target = new_iv_i,
        .value = cand.inner_limit_local,
        .mode = .initialize_join_param,
        .next = jump_empty,
    } }, origin);

    const has_outer = try store.addLocal(.{ .layout_idx = .bool });
    const guard_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = has_outer,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = enter_normal }}),
        .default_branch = enter_empty,
    } }, origin);

    try store.replaceCFStmt(cand.outer_entry_jump, .{ .assign_low_level = .{
        .target = has_outer,
        .op = .num_is_lt,
        .rc_effect = try store.addRcEffect(LowLevel.num_is_lt.rcEffect()),
        .args = try store.addLocalSpan(&.{ cand.outer_iv_local, cand.outer_limit_local }),
        .next = guard_sw,
    } }, origin);

    // 6) Replace `cand.outer_join_stmt` in place with `new_outer_join_id`, eliminating
    //    the old dead outer/inner bodies completely!
    try store.replaceCFStmt(cand.outer_join_stmt, .{ .join = .{
        .id = new_outer_join_id,
        .params = try store.addLocalSpan(new_outer_params.items),
        .body = new_outer_header,
        .remainder = old_outer_rem,
    } }, origin);

    // 7) Keep `proc.frame_locals` complete, unique, and sorted ascending for
    //    downstream post-ARC passes (`ArenaLower`) and backends.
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

fn addTestProcWithFrame(
    store: *LirStore,
    params: []const LocalId,
    ret_layout: layout_mod.Idx,
    body: CFStmtId,
) Allocator.Error!LirProcSpecId {
    const n_locals = store.getLocals().len;
    var all: std.ArrayList(LocalId) = .empty;
    defer all.deinit(store.allocator);
    try all.ensureTotalCapacity(store.allocator, n_locals);
    for (0..n_locals) |i| all.appendAssumeCapacity(@fromBackingInt(@intCast(i)));
    return store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = .{ .bytes = @splat(0) },
        .args = try store.addLocalSpan(params),
        .frame_locals = try store.addLocalSpan(all.items),
        .ret_layout = ret_layout,
        .body = .some(body),
    }, .none);
}

test "interchanges f64 matmul (j, k) -> (k, j) preserving exact IEEE-754 order and ARC certification" {
    const allocator = testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();

    const origin: StmtOrigin = .test_fixture;
    const list_f64 = try layouts.insertLayout(layout_mod.Layout.list(.f64));
    const j_outer: JoinPointId = @fromBackingInt(1);
    const j_inner: JoinPointId = @fromBackingInt(2);

    const a_list = try store.addLocal(.{ .layout_idx = list_f64 });
    const b_list = try store.addLocal(.{ .layout_idx = list_f64 });
    const c_init = try store.addLocal(.{ .layout_idx = list_f64 });
    const row_a = try store.addLocal(.{ .layout_idx = .u64 });
    const row_c = try store.addLocal(.{ .layout_idx = .u64 });
    const n_lim = try store.addLocal(.{ .layout_idx = .u64 });
    const k_lim = try store.addLocal(.{ .layout_idx = .u64 });
    const zero = try store.addLocal(.{ .layout_idx = .u64 });
    const one = try store.addLocal(.{ .layout_idx = .u64 });

    const iv_j = try store.addLocal(.{ .layout_idx = .u64 });
    const c_outer = try store.addLocal(.{ .layout_idx = list_f64 });
    const cond_j = try store.addLocal(.{ .layout_idx = .bool });
    const iv_j_next = try store.addLocal(.{ .layout_idx = .u64 });

    const iv_k = try store.addLocal(.{ .layout_idx = .u64 });
    const c_inner = try store.addLocal(.{ .layout_idx = list_f64 });
    const cond_k = try store.addLocal(.{ .layout_idx = .bool });
    const iv_k_next = try store.addLocal(.{ .layout_idx = .u64 });

    const idx_c = try store.addLocal(.{ .layout_idx = .u64 });
    const idx_a = try store.addLocal(.{ .layout_idx = .u64 });
    const k_mul_n = try store.addLocal(.{ .layout_idx = .u64 });
    const idx_b = try store.addLocal(.{ .layout_idx = .u64 });
    const val_c = try store.addLocal(.{ .layout_idx = .f64 });
    const val_a = try store.addLocal(.{ .layout_idx = .f64 });
    const val_b = try store.addLocal(.{ .layout_idx = .f64 });
    const prod = try store.addLocal(.{ .layout_idx = .f64 });
    const sum = try store.addLocal(.{ .layout_idx = .f64 });
    const c_next = try store.addLocal(.{ .layout_idx = list_f64 });

    // Inner body: C[row_c + j] = C[row_c + j] + A[row_a + k] * B[k * N + j]
    var ib: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
    ib = try store.addCFStmt(.{ .set_local = .{ .target = c_inner, .value = c_next, .mode = .initialize_join_param, .next = ib } }, origin);
    ib = try store.addCFStmt(.{ .set_local = .{ .target = iv_k, .value = iv_k_next, .mode = .initialize_join_param, .next = ib } }, origin);
    ib = try store.addLowLevelStmt(iv_k_next, .num_int_add_wrap, &.{ iv_k, one }, ib, origin);
    ib = try store.addLowLevelStmt(c_next, .list_set_in_place_unsafe, &.{ c_inner, idx_c, sum }, ib, origin);
    ib = try store.addLowLevelStmt(sum, .num_float_add, &.{ val_c, prod }, ib, origin);
    ib = try store.addLowLevelStmt(prod, .num_float_mul, &.{ val_a, val_b }, ib, origin);
    ib = try store.addLowLevelStmt(val_b, .list_get_unsafe, &.{ b_list, idx_b }, ib, origin);
    ib = try store.addLowLevelStmt(idx_b, .num_int_add_wrap, &.{ k_mul_n, iv_j }, ib, origin);
    ib = try store.addLowLevelStmt(k_mul_n, .num_int_mul_wrap, &.{ iv_k, n_lim }, ib, origin);
    ib = try store.addLowLevelStmt(val_a, .list_get_unsafe, &.{ a_list, idx_a }, ib, origin);
    ib = try store.addLowLevelStmt(idx_a, .num_int_add_wrap, &.{ row_a, iv_k }, ib, origin);
    ib = try store.addLowLevelStmt(val_c, .list_get_unsafe, &.{ c_inner, idx_c }, ib, origin);

    // Inner exit -> step outer j
    var iexit: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
    iexit = try store.addCFStmt(.{ .set_local = .{ .target = c_outer, .value = c_inner, .mode = .initialize_join_param, .next = iexit } }, origin);
    iexit = try store.addCFStmt(.{ .set_local = .{ .target = iv_j, .value = iv_j_next, .mode = .initialize_join_param, .next = iexit } }, origin);
    iexit = try store.addLowLevelStmt(iv_j_next, .num_int_add_wrap, &.{ iv_j, one }, iexit, origin);

    const i_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond_k,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ib }}),
        .default_branch = iexit,
    } }, origin);
    const i_cond = try store.addLowLevelStmt(cond_k, .num_is_lt, &.{ iv_k, k_lim }, i_sw, origin);

    var i_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
    i_rem = try store.addCFStmt(.{ .set_local = .{ .target = c_inner, .value = c_outer, .mode = .initialize_join_param, .next = i_rem } }, origin);
    i_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_k, .value = zero, .mode = .initialize_join_param, .next = i_rem } }, origin);

    const inner_join = try store.addCFStmt(.{ .join = .{
        .id = j_inner,
        .params = try store.addLocalSpan(&.{ iv_k, c_inner }),
        .body = i_cond,
        .remainder = i_rem,
    } }, origin);
    // Pure outer prefix: `idx_c = row_c + iv_j`
    const outer_prefix = try store.addLowLevelStmt(idx_c, .num_int_add_wrap, &.{ row_c, iv_j }, inner_join, origin);

    const o_ret = try store.addCFStmt(.{ .ret = .{ .value = c_outer } }, origin);
    const o_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond_j,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = outer_prefix }}),
        .default_branch = o_ret,
    } }, origin);
    const o_cond = try store.addLowLevelStmt(cond_j, .num_is_lt, &.{ iv_j, n_lim }, o_sw, origin);

    var o_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
    o_rem = try store.addCFStmt(.{ .set_local = .{ .target = c_outer, .value = c_init, .mode = .initialize_join_param, .next = o_rem } }, origin);
    o_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_j, .value = zero, .mode = .initialize_join_param, .next = o_rem } }, origin);

    var entry: CFStmtId = try store.addCFStmt(.{ .join = .{
        .id = j_outer,
        .params = try store.addLocalSpan(&.{ iv_j, c_outer }),
        .body = o_cond,
        .remainder = o_rem,
    } }, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = entry } }, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = entry } }, origin);

    const proc_id = try addTestProcWithFrame(&store, &.{ a_list, b_list, c_init, row_a, row_c, n_lim, k_lim }, list_f64, entry);

    var plan = try analyzeProc(allocator, &store, &layouts, proc_id);
    defer plan.deinit(allocator);

    try testing.expectEqual(@as(usize, 1), plan.candidates.len);
    try testing.expectEqual(InterchangeKind.outer_slice_accumulate, plan.candidates[0].kind);
    try testing.expectEqual(@as(u32, 2), plan.candidates[0].orig_locality_score);
    try testing.expectEqual(@as(u32, 5), plan.candidates[0].swapped_locality_score);

    try verifyPlan(allocator, &store, &layouts, &plan);
    try testing.expectEqual(@as(usize, 1), try rewritePlan(allocator, &store, &plan));

    // Must pass real ARC insertion + debug ArcCertify!
    _ = try Arc.insert(&store, &layouts, .{ .roots = &.{proc_id}, .prove_uniqueness = true });
}

test "rejects 2D floating-point scalar reduction and aliased in-place transpose (M4, M7)" {
    const allocator = testing.allocator;
    const origin: StmtOrigin = .test_fixture;
    const j_outer: JoinPointId = @fromBackingInt(1);
    const j_inner: JoinPointId = @fromBackingInt(2);

    // Case 1: 2D float scalar reduction (M4)
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();

        const list_f64 = try layouts.insertLayout(layout_mod.Layout.list(.f64));
        const xs = try store.addLocal(.{ .layout_idx = list_f64 });
        const m_lim = try store.addLocal(.{ .layout_idx = .u64 });
        const n_lim = try store.addLocal(.{ .layout_idx = .u64 });
        const zero_u64 = try store.addLocal(.{ .layout_idx = .u64 });
        const one_u64 = try store.addLocal(.{ .layout_idx = .u64 });
        const zero_f64 = try store.addLocal(.{ .layout_idx = .f64 });

        const iv_o = try store.addLocal(.{ .layout_idx = .u64 });
        const acc_o = try store.addLocal(.{ .layout_idx = .f64 });
        const cond_o = try store.addLocal(.{ .layout_idx = .bool });
        const iv_o_next = try store.addLocal(.{ .layout_idx = .u64 });

        const iv_i = try store.addLocal(.{ .layout_idx = .u64 });
        const acc_i = try store.addLocal(.{ .layout_idx = .f64 });
        const cond_i = try store.addLocal(.{ .layout_idx = .bool });
        const iv_i_next = try store.addLocal(.{ .layout_idx = .u64 });

        const i_mul_m = try store.addLocal(.{ .layout_idx = .u64 });
        const idx = try store.addLocal(.{ .layout_idx = .u64 });
        const val = try store.addLocal(.{ .layout_idx = .f64 });
        const acc_next = try store.addLocal(.{ .layout_idx = .f64 });

        var ib: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
        ib = try store.addCFStmt(.{ .set_local = .{ .target = acc_i, .value = acc_next, .mode = .initialize_join_param, .next = ib } }, origin);
        ib = try store.addCFStmt(.{ .set_local = .{ .target = iv_i, .value = iv_i_next, .mode = .initialize_join_param, .next = ib } }, origin);
        ib = try store.addLowLevelStmt(iv_i_next, .num_int_add_wrap, &.{ iv_i, one_u64 }, ib, origin);
        ib = try store.addLowLevelStmt(acc_next, .num_float_add, &.{ acc_i, val }, ib, origin);
        ib = try store.addLowLevelStmt(val, .list_get_unsafe, &.{ xs, idx }, ib, origin);
        ib = try store.addLowLevelStmt(idx, .num_int_add_wrap, &.{ i_mul_m, iv_o }, ib, origin);
        ib = try store.addLowLevelStmt(i_mul_m, .num_int_mul_wrap, &.{ iv_i, m_lim }, ib, origin);

        var iexit: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
        iexit = try store.addCFStmt(.{ .set_local = .{ .target = acc_o, .value = acc_i, .mode = .initialize_join_param, .next = iexit } }, origin);
        iexit = try store.addCFStmt(.{ .set_local = .{ .target = iv_o, .value = iv_o_next, .mode = .initialize_join_param, .next = iexit } }, origin);
        iexit = try store.addLowLevelStmt(iv_o_next, .num_int_add_wrap, &.{ iv_o, one_u64 }, iexit, origin);

        const i_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_i, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ib }}), .default_branch = iexit } }, origin);
        const i_cond = try store.addLowLevelStmt(cond_i, .num_is_lt, &.{ iv_i, n_lim }, i_sw, origin);
        var i_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
        i_rem = try store.addCFStmt(.{ .set_local = .{ .target = acc_i, .value = acc_o, .mode = .initialize_join_param, .next = i_rem } }, origin);
        i_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_i, .value = zero_u64, .mode = .initialize_join_param, .next = i_rem } }, origin);
        const inner_j = try store.addCFStmt(.{ .join = .{ .id = j_inner, .params = try store.addLocalSpan(&.{ iv_i, acc_i }), .body = i_cond, .remainder = i_rem } }, origin);

        const o_ret = try store.addCFStmt(.{ .ret = .{ .value = acc_o } }, origin);
        const o_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_o, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = inner_j }}), .default_branch = o_ret } }, origin);
        const o_cond = try store.addLowLevelStmt(cond_o, .num_is_lt, &.{ iv_o, m_lim }, o_sw, origin);
        var o_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
        o_rem = try store.addCFStmt(.{ .set_local = .{ .target = acc_o, .value = zero_f64, .mode = .initialize_join_param, .next = o_rem } }, origin);
        o_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_o, .value = zero_u64, .mode = .initialize_join_param, .next = o_rem } }, origin);
        var entry: CFStmtId = try store.addCFStmt(.{ .join = .{ .id = j_outer, .params = try store.addLocalSpan(&.{ iv_o, acc_o }), .body = o_cond, .remainder = o_rem } }, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero_f64, .value = .{ .f64_literal = 0.0 }, .next = entry } }, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one_u64, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = entry } }, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero_u64, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = entry } }, origin);

        const proc_id = try addTestProcWithFrame(&store, &.{ xs, m_lim, n_lim }, .f64, entry);
        var plan = try analyzeProc(allocator, &store, &layouts, proc_id);
        defer plan.deinit(allocator);
        try testing.expectEqual(@as(usize, 0), plan.candidates.len);
    }

    // Case 2: Aliased in-place transpose `dst[i*N + o] = dst[o*N + i]` (M7)
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();

        const list_u32 = try layouts.insertLayout(layout_mod.Layout.list(.u32));
        const dst_init = try store.addLocal(.{ .layout_idx = list_u32 });
        const n_lim = try store.addLocal(.{ .layout_idx = .u64 });
        const zero_u64 = try store.addLocal(.{ .layout_idx = .u64 });
        const one_u64 = try store.addLocal(.{ .layout_idx = .u64 });

        const iv_o = try store.addLocal(.{ .layout_idx = .u64 });
        const dst_o = try store.addLocal(.{ .layout_idx = list_u32 });
        const cond_o = try store.addLocal(.{ .layout_idx = .bool });
        const iv_o_next = try store.addLocal(.{ .layout_idx = .u64 });

        const iv_i = try store.addLocal(.{ .layout_idx = .u64 });
        const dst_i = try store.addLocal(.{ .layout_idx = list_u32 });
        const cond_i = try store.addLocal(.{ .layout_idx = .bool });
        const iv_i_next = try store.addLocal(.{ .layout_idx = .u64 });

        const o_n = try store.addLocal(.{ .layout_idx = .u64 });
        const r_idx = try store.addLocal(.{ .layout_idx = .u64 });
        const i_n = try store.addLocal(.{ .layout_idx = .u64 });
        const w_idx = try store.addLocal(.{ .layout_idx = .u64 });
        const val = try store.addLocal(.{ .layout_idx = .u32 });
        const dst_next = try store.addLocal(.{ .layout_idx = list_u32 });

        var ib: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
        ib = try store.addCFStmt(.{ .set_local = .{ .target = dst_i, .value = dst_next, .mode = .initialize_join_param, .next = ib } }, origin);
        ib = try store.addCFStmt(.{ .set_local = .{ .target = iv_i, .value = iv_i_next, .mode = .initialize_join_param, .next = ib } }, origin);
        ib = try store.addLowLevelStmt(iv_i_next, .num_int_add_wrap, &.{ iv_i, one_u64 }, ib, origin);
        ib = try store.addLowLevelStmt(dst_next, .list_set_in_place_unsafe, &.{ dst_i, w_idx, val }, ib, origin);
        ib = try store.addLowLevelStmt(w_idx, .num_int_add_wrap, &.{ i_n, iv_o }, ib, origin);
        ib = try store.addLowLevelStmt(i_n, .num_int_mul_wrap, &.{ iv_i, n_lim }, ib, origin);
        ib = try store.addLowLevelStmt(val, .list_get_unsafe, &.{ dst_i, r_idx }, ib, origin);
        ib = try store.addLowLevelStmt(r_idx, .num_int_add_wrap, &.{ o_n, iv_i }, ib, origin);
        ib = try store.addLowLevelStmt(o_n, .num_int_mul_wrap, &.{ iv_o, n_lim }, ib, origin);

        var iexit: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
        iexit = try store.addCFStmt(.{ .set_local = .{ .target = dst_o, .value = dst_i, .mode = .initialize_join_param, .next = iexit } }, origin);
        iexit = try store.addCFStmt(.{ .set_local = .{ .target = iv_o, .value = iv_o_next, .mode = .initialize_join_param, .next = iexit } }, origin);
        iexit = try store.addLowLevelStmt(iv_o_next, .num_int_add_wrap, &.{ iv_o, one_u64 }, iexit, origin);

        const i_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_i, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ib }}), .default_branch = iexit } }, origin);
        const i_cond = try store.addLowLevelStmt(cond_i, .num_is_lt, &.{ iv_i, n_lim }, i_sw, origin);
        var i_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
        i_rem = try store.addCFStmt(.{ .set_local = .{ .target = dst_i, .value = dst_o, .mode = .initialize_join_param, .next = i_rem } }, origin);
        i_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_i, .value = zero_u64, .mode = .initialize_join_param, .next = i_rem } }, origin);
        const inner_j = try store.addCFStmt(.{ .join = .{ .id = j_inner, .params = try store.addLocalSpan(&.{ iv_i, dst_i }), .body = i_cond, .remainder = i_rem } }, origin);

        const o_ret = try store.addCFStmt(.{ .ret = .{ .value = dst_o } }, origin);
        const o_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_o, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = inner_j }}), .default_branch = o_ret } }, origin);
        const o_cond = try store.addLowLevelStmt(cond_o, .num_is_lt, &.{ iv_o, n_lim }, o_sw, origin);
        var o_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
        o_rem = try store.addCFStmt(.{ .set_local = .{ .target = dst_o, .value = dst_init, .mode = .initialize_join_param, .next = o_rem } }, origin);
        o_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_o, .value = zero_u64, .mode = .initialize_join_param, .next = o_rem } }, origin);
        var entry: CFStmtId = try store.addCFStmt(.{ .join = .{ .id = j_outer, .params = try store.addLocalSpan(&.{ iv_o, dst_o }), .body = o_cond, .remainder = o_rem } }, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one_u64, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = entry } }, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero_u64, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = entry } }, origin);

        const proc_id = try addTestProcWithFrame(&store, &.{ dst_init, n_lim }, list_u32, entry);
        var plan = try analyzeProc(allocator, &store, &layouts, proc_id);
        defer plan.deinit(allocator);
        try testing.expectEqual(@as(usize, 0), plan.candidates.len);
    }
}
