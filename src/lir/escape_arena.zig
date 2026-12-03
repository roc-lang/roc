//! Exact interprocedural escape & scoped bump-arena inference over statement-only LIR.
//!
//! Computes a monotone least-fixpoint escape summary per procedure over a 2-bit
//! join-semilattice (`EscapeState`, proven in `tools/verify_arena/verify_arena.py`,
//! Rules A1-A10) and classifies every allocation site strictly from explicit LIR
//! control flow, `layout.Store`, and `LowLevel.RcEffect` metadata (zero heuristics):
//!
//! - `.stack_promote`: fixed-size non-escaping `box_box` that does not cross a loop
//!   backedge (Z3 Rule A2).
//! - `.proc_scoped_arena`: non-escaping dynamic allocation outside loops, bulk-freed
//!   via `ScopedArena.reset` at procedure exit (Z3 Rule A3).
//! - `.loop_iter_arena`: non-escaping loop-body allocation proven dead before the
//!   loop backedge, bulk-freed at the end of each iteration so peak memory stays
//!   O(1) in trip count (Z3 Rule A5).
//! - `.callee_return_arena_candidate`: allocation whose only escape is `ret`
//!   (`may_return == true, escapes_extern == false`), eligible for caller-scoped
//!   arena specialization (`check(make(depth))`, Z3 Rule A4).
//! - `.heap`: any allocation that may escape externally, across an indirect/erased
//!   call, into a raw store, or across a loop backedge into a loop-carried join
//!   parameter (Z3 Rules A6-A9).
//!
//! Includes `verifyPlan`, an independent structural certifier that re-checks every
//! promoted site against the CFG and interprocedural summary.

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
/// Parameters at index `>= max_tracked_params` are conservatively treated as `EscapeState.top`.
pub const max_tracked_params: usize = 64;

/// 2-bit escape join-semilattice (Z3 Rule A1):
/// - `none` (`00`): dead at scope exit, never returned or stored externally.
/// - `returns_only` (`01`): may flow to `ret`, never stored externally.
/// - `external` (`10`): may escape into external/global/indirect/raw-pointer storage.
/// - `top` (`11`): both `may_return` and `escapes_extern`.
pub const EscapeState = packed struct(u2) {
    may_return: bool = false,
    escapes_extern: bool = false,

    /// Proven non-escaping within the enclosing procedure.
    pub const none: EscapeState = .{};
    /// Escapes only via the procedure's return value (caller-arena eligible).
    pub const returns_only: EscapeState = .{ .may_return = true };
    /// Escapes into external, indirect, hosted, or raw-pointer memory.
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

/// Exact interprocedural escape summary for one procedure.
pub const ProcSummary = struct {
    /// True iff the procedure is an internal `.roc` body with no hosted/external/dyn ops.
    is_analyzable: bool = false,
    /// Per-parameter escape state for positions `0..max_tracked_params - 1`.
    param_escape: [max_tracked_params]EscapeState = @splat(EscapeState.top),
    /// Aggregate escape state of allocations birthed inside this procedure that reach `ret`.
    return_alloc_escape: EscapeState = EscapeState.none,
    /// True iff the procedure contains at least one concrete allocation site.
    has_local_allocs: bool = false,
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

    /// True iff this procedure births heap allocations whose only escape is `ret`,
    /// making it eligible for caller-scoped arena specialization (`make_in_arena`).
    pub fn isCallerArenaCallee(self: *const ProcSummary) bool {
        return self.is_analyzable and
            self.has_local_allocs and
            self.return_alloc_escape.may_return and
            !self.return_alloc_escape.escapes_extern;
    }
};

/// Target storage class selected for one concrete LIR allocation statement.
pub const StorageDecision = union(enum) {
    /// Fixed-size non-escaping `box_box` promoted into a procedure frame slot (zero RC).
    stack_promote,
    /// Non-escaping dynamic allocation placed in the procedure's scoped bump arena.
    proc_scoped_arena,
    /// Non-escaping loop-body allocation proven dead before the backedge of `JoinPointId`,
    /// bulk-freed at the end of each iteration.
    loop_iter_arena: JoinPointId,
    /// Allocation whose only escape is `ret`, eligible when this procedure is specialized
    /// for a caller's scoped arena (`CallerArenaCall`).
    callee_return_arena_candidate,
    /// Escaping or loop-carried allocation that remains on the general refcounted heap.
    heap,
};

/// Scope in which a caller-arena-specialized call allocates its returned structure.
pub const ArenaRegion = union(enum) {
    /// Procedure-level scoped arena, reset on procedure exit.
    proc_scope,
    /// Per-iteration scoped arena reset before the backedge of `JoinPointId`.
    loop_iter: JoinPointId,
};

/// Classified allocation site produced by `analyze`.
pub const AllocSite = struct {
    proc: LirProcSpecId,
    stmt: CFStmtId,
    target: LocalId,
    escape: EscapeState,
    decision: StorageDecision,
};

/// Call site eligible for callee-into-caller scoped arena specialization (Z3 Rule A4).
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
    caller_arena_calls: []CallerArenaCall,

    /// Release all memory owned by this plan.
    pub fn deinit(self: *Plan) void {
        self.allocator.free(self.summaries);
        self.allocator.free(self.alloc_sites);
        self.allocator.free(self.caller_arena_calls);
        self.summaries = &.{};
        self.alloc_sites = &.{};
        self.caller_arena_calls = &.{};
    }

    /// Look up the escape summary of `proc_id`.
    pub fn summaryOf(self: *const Plan, proc_id: LirProcSpecId) *const ProcSummary {
        const idx = @backingInt(proc_id);
        std.debug.assert(idx < self.summaries.len);
        return &self.summaries[idx];
    }

    /// Look up the classified `AllocSite` for `(proc, stmt)`, if present.
    pub fn allocSiteOf(self: *const Plan, proc: LirProcSpecId, stmt: CFStmtId) ?AllocSite {
        for (self.alloc_sites) |site| {
            if (site.proc == proc and site.stmt == stmt) return site;
        }
        return null;
    }

    /// Look up the `CallerArenaCall` for `(caller, call_stmt)`, if present.
    pub fn callerArenaCallOf(self: *const Plan, caller: LirProcSpecId, call_stmt: CFStmtId) ?CallerArenaCall {
        for (self.caller_arena_calls) |call| {
            if (call.caller == caller and call.call_stmt == call_stmt) return call;
        }
        return null;
    }
};

/// Errors reported by `verifyPlan` if any promoted site violates an escape or loop-leak invariant.
pub const VerifyError = Allocator.Error || error{
    PromotedAllocationEscapes,
    PromotedAllocationLoopCarried,
    InvalidStackPromoteSite,
    InvalidCallerArenaCall,
    SummaryNotSound,
};

/// Directed value-flow edge `src -> dst` (escape flows backwards from `dst` to `src`).
const FlowEdge = struct {
    src: LocalId,
    dst: LocalId,
};

/// Call-site argument flow recorded for fast interprocedural fixpoint iteration.
const DirectCallRecord = struct {
    stmt: CFStmtId,
    target: LocalId,
    callee: LirProcSpecId,
    args: LIR.LocalSpan,
    enclosing_loop: ?JoinPointId,
};

/// Raw concrete allocation site discovered during the per-proc structural scan.
const RawAllocSite = struct {
    stmt: CFStmtId,
    target: LocalId,
    is_fixed_size_box: bool,
    enclosing_loop: ?JoinPointId,
};

/// Per-procedure extracted graph reused across interprocedural fixpoint iterations.
const ProcGraph = struct {
    proc_id: LirProcSpecId,
    is_analyzable: bool = false,
    params: LIR.LocalSpan = LIR.LocalSpan.empty(),
    /// Locals that flow directly to `ret` or external escape inside this procedure alone.
    base_escape: collections.DenseMap(LocalId, EscapeState),
    /// Intra-procedural flow edges (`src -> dst`, meaning `escape[src] |= escape[dst]`).
    edges: std.ArrayList(FlowEdge) = .empty,
    /// Direct calls to internal procedures (re-evaluated each fixpoint pass).
    calls: std.ArrayList(DirectCallRecord) = .empty,
    /// Concrete allocation sites in statement-discovery order.
    allocs: std.ArrayList(RawAllocSite) = .empty,
    /// Locals that are loop-carried (loop header join params or written inside a loop).
    loop_carried: collections.DenseMap(LocalId, void),

    fn init(allocator: Allocator, proc_id: LirProcSpecId) ProcGraph {
        return .{
            .proc_id = proc_id,
            .base_escape = collections.DenseMap(LocalId, EscapeState).init(allocator),
            .loop_carried = collections.DenseMap(LocalId, void).init(allocator),
        };
    }

    fn deinit(self: *ProcGraph, allocator: Allocator) void {
        self.base_escape.deinit();
        self.edges.deinit(allocator);
        self.calls.deinit(allocator);
        self.allocs.deinit(allocator);
        self.loop_carried.deinit();
    }
};

fn localMayCarryPointer(store: *const LirStore, layouts: *const layout_mod.Store, local: LocalId) bool {
    const idx = store.localLayout(local);
    if (idx == .opaque_ptr) return true;
    if (@backingInt(idx) >= layouts.layouts.len()) return true;
    const lv = layouts.getLayout(idx);
    return switch (lv.tag) {
        .ptr, .dynamic, .box, .box_of_zst, .list, .list_of_zst, .erased_callable => true,
        .scalar => switch (lv.getScalar().tag) {
            .str, .opaque_ptr => true,
            .int, .frac, .vector => false,
        },
        .struct_, .closure, .tag_union => layouts.layoutContainsRefcounted(lv),
        .zst, .hole => false,
    };
}

fn isFixedSizeBoxLayout(store: *const LirStore, layouts: *const layout_mod.Store, local: LocalId) bool {
    const idx = store.localLayout(local);
    if (@backingInt(idx) >= layouts.layouts.len()) return false;
    const lv = layouts.getLayout(idx);
    if (lv.tag != .box) return false;
    const payload_idx: layout_mod.Idx = @fromBackingInt(lv.data);
    if (@backingInt(payload_idx) >= layouts.layouts.len()) return false;
    const payload_lv = layouts.getLayout(payload_idx);
    return layouts.layoutSizeAlign(payload_lv).size > 0;
}

fn joinBaseEscape(map: *collections.DenseMap(LocalId, EscapeState), local: LocalId, state: EscapeState) Allocator.Error!void {
    if (state.eql(EscapeState.none)) return;
    const prev = map.get(local) orelse EscapeState.none;
    const next = prev.join(state);
    if (!next.eql(prev)) {
        try map.put(local, next);
    }
}

/// Extract per-procedure flow edges, loop-carried locals, and concrete allocation sites
/// in a single deterministic pass over the procedure's CFG.
fn buildProcGraph(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    proc_id: LirProcSpecId,
) Allocator.Error!ProcGraph {
    var graph = ProcGraph.init(allocator, proc_id);
    errdefer graph.deinit(allocator);

    const proc = store.getProcSpecImmediate(proc_id);
    graph.params = proc.args;
    const body = proc.body.get() orelse return graph;
    if (proc.hosted.get() != null or proc.external or proc.is_static_initializer or proc.abi != .roc) {
        return graph;
    }

    // Pass 1: Collect reachable statements, map join ids -> join body/params, and reject `.dyn`.
    var join_bodies = collections.DenseMap(JoinPointId, CFStmtId).init(allocator);
    defer join_bodies.deinit();
    var join_params = collections.DenseMap(JoinPointId, LIR.LocalSpan).init(allocator);
    defer join_params.deinit();
    var reachable = collections.DenseMap(CFStmtId, void).init(allocator);
    defer reachable.deinit();
    var order: std.ArrayList(CFStmtId) = .empty;
    defer order.deinit(allocator);
    var work: std.ArrayList(CFStmtId) = .empty;
    defer work.deinit(allocator);

    try work.append(allocator, body);
    while (work.pop()) |stmt_id| {
        if ((try reachable.getOrPut(stmt_id)).found_existing) continue;
        try order.append(allocator, stmt_id);
        const stmt = store.getCFStmt(stmt_id);
        if (stmt == .dyn) {
            return graph;
        }
        if (stmt == .join) {
            try join_bodies.put(stmt.join.id, stmt.join.body);
            try join_params.put(stmt.join.id, stmt.join.params);
        }
        try BodyClone.appendSuccessors(store, &work, stmt_id, allocator);
    }

    // Pass 2: 3-color DFS (1 = active, 2 = finished) to detect loop-header joins
    // (any join reached by a backedge `jump`) and map each statement inside a loop
    // to its innermost enclosing loop header.
    const DfsFrame = struct {
        stmt_id: CFStmtId,
        entered: bool,
        pushed_loop: bool,
    };
    var stmt_color = collections.DenseMap(CFStmtId, u8).init(allocator);
    defer stmt_color.deinit();
    var loop_headers = collections.DenseMap(JoinPointId, void).init(allocator);
    defer loop_headers.deinit();
    var join_body_to_id = collections.DenseMap(CFStmtId, JoinPointId).init(allocator);
    defer join_body_to_id.deinit();

    // First find which joins have backedges.
    {
        var dfs: std.ArrayList(DfsFrame) = .empty;
        defer dfs.deinit(allocator);
        try dfs.append(allocator, .{ .stmt_id = body, .entered = false, .pushed_loop = false });
        while (dfs.pop()) |frame| {
            if (frame.entered) {
                try stmt_color.put(frame.stmt_id, 2);
                continue;
            }
            if (stmt_color.get(frame.stmt_id)) |c| {
                if (c == 1) continue;
                continue;
            }
            try stmt_color.put(frame.stmt_id, 1);
            try dfs.append(allocator, .{ .stmt_id = frame.stmt_id, .entered = true, .pushed_loop = false });
            const stmt = store.getCFStmt(frame.stmt_id);
            if (stmt == .jump) {
                if (join_bodies.get(stmt.jump.target)) |target_body| {
                    if (stmt_color.get(target_body)) |c| {
                        if (c == 1) {
                            try loop_headers.put(stmt.jump.target, {});
                        }
                    } else {
                        try dfs.append(allocator, .{ .stmt_id = target_body, .entered = false, .pushed_loop = false });
                    }
                }
            } else {
                const start_len = dfs.items.len;
                var succs: std.ArrayList(CFStmtId) = .empty;
                defer succs.deinit(allocator);
                try BodyClone.appendSuccessors(store, &succs, frame.stmt_id, allocator);
                for (succs.items) |succ| {
                    try dfs.append(allocator, .{ .stmt_id = succ, .entered = false, .pushed_loop = false });
                }
                _ = start_len;
            }
        }
    }

    // Mark all loop-header join parameters as loop-carried and record loop_body -> loop_id.
    for (order.items) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        if (stmt == .join and loop_headers.contains(stmt.join.id)) {
            try join_body_to_id.put(stmt.join.body, stmt.join.id);
            const params = store.getLocalSpan(stmt.join.params);
            for (0..params.len) |pi| {
                try graph.loop_carried.put(GuardedList.at(params, pi), {});
            }
        }
    }

    // Compute innermost enclosing loop header per statement (only for statements
    // reachable inside a loop body).
    var stmt_loop = collections.DenseMap(CFStmtId, JoinPointId).init(allocator);
    defer stmt_loop.deinit();
    if (loop_headers.count() > 0) {
        var dfs: std.ArrayList(DfsFrame) = .empty;
        defer dfs.deinit(allocator);
        var active_loops: std.ArrayList(JoinPointId) = .empty;
        defer active_loops.deinit(allocator);
        var visited_loop = collections.DenseMap(CFStmtId, void).init(allocator);
        defer visited_loop.deinit();

        // Start from each loop header's body to mark every statement reachable within it.
        for (order.items) |stmt_id| {
            const stmt = store.getCFStmt(stmt_id);
            if (stmt != .join or !loop_headers.contains(stmt.join.id)) continue;
            const lid = stmt.join.id;
            visited_loop.clearRetainingCapacity();
            active_loops.clearRetainingCapacity();
            dfs.clearRetainingCapacity();
            try active_loops.append(allocator, lid);
            try dfs.append(allocator, .{ .stmt_id = stmt.join.body, .entered = false, .pushed_loop = false });
            while (dfs.pop()) |frame| {
                if (frame.entered) {
                    if (frame.pushed_loop) _ = active_loops.pop();
                    continue;
                }
                if ((try visited_loop.getOrPut(frame.stmt_id)).found_existing) continue;
                var pushed = false;
                if (join_body_to_id.get(frame.stmt_id)) |inner_id| {
                    if (inner_id != lid) {
                        try active_loops.append(allocator, inner_id);
                        pushed = true;
                    }
                }
                const cur_loop = active_loops.items[active_loops.items.len - 1];
                try stmt_loop.put(frame.stmt_id, cur_loop);
                try dfs.append(allocator, .{ .stmt_id = frame.stmt_id, .entered = true, .pushed_loop = pushed });

                const cur_stmt = store.getCFStmt(frame.stmt_id);
                var succs: std.ArrayList(CFStmtId) = .empty;
                defer succs.deinit(allocator);
                try BodyClone.appendSuccessors(store, &succs, frame.stmt_id, allocator);
                for (succs.items) |succ| {
                    try dfs.append(allocator, .{ .stmt_id = succ, .entered = false, .pushed_loop = false });
                }
                // Follow non-backedge forward jumps inside the loop body too.
                if (cur_stmt == .jump and cur_stmt.jump.target != cur_loop) {
                    if (join_bodies.get(cur_stmt.jump.target)) |tb| {
                        try dfs.append(allocator, .{ .stmt_id = tb, .entered = false, .pushed_loop = false });
                    }
                }
            }
        }
    }

    // Pass 3: Extract exact escape roots, directed flow edges, and allocation sites.
    for (order.items) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        const enc_loop = stmt_loop.get(stmt_id);

        switch (stmt) {
            .init_uninitialized,
            .assign_literal,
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
            .join,
            .jump,
            .crash,
            => {},
            .ret => |s| {
                if (localMayCarryPointer(store, layouts, s.value)) {
                    try joinBaseEscape(&graph.base_escape, s.value, EscapeState.returns_only);
                }
            },
            .set_local => |s| {
                if (localMayCarryPointer(store, layouts, s.target)) {
                    try graph.edges.append(allocator, .{ .src = s.value, .dst = s.target });
                }
                if (enc_loop != null and s.mode == .replace_existing) {
                    try graph.loop_carried.put(s.target, {});
                }
            },
            .assign_ref => |s| {
                switch (s.op.kind) {
                    .local, .nominal, .list_reinterpret, .field, .tag_payload, .tag_payload_struct => {
                        if (localMayCarryPointer(store, layouts, s.target)) {
                            try graph.edges.append(allocator, .{ .src = s.op.source, .dst = s.target });
                        }
                    },
                    .discriminant => {},
                }
            },
            .assign_struct => |s| {
                if (localMayCarryPointer(store, layouts, s.target)) {
                    const fields = store.getLocalSpan(s.fields);
                    for (0..fields.len) |fi| {
                        const f = GuardedList.at(fields, fi);
                        if (localMayCarryPointer(store, layouts, f)) {
                            try graph.edges.append(allocator, .{ .src = f, .dst = s.target });
                        }
                    }
                }
            },
            .assign_tag => |s| {
                if (s.payload) |p| {
                    if (localMayCarryPointer(store, layouts, s.target) and localMayCarryPointer(store, layouts, p)) {
                        try graph.edges.append(allocator, .{ .src = p, .dst = s.target });
                    }
                }
            },
            .assign_list => |s| {
                const elems = store.getLocalSpan(s.elems);
                if (elems.len > 0) {
                    try graph.allocs.append(allocator, .{
                        .stmt = stmt_id,
                        .target = s.target,
                        .is_fixed_size_box = false,
                        .enclosing_loop = enc_loop,
                    });
                }
                for (0..elems.len) |ei| {
                    const e = GuardedList.at(elems, ei);
                    if (localMayCarryPointer(store, layouts, e)) {
                        try graph.edges.append(allocator, .{ .src = e, .dst = s.target });
                    }
                }
            },
            .store_struct => |s| {
                // Storing through a raw pointer `dest` may make every field externally observable (Z3 Rule A7).
                const fields = store.getLocalSpan(s.fields);
                for (0..fields.len) |fi| {
                    const f = GuardedList.at(fields, fi);
                    if (localMayCarryPointer(store, layouts, f)) {
                        try joinBaseEscape(&graph.base_escape, f, EscapeState.external);
                    }
                }
            },
            .store_tag => |s| {
                if (s.payload) |p| {
                    if (localMayCarryPointer(store, layouts, p)) {
                        try joinBaseEscape(&graph.base_escape, p, EscapeState.external);
                    }
                }
            },
            .assign_low_level => |s| {
                const rc = store.stmtRow(s.rc_effect);
                if (rc.may_allocate) {
                    const is_fixed_box = (s.op == .box_box) and isFixedSizeBoxLayout(store, layouts, s.target);
                    try graph.allocs.append(allocator, .{
                        .stmt = stmt_id,
                        .target = s.target,
                        .is_fixed_size_box = is_fixed_box,
                        .enclosing_loop = enc_loop,
                    });
                }
                const target_carries_ptr = localMayCarryPointer(store, layouts, s.target);
                const flow_mask = rc.result_aliases_consumed_args | rc.retain_args | rc.result_borrows_args | rc.result_shares_args;
                const args = store.getLocalSpan(s.args);
                for (0..args.len) |ai| {
                    const arg = GuardedList.at(args, ai);
                    if (!localMayCarryPointer(store, layouts, arg)) continue;
                    const bit: u64 = if (ai < 64) (@as(u64, 1) << @intCast(ai)) else 0;
                    if ((flow_mask & bit) != 0) {
                        if (target_carries_ptr) {
                            try graph.edges.append(allocator, .{ .src = arg, .dst = s.target });
                        }
                    } else if (rc.retain_result and target_carries_ptr) {
                        try graph.edges.append(allocator, .{ .src = arg, .dst = s.target });
                    }
                }
            },
            .assign_call => |s| {
                try graph.calls.append(allocator, .{
                    .stmt = stmt_id,
                    .target = s.target,
                    .callee = s.proc,
                    .args = s.args,
                    .enclosing_loop = enc_loop,
                });
            },
            .assign_call_erased => |s| {
                // Unknown indirect callee: every pointer-carrying operand escapes externally (Z3 Rule A9).
                const data = store.stmtRow(s.data);
                if (localMayCarryPointer(store, layouts, data.closure)) {
                    try joinBaseEscape(&graph.base_escape, data.closure, EscapeState.external);
                }
                const args = store.getLocalSpan(data.args);
                for (0..args.len) |ai| {
                    const a = GuardedList.at(args, ai);
                    if (localMayCarryPointer(store, layouts, a)) {
                        try joinBaseEscape(&graph.base_escape, a, EscapeState.external);
                    }
                }
            },
            .assign_packed_erased_fn => |s| {
                const data = store.stmtRow(s.data);
                if (data.capture.get()) |cap| {
                    if (localMayCarryPointer(store, layouts, cap)) {
                        try joinBaseEscape(&graph.base_escape, cap, EscapeState.external);
                    }
                }
                if (data.reuse.get()) |reuse| {
                    if (localMayCarryPointer(store, layouts, reuse)) {
                        try joinBaseEscape(&graph.base_escape, reuse, EscapeState.external);
                    }
                }
            },
            .str_match => |s| {
                const data = store.stmtRow(s.data);
                const steps = store.getStrMatchSteps(data.steps);
                for (0..steps.len) |si| {
                    switch (GuardedList.at(steps, si).capture) {
                        .discard => {},
                        .view => |cap_local| {
                            try graph.edges.append(allocator, .{ .src = s.source, .dst = cap_local });
                        },
                    }
                }
            },
            .str_match_set => |s| {
                const arms = store.getStrMatchArms(s.arms);
                for (0..arms.len) |ai| {
                    const arm = GuardedList.at(arms, ai);
                    const steps = store.getStrMatchSteps(arm.steps);
                    for (0..steps.len) |si| {
                        switch (GuardedList.at(steps, si).capture) {
                            .discard => {},
                            .view => |cap_local| {
                                try graph.edges.append(allocator, .{ .src = s.source, .dst = cap_local });
                            },
                        }
                    }
                }
            },
            .dyn => unreachable, // rejected in Pass 1 above
        }
    }

    graph.is_analyzable = true;
    return graph;
}

/// Solve local escape states for one procedure given current interprocedural `summaries`.
fn solveProcLocalEscapes(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    graph: *ProcGraph,
    summaries: []const ProcSummary,
    out_escapes: *collections.DenseMap(LocalId, EscapeState),
) Allocator.Error!void {
    out_escapes.clearRetainingCapacity();

    // Seed with intra-procedural escape roots.
    var it = graph.base_escape.iterator();
    while (it.next()) |entry| {
        try out_escapes.put(entry.key_ptr.*, entry.value_ptr.*);
    }

    // Build dynamic call-induced edges & external escapes from current callee summaries.
    var call_edges: std.ArrayList(FlowEdge) = .empty;
    defer call_edges.deinit(allocator);

    for (graph.calls.items) |call| {
        const callee_idx = @backingInt(call.callee);
        const callee_sum: ?*const ProcSummary = if (callee_idx < summaries.len) &summaries[callee_idx] else null;
        const args = store.getLocalSpan(call.args);
        const target_carries_ptr = localMayCarryPointer(store, layouts, call.target);

        for (0..args.len) |ai| {
            const arg = GuardedList.at(args, ai);
            if (!localMayCarryPointer(store, layouts, arg)) continue;
            const pe = if (callee_sum) |cs| cs.paramEscape(ai) else EscapeState.top;
            if (pe.escapes_extern) {
                try joinBaseEscape(out_escapes, arg, EscapeState.external);
            }
            if (pe.may_return and target_carries_ptr) {
                try call_edges.append(allocator, .{ .src = arg, .dst = call.target });
            }
        }
    }

    // Fixed-point backward propagation over intra-proc + call-induced edges.
    var changed = true;
    while (changed) {
        changed = false;
        for (graph.edges.items) |e| {
            const dst_esc = out_escapes.get(e.dst) orelse EscapeState.none;
            if (dst_esc.eql(EscapeState.none)) continue;
            const src_esc = out_escapes.get(e.src) orelse EscapeState.none;
            const joined = src_esc.join(dst_esc);
            if (!joined.eql(src_esc)) {
                try out_escapes.put(e.src, joined);
                changed = true;
            }
        }
        for (call_edges.items) |e| {
            const dst_esc = out_escapes.get(e.dst) orelse EscapeState.none;
            if (dst_esc.eql(EscapeState.none)) continue;
            const src_esc = out_escapes.get(e.src) orelse EscapeState.none;
            const joined = src_esc.join(dst_esc);
            if (!joined.eql(src_esc)) {
                try out_escapes.put(e.src, joined);
                changed = true;
            }
        }
    }
}

/// Compute the set of locals that transitively flow into any loop-carried local
/// (ensuring Z3 Rule A8: allocations flowing across a loop backedge are never promoted
/// into per-iteration or unbounded outer arenas).
fn computeLoopCarriedSources(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    graph: *ProcGraph,
    summaries: []const ProcSummary,
    out_carried: *collections.DenseMap(LocalId, void),
) Allocator.Error!void {
    out_carried.clearRetainingCapacity();
    var it = graph.loop_carried.iterator();
    while (it.next()) |entry| {
        try out_carried.put(entry.key_ptr.*, {});
    }
    if (out_carried.count() == 0) return;

    var call_edges: std.ArrayList(FlowEdge) = .empty;
    defer call_edges.deinit(allocator);
    for (graph.calls.items) |call| {
        const callee_idx = @backingInt(call.callee);
        const callee_sum: ?*const ProcSummary = if (callee_idx < summaries.len) &summaries[callee_idx] else null;
        const args = store.getLocalSpan(call.args);
        const target_carries_ptr = localMayCarryPointer(store, layouts, call.target);
        if (!target_carries_ptr) continue;
        for (0..args.len) |ai| {
            const arg = GuardedList.at(args, ai);
            if (!localMayCarryPointer(store, layouts, arg)) continue;
            const pe = if (callee_sum) |cs| cs.paramEscape(ai) else EscapeState.top;
            if (pe.may_return) {
                try call_edges.append(allocator, .{ .src = arg, .dst = call.target });
            }
        }
    }

    var changed = true;
    while (changed) {
        changed = false;
        for (graph.edges.items) |e| {
            if (out_carried.contains(e.dst) and !out_carried.contains(e.src)) {
                try out_carried.put(e.src, {});
                changed = true;
            }
        }
        for (call_edges.items) |e| {
            if (out_carried.contains(e.dst) and !out_carried.contains(e.src)) {
                try out_carried.put(e.src, {});
                changed = true;
            }
        }
    }
}

/// Analyze every procedure in `store` and produce a deterministic escape & arena plan.
pub fn analyze(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
) Allocator.Error!Plan {
    const proc_count = store.procSpecCount();
    const summaries = try allocator.alloc(ProcSummary, proc_count);
    errdefer allocator.free(summaries);

    var graphs = try allocator.alloc(ProcGraph, proc_count);
    defer {
        for (graphs) |*g| g.deinit(allocator);
        allocator.free(graphs);
    }

    for (0..proc_count) |pi| {
        const proc_id: LirProcSpecId = @fromBackingInt(@as(u32, @intCast(pi)));
        graphs[pi] = try buildProcGraph(allocator, store, layouts, proc_id);
        const params = store.getLocalSpan(graphs[pi].params);
        if (graphs[pi].is_analyzable) {
            // Least-fixpoint seed: analyzable params start at `EscapeState.none` and
            // monotonically rise under `EscapeState.join` (Z3 Rule A1).
            summaries[pi] = .{
                .is_analyzable = true,
                .param_escape = @splat(EscapeState.none),
                .return_alloc_escape = EscapeState.none,
                .has_local_allocs = graphs[pi].allocs.items.len > 0,
                .param_count = @intCast(params.len),
            };
        } else {
            summaries[pi] = .{
                .is_analyzable = false,
                .param_escape = @splat(EscapeState.top),
                .return_alloc_escape = EscapeState.top,
                .has_local_allocs = false,
                .param_count = @intCast(params.len),
            };
        }
    }

    // Interprocedural least fixpoint over all analyzable procedures.
    var local_escapes = collections.DenseMap(LocalId, EscapeState).init(allocator);
    defer local_escapes.deinit();

    var changed = true;
    while (changed) {
        changed = false;
        for (0..proc_count) |pi| {
            if (!graphs[pi].is_analyzable) continue;
            try solveProcLocalEscapes(allocator, store, layouts, &graphs[pi], summaries, &local_escapes);

            const params = store.getLocalSpan(graphs[pi].params);
            const tracked = @min(params.len, max_tracked_params);
            for (0..tracked) |idx| {
                const p_local = GuardedList.at(params, idx);
                const new_esc = summaries[pi].param_escape[idx].join(local_escapes.get(p_local) orelse EscapeState.none);
                if (!new_esc.eql(summaries[pi].param_escape[idx])) {
                    summaries[pi].param_escape[idx] = new_esc;
                    changed = true;
                }
            }

            // Compute aggregate escape of allocations birthed locally (or returned from
            // caller-arena callees) that flow into `ret`.
            var ret_alloc_esc = summaries[pi].return_alloc_escape;
            for (graphs[pi].allocs.items) |a| {
                const a_esc = local_escapes.get(a.target) orelse EscapeState.none;
                if (a_esc.may_return) {
                    ret_alloc_esc = ret_alloc_esc.join(a_esc);
                }
            }
            for (graphs[pi].calls.items) |call| {
                const callee_idx = @backingInt(call.callee);
                if (callee_idx < summaries.len and summaries[callee_idx].has_local_allocs) {
                    const c_esc = local_escapes.get(call.target) orelse EscapeState.none;
                    if (c_esc.may_return) {
                        ret_alloc_esc = ret_alloc_esc.join(summaries[callee_idx].return_alloc_escape).join(c_esc);
                        if (!summaries[pi].has_local_allocs) {
                            summaries[pi].has_local_allocs = true;
                            changed = true;
                        }
                    }
                }
            }
            if (!ret_alloc_esc.eql(summaries[pi].return_alloc_escape)) {
                summaries[pi].return_alloc_escape = ret_alloc_esc;
                changed = true;
            }
        }
    }

    // Final per-procedure classification of allocation sites and caller-arena calls.
    var alloc_sites: std.ArrayList(AllocSite) = .empty;
    errdefer alloc_sites.deinit(allocator);
    var caller_arena_calls: std.ArrayList(CallerArenaCall) = .empty;
    errdefer caller_arena_calls.deinit(allocator);
    var carried_sources = collections.DenseMap(LocalId, void).init(allocator);
    defer carried_sources.deinit();

    for (0..proc_count) |pi| {
        if (!graphs[pi].is_analyzable) continue;
        const proc_id: LirProcSpecId = @fromBackingInt(@as(u32, @intCast(pi)));
        try solveProcLocalEscapes(allocator, store, layouts, &graphs[pi], summaries, &local_escapes);
        try computeLoopCarriedSources(allocator, store, layouts, &graphs[pi], summaries, &carried_sources);

        for (graphs[pi].allocs.items) |a| {
            const esc = local_escapes.get(a.target) orelse EscapeState.none;
            const decision: StorageDecision = blk: {
                if (esc.escapes_extern) break :blk .heap;
                if (esc.may_return) break :blk .callee_return_arena_candidate;
                if (carried_sources.contains(a.target)) break :blk .heap;
                if (a.is_fixed_size_box) break :blk .stack_promote;
                if (a.enclosing_loop) |lid| break :blk .{ .loop_iter_arena = lid };
                break :blk .proc_scoped_arena;
            };
            try alloc_sites.append(allocator, .{
                .proc = proc_id,
                .stmt = a.stmt,
                .target = a.target,
                .escape = esc,
                .decision = decision,
            });
        }

        // Identify caller-arena call sites (Z3 Rule A4: `check(make(depth))`).
        for (graphs[pi].calls.items) |call| {
            const callee_idx = @backingInt(call.callee);
            if (callee_idx >= summaries.len or !summaries[callee_idx].isCallerArenaCallee()) continue;
            const call_esc = local_escapes.get(call.target) orelse EscapeState.none;
            if (!call_esc.eql(EscapeState.none)) continue;
            if (carried_sources.contains(call.target)) continue;

            const region: ArenaRegion = if (call.enclosing_loop) |lid|
                .{ .loop_iter = lid }
            else
                .proc_scope;
            try caller_arena_calls.append(allocator, .{
                .caller = proc_id,
                .call_stmt = call.stmt,
                .callee = call.callee,
                .target = call.target,
                .region = region,
            });
        }
    }

    return .{
        .allocator = allocator,
        .summaries = summaries,
        .alloc_sites = try alloc_sites.toOwnedSlice(allocator),
        .caller_arena_calls = try caller_arena_calls.toOwnedSlice(allocator),
    };
}

/// Independent structural certifier re-checking every promoted allocation site and
/// caller-arena call site in `plan` against `store` and `layouts`.
pub fn verifyPlan(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    plan: *const Plan,
) VerifyError!void {
    const proc_count = store.procSpecCount();
    if (plan.summaries.len != proc_count) return error.SummaryNotSound;

    var local_escapes = collections.DenseMap(LocalId, EscapeState).init(allocator);
    defer local_escapes.deinit();
    var carried_sources = collections.DenseMap(LocalId, void).init(allocator);
    defer carried_sources.deinit();

    for (0..proc_count) |pi| {
        const proc_id: LirProcSpecId = @fromBackingInt(@as(u32, @intCast(pi)));
        var graph = try buildProcGraph(allocator, store, layouts, proc_id);
        defer graph.deinit(allocator);

        if (!graph.is_analyzable) {
            if (plan.summaries[pi].is_analyzable) return error.SummaryNotSound;
            continue;
        }
        try solveProcLocalEscapes(allocator, store, layouts, &graph, plan.summaries, &local_escapes);
        try computeLoopCarriedSources(allocator, store, layouts, &graph, plan.summaries, &carried_sources);

        // Verify summary soundness: every param's computed escape <= recorded summary.
        const params = store.getLocalSpan(graph.params);
        const tracked = @min(params.len, max_tracked_params);
        for (0..tracked) |idx| {
            const p_local = GuardedList.at(params, idx);
            const actual = local_escapes.get(p_local) orelse EscapeState.none;
            if (!actual.leq(plan.summaries[pi].param_escape[idx])) {
                return error.SummaryNotSound;
            }
        }

        // Verify every promoted allocation site in this procedure.
        for (plan.alloc_sites) |site| {
            if (site.proc != proc_id) continue;
            const actual = local_escapes.get(site.target) orelse EscapeState.none;
            switch (site.decision) {
                .heap => {},
                .callee_return_arena_candidate => {
                    if (actual.escapes_extern or !actual.may_return) {
                        return error.PromotedAllocationEscapes;
                    }
                },
                .stack_promote => {
                    if (!actual.eql(EscapeState.none)) return error.PromotedAllocationEscapes;
                    if (carried_sources.contains(site.target)) return error.PromotedAllocationLoopCarried;
                    const stmt = store.getCFStmt(site.stmt);
                    if (stmt != .assign_low_level or stmt.assign_low_level.op != .box_box or !isFixedSizeBoxLayout(store, layouts, site.target)) {
                        return error.InvalidStackPromoteSite;
                    }
                },
                .proc_scoped_arena, .loop_iter_arena => {
                    if (!actual.eql(EscapeState.none)) return error.PromotedAllocationEscapes;
                    if (carried_sources.contains(site.target)) return error.PromotedAllocationLoopCarried;
                },
            }
        }

        // Verify every caller-arena call site in this procedure.
        for (plan.caller_arena_calls) |call| {
            if (call.caller != proc_id) continue;
            const callee_idx = @backingInt(call.callee);
            if (callee_idx >= plan.summaries.len or !plan.summaries[callee_idx].isCallerArenaCallee()) {
                return error.InvalidCallerArenaCall;
            }
            const actual = local_escapes.get(call.target) orelse EscapeState.none;
            if (!actual.eql(EscapeState.none)) return error.PromotedAllocationEscapes;
            if (carried_sources.contains(call.target)) return error.PromotedAllocationLoopCarried;
        }
    }
}

test "escape_arena: non-escaping Box(u64) promotes to stack_promote" {
    const allocator = std.testing.allocator;
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();
    const box_u64 = try layouts.insertLayout(layout_mod.Layout.box(.u64));

    var store = LirStore.init(allocator);
    defer store.deinit();

    const x = try store.addLocal(.{ .layout_idx = .u64 });
    const boxed = try store.addLocal(.{ .layout_idx = box_u64 });
    const unboxed = try store.addLocal(.{ .layout_idx = .u64 });

    const s_ret = try store.addCFStmt(.{ .ret = .{ .value = unboxed } }, .test_fixture);
    const s_unbox = try store.addCFStmt(.{ .assign_low_level = .{
        .target = unboxed,
        .op = .box_unbox,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.box_unbox.rcEffect()),
        .args = try store.addLocalSpan(&.{boxed}),
        .next = s_ret,
    } }, .test_fixture);
    const s_box = try store.addCFStmt(.{ .assign_low_level = .{
        .target = boxed,
        .op = .box_box,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.box_box.rcEffect()),
        .args = try store.addLocalSpan(&.{x}),
        .next = s_unbox,
    } }, .test_fixture);

    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = try store.addLocalSpan(&.{x}),
        .body = .some(s_box),
        .ret_layout = .u64,
    }, .none);

    var plan = try analyze(allocator, &store, &layouts);
    defer plan.deinit();
    try verifyPlan(allocator, &store, &layouts, &plan);

    const site = plan.allocSiteOf(proc, s_box) orelse return error.TestUnexpectedResult;
    try std.testing.expectEqual(StorageDecision.stack_promote, site.decision);
    try std.testing.expect(site.escape.eql(EscapeState.none));
}

test "escape_arena: returning Box(u64) is rejected for local promotion and marked callee_return_arena_candidate" {
    const allocator = std.testing.allocator;
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();
    const box_u64 = try layouts.insertLayout(layout_mod.Layout.box(.u64));

    var store = LirStore.init(allocator);
    defer store.deinit();

    const x = try store.addLocal(.{ .layout_idx = .u64 });
    const boxed = try store.addLocal(.{ .layout_idx = box_u64 });

    const s_ret = try store.addCFStmt(.{ .ret = .{ .value = boxed } }, .test_fixture);
    const s_box = try store.addCFStmt(.{ .assign_low_level = .{
        .target = boxed,
        .op = .box_box,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.box_box.rcEffect()),
        .args = try store.addLocalSpan(&.{x}),
        .next = s_ret,
    } }, .test_fixture);

    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(2),
        .args = try store.addLocalSpan(&.{x}),
        .body = .some(s_box),
        .ret_layout = box_u64,
    }, .none);

    var plan = try analyze(allocator, &store, &layouts);
    defer plan.deinit();
    try verifyPlan(allocator, &store, &layouts, &plan);

    const site = plan.allocSiteOf(proc, s_box) orelse return error.TestUnexpectedResult;
    try std.testing.expectEqual(StorageDecision.callee_return_arena_candidate, site.decision);
    try std.testing.expect(plan.summaryOf(proc).isCallerArenaCallee());
}

test "escape_arena: binary_trees pattern check(make(x)) promotes make call to caller scoped arena" {
    const allocator = std.testing.allocator;
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();
    const box_u64 = try layouts.insertLayout(layout_mod.Layout.box(.u64));

    var store = LirStore.init(allocator);
    defer store.deinit();

    // make(x: u64) -> Box(u64)
    const m_x = try store.addLocal(.{ .layout_idx = .u64 });
    const m_box = try store.addLocal(.{ .layout_idx = box_u64 });
    const m_ret = try store.addCFStmt(.{ .ret = .{ .value = m_box } }, .test_fixture);
    const m_alloc = try store.addCFStmt(.{ .assign_low_level = .{
        .target = m_box,
        .op = .box_box,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.box_box.rcEffect()),
        .args = try store.addLocalSpan(&.{m_x}),
        .next = m_ret,
    } }, .test_fixture);
    const make_proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(10),
        .args = try store.addLocalSpan(&.{m_x}),
        .body = .some(m_alloc),
        .ret_layout = box_u64,
    }, .none);

    // check(node: Box(u64)) -> u64 (unboxes scalar and returns it; param does not escape!)
    const c_node = try store.addLocal(.{ .layout_idx = box_u64 });
    const c_val = try store.addLocal(.{ .layout_idx = .u64 });
    const c_ret = try store.addCFStmt(.{ .ret = .{ .value = c_val } }, .test_fixture);
    const c_unbox = try store.addCFStmt(.{ .assign_low_level = .{
        .target = c_val,
        .op = .box_unbox,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.box_unbox.rcEffect()),
        .args = try store.addLocalSpan(&.{c_node}),
        .next = c_ret,
    } }, .test_fixture);
    const check_proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(11),
        .args = try store.addLocalSpan(&.{c_node}),
        .body = .some(c_unbox),
        .ret_layout = .u64,
    }, .none);

    // main(n: u64) -> u64 { t = make(n); r = check(t); ret r }
    const main_n = try store.addLocal(.{ .layout_idx = .u64 });
    const main_t = try store.addLocal(.{ .layout_idx = box_u64 });
    const main_r = try store.addLocal(.{ .layout_idx = .u64 });
    const main_ret = try store.addCFStmt(.{ .ret = .{ .value = main_r } }, .test_fixture);
    const main_check = try store.addCFStmt(.{ .assign_call = .{
        .target = main_r,
        .proc = check_proc,
        .args = try store.addLocalSpan(&.{main_t}),
        .next = main_ret,
    } }, .test_fixture);
    const main_make = try store.addCFStmt(.{ .assign_call = .{
        .target = main_t,
        .proc = make_proc,
        .args = try store.addLocalSpan(&.{main_n}),
        .next = main_check,
    } }, .test_fixture);
    const main_proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(12),
        .args = try store.addLocalSpan(&.{main_n}),
        .body = .some(main_make),
        .ret_layout = .u64,
    }, .none);

    var plan = try analyze(allocator, &store, &layouts);
    defer plan.deinit();
    try verifyPlan(allocator, &store, &layouts, &plan);

    try std.testing.expect(plan.summaryOf(check_proc).paramEscape(0).eql(EscapeState.none));
    try std.testing.expect(plan.summaryOf(make_proc).isCallerArenaCallee());
    const arena_call = plan.callerArenaCallOf(main_proc, main_make) orelse return error.TestUnexpectedResult;
    try std.testing.expectEqual(make_proc, arena_call.callee);
    try std.testing.expectEqual(ArenaRegion.proc_scope, arena_call.region);
}

test "escape_arena: loop-body non-escaping List uses loop_iter_arena; loop-carried List stays heap" {
    const allocator = std.testing.allocator;
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();
    const list_u64 = try layouts.insertLayout(layout_mod.Layout.list(.u64));

    var store = LirStore.init(allocator);
    defer store.deinit();

    // Loop with:
    //   - `tmp = [i]` (dead before backedge -> loop_iter_arena)
    //   - `carried = [i]` -> `set_local acc = carried` (flows across backedge -> heap!)
    const n = try store.addLocal(.{ .layout_idx = .u64 });
    const i = try store.addLocal(.{ .layout_idx = .u64 });
    const zero = try store.addLocal(.{ .layout_idx = .u64 });
    const cond = try store.addLocal(.{ .layout_idx = .bool });
    const tmp_list = try store.addLocal(.{ .layout_idx = list_u64 });
    const carried_list = try store.addLocal(.{ .layout_idx = list_u64 });
    const acc_list = try store.addLocal(.{ .layout_idx = list_u64 });
    const init_empty = try store.addLocal(.{ .layout_idx = list_u64 });
    const tmp_len = try store.addLocal(.{ .layout_idx = .u64 });

    const loop_id: JoinPointId = @fromBackingInt(1);
    const s_ret = try store.addCFStmt(.{ .ret = .{ .value = i } }, .test_fixture);
    const s_jmp_back = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
    const s_set_acc = try store.addCFStmt(.{ .set_local = .{ .target = acc_list, .value = carried_list, .mode = .replace_existing, .next = s_jmp_back } }, .test_fixture);
    const s_alloc_carried = try store.addCFStmt(.{ .assign_list = .{ .target = carried_list, .elems = try store.addLocalSpan(&.{i}), .next = s_set_acc } }, .test_fixture);
    const s_len = try store.addCFStmt(.{ .assign_low_level = .{
        .target = tmp_len,
        .op = .list_len,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.list_len.rcEffect()),
        .args = try store.addLocalSpan(&.{tmp_list}),
        .next = s_alloc_carried,
    } }, .test_fixture);
    const s_alloc_tmp = try store.addCFStmt(.{ .assign_list = .{ .target = tmp_list, .elems = try store.addLocalSpan(&.{i}), .next = s_len } }, .test_fixture);
    const s_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_alloc_tmp }}),
        .default_branch = s_ret,
    } }, .test_fixture);
    const s_cmp = try store.addCFStmt(.{ .assign_low_level = .{
        .target = cond,
        .op = .num_is_lt,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.num_is_lt.rcEffect()),
        .args = try store.addLocalSpan(&.{ i, n }),
        .next = s_sw,
    } }, .test_fixture);
    const s_jmp_enter = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
    const s_init_acc = try store.addCFStmt(.{ .set_local = .{ .target = acc_list, .value = init_empty, .mode = .initialize_join_param, .next = s_jmp_enter } }, .test_fixture);
    const s_init_i = try store.addCFStmt(.{ .set_local = .{ .target = i, .value = zero, .mode = .initialize_join_param, .next = s_init_acc } }, .test_fixture);
    const s_join = try store.addCFStmt(.{ .join = .{
        .id = loop_id,
        .params = try store.addLocalSpan(&.{ i, acc_list }),
        .body = s_cmp,
        .remainder = s_init_i,
    } }, .test_fixture);
    const s_empty = try store.addCFStmt(.{ .assign_list = .{ .target = init_empty, .elems = LIR.LocalSpan.empty(), .next = s_join } }, .test_fixture);
    const s_zero = try store.addCFStmt(.{ .assign_literal = .{
        .target = zero,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = s_empty,
    } }, .test_fixture);

    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(20),
        .args = try store.addLocalSpan(&.{n}),
        .body = .some(s_zero),
        .ret_layout = .u64,
    }, .none);

    var plan = try analyze(allocator, &store, &layouts);
    defer plan.deinit();
    try verifyPlan(allocator, &store, &layouts, &plan);

    const tmp_site = plan.allocSiteOf(proc, s_alloc_tmp) orelse return error.TestUnexpectedResult;
    try std.testing.expectEqual(StorageDecision{ .loop_iter_arena = loop_id }, tmp_site.decision);

    const carried_site = plan.allocSiteOf(proc, s_alloc_carried) orelse return error.TestUnexpectedResult;
    try std.testing.expectEqual(StorageDecision.heap, carried_site.decision);
}

test "escape_arena: store_struct into raw pointer and indirect erased call force heap" {
    const allocator = std.testing.allocator;
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();
    const box_u64 = try layouts.insertLayout(layout_mod.Layout.box(.u64));
    const ptr_box = try layouts.insertLayout(layout_mod.Layout.ptr(box_u64));
    const erased_fn = try layouts.insertLayout(layout_mod.Layout.erasedCallable());

    var store = LirStore.init(allocator);
    defer store.deinit();

    // Case 1: store_struct escapes boxed local through raw pointer param.
    const out_ptr = try store.addLocal(.{ .layout_idx = ptr_box });
    const x = try store.addLocal(.{ .layout_idx = .u64 });
    const b1 = try store.addLocal(.{ .layout_idx = box_u64 });
    const s1_ret = try store.addCFStmt(.{ .ret = .{ .value = x } }, .test_fixture);
    const s1_store = try store.addCFStmt(.{ .store_struct = .{
        .dest = out_ptr,
        .struct_layout = box_u64,
        .fields = try store.addLocalSpan(&.{b1}),
        .next = s1_ret,
    } }, .test_fixture);
    const s1_box = try store.addCFStmt(.{ .assign_low_level = .{
        .target = b1,
        .op = .box_box,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.box_box.rcEffect()),
        .args = try store.addLocalSpan(&.{x}),
        .next = s1_store,
    } }, .test_fixture);
    const proc1 = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(30),
        .args = try store.addLocalSpan(&.{ out_ptr, x }),
        .body = .some(s1_box),
        .ret_layout = .u64,
    }, .none);

    // Case 2: assign_call_erased passes boxed local to unknown closure.
    const cls = try store.addLocal(.{ .layout_idx = erased_fn });
    const x2 = try store.addLocal(.{ .layout_idx = .u64 });
    const b2 = try store.addLocal(.{ .layout_idx = box_u64 });
    const res2 = try store.addLocal(.{ .layout_idx = .u64 });
    const s2_ret = try store.addCFStmt(.{ .ret = .{ .value = res2 } }, .test_fixture);
    const erased_data = try store.addStmtRow(LIR.ErasedCallData, .{
        .closure = cls,
        .args = try store.addLocalSpan(&.{b2}),
        .arg_plan = @fromBackingInt(0),
    });
    const s2_call = try store.addCFStmt(.{ .assign_call_erased = .{
        .target = res2,
        .data = erased_data,
        .next = s2_ret,
    } }, .test_fixture);
    const s2_box = try store.addCFStmt(.{ .assign_low_level = .{
        .target = b2,
        .op = .box_box,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.box_box.rcEffect()),
        .args = try store.addLocalSpan(&.{x2}),
        .next = s2_call,
    } }, .test_fixture);
    const proc2 = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(31),
        .args = try store.addLocalSpan(&.{ cls, x2 }),
        .body = .some(s2_box),
        .ret_layout = .u64,
    }, .none);

    var plan = try analyze(allocator, &store, &layouts);
    defer plan.deinit();
    try verifyPlan(allocator, &store, &layouts, &plan);

    const site1 = plan.allocSiteOf(proc1, s1_box) orelse return error.TestUnexpectedResult;
    try std.testing.expectEqual(StorageDecision.heap, site1.decision);
    try std.testing.expect(site1.escape.escapes_extern);

    const site2 = plan.allocSiteOf(proc2, s2_box) orelse return error.TestUnexpectedResult;
    try std.testing.expectEqual(StorageDecision.heap, site2.decision);
    try std.testing.expect(site2.escape.escapes_extern);
}

test "escape_arena: recursive check(make(i)) inside a loop promotes to loop_iter caller arena" {
    const allocator = std.testing.allocator;
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();
    const box_u64 = try layouts.insertLayout(layout_mod.Layout.box(.u64));

    var store = LirStore.init(allocator);
    defer store.deinit();

    // make(x: u64) -> Box(u64)
    const m_x = try store.addLocal(.{ .layout_idx = .u64 });
    const m_box = try store.addLocal(.{ .layout_idx = box_u64 });
    const m_ret = try store.addCFStmt(.{ .ret = .{ .value = m_box } }, .test_fixture);
    const m_alloc = try store.addCFStmt(.{ .assign_low_level = .{
        .target = m_box,
        .op = .box_box,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.box_box.rcEffect()),
        .args = try store.addLocalSpan(&.{m_x}),
        .next = m_ret,
    } }, .test_fixture);
    const make_proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(40),
        .args = try store.addLocalSpan(&.{m_x}),
        .body = .some(m_alloc),
        .ret_layout = box_u64,
    }, .none);

    // Self-recursive check_rec(node: Box(u64), depth: u64) -> u64 (param 0 never escapes!).
    const c_node = try store.addLocal(.{ .layout_idx = box_u64 });
    const c_depth = try store.addLocal(.{ .layout_idx = .u64 });
    const c_zero = try store.addLocal(.{ .layout_idx = .u64 });
    const c_is_zero = try store.addLocal(.{ .layout_idx = .bool });
    const c_val = try store.addLocal(.{ .layout_idx = .u64 });
    const c_rec = try store.addLocal(.{ .layout_idx = .u64 });
    const check_proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(41),
        .args = try store.addLocalSpan(&.{ c_node, c_depth }),
        .body = .none,
        .ret_layout = .u64,
    }, .none);
    const c_ret_base = try store.addCFStmt(.{ .ret = .{ .value = c_val } }, .test_fixture);
    const c_unbox = try store.addCFStmt(.{ .assign_low_level = .{
        .target = c_val,
        .op = .box_unbox,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.box_unbox.rcEffect()),
        .args = try store.addLocalSpan(&.{c_node}),
        .next = c_ret_base,
    } }, .test_fixture);
    const c_ret_rec = try store.addCFStmt(.{ .ret = .{ .value = c_rec } }, .test_fixture);
    const c_call_rec = try store.addCFStmt(.{ .assign_call = .{
        .target = c_rec,
        .proc = check_proc,
        .args = try store.addLocalSpan(&.{ c_node, c_zero }),
        .next = c_ret_rec,
    } }, .test_fixture);
    const c_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = c_is_zero,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = c_unbox }}),
        .default_branch = c_call_rec,
    } }, .test_fixture);
    const c_cmp = try store.addCFStmt(.{ .assign_low_level = .{
        .target = c_is_zero,
        .op = .num_is_eq,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.num_is_eq.rcEffect()),
        .args = try store.addLocalSpan(&.{ c_depth, c_zero }),
        .next = c_sw,
    } }, .test_fixture);
    const c_lit0 = try store.addCFStmt(.{ .assign_literal = .{
        .target = c_zero,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = c_cmp,
    } }, .test_fixture);
    store.setProcSpecBody(check_proc, c_lit0);

    // Loop driver: while i < n { t = make(i); sum = check_rec(t, i); jump loop }
    const n = try store.addLocal(.{ .layout_idx = .u64 });
    const i = try store.addLocal(.{ .layout_idx = .u64 });
    const sum = try store.addLocal(.{ .layout_idx = .u64 });
    const zero = try store.addLocal(.{ .layout_idx = .u64 });
    const cond = try store.addLocal(.{ .layout_idx = .bool });
    const tree = try store.addLocal(.{ .layout_idx = box_u64 });
    const checked = try store.addLocal(.{ .layout_idx = .u64 });

    const loop_id: JoinPointId = @fromBackingInt(1);
    const d_ret = try store.addCFStmt(.{ .ret = .{ .value = sum } }, .test_fixture);
    const d_jmp_back = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
    const d_set_sum = try store.addCFStmt(.{ .set_local = .{ .target = sum, .value = checked, .mode = .replace_existing, .next = d_jmp_back } }, .test_fixture);
    const d_check = try store.addCFStmt(.{ .assign_call = .{
        .target = checked,
        .proc = check_proc,
        .args = try store.addLocalSpan(&.{ tree, i }),
        .next = d_set_sum,
    } }, .test_fixture);
    const d_make = try store.addCFStmt(.{ .assign_call = .{
        .target = tree,
        .proc = make_proc,
        .args = try store.addLocalSpan(&.{i}),
        .next = d_check,
    } }, .test_fixture);
    const d_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = d_make }}),
        .default_branch = d_ret,
    } }, .test_fixture);
    const d_cmp = try store.addCFStmt(.{ .assign_low_level = .{
        .target = cond,
        .op = .num_is_lt,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.num_is_lt.rcEffect()),
        .args = try store.addLocalSpan(&.{ i, n }),
        .next = d_sw,
    } }, .test_fixture);
    const d_jmp_enter = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
    const d_init_sum = try store.addCFStmt(.{ .set_local = .{ .target = sum, .value = zero, .mode = .initialize_join_param, .next = d_jmp_enter } }, .test_fixture);
    const d_init_i = try store.addCFStmt(.{ .set_local = .{ .target = i, .value = zero, .mode = .initialize_join_param, .next = d_init_sum } }, .test_fixture);
    const d_join = try store.addCFStmt(.{ .join = .{
        .id = loop_id,
        .params = try store.addLocalSpan(&.{ i, sum }),
        .body = d_cmp,
        .remainder = d_init_i,
    } }, .test_fixture);
    const d_zero = try store.addCFStmt(.{ .assign_literal = .{
        .target = zero,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = d_join,
    } }, .test_fixture);
    const driver_proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(42),
        .args = try store.addLocalSpan(&.{n}),
        .body = .some(d_zero),
        .ret_layout = .u64,
    }, .none);

    var plan = try analyze(allocator, &store, &layouts);
    defer plan.deinit();
    try verifyPlan(allocator, &store, &layouts, &plan);

    try std.testing.expect(plan.summaryOf(check_proc).paramEscape(0).eql(EscapeState.none));
    const arena_call = plan.callerArenaCallOf(driver_proc, d_make) orelse return error.TestUnexpectedResult;
    try std.testing.expectEqual(make_proc, arena_call.callee);
    try std.testing.expectEqual(ArenaRegion{ .loop_iter = loop_id }, arena_call.region);
}
