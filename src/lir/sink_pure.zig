//! Exact pre-ARC single-arm sinking of `PureTotal` computations.
//!
//! Sinks `PureTotal` statements (and transitive chains of them) that precede a
//! `switch_stmt` directly into the entry of the single switch arm that
//! exclusively consumes them, without creating new statements or locals.
//!
//! Soundness invariants:
//! - Only `PureTotal` statements (`pure_total.zig`, backed by
//!   `base.LowLevel.totality()`) with a single definition of their target
//!   local (`def_count == 1`) and a single incoming CFG edge (`pred_count == 1`)
//!   are eligible to sink. Trapping, crashing, precondition-bearing,
//!   side-effecting, or non-terminating operations are never sunk.
//! - A statement is never sunk past a write to any of its read operands, never
//!   sunk across a `join.body` edge (only along the exact 1-to-1 `join ->
//!   join.remainder` fallthrough edge when `JoinExtra` is empty), never sunk
//!   across `.dyn` (`frame_alloc` / `slot_store`, with all `local.dyn.?.desc`
//!   and `ProductShape.descriptors` additionally pinned at procedure entry),
//!   never sunk across writes to dynamic `.boxy` locals (`Local.dyn != null`,
//!   which overwrite frame buffers potentially aliased by `.view` locals),
//!   never sunk across explicit RC statements (`.incref`, `.decref`,
//!   `.decref_if_initialized`, `.free`), never sunk across refcount-observing
//!   uniqueness queries (`LowLevel.observesRefcount()`), and never sunk across
//!   memory mutations (`store_struct`, `store_tag`, non-`PureTotal`/tail/
//!   impure-extra `assign_call`, `assign_call_erased`, or
//!   `LowLevel.mutatesMemory()`).
//! - Exclusivity to one switch arm is proven via the exact structural DAG
//!   dominator tree (built in `O((V + E) log V)` with binary-lifting LCA).
//!   A reader lies strictly inside arm `k` iff arm `k`'s unique-entry head
//!   (`pred_count == 1`) dominates the reader. Reads in any `join.body` or
//!   `switch_stmt.continuation` are siblings of switch arms in the structural
//!   DAG and are therefore never dominated by a single arm.
//! - Switches are processed once in reverse topological order (strictly
//!   `O((V + E) log V)` worst-case time, with zero cascaded re-walking across
//!   nested switches). When sinking from a `join.body` entry, `proc.join_points`
//!   is updated alongside `CFStmt.join.body`.
//! - `ProcShapes.switch_stmt` skips switch-free procedures in release builds;
//!   Debug builds still scan them to verify `ProcShapes.switch_stmt` is an
//!   exact superset.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const collections = @import("collections");
const core = @import("lir_core");
const BodyClone = @import("body_clone.zig");
const PureTotal = @import("pure_total.zig");

const Allocator = std.mem.Allocator;
const LIR = core.LIR;
const LirStore = core.LirStore;
const CFStmtId = LIR.CFStmtId;
const JoinPointId = LIR.JoinPointId;
const LocalId = LIR.LocalId;
const LirProcSpecId = LIR.LirProcSpecId;
const GuardedList = LirStore.GuardedList;

/// Aggregate counters returned by `run` / `runWithSummary` for testing and
/// diagnostics.
pub const Stats = struct {
    /// Number of statements sunk into single switch arms.
    sunk_stmts: usize = 0,
    /// Number of procedures where at least one statement was sunk.
    rewritten_procs: usize = 0,
};

/// Run exact single-arm `PureTotal` sinking across every rewritable procedure
/// in `store`, computing a fresh `PureTotal.Summary`.
pub fn run(
    allocator: Allocator,
    store: *LirStore,
    guarded_static_slots: ?*const std.DynamicBitSetUnmanaged,
) Allocator.Error!Stats {
    var summary = try PureTotal.compute(allocator, store, guarded_static_slots);
    defer summary.deinit();
    return runWithSummary(allocator, store, &summary, guarded_static_slots);
}

/// Run exact single-arm `PureTotal` sinking using a precomputed `PureTotal`
/// procedure summary.
pub fn runWithSummary(
    allocator: Allocator,
    store: *LirStore,
    summary: *const PureTotal.Summary,
    guarded_static_slots: ?*const std.DynamicBitSetUnmanaged,
) Allocator.Error!Stats {
    var scratch = Scratch.init(allocator);
    defer scratch.deinit();

    var stats: Stats = .{};
    for (0..store.procSpecCount()) |proc_idx| {
        const proc_id: LirProcSpecId = @fromBackingInt(@as(u32, @intCast(proc_idx)));
        const sunk = try runProc(&scratch, store, proc_id, summary, guarded_static_slots);
        if (sunk > 0) {
            stats.sunk_stmts += sunk;
            stats.rewritten_procs += 1;
        }
    }
    return stats;
}

/// A safe, reallocation-proof reference to a single mutable `CFStmtId` slot in
/// `LirStore`.
const SlotRef = union(enum) {
    none,
    proc_body,
    linear_next: CFStmtId,
    switch_branch: struct { sw: CFStmtId, idx: usize },
    switch_default: CFStmtId,
    switch_cont: CFStmtId,
    switch_init_branch: CFStmtId,
    switch_uninit_branch: CFStmtId,
    str_match_hit: CFStmtId,
    str_match_miss: CFStmtId,
    str_match_set_arm: struct { stmt: CFStmtId, idx: usize },
    str_match_set_miss: CFStmtId,
    join_body: CFStmtId,
    join_remainder: CFStmtId,
};

fn writeSlot(s: *Scratch, store: *LirStore, proc_id: LirProcSpecId, slot: SlotRef, value: CFStmtId) Allocator.Error!void {
    switch (slot) {
        .none => base.invariant("sink_pure: writeSlot called on unset SlotRef", .{}),
        .proc_body => store.getProcSpecPtr(proc_id).body = .some(value),
        .linear_next => |id| BodyClone.setLinearNext(store.getCFStmtPtr(id), value),
        .switch_branch => |sb| {
            const branches = store.getCFStmt(sb.sw).switch_stmt.branches;
            GuardedList.atPtr(store.getCFSwitchBranchesMut(branches), sb.idx).body = value;
        },
        .switch_default => |id| store.getCFStmtPtr(id).switch_stmt.default_branch = value,
        .switch_cont => |id| store.getCFStmtPtr(id).switch_stmt.continuation = value,
        .switch_init_branch => |id| store.getCFStmtPtr(id).switch_initialized_payload.initialized_branch = value,
        .switch_uninit_branch => |id| store.getCFStmtPtr(id).switch_initialized_payload.uninitialized_branch = value,
        .str_match_hit => |id| store.getCFStmtPtr(id).str_match.on_match = value,
        .str_match_miss => |id| store.getCFStmtPtr(id).str_match.on_miss = value,
        .str_match_set_arm => |sm| {
            const arms = store.getCFStmt(sm.stmt).str_match_set.arms;
            GuardedList.atPtr(store.getStrMatchArmsMut(arms), sm.idx).on_match = value;
        },
        .str_match_set_miss => |id| store.getCFStmtPtr(id).str_match_set.on_miss = value,
        .join_body => |id| {
            const join_id = store.getCFStmt(id).join.id;
            const join_points = store.getJoinPointSpanMut(store.getProcSpecImmediate(proc_id).join_points);
            if (!s.join_points_indexed) {
                for (0..GuardedList.borrowLen(join_points)) |i| {
                    try s.join_point_idx.put(GuardedList.at(join_points, i).id, i);
                }
                s.join_points_indexed = true;
            }
            store.getCFStmtPtr(id).join.body = value;
            if (s.join_point_idx.get(join_id)) |jp_idx| {
                GuardedList.atPtr(join_points, jp_idx).body = value;
            }
        },
        .join_remainder => |id| store.getCFStmtPtr(id).join.remainder = value,
    }
}

const RawEdge = struct {
    from: u32,
    to: u32,
};

const ChainEntry = struct {
    idx: u32,
    stmt_id: CFStmtId,
    in_slot: SlotRef,
    is_join: bool,
};

const Scratch = struct {
    allocator: Allocator,
    id_to_idx: collections.DenseMap(CFStmtId, u32),
    idx_to_id: std.ArrayList(CFStmtId) = .empty,
    in_slot: std.ArrayList(SlotRef) = .empty,
    edges: std.ArrayList(RawEdge) = .empty,
    pred_count: std.ArrayList(u32) = .empty,
    out_offsets: std.ArrayList(u32) = .empty,
    out_targets: std.ArrayList(u32) = .empty,
    in_offsets: std.ArrayList(u32) = .empty,
    in_sources: std.ArrayList(u32) = .empty,
    cursor: std.ArrayList(u32) = .empty,
    in_deg_rem: std.ArrayList(u32) = .empty,
    topo: std.ArrayList(u32) = .empty,
    idom: std.ArrayList(u32) = .empty,
    dom_depth: std.ArrayList(u32) = .empty,
    dom_up: std.ArrayList(u32) = .empty,
    log_n: usize = 1,
    dom_child_offsets: std.ArrayList(u32) = .empty,
    dom_children: std.ArrayList(u32) = .empty,
    dom_tin: std.ArrayList(u32) = .empty,
    dom_tout: std.ArrayList(u32) = .empty,
    euler_stack: std.ArrayList(struct { node: u32, exit: bool }) = .empty,

    def_count: collections.DenseMap(LocalId, u32),
    reads_by_local: collections.DenseMap(LocalId, std.ArrayList(u32)),
    pinned_meta_seen: collections.DenseMap(LocalId, void),
    join_point_idx: collections.DenseMap(JoinPointId, usize),
    join_points_indexed: bool = false,
    /// For each sunk statement node `u`, the original `arm_idx` it moved into
    /// (or `null` if not sunk). Used so upstream statements in the same chain
    /// see their sunk consumer at the consumer's new arm without recomputing
    /// the dominator tree.
    sunk_target_arm: std.ArrayList(?u32) = .empty,
    chain: std.ArrayList(ChainEntry) = .empty,
    clobbered: collections.DenseMap(LocalId, void),

    fn init(allocator: Allocator) Scratch {
        return .{
            .allocator = allocator,
            .id_to_idx = collections.DenseMap(CFStmtId, u32).init(allocator),
            .def_count = collections.DenseMap(LocalId, u32).init(allocator),
            .reads_by_local = collections.DenseMap(LocalId, std.ArrayList(u32)).init(allocator),
            .pinned_meta_seen = collections.DenseMap(LocalId, void).init(allocator),
            .join_point_idx = collections.DenseMap(JoinPointId, usize).init(allocator),
            .clobbered = collections.DenseMap(LocalId, void).init(allocator),
        };
    }

    fn deinit(self: *Scratch) void {
        self.clearReadsByLocal();
        self.reads_by_local.deinit();
        self.pinned_meta_seen.deinit();
        self.join_point_idx.deinit();
        self.id_to_idx.deinit();
        self.idx_to_id.deinit(self.allocator);
        self.in_slot.deinit(self.allocator);
        self.edges.deinit(self.allocator);
        self.pred_count.deinit(self.allocator);
        self.out_offsets.deinit(self.allocator);
        self.out_targets.deinit(self.allocator);
        self.in_offsets.deinit(self.allocator);
        self.in_sources.deinit(self.allocator);
        self.cursor.deinit(self.allocator);
        self.in_deg_rem.deinit(self.allocator);
        self.topo.deinit(self.allocator);
        self.idom.deinit(self.allocator);
        self.dom_depth.deinit(self.allocator);
        self.dom_up.deinit(self.allocator);
        self.dom_child_offsets.deinit(self.allocator);
        self.dom_children.deinit(self.allocator);
        self.dom_tin.deinit(self.allocator);
        self.dom_tout.deinit(self.allocator);
        self.euler_stack.deinit(self.allocator);
        self.def_count.deinit();
        self.sunk_target_arm.deinit(self.allocator);
        self.chain.deinit(self.allocator);
        self.clobbered.deinit();
    }

    fn clearReadsByLocal(self: *Scratch) void {
        var it = self.reads_by_local.iterator();
        while (it.next()) |entry| {
            entry.value_ptr.deinit(self.allocator);
        }
        self.reads_by_local.clearRetainingCapacity();
    }

    fn clear(self: *Scratch) void {
        self.clearReadsByLocal();
        self.pinned_meta_seen.clearRetainingCapacity();
        self.join_point_idx.clearRetainingCapacity();
        self.join_points_indexed = false;
        self.log_n = 1;
        self.id_to_idx.clearRetainingCapacity();
        self.idx_to_id.clearRetainingCapacity();
        self.in_slot.clearRetainingCapacity();
        self.edges.clearRetainingCapacity();
        self.pred_count.clearRetainingCapacity();
        self.out_offsets.clearRetainingCapacity();
        self.out_targets.clearRetainingCapacity();
        self.in_offsets.clearRetainingCapacity();
        self.in_sources.clearRetainingCapacity();
        self.cursor.clearRetainingCapacity();
        self.in_deg_rem.clearRetainingCapacity();
        self.topo.clearRetainingCapacity();
        self.idom.clearRetainingCapacity();
        self.dom_depth.clearRetainingCapacity();
        self.dom_up.clearRetainingCapacity();
        self.dom_child_offsets.clearRetainingCapacity();
        self.dom_children.clearRetainingCapacity();
        self.dom_tin.clearRetainingCapacity();
        self.dom_tout.clearRetainingCapacity();
        self.euler_stack.clearRetainingCapacity();
        self.def_count.clearRetainingCapacity();
        self.sunk_target_arm.clearRetainingCapacity();
        self.chain.clearRetainingCapacity();
        self.clobbered.clearRetainingCapacity();
    }
};

fn runProc(
    s: *Scratch,
    store: *LirStore,
    proc_id: LirProcSpecId,
    summary: *const PureTotal.Summary,
    guarded_static_slots: ?*const std.DynamicBitSetUnmanaged,
) Allocator.Error!usize {
    const body = BodyClone.rewritableProcBody(store, proc_id) orelse return 0;
    const proc = store.getProcSpecImmediate(proc_id);
    if (proc.is_static_initializer or proc.external or proc.abi != .roc) return 0;
    const admitted = proc.shapes.switch_stmt;
    if (!admitted and builtin.mode != .debug) return 0;

    s.clear();
    const alloc = s.allocator;

    // Step 1: Collect reachable statements, record single-pred incoming slots,
    // and build the structural DAG edges (preserving parallel switch edges so
    // shared switch arm targets always have pred_count >= 2).
    try s.id_to_idx.put(body, 0);
    try s.idx_to_id.append(alloc, body);
    try s.in_slot.append(alloc, .proc_body);
    var has_switch = false;
    var scan_idx: usize = 0;
    while (scan_idx < s.idx_to_id.items.len) : (scan_idx += 1) {
        const stmt_id = s.idx_to_id.items[scan_idx];
        const stmt = store.getCFStmt(stmt_id);
        if (stmt == .switch_stmt) has_switch = true;
        try collectSlotEdges(s, store, @intCast(scan_idx), stmt_id, stmt);
    }
    if (!admitted) {
        if (has_switch) base.invariant("sink_pure: ProcShapes.switch_stmt missed a switch_stmt", .{});
        return 0;
    }
    if (!has_switch) return 0;

    const n: usize = s.idx_to_id.items.len;

    // Step 2: Build CSR adjacency lists and topological sort of the structural DAG.
    try s.pred_count.resize(alloc, n);
    @memset(s.pred_count.items, 0);
    try s.out_offsets.resize(alloc, n + 1);
    @memset(s.out_offsets.items, 0);
    for (s.edges.items) |e| {
        s.out_offsets.items[e.from + 1] += 1;
        s.pred_count.items[e.to] += 1;
    }
    for (0..n) |i| s.out_offsets.items[i + 1] += s.out_offsets.items[i];

    try s.out_targets.resize(alloc, s.edges.items.len);
    try s.cursor.resize(alloc, n);
    @memcpy(s.cursor.items, s.out_offsets.items[0..n]);
    for (s.edges.items) |e| {
        s.out_targets.items[s.cursor.items[e.from]] = e.to;
        s.cursor.items[e.from] += 1;
    }

    try s.in_offsets.resize(alloc, n + 1);
    s.in_offsets.items[0] = 0;
    for (0..n) |i| s.in_offsets.items[i + 1] = s.in_offsets.items[i] + s.pred_count.items[i];
    try s.in_sources.resize(alloc, s.edges.items.len);
    @memcpy(s.cursor.items, s.in_offsets.items[0..n]);
    for (s.edges.items) |e| {
        s.in_sources.items[s.cursor.items[e.to]] = e.from;
        s.cursor.items[e.to] += 1;
    }

    try s.in_deg_rem.resize(alloc, n);
    @memcpy(s.in_deg_rem.items, s.pred_count.items);
    if (s.in_deg_rem.items[0] != 0) {
        base.invariant("sink_pure: procedure entry statement has a structural predecessor", .{});
    }
    try s.topo.ensureTotalCapacity(alloc, n);
    s.topo.appendAssumeCapacity(0);
    var head: usize = 0;
    while (head < s.topo.items.len) : (head += 1) {
        const u = s.topo.items[head];
        for (s.out_targets.items[s.out_offsets.items[u]..s.out_offsets.items[u + 1]]) |v| {
            s.in_deg_rem.items[v] -= 1;
            if (s.in_deg_rem.items[v] == 0) {
                s.topo.appendAssumeCapacity(v);
            }
        }
    }
    if (s.topo.items.len != n) {
        base.invariant("sink_pure: structural LIR graph contains a cycle", .{});
    }

    // Step 3: Exact dominator tree over the structural DAG with binary-lifting
    // LCA (`O((V + E) log V)` worst-case time, avoiding `Theta(K^2)` on wide
    // switch-to-error-sink chains).
    const log_n: usize = if (n <= 1) 1 else @as(usize, @bitSizeOf(u32) - @clz(@as(u32, @intCast(n - 1)))) + 1;
    s.log_n = log_n;
    try s.idom.resize(alloc, n);
    try s.dom_depth.resize(alloc, n);
    try s.dom_up.resize(alloc, n * log_n);
    s.idom.items[0] = 0;
    s.dom_depth.items[0] = 0;
    for (0..log_n) |k| s.dom_up.items[k] = 0;

    for (s.topo.items[1..]) |u| {
        const preds = s.in_sources.items[s.in_offsets.items[u]..s.in_offsets.items[u + 1]];
        var d = preds[0];
        for (preds[1..]) |p| {
            d = domLca(d, p, s.dom_up.items, s.dom_depth.items, log_n);
        }
        s.idom.items[u] = d;
        s.dom_depth.items[u] = s.dom_depth.items[d] + 1;
        const row = u * log_n;
        s.dom_up.items[row] = d;
        for (1..log_n) |k| {
            const prev = s.dom_up.items[row + k - 1];
            s.dom_up.items[row + k] = s.dom_up.items[prev * log_n + k - 1];
        }
    }

    // Step 4: Euler tour (`tin`/`tout`) on the dominator tree for O(1) dominance queries.
    try s.dom_child_offsets.resize(alloc, n + 1);
    @memset(s.dom_child_offsets.items, 0);
    for (1..n) |i| s.dom_child_offsets.items[s.idom.items[i] + 1] += 1;
    for (0..n) |i| s.dom_child_offsets.items[i + 1] += s.dom_child_offsets.items[i];
    try s.dom_children.resize(alloc, n - 1);
    @memcpy(s.cursor.items, s.dom_child_offsets.items[0..n]);
    for (1..n) |i| {
        const parent = s.idom.items[i];
        s.dom_children.items[s.cursor.items[parent]] = @intCast(i);
        s.cursor.items[parent] += 1;
    }

    try s.dom_tin.resize(alloc, n);
    try s.dom_tout.resize(alloc, n);
    var timer: u32 = 0;
    try s.euler_stack.append(alloc, .{ .node = 0, .exit = false });
    while (s.euler_stack.pop()) |frame| {
        if (frame.exit) {
            s.dom_tout.items[frame.node] = timer;
            continue;
        }
        timer += 1;
        s.dom_tin.items[frame.node] = timer;
        try s.euler_stack.append(alloc, .{ .node = frame.node, .exit = true });
        const children = s.dom_children.items[s.dom_child_offsets.items[frame.node]..s.dom_child_offsets.items[frame.node + 1]];
        var ci = children.len;
        while (ci > 0) {
            ci -= 1;
            try s.euler_stack.append(alloc, .{ .node = children[ci], .exit = false });
        }
    }

    // Step 5: Collect exact def counts and reads across the procedure,
    // including:
    // - Procedure parameters and hidden ABI/dynamic-result locals (defs +
    //   metadata descriptor pinning),
    // - `.boxy` local descriptors (`local.dyn.?.desc` and
    //   `ProductShape.descriptors` pinned as reads at entry node 0 so
    //   out-of-band descriptor references never sink into switch arms),
    // - `JoinExtra` locals (`retained`, `maybe_uninitialized_params`,
    //   `maybe_uninitialized_conditions` recorded as reads at the `join` node).
    const proc_args = store.getLocalSpan(proc.args);
    for (0..GuardedList.borrowLen(proc_args)) |i| {
        const arg = GuardedList.at(proc_args, i);
        try incrementDef(s, arg);
        try pinLocalMetadata(s, store, arg);
    }
    if (proc.erased_reuse_arg.get()) |local_id| {
        try incrementDef(s, local_id);
        try pinLocalMetadata(s, store, local_id);
    }
    if (proc.erased_capture_arg.get()) |local_id| {
        try incrementDef(s, local_id);
        try pinLocalMetadata(s, store, local_id);
    }
    if (proc.dyn_result.get()) |local_id| {
        try incrementDef(s, local_id);
        try pinLocalMetadata(s, store, local_id);
    }
    const frame_locals = store.getLocalSpan(proc.frame_locals);
    for (0..GuardedList.borrowLen(frame_locals)) |i| {
        try pinLocalMetadata(s, store, GuardedList.at(frame_locals, i));
    }
    for (0..n) |idx| {
        const stmt = store.getCFStmt(s.idx_to_id.items[idx]);
        var def_ctx = DefCollectCtx{ .s = s, .store = store };
        BodyClone.forEachStmtDef(store, stmt, &def_ctx, collectDef);
        if (def_ctx.failure) |err| return err;

        var read_ctx = ReadCollectCtx{ .s = s, .store = store, .reader_idx = @intCast(idx) };
        BodyClone.forEachStmtRead(store, stmt, &read_ctx, collectRead);
        if (read_ctx.failure) |err| return err;

        if (stmt == .join) {
            const extra = store.stmtRowOrDefault(stmt.join.extra);
            try recordSpanReads(s, store, extra.retained, @intCast(idx));
            try recordSpanReads(s, store, extra.maybe_uninitialized_params, @intCast(idx));
            try recordSpanReads(s, store, extra.maybe_uninitialized_conditions, @intCast(idx));
        }
    }

    // Step 6: Single-pass reverse-topological sinking across every `switch_stmt`.
    // Each statement belongs to at most one switch's preceding linear chain,
    // guaranteeing strictly O((V + E) log V) worst-case time with zero cascaded
    // re-walking across nested switches.
    try s.sunk_target_arm.resize(alloc, n);
    @memset(s.sunk_target_arm.items, null);

    var total_sunk: usize = 0;
    var topo_i: usize = n;
    while (topo_i > 0) {
        topo_i -= 1;
        const sw_idx = s.topo.items[topo_i];
        const sw_id = s.idx_to_id.items[sw_idx];
        if (store.getCFStmt(sw_id) != .switch_stmt) continue;

        s.chain.clearRetainingCapacity();
        try collectPrecedingChain(s, store, summary, sw_idx);
        if (s.chain.items.len == 0) continue;

        total_sunk += try sinkChainIntoSwitch(s, store, proc_id, sw_idx, sw_id, summary, guarded_static_slots);
    }

    return total_sunk;
}

/// Walk backwards along single-predecessor straight-line predecessors of
/// `sw_idx` (stopping at any multi-pred merge, branch, `join.body` entry,
/// `JoinExtra` join, `.dyn`, explicit RC statement, or memory-mutating
/// statement) to build `s.chain` in execution order (earliest first, closest
/// to `sw_idx` last).
fn collectPrecedingChain(
    s: *Scratch,
    store: *const LirStore,
    summary: *const PureTotal.Summary,
    sw_idx: u32,
) Allocator.Error!void {
    const alloc = s.allocator;
    var cur: u32 = sw_idx;
    while (s.pred_count.items[cur] == 1) {
        const pred = s.in_sources.items[s.in_offsets.items[cur]];
        const pred_id = s.idx_to_id.items[pred];
        const pred_stmt = store.getCFStmt(pred_id);
        const pred_slot = s.in_slot.items[pred];

        const is_join = switch (pred_stmt) {
            .join => |j| blk: {
                // Only step backwards across a JoinExtra-free `join` from its
                // `remainder` (never from `join.body`). No `jump` can target
                // `join.remainder`, so `join -> remainder` is a 1-to-1
                // fallthrough edge.
                if (s.id_to_idx.get(j.remainder).? != cur) break :blk null;
                if (hasNonEmptyJoinExtra(store, j.extra)) break :blk null;
                break :blk true;
            },
            .store_struct,
            .store_tag,
            .dyn,
            .assign_call_erased,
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
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .jump,
            .ret,
            .crash,
            => null,
            .assign_call => |c| if (PureTotal.isCallExtraPure(store, c.extra) and c.tail_call == .none and summary.isPureProc(c.proc)) false else null,
            .assign_low_level => |ll| if (!ll.op.mutatesMemory() and !ll.op.observesRefcount()) false else null,
            .init_uninitialized,
            .assign_ref,
            .assign_literal,
            .assign_packed_erased_fn,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .set_local,
            .debug,
            .expect,
            => false,
        };

        if (is_join) |join_flag| {
            // Any non-join write to a dynamic `.boxy` local mutates a frame
            // buffer that `.view` locals may alias; treat it as a barrier.
            if (!join_flag and stmtDefinesDynamicLocal(store, pred_stmt)) break;

            // Only nodes with a single incoming slot (or proc entry) can be
            // cleanly unlinked; a multi-pred statement still remains in the
            // chain for clobber tracking, then stops walking further back.
            try s.chain.append(alloc, .{
                .idx = pred,
                .stmt_id = pred_id,
                .in_slot = pred_slot,
                .is_join = join_flag,
            });
            if (pred == 0 or s.pred_count.items[pred] != 1) break;
            cur = pred;
        } else {
            break;
        }
    }

    std.mem.reverse(ChainEntry, s.chain.items);
}

fn sinkChainIntoSwitch(
    s: *Scratch,
    store: *LirStore,
    proc_id: LirProcSpecId,
    sw_idx: u32,
    sw_id: CFStmtId,
    summary: *const PureTotal.Summary,
    guarded_static_slots: ?*const std.DynamicBitSetUnmanaged,
) Allocator.Error!usize {
    // Original arm head indices in the dominator tree for this switch.
    // Note: an earlier reverse-topo sink at an inner switch may have updated
    // `store`'s arm head CFStmtId, but `dom_tin`/`dom_tout` of the original
    // arm head still exactly captures every node originally inside that arm
    // (including nodes sunk deeper inside that arm).
    var sunk_here: usize = 0;
    s.clobbered.clearRetainingCapacity();

    // Also mark switch's own condition as read at `sw_idx` (already in
    // `reads_by_local`, which is NOT dominated by any arm of `sw_idx`).
    var i: usize = s.chain.items.len;
    while (i > 0) {
        i -= 1;
        const entry = s.chain.items[i];
        const stmt = store.getCFStmt(entry.stmt_id);

        if (entry.is_join) {
            const params = store.getLocalSpan(stmt.join.params);
            for (0..GuardedList.borrowLen(params)) |pi| {
                try s.clobbered.put(GuardedList.at(params, pi), {});
            }
            continue;
        }

        // Only single-entry (or proc entry) statements can be unlinked.
        const can_unlink = (entry.idx == 0) or (s.pred_count.items[entry.idx] == 1);
        var sunk_this = false;
        if (can_unlink) {
            if (PureTotal.sinkablePureTarget(store, stmt, summary, guarded_static_slots)) |target| {
                if ((s.def_count.get(target) orelse 0) == 1) {
                    var clobber_ctx = ClobberCheckCtx{ .clobbered = &s.clobbered };
                    BodyClone.forEachStmtRead(store, stmt, &clobber_ctx, checkClobbered);
                    if (!clobber_ctx.hit) {
                        if (findExclusiveSwitchArm(s, sw_idx, sw_id, target)) |arm| {
                            // Unlink `entry.stmt_id` from its current linear slot.
                            const after = BodyClone.linearNext(stmt);
                            try writeSlot(s, store, proc_id, entry.in_slot, after);

                            // Prepend `entry.stmt_id` to the live head of the chosen arm.
                            const live_arm_head = readSwitchArmHead(store, sw_id, arm.slot_kind);
                            BodyClone.setLinearNext(store.getCFStmtPtr(entry.stmt_id), live_arm_head);
                            writeSwitchArmHead(store, sw_id, arm.slot_kind, entry.stmt_id);

                            s.sunk_target_arm.items[entry.idx] = arm.orig_arm_idx;
                            sunk_here += 1;
                            sunk_this = true;
                        }
                    }
                }
            }
        }

        if (!sunk_this) {
            var def_ctx = ClobberAddCtx{ .clobbered = &s.clobbered };
            BodyClone.forEachStmtDef(store, stmt, &def_ctx, addClobbered);
            if (def_ctx.failure) |err| return err;
        }
    }

    return sunk_here;
}

const ArmSlotKind = union(enum) {
    branch: usize,
    default,
};

const ExclusiveArm = struct {
    slot_kind: ArmSlotKind,
    orig_arm_idx: u32,
};

fn readSwitchArmHead(store: *const LirStore, sw_id: CFStmtId, kind: ArmSlotKind) CFStmtId {
    const sw = store.getCFStmt(sw_id).switch_stmt;
    return switch (kind) {
        .branch => |bi| GuardedList.at(store.getCFSwitchBranches(sw.branches), bi).body,
        .default => sw.default_branch,
    };
}

fn writeSwitchArmHead(store: *LirStore, sw_id: CFStmtId, kind: ArmSlotKind, value: CFStmtId) void {
    switch (kind) {
        .branch => |bi| {
            const branches = store.getCFStmt(sw_id).switch_stmt.branches;
            GuardedList.atPtr(store.getCFSwitchBranchesMut(branches), bi).body = value;
        },
        .default => store.getCFStmtPtr(sw_id).switch_stmt.default_branch = value,
    }
}

/// Find the unique arm of `sw_id` whose original unique-entry head
/// (`pred_count == 1`) dominates every read of `target` (taking into account
/// readers already sunk into an arm of `sw_id`) in `O(log V + |reads|)` time
/// via binary lifting on the structural dominator tree. Returns `null` if
/// `target` has zero reads or is read outside every single arm.
fn findExclusiveSwitchArm(
    s: *const Scratch,
    sw_idx: u32,
    sw_id: CFStmtId,
    target: LocalId,
) ?ExclusiveArm {
    const reads = s.reads_by_local.get(target) orelse return null;
    if (reads.items.len == 0) return null;

    const tin = s.dom_tin.items;
    const tout = s.dom_tout.items;
    const eff0 = s.sunk_target_arm.items[reads.items[0]] orelse reads.items[0];
    if (eff0 == sw_idx or !isDominatedBy(tin, tout, eff0, sw_idx)) return null;

    // Any unique-entry arm `A` of `sw_idx` has `idom[A] == sw_idx`, hence
    // `dom_depth[A] == dom_depth[sw_idx] + 1`. Lift `eff0` up to that depth
    // in `O(log V)` to obtain the sole candidate arm dominating `reads[0]`.
    const target_depth = s.dom_depth.items[sw_idx] + 1;
    const cand = domLift(eff0, s.dom_depth.items[eff0] - target_depth, s.dom_up.items, s.log_n);
    if (s.pred_count.items[cand] != 1) return null;

    const slot_kind: ArmSlotKind = switch (s.in_slot.items[cand]) {
        .switch_branch => |sb| if (sb.sw == sw_id) .{ .branch = sb.idx } else return null,
        .switch_default => |id| if (id == sw_id) .default else return null,
        .none,
        .proc_body,
        .linear_next,
        .switch_cont,
        .switch_init_branch,
        .switch_uninit_branch,
        .str_match_hit,
        .str_match_miss,
        .str_match_set_arm,
        .str_match_set_miss,
        .join_body,
        .join_remainder,
        => return null,
    };

    if (!allReadsDominatedBy(s, reads.items[1..], cand)) return null;
    return .{ .slot_kind = slot_kind, .orig_arm_idx = cand };
}

fn allReadsDominatedBy(s: *const Scratch, readers: []const u32, arm_idx: u32) bool {
    const tin = s.dom_tin.items;
    const tout = s.dom_tout.items;
    for (readers) |r| {
        const eff = s.sunk_target_arm.items[r] orelse r;
        if (!isDominatedBy(tin, tout, eff, arm_idx)) return false;
    }
    return true;
}

fn hasNonEmptyJoinExtra(store: *const LirStore, extra_id: LIR.StmtRowId(LIR.JoinExtra)) bool {
    if (extra_id == .none) return false;
    const extra = store.stmtRowOrDefault(extra_id);
    return extra.retained.len != 0 or
        extra.maybe_uninitialized_params.len != 0 or
        extra.maybe_uninitialized_conditions.len != 0;
}

fn pinLocalMetadata(s: *Scratch, store: *const LirStore, local_id: LocalId) Allocator.Error!void {
    const gop = try s.pinned_meta_seen.getOrPut(local_id);
    if (gop.found_existing) return;
    const local = store.getLocal(local_id);
    if (local.dyn) |dyn_info| {
        try recordRead(s, dyn_info.desc, 0);
    }
    if (local.product != .none) {
        const shape = store.stmtRow(local.product);
        try recordSpanReads(s, store, shape.descriptors, 0);
    }
}

fn collectSlotEdges(
    s: *Scratch,
    store: *const LirStore,
    from: u32,
    stmt_id: CFStmtId,
    stmt: LIR.CFStmt,
) Allocator.Error!void {
    switch (stmt) {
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
        .dyn,
        => |a| try addEdge(s, from, a.next, .{ .linear_next = stmt_id }),
        .switch_stmt => |sw| {
            const branches = store.getCFSwitchBranches(sw.branches);
            for (0..GuardedList.borrowLen(branches)) |bi| {
                try addEdge(s, from, GuardedList.at(branches, bi).body, .{ .switch_branch = .{ .sw = stmt_id, .idx = bi } });
            }
            try addEdge(s, from, sw.default_branch, .{ .switch_default = stmt_id });
            if (sw.continuation) |cont| {
                try addEdge(s, from, cont, .{ .switch_cont = stmt_id });
            }
        },
        .switch_initialized_payload => |sw| {
            try addEdge(s, from, sw.initialized_branch, .{ .switch_init_branch = stmt_id });
            try addEdge(s, from, sw.uninitialized_branch, .{ .switch_uninit_branch = stmt_id });
        },
        .str_match => |sm| {
            try addEdge(s, from, sm.on_match, .{ .str_match_hit = stmt_id });
            try addEdge(s, from, sm.on_miss, .{ .str_match_miss = stmt_id });
        },
        .str_match_set => |sms| {
            const arms = store.getStrMatchArms(sms.arms);
            for (0..GuardedList.borrowLen(arms)) |ai| {
                try addEdge(s, from, GuardedList.at(arms, ai).on_match, .{ .str_match_set_arm = .{ .stmt = stmt_id, .idx = ai } });
            }
            try addEdge(s, from, sms.on_miss, .{ .str_match_set_miss = stmt_id });
        },
        .join => |j| {
            try addEdge(s, from, j.body, .{ .join_body = stmt_id });
            try addEdge(s, from, j.remainder, .{ .join_remainder = stmt_id });
        },
        .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .jump, .ret, .crash => {},
    }
}

fn addEdge(s: *Scratch, from: u32, to_id: CFStmtId, slot: SlotRef) Allocator.Error!void {
    const gop = try s.id_to_idx.getOrPut(to_id);
    if (!gop.found_existing) {
        const idx: u32 = @intCast(s.idx_to_id.items.len);
        gop.value_ptr.* = idx;
        try s.idx_to_id.append(s.allocator, to_id);
        try s.in_slot.append(s.allocator, slot);
    }
    try s.edges.append(s.allocator, .{ .from = from, .to = gop.value_ptr.* });
}

fn incrementDef(s: *Scratch, local: LocalId) Allocator.Error!void {
    const gop = try s.def_count.getOrPut(local);
    if (gop.found_existing) {
        gop.value_ptr.* += 1;
    } else {
        gop.value_ptr.* = 1;
    }
}

fn recordRead(s: *Scratch, local: LocalId, reader_idx: u32) Allocator.Error!void {
    const gop = try s.reads_by_local.getOrPut(local);
    if (!gop.found_existing) {
        gop.value_ptr.* = .empty;
    }
    try gop.value_ptr.append(s.allocator, reader_idx);
}

fn recordSpanReads(s: *Scratch, store: *const LirStore, span: LIR.LocalSpan, reader_idx: u32) Allocator.Error!void {
    const locals = store.getLocalSpan(span);
    for (0..GuardedList.borrowLen(locals)) |i| {
        try recordRead(s, GuardedList.at(locals, i), reader_idx);
    }
}

const DynDefCheckCtx = struct {
    store: *const LirStore,
    has_dyn: bool = false,
};

fn checkDynDef(ctx: *DynDefCheckCtx, local: LocalId) void {
    if (ctx.store.getLocal(local).dyn != null) ctx.has_dyn = true;
}

fn stmtDefinesDynamicLocal(store: *const LirStore, stmt: LIR.CFStmt) bool {
    var ctx = DynDefCheckCtx{ .store = store };
    BodyClone.forEachStmtDef(store, stmt, &ctx, checkDynDef);
    return ctx.has_dyn;
}

const DefCollectCtx = struct {
    s: *Scratch,
    store: *const LirStore,
    failure: ?Allocator.Error = null,
};

fn collectDef(ctx: *DefCollectCtx, local: LocalId) void {
    if (ctx.failure != null) return;
    incrementDef(ctx.s, local) catch |err| {
        ctx.failure = err;
        return;
    };
    pinLocalMetadata(ctx.s, ctx.store, local) catch |err| {
        ctx.failure = err;
    };
}

const ReadCollectCtx = struct {
    s: *Scratch,
    store: *const LirStore,
    reader_idx: u32,
    failure: ?Allocator.Error = null,
};

fn collectRead(ctx: *ReadCollectCtx, local: LocalId) void {
    if (ctx.failure != null) return;
    recordRead(ctx.s, local, ctx.reader_idx) catch |err| {
        ctx.failure = err;
        return;
    };
    pinLocalMetadata(ctx.s, ctx.store, local) catch |err| {
        ctx.failure = err;
    };
}

const ClobberCheckCtx = struct {
    clobbered: *const collections.DenseMap(LocalId, void),
    hit: bool = false,
};

fn checkClobbered(ctx: *ClobberCheckCtx, local: LocalId) void {
    if (ctx.clobbered.contains(local)) ctx.hit = true;
}

const ClobberAddCtx = struct {
    clobbered: *collections.DenseMap(LocalId, void),
    failure: ?Allocator.Error = null,
};

fn addClobbered(ctx: *ClobberAddCtx, local: LocalId) void {
    if (ctx.failure != null) return;
    ctx.clobbered.put(local, {}) catch |err| {
        ctx.failure = err;
    };
}

/// Lift `node` up by `steps` edges in the structural dominator tree (`O(log V)`).
fn domLift(node: u32, steps: u32, up: []const u32, log_n: usize) u32 {
    var cur = node;
    var diff = steps;
    var bit: usize = 0;
    while (diff > 0) : (bit += 1) {
        if ((diff & 1) != 0) cur = up[cur * log_n + bit];
        diff >>= 1;
    }
    return cur;
}

/// Binary-lifting LCA on the structural dominator tree (`O(log V)`).
fn domLca(a_in: u32, b_in: u32, up: []const u32, depth: []const u32, log_n: usize) u32 {
    var a = a_in;
    var b = b_in;
    if (depth[a] < depth[b]) {
        const tmp = a;
        a = b;
        b = tmp;
    }
    a = domLift(a, depth[a] - depth[b], up, log_n);
    if (a == b) return a;
    var k = log_n;
    while (k > 0) {
        k -= 1;
        const pa = up[a * log_n + k];
        const pb = up[b * log_n + k];
        if (pa != pb) {
            a = pa;
            b = pb;
        }
    }
    return up[a * log_n];
}

fn isDominatedBy(tin: []const u32, tout: []const u32, node: u32, ancestor: u32) bool {
    return tin[ancestor] <= tin[node] and tin[node] <= tout[ancestor];
}

const testing = std.testing;
const Arc = @import("arc.zig");
const layout_mod = @import("layout");

fn addProc(
    store: *LirStore,
    args: []const LocalId,
    frame_locals: []const LocalId,
    join_points: []const LIR.JoinPoint,
    body: CFStmtId,
    ret_layout: layout_mod.Idx,
) Allocator.Error!LirProcSpecId {
    return store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = .{ .bytes = @splat(1) },
        .args = try store.addLocalSpan(args),
        .frame_locals = try store.addLocalSpan(frame_locals),
        .join_points = try store.addJoinPointSpan(join_points),
        .body = .some(body),
        .ret_layout = ret_layout,
        .shapes = .{ .switch_stmt = true },
    }, base.SourceLoc.none);
}

test "SinkPure sinks PureTotal chain into single consuming arm and passes ARC certify" {
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    const cond = try store.addLocal(.{ .layout_idx = .bool });
    const base_str = try store.addLocal(.{ .layout_idx = .str });
    const idx = try store.addLocal(.{ .layout_idx = .u64 });
    const idx_str = try store.addLocal(.{ .layout_idx = .str });
    const fb_str = try store.addLocal(.{ .layout_idx = .str });

    const hot_ret = try store.addCFStmt(.{ .ret = .{ .value = base_str } }, .test_fixture);
    const cold_ret = try store.addCFStmt(.{ .ret = .{ .value = fb_str } }, .test_fixture);
    const branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = hot_ret }});
    const sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = branches,
        .default_branch = cold_ret,
    } }, .test_fixture);
    const concat = try store.addCFStmt(.{ .assign_low_level = .{
        .target = fb_str,
        .op = .str_concat,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.str_concat.rcEffect()),
        .args = try store.addLocalSpan(&.{ base_str, idx_str }),
        .next = sw,
    } }, .test_fixture);
    const to_str = try store.addCFStmt(.{ .assign_low_level = .{
        .target = idx_str,
        .op = .u64_to_str,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.u64_to_str.rcEffect()),
        .args = try store.addLocalSpan(&.{idx}),
        .next = concat,
    } }, .test_fixture);

    const proc_id = try addProc(&store, &.{ cond, base_str, idx }, &.{ cond, base_str, idx, idx_str, fb_str }, &.{}, to_str, .str);
    const stats = try run(testing.allocator, &store, null);
    try testing.expectEqual(@as(usize, 2), stats.sunk_stmts);
    try testing.expectEqual(@as(usize, 1), stats.rewritten_procs);
    try testing.expectEqual(sw, store.getProcSpecImmediate(proc_id).body.get().?);
    try testing.expectEqual(to_str, store.getCFStmt(sw).switch_stmt.default_branch);

    _ = try Arc.insert(&store, &layouts, .{ .roots = &.{proc_id} });
}

test "SinkPure patches proc.join_points when sinking from join.body" {
    var store = LirStore.init(testing.allocator);
    defer store.deinit();

    const cond = try store.addLocal(.{ .layout_idx = .bool });
    const x = try store.addLocal(.{ .layout_idx = .u64 });
    const s_val = try store.addLocal(.{ .layout_idx = .str });
    const other = try store.addLocal(.{ .layout_idx = .str });
    const j_id: JoinPointId = @fromBackingInt(@as(u32, 1));

    const hot_ret = try store.addCFStmt(.{ .ret = .{ .value = other } }, .test_fixture);
    const cold_ret = try store.addCFStmt(.{ .ret = .{ .value = s_val } }, .test_fixture);
    const branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = hot_ret }});
    const sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = branches,
        .default_branch = cold_ret,
    } }, .test_fixture);
    const to_str = try store.addCFStmt(.{ .assign_low_level = .{
        .target = s_val,
        .op = .u64_to_str,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.u64_to_str.rcEffect()),
        .args = try store.addLocalSpan(&.{x}),
        .next = sw,
    } }, .test_fixture);
    const jump_j = try store.addCFStmt(.{ .jump = .{ .target = j_id } }, .test_fixture);
    const join_stmt = try store.addCFStmt(.{ .join = .{
        .id = j_id,
        .params = LIR.LocalSpan.empty(),
        .body = to_str,
        .remainder = jump_j,
    } }, .test_fixture);

    const proc_id = try addProc(
        &store,
        &.{ cond, x, other },
        &.{ cond, x, other, s_val },
        &.{.{ .id = j_id, .params = LIR.LocalSpan.empty(), .body = to_str }},
        join_stmt,
        .str,
    );

    const stats = try run(testing.allocator, &store, null);
    try testing.expectEqual(@as(usize, 1), stats.sunk_stmts);
    try testing.expectEqual(sw, store.getCFStmt(join_stmt).join.body);
    const jps = store.getJoinPointSpan(store.getProcSpecImmediate(proc_id).join_points);
    try testing.expectEqual(sw, GuardedList.at(jps, 0).body);
}

test "SinkPure never sinks crashing ops or Dec math" {
    // 1. Crashing op (`num_negate_checked`) and `.dec` `num_sqrt` must not sink.
    {
        var store = LirStore.init(testing.allocator);
        defer store.deinit();
        const cond = try store.addLocal(.{ .layout_idx = .bool });
        const x = try store.addLocal(.{ .layout_idx = .i64 });
        const neg = try store.addLocal(.{ .layout_idx = .i64 });
        const d_in = try store.addLocal(.{ .layout_idx = .dec });
        const d_out = try store.addLocal(.{ .layout_idx = .dec });
        const zero = try store.addLocal(.{ .layout_idx = .i64 });

        const r1 = try store.addCFStmt(.{ .ret = .{ .value = zero } }, .test_fixture);
        const r2 = try store.addCFStmt(.{ .ret = .{ .value = neg } }, .test_fixture);
        const br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = r1 }});
        const sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond, .branches = br, .default_branch = r2 } }, .test_fixture);
        const sqrt_stmt = try store.addCFStmt(.{ .assign_low_level = .{
            .target = d_out,
            .op = .num_sqrt,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.num_sqrt.rcEffect()),
            .args = try store.addLocalSpan(&.{d_in}),
            .next = sw,
        } }, .test_fixture);
        const neg_stmt = try store.addCFStmt(.{ .assign_low_level = .{
            .target = neg,
            .op = .num_negate_checked,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.num_negate_checked.rcEffect()),
            .args = try store.addLocalSpan(&.{x}),
            .next = sqrt_stmt,
        } }, .test_fixture);
        _ = try addProc(&store, &.{ cond, x, d_in, zero }, &.{ cond, x, d_in, zero, neg, d_out }, &.{}, neg_stmt, .i64);
        const stats = try run(testing.allocator, &store, null);
        try testing.expectEqual(@as(usize, 0), stats.sunk_stmts);
    }
}

test "SinkPure pins boxy local.dyn descriptor" {
    // 2. `.boxy` descriptor local pinned by `local.dyn.?.desc` + `.dyn` barrier.
    {
        var store = LirStore.init(testing.allocator);
        defer store.deinit();
        const cond = try store.addLocal(.{ .layout_idx = .bool });
        const desc = try store.addLocal(.{ .layout_idx = .u64 });
        const dyn_local = try store.addLocal(.{
            .layout_idx = .opaque_ptr,
            .dyn = .{ .desc = desc, .storage = .frame },
        });
        const out = try store.addLocal(.{ .layout_idx = .u64 });
        const r1 = try store.addCFStmt(.{ .ret = .{ .value = out } }, .test_fixture);
        const r2 = try store.addCFStmt(.{ .ret = .{ .value = desc } }, .test_fixture);
        const br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = r1 }});
        const sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond, .branches = br, .default_branch = r2 } }, .test_fixture);
        const lit = try store.addCFStmt(.{ .assign_literal = .{
            .target = desc,
            .value = .{ .i64_literal = .{ .value = 42, .layout_idx = .u64 } },
            .next = sw,
        } }, .test_fixture);
        _ = try addProc(&store, &.{ cond, out }, &.{ cond, out, desc, dyn_local }, &.{}, lit, .u64);
        const stats = try run(testing.allocator, &store, null);
        try testing.expectEqual(@as(usize, 0), stats.sunk_stmts);
    }
}

test "SinkPure never sinks across JoinExtra" {
    // 3. `JoinExtra.retained` prevents sinking past the join.
    {
        var store = LirStore.init(testing.allocator);
        defer store.deinit();
        const cond = try store.addLocal(.{ .layout_idx = .bool });
        const x = try store.addLocal(.{ .layout_idx = .u64 });
        const s_val = try store.addLocal(.{ .layout_idx = .str });
        const other = try store.addLocal(.{ .layout_idx = .str });
        const j_id: JoinPointId = @fromBackingInt(@as(u32, 1));

        const j_body = try store.addCFStmt(.{ .ret = .{ .value = other } }, .test_fixture);
        const r1 = try store.addCFStmt(.{ .jump = .{ .target = j_id } }, .test_fixture);
        const r2 = try store.addCFStmt(.{ .ret = .{ .value = s_val } }, .test_fixture);
        const br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = r1 }});
        const sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond, .branches = br, .default_branch = r2 } }, .test_fixture);
        const extra = try store.addStmtRow(LIR.JoinExtra, .{ .retained = try store.addLocalSpan(&.{s_val}) });
        const join_stmt = try store.addCFStmt(.{ .join = .{
            .id = j_id,
            .params = LIR.LocalSpan.empty(),
            .extra = extra,
            .body = j_body,
            .remainder = sw,
        } }, .test_fixture);
        const to_str = try store.addCFStmt(.{ .assign_low_level = .{
            .target = s_val,
            .op = .u64_to_str,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.u64_to_str.rcEffect()),
            .args = try store.addLocalSpan(&.{x}),
            .next = join_stmt,
        } }, .test_fixture);
        _ = try addProc(&store, &.{ cond, x, other }, &.{ cond, x, other, s_val }, &.{}, to_str, .str);
        const stats = try run(testing.allocator, &store, null);
        try testing.expectEqual(@as(usize, 0), stats.sunk_stmts);
    }
}

test "SinkPure never sinks into shared-jump loop" {
    // 4. Shared `jump J` loop: `join.body` is a structural sibling of `rem_sw`
    // and `collectPrecedingChain` never crosses `join.body`, so nothing sinks.
    {
        var store = LirStore.init(testing.allocator);
        defer store.deinit();
        const cond = try store.addLocal(.{ .layout_idx = .bool });
        const x = try store.addLocal(.{ .layout_idx = .u64 });
        const s_val = try store.addLocal(.{ .layout_idx = .str });
        const other = try store.addLocal(.{ .layout_idx = .str });
        const j_id: JoinPointId = @fromBackingInt(@as(u32, 1));

        // Shared jump statement used by BOTH `join.remainder` and `join.body`!
        const shared_jump = try store.addCFStmt(.{ .jump = .{ .target = j_id } }, .test_fixture);
        const exit_ret = try store.addCFStmt(.{ .ret = .{ .value = s_val } }, .test_fixture);
        const body_br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = shared_jump }});
        const body_sw = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = body_br,
            .default_branch = exit_ret,
        } }, .test_fixture);
        const rem_ret = try store.addCFStmt(.{ .ret = .{ .value = other } }, .test_fixture);
        const rem_br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = shared_jump }});
        const rem_sw = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = rem_br,
            .default_branch = rem_ret,
        } }, .test_fixture);
        const join_stmt = try store.addCFStmt(.{ .join = .{
            .id = j_id,
            .params = LIR.LocalSpan.empty(),
            .body = body_sw,
            .remainder = rem_sw,
        } }, .test_fixture);
        const to_str = try store.addCFStmt(.{ .assign_low_level = .{
            .target = s_val,
            .op = .u64_to_str,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.u64_to_str.rcEffect()),
            .args = try store.addLocalSpan(&.{x}),
            .next = join_stmt,
        } }, .test_fixture);
        _ = try addProc(&store, &.{ cond, x, other }, &.{ cond, x, other, s_val }, &.{}, to_str, .str);
        const stats = try run(testing.allocator, &store, null);
        try testing.expectEqual(@as(usize, 0), stats.sunk_stmts);
    }
}

test "SinkPure never sinks into shared switch arm, mutual loops, or across memory mutations" {
    // 5. Shared switch arm target (`pred_count == 2`) must not be sunk into.
    {
        var store = LirStore.init(testing.allocator);
        defer store.deinit();
        const tag = try store.addLocal(.{ .layout_idx = .u64 });
        const x = try store.addLocal(.{ .layout_idx = .u64 });
        const s_val = try store.addLocal(.{ .layout_idx = .str });

        const shared_ret = try store.addCFStmt(.{ .ret = .{ .value = s_val } }, .test_fixture);
        const br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = shared_ret }});
        const sw = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = tag,
            .branches = br,
            .default_branch = shared_ret,
        } }, .test_fixture);
        const to_str = try store.addCFStmt(.{ .assign_low_level = .{
            .target = s_val,
            .op = .u64_to_str,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.u64_to_str.rcEffect()),
            .args = try store.addLocalSpan(&.{x}),
            .next = sw,
        } }, .test_fixture);
        _ = try addProc(&store, &.{ tag, x }, &.{ tag, x, s_val }, &.{}, to_str, .str);
        const stats = try run(testing.allocator, &store, null);
        try testing.expectEqual(@as(usize, 0), stats.sunk_stmts);
    }

    // 6. Mutually recursive joins (`J1 <-> J2`): `J1.body` and `J2.body` are
    // structural siblings of `rem_sw` and `collectPrecedingChain` never crosses
    // a `join.body` edge, so nothing sinks across J1/J2 into the cycle.
    {
        var store = LirStore.init(testing.allocator);
        defer store.deinit();
        const cond = try store.addLocal(.{ .layout_idx = .bool });
        const x = try store.addLocal(.{ .layout_idx = .u64 });
        const s_val = try store.addLocal(.{ .layout_idx = .str });
        const other = try store.addLocal(.{ .layout_idx = .str });
        const j1_id: JoinPointId = @fromBackingInt(@as(u32, 1));
        const j2_id: JoinPointId = @fromBackingInt(@as(u32, 2));

        // J1 body jumps to J2 (or exits); J2 body jumps back to J1 (or exits).
        const j1_exit = try store.addCFStmt(.{ .ret = .{ .value = s_val } }, .test_fixture);
        const j1_to_j2 = try store.addCFStmt(.{ .jump = .{ .target = j2_id } }, .test_fixture);
        const j1_br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = j1_to_j2 }});
        const j1_body = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond, .branches = j1_br, .default_branch = j1_exit } }, .test_fixture);

        const j2_exit = try store.addCFStmt(.{ .ret = .{ .value = other } }, .test_fixture);
        const j2_to_j1 = try store.addCFStmt(.{ .jump = .{ .target = j1_id } }, .test_fixture);
        const j2_br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = j2_to_j1 }});
        const j2_body = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond, .branches = j2_br, .default_branch = j2_exit } }, .test_fixture);

        const enter_j1 = try store.addCFStmt(.{ .jump = .{ .target = j1_id } }, .test_fixture);
        const skip_ret = try store.addCFStmt(.{ .ret = .{ .value = other } }, .test_fixture);
        const rem_br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = enter_j1 }});
        const rem_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond, .branches = rem_br, .default_branch = skip_ret } }, .test_fixture);

        const j2_stmt = try store.addCFStmt(.{ .join = .{ .id = j2_id, .params = LIR.LocalSpan.empty(), .body = j2_body, .remainder = rem_sw } }, .test_fixture);
        const j1_stmt = try store.addCFStmt(.{ .join = .{ .id = j1_id, .params = LIR.LocalSpan.empty(), .body = j1_body, .remainder = j2_stmt } }, .test_fixture);
        const to_str = try store.addCFStmt(.{ .assign_low_level = .{
            .target = s_val,
            .op = .u64_to_str,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.u64_to_str.rcEffect()),
            .args = try store.addLocalSpan(&.{x}),
            .next = j1_stmt,
        } }, .test_fixture);
        _ = try addProc(&store, &.{ cond, x, other }, &.{ cond, x, other, s_val }, &.{}, to_str, .str);
        const stats = try run(testing.allocator, &store, null);
        try testing.expectEqual(@as(usize, 0), stats.sunk_stmts);
    }

    // 7. Memory-mutation barrier (`box_prepare_update` / non-PureTotal call)
    // breaks the sinking chain so preceding pure ops cannot cross it.
    {
        var store = LirStore.init(testing.allocator);
        defer store.deinit();
        const cond = try store.addLocal(.{ .layout_idx = .bool });
        const box_in = try store.addLocal(.{ .layout_idx = .u64 });
        const box_out = try store.addLocal(.{ .layout_idx = .u64 });
        const x = try store.addLocal(.{ .layout_idx = .u64 });
        const s_val = try store.addLocal(.{ .layout_idx = .str });
        const other = try store.addLocal(.{ .layout_idx = .str });

        const r1 = try store.addCFStmt(.{ .ret = .{ .value = other } }, .test_fixture);
        const r2 = try store.addCFStmt(.{ .ret = .{ .value = s_val } }, .test_fixture);
        const br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = r1 }});
        const sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond, .branches = br, .default_branch = r2 } }, .test_fixture);
        const mut_op = try store.addCFStmt(.{ .assign_low_level = .{
            .target = box_out,
            .op = .box_prepare_update,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.box_prepare_update.rcEffect()),
            .args = try store.addLocalSpan(&.{box_in}),
            .next = sw,
        } }, .test_fixture);
        const to_str = try store.addCFStmt(.{ .assign_low_level = .{
            .target = s_val,
            .op = .u64_to_str,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.u64_to_str.rcEffect()),
            .args = try store.addLocalSpan(&.{x}),
            .next = mut_op,
        } }, .test_fixture);
        _ = try addProc(&store, &.{ cond, box_in, x, other }, &.{ cond, box_in, box_out, x, other, s_val }, &.{}, to_str, .str);
        const stats = try run(testing.allocator, &store, null);
        try testing.expectEqual(@as(usize, 0), stats.sunk_stmts);
    }
}

test "SinkPure pins ProductShape.descriptors at entry" {
    // 8. `.boxy` `ProductShape.descriptors` field descriptor local (distinct
    // from `local.dyn.?.desc`) is pinned at entry and never sunk into a switch
    // arm, even if its only CFStmt read is inside one arm.
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    const cond = try store.addLocal(.{ .layout_idx = .bool });
    const prod_desc = try store.addLocal(.{ .layout_idx = .u64 });
    const field_desc = try store.addLocal(.{ .layout_idx = .u64 });
    const other = try store.addLocal(.{ .layout_idx = .u64 });
    const shape = try store.addStmtRow(LIR.ProductShape, .{
        .layouts = try store.addU32Span(&.{@backingInt(layout_mod.Idx.u64)}),
        .slots = try store.addU32Span(&.{ 0, 0 }),
        .descriptors = try store.addLocalSpan(&.{field_desc}),
    });
    const prod = try store.addLocal(.{
        .layout_idx = .opaque_ptr,
        .dyn = .{ .desc = prod_desc, .storage = .frame },
        .product = shape,
    });

    const r1 = try store.addCFStmt(.{ .ret = .{ .value = other } }, .test_fixture);
    const r2 = try store.addCFStmt(.{ .ret = .{ .value = field_desc } }, .test_fixture);
    const br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = r1 }});
    const sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond, .branches = br, .default_branch = r2 } }, .test_fixture);
    const def_field_desc = try store.addCFStmt(.{ .assign_literal = .{
        .target = field_desc,
        .value = .{ .i64_literal = .{ .value = 42, .layout_idx = .u64 } },
        .next = sw,
    } }, .test_fixture);
    _ = try addProc(&store, &.{ cond, prod_desc, other }, &.{ cond, prod_desc, field_desc, other, prod }, &.{}, def_field_desc, .u64);
    const stats = try run(testing.allocator, &store, null);
    try testing.expectEqual(@as(usize, 0), stats.sunk_stmts);
}

test "SinkPure blocks sinking across join.body" {
    // 9. Pure def before a loop `join` read only in one arm of a switch inside
    // `join.body` must NOT sink across `join.body`.
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    const cond = try store.addLocal(.{ .layout_idx = .bool });
    const x = try store.addLocal(.{ .layout_idx = .u64 });
    const s_val = try store.addLocal(.{ .layout_idx = .str });
    const other = try store.addLocal(.{ .layout_idx = .str });
    const loop_id: JoinPointId = @fromBackingInt(@as(u32, 1));

    const r_other = try store.addCFStmt(.{ .ret = .{ .value = other } }, .test_fixture);
    const r_s = try store.addCFStmt(.{ .ret = .{ .value = s_val } }, .test_fixture);
    const body_br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = r_other }});
    const body_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = body_br,
        .default_branch = r_s,
    } }, .test_fixture);
    const enter_loop = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
    const join_stmt = try store.addCFStmt(.{ .join = .{
        .id = loop_id,
        .params = LIR.LocalSpan.empty(),
        .body = body_sw,
        .remainder = enter_loop,
    } }, .test_fixture);
    const to_str = try store.addCFStmt(.{ .assign_low_level = .{
        .target = s_val,
        .op = .u64_to_str,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.u64_to_str.rcEffect()),
        .args = try store.addLocalSpan(&.{x}),
        .next = join_stmt,
    } }, .test_fixture);
    _ = try addProc(
        &store,
        &.{ cond, x, other },
        &.{ cond, x, other, s_val },
        &.{.{ .id = loop_id, .params = LIR.LocalSpan.empty(), .body = body_sw }},
        to_str,
        .str,
    );
    const stats = try run(testing.allocator, &store, null);
    try testing.expectEqual(@as(usize, 0), stats.sunk_stmts);
}

test "SinkPure blocks sinking when switch_stmt continuation reads local" {
    // 10. `switch_stmt` with non-null `continuation` reading `s_val`: must NOT
    // sink `s_val` into any arm.
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    const cond = try store.addLocal(.{ .layout_idx = .bool });
    const x = try store.addLocal(.{ .layout_idx = .u64 });
    const s_val = try store.addLocal(.{ .layout_idx = .str });
    const other = try store.addLocal(.{ .layout_idx = .str });

    const r1 = try store.addCFStmt(.{ .ret = .{ .value = other } }, .test_fixture);
    const r2 = try store.addCFStmt(.{ .ret = .{ .value = s_val } }, .test_fixture);
    const cont = try store.addCFStmt(.{ .ret = .{ .value = s_val } }, .test_fixture);
    const br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = r1 }});
    const sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = br,
        .default_branch = r2,
        .continuation = cont,
    } }, .test_fixture);
    const to_str = try store.addCFStmt(.{ .assign_low_level = .{
        .target = s_val,
        .op = .u64_to_str,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.u64_to_str.rcEffect()),
        .args = try store.addLocalSpan(&.{x}),
        .next = sw,
    } }, .test_fixture);
    _ = try addProc(&store, &.{ cond, x, other }, &.{ cond, x, other, s_val }, &.{}, to_str, .str);
    const stats = try run(testing.allocator, &store, null);
    try testing.expectEqual(@as(usize, 0), stats.sunk_stmts);
}

test "SinkPure treats RC statements, impure CallExtra, and dyn set_local as barriers" {
    // 11a. Explicit RC statement (`.incref`) acts as a hard barrier.
    {
        var store = LirStore.init(testing.allocator);
        defer store.deinit();
        const cond = try store.addLocal(.{ .layout_idx = .bool });
        const x = try store.addLocal(.{ .layout_idx = .u64 });
        const s_val = try store.addLocal(.{ .layout_idx = .str });
        const other = try store.addLocal(.{ .layout_idx = .str });

        const r1 = try store.addCFStmt(.{ .ret = .{ .value = other } }, .test_fixture);
        const r2 = try store.addCFStmt(.{ .ret = .{ .value = s_val } }, .test_fixture);
        const br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = r1 }});
        const sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond, .branches = br, .default_branch = r2 } }, .test_fixture);
        const inc = try store.addCFStmt(.{ .incref = .{ .value = other, .rc = .{ .concrete = .{ .op = .incref, .layout_idx = .str } }, .count = 1, .next = sw } }, .test_fixture);
        const to_str = try store.addCFStmt(.{ .assign_low_level = .{
            .target = s_val,
            .op = .u64_to_str,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.u64_to_str.rcEffect()),
            .args = try store.addLocalSpan(&.{x}),
            .next = inc,
        } }, .test_fixture);
        _ = try addProc(&store, &.{ cond, x, other }, &.{ cond, x, other, s_val }, &.{}, to_str, .str);
        const stats = try run(testing.allocator, &store, null);
        try testing.expectEqual(@as(usize, 0), stats.sunk_stmts);
    }

    // 11b. A frame-replacing call acts as a barrier.
    {
        var store = LirStore.init(testing.allocator);
        defer store.deinit();
        const p_arg = try store.addLocal(.{ .layout_idx = .u64 });
        const p_ret = try store.addCFStmt(.{ .ret = .{ .value = p_arg } }, .test_fixture);
        const pure_callee = try addProc(&store, &.{p_arg}, &.{p_arg}, &.{}, p_ret, .u64);

        const cond = try store.addLocal(.{ .layout_idx = .bool });
        const x = try store.addLocal(.{ .layout_idx = .u64 });
        const tmp = try store.addLocal(.{ .layout_idx = .u64 });
        const s_val = try store.addLocal(.{ .layout_idx = .str });
        const other = try store.addLocal(.{ .layout_idx = .str });

        const r1 = try store.addCFStmt(.{ .ret = .{ .value = other } }, .test_fixture);
        const r2 = try store.addCFStmt(.{ .ret = .{ .value = s_val } }, .test_fixture);
        const br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = r1 }});
        const sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond, .branches = br, .default_branch = r2 } }, .test_fixture);
        const bad_extra = try store.addStmtRow(LIR.CallExtra, .{ .frame_call = .forward });
        const call = try store.addCFStmt(.{ .assign_call = .{
            .target = tmp,
            .proc = pure_callee,
            .args = try store.addLocalSpan(&.{x}),
            .extra = bad_extra,
            .next = sw,
        } }, .test_fixture);
        const to_str = try store.addCFStmt(.{ .assign_low_level = .{
            .target = s_val,
            .op = .u64_to_str,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.u64_to_str.rcEffect()),
            .args = try store.addLocalSpan(&.{x}),
            .next = call,
        } }, .test_fixture);
        _ = try addProc(&store, &.{ cond, x, other }, &.{ cond, x, tmp, other, s_val }, &.{}, to_str, .str);
        const stats = try run(testing.allocator, &store, null);
        try testing.expectEqual(@as(usize, 0), stats.sunk_stmts);
    }

    // 12. Dynamic `set_local` (`target.dyn != null`) overwrites a `.boxy` frame
    // buffer potentially aliased by `.view` locals and acts as a barrier.
    {
        var store = LirStore.init(testing.allocator);
        defer store.deinit();
        const cond = try store.addLocal(.{ .layout_idx = .bool });
        const desc = try store.addLocal(.{ .layout_idx = .u64 });
        const dyn_src = try store.addLocal(.{ .layout_idx = .opaque_ptr, .dyn = .{ .desc = desc, .storage = .frame } });
        const dyn_dst = try store.addLocal(.{ .layout_idx = .opaque_ptr, .dyn = .{ .desc = desc, .storage = .frame } });
        const x = try store.addLocal(.{ .layout_idx = .u64 });
        const s_val = try store.addLocal(.{ .layout_idx = .str });
        const other = try store.addLocal(.{ .layout_idx = .str });

        const r1 = try store.addCFStmt(.{ .ret = .{ .value = other } }, .test_fixture);
        const r2 = try store.addCFStmt(.{ .ret = .{ .value = s_val } }, .test_fixture);
        const br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = r1 }});
        const sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond, .branches = br, .default_branch = r2 } }, .test_fixture);
        const copy_dyn = try store.addCFStmt(.{ .set_local = .{ .target = dyn_dst, .value = dyn_src, .mode = .replace_existing, .next = sw } }, .test_fixture);
        const to_str = try store.addCFStmt(.{ .assign_low_level = .{
            .target = s_val,
            .op = .u64_to_str,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.u64_to_str.rcEffect()),
            .args = try store.addLocalSpan(&.{x}),
            .next = copy_dyn,
        } }, .test_fixture);
        _ = try addProc(&store, &.{ cond, desc, dyn_src, x, other }, &.{ cond, desc, dyn_src, dyn_dst, x, other, s_val }, &.{}, to_str, .str);
        const stats = try run(testing.allocator, &store, null);
        try testing.expectEqual(@as(usize, 0), stats.sunk_stmts);
    }
}

test "SinkPure never sinks across refcount-observing uniqueness queries" {
    // Sinking a refcount-retaining expression (e.g. `assign_struct({ p })`)
    // past `list_owned_unique`, `list_slack_unique`, or `list_map_can_reuse`
    // would change the runtime refcount observed by the uniqueness check,
    // producing a stale `true` witness for downstream `*_unsafe` writers.
    const ops = [_]LIR.LowLevel{ .list_owned_unique, .list_slack_unique, .list_map_can_reuse };
    for (ops) |unique_op| {
        var store = LirStore.init(testing.allocator);
        defer store.deinit();
        const cond = try store.addLocal(.{ .layout_idx = .bool });
        const list_p = try store.addLocal(.{ .layout_idx = .u64 });
        const boxed_y = try store.addLocal(.{ .layout_idx = .u64 });
        const q = try store.addLocal(.{ .layout_idx = .bool });
        const other = try store.addLocal(.{ .layout_idx = .u64 });

        const r1 = try store.addCFStmt(.{ .ret = .{ .value = other } }, .test_fixture);
        const r2 = try store.addCFStmt(.{ .ret = .{ .value = boxed_y } }, .test_fixture);
        const br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = r1 }});
        const sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond, .branches = br, .default_branch = r2 } }, .test_fixture);
        const unique_check = try store.addCFStmt(.{ .assign_low_level = .{
            .target = q,
            .op = unique_op,
            .rc_effect = try store.addRcEffect(unique_op.rcEffect()),
            .args = try store.addLocalSpan(&.{list_p}),
            .next = sw,
        } }, .test_fixture);
        const build_struct = try store.addCFStmt(.{ .assign_struct = .{
            .target = boxed_y,
            .fields = try store.addLocalSpan(&.{list_p}),
            .next = unique_check,
        } }, .test_fixture);
        _ = try addProc(&store, &.{ cond, list_p, other }, &.{ cond, list_p, boxed_y, q, other }, &.{}, build_struct, .u64);
        const stats = try run(testing.allocator, &store, null);
        try testing.expectEqual(@as(usize, 0), stats.sunk_stmts);
    }
}

test "SinkPure lifts exclusive arm in O(log V) on wide switches" {
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    const tag = try store.addLocal(.{ .layout_idx = .u64 });
    const x = try store.addLocal(.{ .layout_idx = .u64 });
    const s_val = try store.addLocal(.{ .layout_idx = .str });
    const other = try store.addLocal(.{ .layout_idx = .str });

    var branches_buf: [64]LIR.CFSwitchBranch = undefined;
    for (0..64) |bi| {
        const arm_ret = try store.addCFStmt(.{ .ret = .{ .value = if (bi == 47) s_val else other } }, .test_fixture);
        branches_buf[bi] = .{ .value = @intCast(bi), .body = arm_ret };
    }
    const def_ret = try store.addCFStmt(.{ .ret = .{ .value = other } }, .test_fixture);
    const sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = tag,
        .branches = try store.addCFSwitchBranches(&branches_buf),
        .default_branch = def_ret,
    } }, .test_fixture);
    const to_str = try store.addCFStmt(.{ .assign_low_level = .{
        .target = s_val,
        .op = .u64_to_str,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.u64_to_str.rcEffect()),
        .args = try store.addLocalSpan(&.{x}),
        .next = sw,
    } }, .test_fixture);

    const proc_id = try addProc(&store, &.{ tag, x, other }, &.{ tag, x, s_val, other }, &.{}, to_str, .str);
    const stats = try run(testing.allocator, &store, null);
    try testing.expectEqual(@as(usize, 1), stats.sunk_stmts);
    try testing.expectEqual(sw, store.getProcSpecImmediate(proc_id).body.get().?);
    const live_branches = store.getCFSwitchBranches(store.getCFStmt(sw).switch_stmt.branches);
    try testing.expectEqual(to_str, GuardedList.at(live_branches, 47).body);
}

test "SinkPure excludes guarded static_data, static initializers, and non-roc ABI procs" {
    // 1. Guarded `static_data` slot must not sink when flagged in `guarded_static_slots`.
    {
        var store = LirStore.init(testing.allocator);
        defer store.deinit();
        const cond = try store.addLocal(.{ .layout_idx = .bool });
        const s_val = try store.addLocal(.{ .layout_idx = .u64 });
        const other = try store.addLocal(.{ .layout_idx = .u64 });
        const r1 = try store.addCFStmt(.{ .ret = .{ .value = other } }, .test_fixture);
        const r2 = try store.addCFStmt(.{ .ret = .{ .value = s_val } }, .test_fixture);
        const br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = r1 }});
        const sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond, .branches = br, .default_branch = r2 } }, .test_fixture);
        const load_static = try store.addCFStmt(.{ .assign_literal = .{
            .target = s_val,
            .value = .{ .static_data = .{ .id = @fromBackingInt(@as(u32, 0)) } },
            .next = sw,
        } }, .test_fixture);
        _ = try addProc(&store, &.{ cond, other }, &.{ cond, s_val, other }, &.{}, load_static, .u64);

        var guarded = try std.DynamicBitSetUnmanaged.initEmpty(testing.allocator, 1);
        defer guarded.deinit(testing.allocator);
        guarded.set(0);

        const stats_guarded = try run(testing.allocator, &store, &guarded);
        try testing.expectEqual(@as(usize, 0), stats_guarded.sunk_stmts);

        const stats_unguarded = try run(testing.allocator, &store, null);
        try testing.expectEqual(@as(usize, 1), stats_unguarded.sunk_stmts);
    }

    // 2. `is_static_initializer` and `abi != .roc` procedures are never rewritten.
    for ([_]bool{ true, false }) |is_init| {
        var store = LirStore.init(testing.allocator);
        defer store.deinit();
        const cond = try store.addLocal(.{ .layout_idx = .bool });
        const x = try store.addLocal(.{ .layout_idx = .u64 });
        const s_val = try store.addLocal(.{ .layout_idx = .str });
        const other = try store.addLocal(.{ .layout_idx = .str });
        const r1 = try store.addCFStmt(.{ .ret = .{ .value = other } }, .test_fixture);
        const r2 = try store.addCFStmt(.{ .ret = .{ .value = s_val } }, .test_fixture);
        const br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = r1 }});
        const sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond, .branches = br, .default_branch = r2 } }, .test_fixture);
        const to_str = try store.addCFStmt(.{ .assign_low_level = .{
            .target = s_val,
            .op = .u64_to_str,
            .rc_effect = try store.addRcEffect(LIR.LowLevel.u64_to_str.rcEffect()),
            .args = try store.addLocalSpan(&.{x}),
            .next = sw,
        } }, .test_fixture);
        const proc_id = try addProc(&store, &.{ cond, x, other }, &.{ cond, x, s_val, other }, &.{}, to_str, .str);
        if (is_init) {
            store.getProcSpecPtr(proc_id).is_static_initializer = true;
        } else {
            store.getProcSpecPtr(proc_id).abi = .erased_callable;
        }
        const stats = try run(testing.allocator, &store, null);
        try testing.expectEqual(@as(usize, 0), stats.sunk_stmts);
    }
}

test "SinkPure sinks across merge join nested inside outer loop and updates join_points" {
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    const cond = try store.addLocal(.{ .layout_idx = .bool });
    const done = try store.addLocal(.{ .layout_idx = .bool });
    const x = try store.addLocal(.{ .layout_idx = .u64 });
    const s_val = try store.addLocal(.{ .layout_idx = .str });
    const other = try store.addLocal(.{ .layout_idx = .str });
    const res_param = try store.addLocal(.{ .layout_idx = .str });
    const loop_id: JoinPointId = @fromBackingInt(@as(u32, 1));
    const merge_id: JoinPointId = @fromBackingInt(@as(u32, 2));

    // Merge join body: either return `res_param` or loop back to `loop_id`.
    const ret_res = try store.addCFStmt(.{ .ret = .{ .value = res_param } }, .test_fixture);
    const back_edge = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
    const exit_br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ret_res }});
    const merge_body = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = done,
        .branches = exit_br,
        .default_branch = back_edge,
    } }, .test_fixture);

    // Inner switch inside `merge_join.remainder`: arm 0 uses `other`, default uses `s_val`.
    const jump_hot_target = try store.addCFStmt(.{ .jump = .{ .target = merge_id } }, .test_fixture);
    const jump_hot = try store.addCFStmt(.{ .set_local = .{
        .target = res_param,
        .value = other,
        .mode = .initialize_join_param,
        .next = jump_hot_target,
    } }, .test_fixture);
    const jump_cold_target = try store.addCFStmt(.{ .jump = .{ .target = merge_id } }, .test_fixture);
    const jump_cold = try store.addCFStmt(.{ .set_local = .{
        .target = res_param,
        .value = s_val,
        .mode = .initialize_join_param,
        .next = jump_cold_target,
    } }, .test_fixture);
    const sw_br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = jump_hot }});
    const sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = sw_br,
        .default_branch = jump_cold,
    } }, .test_fixture);

    const merge_join = try store.addCFStmt(.{ .join = .{
        .id = merge_id,
        .params = try store.addLocalSpan(&.{res_param}),
        .body = merge_body,
        .remainder = sw,
    } }, .test_fixture);

    // Loop body starts with `to_str`, then `merge_join`.
    const to_str = try store.addCFStmt(.{ .assign_low_level = .{
        .target = s_val,
        .op = .u64_to_str,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.u64_to_str.rcEffect()),
        .args = try store.addLocalSpan(&.{x}),
        .next = merge_join,
    } }, .test_fixture);

    const enter_loop = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
    const loop_join = try store.addCFStmt(.{ .join = .{
        .id = loop_id,
        .params = LIR.LocalSpan.empty(),
        .body = to_str,
        .remainder = enter_loop,
    } }, .test_fixture);

    const proc_id = try addProc(
        &store,
        &.{ cond, done, x, other },
        &.{ cond, done, x, s_val, other, res_param },
        &.{
            .{ .id = loop_id, .params = LIR.LocalSpan.empty(), .body = to_str },
            .{ .id = merge_id, .params = try store.addLocalSpan(&.{res_param}), .body = merge_body },
        },
        loop_join,
        .str,
    );

    const stats = try run(testing.allocator, &store, null);
    try testing.expectEqual(@as(usize, 1), stats.sunk_stmts);
    try testing.expectEqual(merge_join, store.getCFStmt(loop_join).join.body);
    try testing.expectEqual(to_str, store.getCFStmt(sw).switch_stmt.default_branch);
    try testing.expectEqual(jump_cold, store.getCFStmt(to_str).assign_low_level.next);

    // Verify `proc.join_points` was updated alongside `CFStmt.join.body`.
    const jps = store.getJoinPointSpan(store.getProcSpecImmediate(proc_id).join_points);
    try testing.expectEqual(merge_join, GuardedList.at(jps, 0).body);

    _ = try Arc.insert(&store, &layouts, .{ .roots = &.{proc_id} });
}

test "SinkPure handles nested switches in reverse topological order and passes ARC certify" {
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(testing.allocator, .u64);
    defer layouts.deinit();

    const cond1 = try store.addLocal(.{ .layout_idx = .bool });
    const cond2 = try store.addLocal(.{ .layout_idx = .bool });
    const base_str = try store.addLocal(.{ .layout_idx = .str });
    const x = try store.addLocal(.{ .layout_idx = .u64 });
    const idx_str = try store.addLocal(.{ .layout_idx = .str });
    const fb_str = try store.addLocal(.{ .layout_idx = .str });

    // Inner switch: arm 1 returns `base_str`, default returns `fb_str`.
    const inner_hot = try store.addCFStmt(.{ .ret = .{ .value = base_str } }, .test_fixture);
    const inner_cold = try store.addCFStmt(.{ .ret = .{ .value = fb_str } }, .test_fixture);
    const inner_br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = inner_hot }});
    const sw_inner = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond2,
        .branches = inner_br,
        .default_branch = inner_cold,
    } }, .test_fixture);
    const concat = try store.addCFStmt(.{ .assign_low_level = .{
        .target = fb_str,
        .op = .str_concat,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.str_concat.rcEffect()),
        .args = try store.addLocalSpan(&.{ base_str, idx_str }),
        .next = sw_inner,
    } }, .test_fixture);

    // Outer switch: arm 1 returns `base_str`, default enters `concat -> sw_inner`.
    const outer_hot = try store.addCFStmt(.{ .ret = .{ .value = base_str } }, .test_fixture);
    const outer_br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = outer_hot }});
    const sw_outer = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond1,
        .branches = outer_br,
        .default_branch = concat,
    } }, .test_fixture);
    const to_str = try store.addCFStmt(.{ .assign_low_level = .{
        .target = idx_str,
        .op = .u64_to_str,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.u64_to_str.rcEffect()),
        .args = try store.addLocalSpan(&.{x}),
        .next = sw_outer,
    } }, .test_fixture);

    const proc_id = try addProc(
        &store,
        &.{ cond1, cond2, base_str, x },
        &.{ cond1, cond2, base_str, x, idx_str, fb_str },
        &.{},
        to_str,
        .str,
    );

    const stats = try run(testing.allocator, &store, null);
    try testing.expectEqual(@as(usize, 2), stats.sunk_stmts);

    // `to_str` sinks into `sw_outer.default_branch` ahead of `sw_inner`
    // (which replaced `concat` as `sw_outer.default_branch` when `sw_inner` ran first).
    try testing.expectEqual(sw_outer, store.getProcSpecImmediate(proc_id).body.get().?);
    try testing.expectEqual(to_str, store.getCFStmt(sw_outer).switch_stmt.default_branch);
    try testing.expectEqual(sw_inner, store.getCFStmt(to_str).assign_low_level.next);
    try testing.expectEqual(concat, store.getCFStmt(sw_inner).switch_stmt.default_branch);
    try testing.expectEqual(inner_cold, store.getCFStmt(concat).assign_low_level.next);

    _ = try Arc.insert(&store, &layouts, .{ .roots = &.{proc_id} });
}

test "SinkPure propagates allocation failures cleanly" {
    const TestFn = struct {
        fn runCheck(allocator: Allocator) Allocator.Error!void {
            var store = LirStore.init(allocator);
            defer store.deinit();

            const cond = try store.addLocal(.{ .layout_idx = .bool });
            const x = try store.addLocal(.{ .layout_idx = .u64 });
            const s_val = try store.addLocal(.{ .layout_idx = .str });
            const other = try store.addLocal(.{ .layout_idx = .str });
            const hot_ret = try store.addCFStmt(.{ .ret = .{ .value = other } }, .test_fixture);
            const cold_ret = try store.addCFStmt(.{ .ret = .{ .value = s_val } }, .test_fixture);
            const br = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = hot_ret }});
            const sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond, .branches = br, .default_branch = cold_ret } }, .test_fixture);
            const to_str = try store.addCFStmt(.{ .assign_low_level = .{
                .target = s_val,
                .op = .u64_to_str,
                .rc_effect = try store.addRcEffect(LIR.LowLevel.u64_to_str.rcEffect()),
                .args = try store.addLocalSpan(&.{x}),
                .next = sw,
            } }, .test_fixture);
            _ = try addProc(&store, &.{ cond, x, other }, &.{ cond, x, other, s_val }, &.{}, to_str, .str);
            _ = try run(allocator, &store, null);
        }
    };
    try testing.checkAllAllocationFailures(testing.allocator, TestFn.runCheck, .{});
}
