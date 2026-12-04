//! Exact, bottom-up `PureTotal` procedure summary over statement-only LIR.
//!
//! A procedure is `PureTotal` iff every execution of its body is guaranteed to:
//! 1. Terminate (no intra-procedural loop cycles and no recursion / call-graph
//!    cycles, proven via 3-color DFS per procedure and Kahn's topological sort
//!    over the direct call graph).
//! 2. Perform no observable side effects (no hosted/external/non-Roc-ABI calls,
//!    no `debug`, `expect`, `expect_err`, `crash`, `runtime_error`,
//!    `comptime_exhaustiveness_failed`, `dyn`, or raw memory stores).
//! 3. Execute no trapping or precondition-bearing operations (checked via
//!    `base.LowLevel.totality()` and operand/target layout checks for
//!    `.total_non_dec` ops) and read no guarded compile-time static slots
//!    (`comptime_value_guards.guardedSlots`).
//!
//! Allocation and reference-counting operations (`str_concat`, `u64_to_str`,
//! `assign_list`, etc.) are pure and total in Roc's value semantics, which is
//! what allows pre-ARC code motion (`SinkPure`) to move them into cold arms
//! before ARC turns them into runtime calls LLVM cannot sink.

const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const core = @import("lir_core");
const BodyClone = @import("body_clone.zig");

const Allocator = std.mem.Allocator;
const LIR = core.LIR;
const LirStore = core.LirStore;
const CFStmtId = LIR.CFStmtId;
const JoinPointId = LIR.JoinPointId;
const LirProcSpecId = LIR.LirProcSpecId;
const GuardedList = LirStore.GuardedList;

/// Whole-program `PureTotal` classification for every procedure in a `LirStore`.
pub const Summary = struct {
    allocator: Allocator,
    pure_procs: []bool,

    /// Release memory owned by this summary.
    pub fn deinit(self: *Summary) void {
        self.allocator.free(self.pure_procs);
        self.pure_procs = &.{};
    }

    /// Whether `proc_id` is proven `PureTotal` (acyclic, non-trapping, no side effects).
    pub fn isPureProc(self: *const Summary, proc_id: LirProcSpecId) bool {
        const idx = @backingInt(proc_id);
        std.debug.assert(idx < self.pure_procs.len);
        return self.pure_procs[idx];
    }
};

const DfsFrame = struct {
    stmt_id: CFStmtId,
    entered: bool,
};

const CallEdge = struct {
    caller: u32,
    callee: u32,
};

/// Compute the exact `PureTotal` procedure summary for `store` in
/// `O(procs + stmts + calls)` time.
pub fn compute(
    allocator: Allocator,
    store: *const LirStore,
    guarded_static_slots: ?*const std.DynamicBitSetUnmanaged,
) Allocator.Error!Summary {
    const proc_count = store.procSpecCount();
    const pure_procs = try allocator.alloc(bool, proc_count);
    errdefer allocator.free(pure_procs);
    @memset(pure_procs, false);

    if (proc_count == 0) {
        return .{ .allocator = allocator, .pure_procs = pure_procs };
    }

    const local_pure = try allocator.alloc(bool, proc_count);
    defer allocator.free(local_pure);
    @memset(local_pure, false);

    const remaining_callees = try allocator.alloc(u32, proc_count);
    defer allocator.free(remaining_callees);
    @memset(remaining_callees, 0);

    var raw_edges: std.ArrayList(CallEdge) = .empty;
    defer raw_edges.deinit(allocator);

    var seen_callees = collections.DenseMap(LirProcSpecId, void).init(allocator);
    defer seen_callees.deinit();

    var join_bodies = collections.DenseMap(JoinPointId, CFStmtId).init(allocator);
    defer join_bodies.deinit();
    var stmt_color = collections.DenseMap(CFStmtId, u8).init(allocator);
    defer stmt_color.deinit();
    var dfs_stack: std.ArrayList(DfsFrame) = .empty;
    defer dfs_stack.deinit(allocator);
    var join_scan_work: std.ArrayList(CFStmtId) = .empty;
    defer join_scan_work.deinit(allocator);
    var join_scan_seen = collections.DenseMap(CFStmtId, void).init(allocator);
    defer join_scan_seen.deinit();

    for (0..proc_count) |proc_idx| {
        const proc_id: LirProcSpecId = @fromBackingInt(@as(u32, @intCast(proc_idx)));
        const proc = store.getProcSpecImmediate(proc_id);
        const body = proc.body.get() orelse continue;
        if (proc.hosted.get() != null or proc.external or proc.is_static_initializer or proc.abi != .roc) continue;

        // Collect all join bodies reachable structurally and verify every
        // statement in the body is locally pure/total.
        join_bodies.clearRetainingCapacity();
        join_scan_seen.clearRetainingCapacity();
        join_scan_work.clearRetainingCapacity();
        try join_scan_work.append(allocator, body);
        var body_pure = true;
        seen_callees.clearRetainingCapacity();

        while (join_scan_work.pop()) |stmt_id| {
            if ((try join_scan_seen.getOrPut(stmt_id)).found_existing) continue;
            const stmt = store.getCFStmt(stmt_id);
            if (stmt == .join) {
                try join_bodies.put(stmt.join.id, stmt.join.body);
            }
            if (!try isLocallyPureProcStmt(store, stmt, guarded_static_slots, &seen_callees)) {
                body_pure = false;
                break;
            }
            try BodyClone.appendSuccessors(store, &join_scan_work, stmt_id, allocator);
        }
        if (!body_pure) continue;

        // Prove acyclicity of control flow (including jump -> join.body edges)
        // via 3-color DFS: 1 = visiting (on stack), 2 = finished.
        stmt_color.clearRetainingCapacity();
        dfs_stack.clearRetainingCapacity();
        try dfs_stack.append(allocator, .{ .stmt_id = body, .entered = false });
        var has_cycle = false;
        while (dfs_stack.pop()) |frame| {
            if (frame.entered) {
                try stmt_color.put(frame.stmt_id, 2);
                continue;
            }
            if (stmt_color.get(frame.stmt_id)) |color| {
                if (color == 1) {
                    has_cycle = true;
                    break;
                }
                continue;
            }
            try stmt_color.put(frame.stmt_id, 1);
            try dfs_stack.append(allocator, .{ .stmt_id = frame.stmt_id, .entered = true });
            const stmt = store.getCFStmt(frame.stmt_id);
            if (stmt == .jump) {
                const target_body = join_bodies.get(stmt.jump.target) orelse
                    base.invariant("pure_total: jump targets undeclared join point", .{});
                if (stmt_color.get(target_body)) |c| {
                    if (c == 1) {
                        has_cycle = true;
                        break;
                    }
                } else {
                    try dfs_stack.append(allocator, .{ .stmt_id = target_body, .entered = false });
                }
            } else {
                var ctx = DfsPushCtx{
                    .allocator = allocator,
                    .stack = &dfs_stack,
                    .color = &stmt_color,
                    .has_cycle = &has_cycle,
                };
                BodyClone.forEachSuccessor(store, &stmt, .{ .switch_edges = .arms_only, .join_body = false }, &ctx, pushDfsSucc);
                if (ctx.failure) |err| return err;
                if (has_cycle) break;
            }
        }
        if (has_cycle) continue;

        local_pure[proc_idx] = true;
        var callee_it = seen_callees.iterator();
        var callee_count: u32 = 0;
        while (callee_it.next()) |entry| {
            const callee_idx: u32 = @backingInt(entry.key_ptr.*);
            std.debug.assert(callee_idx < proc_count);
            try raw_edges.append(allocator, .{ .caller = @intCast(proc_idx), .callee = callee_idx });
            callee_count += 1;
        }
        remaining_callees[proc_idx] = callee_count;
    }

    // Build reverse CSR adjacency list: callee -> list of callers.
    const rev_offsets = try allocator.alloc(u32, proc_count + 1);
    defer allocator.free(rev_offsets);
    @memset(rev_offsets, 0);
    for (raw_edges.items) |e| {
        std.debug.assert(e.callee < proc_count);
        rev_offsets[e.callee + 1] += 1;
    }
    for (0..proc_count) |i| {
        rev_offsets[i + 1] += rev_offsets[i];
    }
    const rev_callers = try allocator.alloc(u32, raw_edges.items.len);
    defer allocator.free(rev_callers);
    const rev_cursor = try allocator.alloc(u32, proc_count);
    defer allocator.free(rev_cursor);
    @memcpy(rev_cursor, rev_offsets[0..proc_count]);
    for (raw_edges.items) |e| {
        rev_callers[rev_cursor[e.callee]] = e.caller;
        rev_cursor[e.callee] += 1;
    }

    // Bottom-up Kahn propagation: a locally pure procedure becomes PureTotal
    // iff every direct callee it invokes becomes PureTotal (which also proves
    // the call graph is acyclic: recursive/mutually recursive procs never reach
    // remaining_callees == 0).
    var queue: std.ArrayList(u32) = .empty;
    defer queue.deinit(allocator);
    for (0..proc_count) |i| {
        if (local_pure[i] and remaining_callees[i] == 0) {
            pure_procs[i] = true;
            try queue.append(allocator, @intCast(i));
        }
    }

    var head: usize = 0;
    while (head < queue.items.len) : (head += 1) {
        const callee = queue.items[head];
        const start = rev_offsets[callee];
        const end = rev_offsets[callee + 1];
        for (rev_callers[start..end]) |caller| {
            if (!local_pure[caller] or pure_procs[caller]) continue;
            remaining_callees[caller] -= 1;
            if (remaining_callees[caller] == 0) {
                pure_procs[caller] = true;
                try queue.append(allocator, caller);
            }
        }
    }

    return .{ .allocator = allocator, .pure_procs = pure_procs };
}

const DfsPushCtx = struct {
    allocator: Allocator,
    stack: *std.ArrayList(DfsFrame),
    color: *collections.DenseMap(CFStmtId, u8),
    has_cycle: *bool,
    failure: ?Allocator.Error = null,
};

fn pushDfsSucc(ctx: *DfsPushCtx, succ: CFStmtId) void {
    if (ctx.failure != null or ctx.has_cycle.*) return;
    if (ctx.color.get(succ)) |c| {
        if (c == 1) ctx.has_cycle.* = true;
        return;
    }
    ctx.stack.append(ctx.allocator, .{ .stmt_id = succ, .entered = false }) catch |err| {
        ctx.failure = err;
    };
}

/// Whether a direct call's `CallExtra` metadata permits treating the call as
/// an ordinary pure call (`is_cold` is allowed; frame replacement and pending
/// tail-drive calls are excluded).
pub fn isCallExtraPure(store: *const LirStore, extra_id: LIR.StmtRowId(LIR.CallExtra)) bool {
    if (extra_id == .none) return true;
    const extra = store.stmtRowOrDefault(extra_id);
    // `is_cold` is a pure branch-frequency annotation; frame-replacing tail
    // calls and pending-drive calls are excluded.
    return extra.frame_call == .ordinary and extra.drive == .none;
}

fn isLocallyPureProcStmt(
    store: *const LirStore,
    stmt: LIR.CFStmt,
    guarded_static_slots: ?*const std.DynamicBitSetUnmanaged,
    seen_callees: *collections.DenseMap(LirProcSpecId, void),
) Allocator.Error!bool {
    return switch (stmt) {
        .assign_literal => |s| isPureTotalLiteral(s.value, guarded_static_slots),
        .assign_ref => |s| s.extra == .none,
        .assign_list,
        .assign_struct,
        .assign_tag,
        .set_local,
        .init_uninitialized,
        .switch_stmt,
        .switch_initialized_payload,
        .str_match,
        .str_match_set,
        .join,
        .jump,
        .ret,
        => true,
        .assign_low_level => |s| isPureTotalLowLevelStmt(store, s),
        .assign_call => |s| blk: {
            if (!isCallExtraPure(store, s.extra) or s.tail_call != .none) break :blk false;
            try seen_callees.put(s.proc, {});
            break :blk true;
        },
        .assign_call_erased,
        .assign_packed_erased_fn,
        .store_struct,
        .store_tag,
        .dyn,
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
        .crash,
        => false,
    };
}

/// If `stmt` is a single-target `PureTotal` statement eligible for sinking
/// into a dominated switch arm, returns its target local; otherwise returns
/// `null`.
///
/// Note: `.assign_ref` includes `.tag_payload` / `.tag_payload_struct`, which
/// are sound to sink into a dominated switch arm (the dominating discriminant
/// check still dominates the arm), but must never be hoisted above guards.
pub fn sinkablePureTarget(
    store: *const LirStore,
    stmt: LIR.CFStmt,
    summary: *const Summary,
    guarded_static_slots: ?*const std.DynamicBitSetUnmanaged,
) ?LIR.LocalId {
    const target: LIR.LocalId = switch (stmt) {
        .assign_literal => |s| if (isPureTotalLiteral(s.value, guarded_static_slots)) s.target else return null,
        .assign_ref => |s| if (s.extra == .none) s.target else return null,
        .assign_list => |s| s.target,
        .assign_struct => |s| s.target,
        .assign_tag => |s| s.target,
        .assign_low_level => |s| if (isPureTotalLowLevelStmt(store, s)) s.target else return null,
        .assign_call => |s| if (isCallExtraPure(store, s.extra) and s.tail_call == .none and summary.isPureProc(s.proc)) s.target else return null,
        .init_uninitialized,
        .assign_call_erased,
        .assign_packed_erased_fn,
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
        => return null,
    };
    // Dynamic `.boxy` locals back frame buffers that `.view` locals may alias.
    if (store.getLocal(target).dyn != null) return null;
    return target;
}

/// Whether `stmt` (an `assign_low_level` payload) is pure and total on its
/// concrete operand and target layouts, using `base.LowLevel.totality()` as
/// the single source of truth.
pub fn isPureTotalLowLevelStmt(
    store: *const LirStore,
    stmt: @FieldType(LIR.CFStmt, "assign_low_level"),
) bool {
    if (store.stmtRowOrDefault(stmt.extra).dyn_elem_desc) return false;
    return switch (stmt.op.totality()) {
        .partial => false,
        .total => true,
        .total_non_dec => blk: {
            const target_layout = store.getLocal(stmt.target).layout_idx;
            if (target_layout != .f32 and target_layout != .f64) break :blk false;
            const args = store.getLocalSpan(stmt.args);
            for (0..GuardedList.borrowLen(args)) |i| {
                const arg_layout = store.getLocal(GuardedList.at(args, i)).layout_idx;
                if (arg_layout != .f32 and arg_layout != .f64) break :blk false;
            }
            break :blk true;
        },
    };
}

/// Whether `value` is a pure, total literal with no compile-time failure guard.
pub fn isPureTotalLiteral(
    value: LIR.LiteralValue,
    guarded_static_slots: ?*const std.DynamicBitSetUnmanaged,
) bool {
    return switch (value) {
        .static_data => |s| blk: {
            const guarded = guarded_static_slots orelse break :blk true;
            const idx = @backingInt(s.id);
            if (idx < guarded.capacity() and guarded.isSet(idx)) break :blk false;
            break :blk true;
        },
        .i64_literal,
        .i128_literal,
        .f32_literal,
        .f64_literal,
        .dec_literal,
        .str_literal,
        .bytes_literal,
        .proc_ref,
        => true,
    };
}

const testing = std.testing;

fn addTestProc(store: *LirStore, args: []const LIR.LocalId, body: CFStmtId, ret_layout: @import("layout").Idx) Allocator.Error!LirProcSpecId {
    return store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = .{ .bytes = @splat(1) },
        .args = try store.addLocalSpan(args),
        .body = .some(body),
        .ret_layout = ret_layout,
    }, base.SourceLoc.none);
}

test "PureTotal classifies acyclic pure chains and rejects traps, Dec math, loops, and recursion" {
    var store = LirStore.init(testing.allocator);
    defer store.deinit();

    // p0: pure leaf (u64_to_str)
    const p0_arg = try store.addLocal(.{ .layout_idx = .u64 });
    const p0_res = try store.addLocal(.{ .layout_idx = .str });
    const p0_ret = try store.addCFStmt(.{ .ret = .{ .value = p0_res } }, .test_fixture);
    const p0_body = try store.addCFStmt(.{ .assign_low_level = .{
        .target = p0_res,
        .op = .u64_to_str,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.u64_to_str.rcEffect()),
        .args = try store.addLocalSpan(&.{p0_arg}),
        .next = p0_ret,
    } }, .test_fixture);
    const p0 = try addTestProc(&store, &.{p0_arg}, p0_body, .str);

    // p1: pure caller of p0 with `is_cold = true` CallExtra
    const p1_arg = try store.addLocal(.{ .layout_idx = .u64 });
    const p1_res = try store.addLocal(.{ .layout_idx = .str });
    const p1_ret = try store.addCFStmt(.{ .ret = .{ .value = p1_res } }, .test_fixture);
    const p1_extra = try store.addStmtRow(LIR.CallExtra, .{ .is_cold = true });
    const p1_body = try store.addCFStmt(.{ .assign_call = .{
        .target = p1_res,
        .proc = p0,
        .args = try store.addLocalSpan(&.{p1_arg}),
        .extra = p1_extra,
        .next = p1_ret,
    } }, .test_fixture);
    const p1 = try addTestProc(&store, &.{p1_arg}, p1_body, .str);

    // p2: trapping leaf (num_negate_checked crashes on minInt)
    const p2_arg = try store.addLocal(.{ .layout_idx = .i64 });
    const p2_res = try store.addLocal(.{ .layout_idx = .i64 });
    const p2_ret = try store.addCFStmt(.{ .ret = .{ .value = p2_res } }, .test_fixture);
    const p2_body = try store.addCFStmt(.{ .assign_low_level = .{
        .target = p2_res,
        .op = .num_negate_checked,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.num_negate_checked.rcEffect()),
        .args = try store.addLocalSpan(&.{p2_arg}),
        .next = p2_ret,
    } }, .test_fixture);
    const p2 = try addTestProc(&store, &.{p2_arg}, p2_body, .i64);

    // p3: Dec num_sqrt crashes on negative Dec -> must be impure
    const p3_arg = try store.addLocal(.{ .layout_idx = .dec });
    const p3_res = try store.addLocal(.{ .layout_idx = .dec });
    const p3_ret = try store.addCFStmt(.{ .ret = .{ .value = p3_res } }, .test_fixture);
    const p3_body = try store.addCFStmt(.{ .assign_low_level = .{
        .target = p3_res,
        .op = .num_sqrt,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.num_sqrt.rcEffect()),
        .args = try store.addLocalSpan(&.{p3_arg}),
        .next = p3_ret,
    } }, .test_fixture);
    const p3 = try addTestProc(&store, &.{p3_arg}, p3_body, .dec);

    // p4: F64 num_sqrt never traps -> PureTotal
    const p4_arg = try store.addLocal(.{ .layout_idx = .f64 });
    const p4_res = try store.addLocal(.{ .layout_idx = .f64 });
    const p4_ret = try store.addCFStmt(.{ .ret = .{ .value = p4_res } }, .test_fixture);
    const p4_body = try store.addCFStmt(.{ .assign_low_level = .{
        .target = p4_res,
        .op = .num_sqrt,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.num_sqrt.rcEffect()),
        .args = try store.addLocalSpan(&.{p4_arg}),
        .next = p4_ret,
    } }, .test_fixture);
    const p4 = try addTestProc(&store, &.{p4_arg}, p4_body, .f64);

    // p5: self-loop via join/jump -> must NOT be PureTotal
    const p5_arg = try store.addLocal(.{ .layout_idx = .u64 });
    const j_id: JoinPointId = @fromBackingInt(@as(u32, 1));
    const p5_jump_body = try store.addCFStmt(.{ .jump = .{ .target = j_id } }, .test_fixture);
    const p5_jump_rem = try store.addCFStmt(.{ .jump = .{ .target = j_id } }, .test_fixture);
    const p5_join = try store.addCFStmt(.{ .join = .{
        .id = j_id,
        .params = LIR.LocalSpan.empty(),
        .body = p5_jump_body,
        .remainder = p5_jump_rem,
    } }, .test_fixture);
    const p5 = try addTestProc(&store, &.{p5_arg}, p5_join, .u64);

    // p6: direct recursion -> must NOT be PureTotal
    const p6_arg = try store.addLocal(.{ .layout_idx = .u64 });
    const p6_res = try store.addLocal(.{ .layout_idx = .u64 });
    const p6_ret = try store.addCFStmt(.{ .ret = .{ .value = p6_res } }, .test_fixture);
    const p6_id: LirProcSpecId = @fromBackingInt(@as(u32, @intCast(store.procSpecCount())));
    const p6_call = try store.addCFStmt(.{ .assign_call = .{
        .target = p6_res,
        .proc = p6_id,
        .args = try store.addLocalSpan(&.{p6_arg}),
        .next = p6_ret,
    } }, .test_fixture);
    const p6 = try addTestProc(&store, &.{p6_arg}, p6_call, .u64);
    try testing.expectEqual(p6_id, p6);

    var summary = try compute(testing.allocator, &store, null);
    defer summary.deinit();

    try testing.expect(summary.isPureProc(p0));
    try testing.expect(summary.isPureProc(p1));
    try testing.expect(!summary.isPureProc(p2));
    try testing.expect(!summary.isPureProc(p3));
    try testing.expect(summary.isPureProc(p4));
    try testing.expect(!summary.isPureProc(p5));
    try testing.expect(!summary.isPureProc(p6));
}

test "PureTotal.compute propagates allocation failures cleanly" {
    const TestFn = struct {
        fn runCheck(allocator: Allocator) Allocator.Error!void {
            var store = LirStore.init(allocator);
            defer store.deinit();

            const p0_arg = try store.addLocal(.{ .layout_idx = .u64 });
            const p0_res = try store.addLocal(.{ .layout_idx = .str });
            const p0_ret = try store.addCFStmt(.{ .ret = .{ .value = p0_res } }, .test_fixture);
            const p0_body = try store.addCFStmt(.{ .assign_low_level = .{
                .target = p0_res,
                .op = .u64_to_str,
                .rc_effect = try store.addRcEffect(LIR.LowLevel.u64_to_str.rcEffect()),
                .args = try store.addLocalSpan(&.{p0_arg}),
                .next = p0_ret,
            } }, .test_fixture);
            const p0 = try addTestProc(&store, &.{p0_arg}, p0_body, .str);

            const p1_arg = try store.addLocal(.{ .layout_idx = .u64 });
            const p1_res = try store.addLocal(.{ .layout_idx = .str });
            const j_id: JoinPointId = @fromBackingInt(@as(u32, 1));
            const p1_ret = try store.addCFStmt(.{ .ret = .{ .value = p1_res } }, .test_fixture);
            const p1_jump = try store.addCFStmt(.{ .jump = .{ .target = j_id } }, .test_fixture);
            const p1_call = try store.addCFStmt(.{ .assign_call = .{
                .target = p1_res,
                .proc = p0,
                .args = try store.addLocalSpan(&.{p1_arg}),
                .next = p1_jump,
            } }, .test_fixture);
            const p1_join = try store.addCFStmt(.{ .join = .{
                .id = j_id,
                .params = LIR.LocalSpan.empty(),
                .body = p1_ret,
                .remainder = p1_call,
            } }, .test_fixture);
            _ = try addTestProc(&store, &.{p1_arg}, p1_join, .str);

            var summary = try compute(allocator, &store, null);
            summary.deinit();
        }
    };
    try testing.checkAllAllocationFailures(testing.allocator, TestFn.runCheck, .{});
}
