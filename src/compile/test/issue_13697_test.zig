//! Regression test for https://github.com/roc-lang/roc/issues/13697.
//!
//! Unpacking a multi-refcounted-field record payload from `Try(State, [Stopped])`
//! (as produced by `next = step(state, n)?`) must normalize the direct
//! `ref.tag_payload` reads into a single `tag_payload_struct` view so ARC
//! dismantling takes the record's list fields directly out of the dying `Try`
//! without retaining either list.

const std = @import("std");
const eval = @import("eval");
const layout = @import("layout");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const LIR = lir.LIR;
const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error || eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual };

const issue_13697_repro =
    \\State : { bytes : List(U8), other : List(U8), count : U64 }
    \\
    \\step : State, U64 -> Try(State, [Stopped])
    \\step = |state, n| {
    \\    if n == 0 return Err(Stopped)
    \\    if n == 1 return Ok(state)
    \\    Ok({ ..state, count: n })
    \\}
    \\
    \\advance = |state, n| {
    \\    next = step(state, n)?
    \\    first = next.bytes.get(0)?
    \\    Ok({ ..next, count: next.count + first.to_u64() })
    \\}
    \\
    \\main! = |args| {
    \\    n = args.len()
    \\    state = {
    \\        bytes: List.repeat(7.U8, n + 1),
    \\        other: List.repeat(9.U8, n + 2),
    \\        count: 0,
    \\    }
    \\    match advance(state, n + 2) {
    \\        Ok(s) => if s.count == n + 9 and s.bytes.len() == n + 1 and s.other.len() == n + 2 Ok({}) else Err(Exit(1))
    \\        Err(Stopped) => Err(Exit(2))
    \\        Err(OutOfBounds) => Err(Exit(3))
    \\    }
    \\}
;

const issue_13697_whole_use =
    \\State : { bytes : List(U8), other : List(U8), count : U64 }
    \\
    \\step : State, U64 -> Try(State, [Stopped])
    \\step = |state, n| {
    \\    if n == 0 return Err(Stopped)
    \\    if n == 1 return Ok(state)
    \\    Ok({ ..state, count: n })
    \\}
    \\
    \\keep_or_step = |state, n| {
    \\    res = step(state, n)
    \\    match res {
    \\        Ok(next) => if next.bytes.len() > 0 res else Ok({ ..next, count: next.count + 1 })
    \\        Err(Stopped) => Err(Stopped)
    \\    }
    \\}
    \\
    \\main! = |args| {
    \\    n = args.len()
    \\    state = {
    \\        bytes: List.repeat(7.U8, n + 1),
    \\        other: List.repeat(9.U8, n + 2),
    \\        count: 0,
    \\    }
    \\    match keep_or_step(state, n + 2) {
    \\        Ok(s) => if s.count == n + 2 and s.bytes.len() == n + 1 and s.other.len() == n + 2 Ok({}) else Err(Exit(1))
    \\        Err(Stopped) => Err(Exit(2))
    \\    }
    \\}
;

const ProcStats = struct {
    payload_struct_views: usize = 0,
    list_increfs: usize = 0,
};

fn countProcStats(
    store: *const lir.LirStore,
    layouts: *const layout.Store,
    proc_id: LIR.LirProcSpecId,
) std.mem.Allocator.Error!ProcStats {
    const alloc = std.testing.allocator;
    var stats = ProcStats{};
    const body = store.getProcSpec(proc_id).body.get() orelse return stats;

    var visited = std.AutoHashMapUnmanaged(u32, void).empty;
    defer visited.deinit(alloc);
    var work = std.ArrayList(LIR.CFStmtId).empty;
    defer work.deinit(alloc);
    try work.append(alloc, body);

    while (work.pop()) |stmt_id| {
        if ((try visited.getOrPut(alloc, @backingInt(stmt_id))).found_existing) continue;
        switch (store.getCFStmt(stmt_id)) {
            .assign_ref => |stmt| {
                if (stmt.op.kind == .tag_payload_struct) {
                    const target_layout = layouts.getLayout(store.getLocal(stmt.target).layout_idx);
                    if (target_layout.tag == .struct_) {
                        var list_fields: usize = 0;
                        const fields = layouts.getStructInfo(target_layout).fields;
                        for (0..fields.len) |fi| {
                            if (layouts.getLayout(fields.get(@intCast(fi)).layout).tag == .list) {
                                list_fields += 1;
                            }
                        }
                        if (list_fields >= 2) {
                            stats.payload_struct_views += 1;
                        }
                    }
                }
                try work.append(alloc, stmt.next);
            },
            .incref => |stmt| {
                if (layouts.getLayout(store.getLocal(stmt.value).layout_idx).tag == .list) {
                    stats.list_increfs += 1;
                }
                try work.append(alloc, stmt.next);
            },
            inline .init_uninitialized,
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
            .decref,
            .decref_if_initialized,
            .free,
            .dyn,
            => |stmt| try work.append(alloc, stmt.next),
            .join => |stmt| {
                try work.append(alloc, stmt.body);
                try work.append(alloc, stmt.remainder);
            },
            .switch_stmt => |stmt| {
                try work.append(alloc, stmt.default_branch);
                const branches = store.getCFSwitchBranches(stmt.branches);
                for (0..GuardedList.borrowLen(branches)) |i| {
                    try work.append(alloc, GuardedList.at(branches, i).body);
                }
            },
            .switch_initialized_payload => |stmt| {
                try work.append(alloc, stmt.initialized_branch);
                try work.append(alloc, stmt.uninitialized_branch);
            },
            .str_match => |stmt| {
                try work.append(alloc, stmt.on_match);
                try work.append(alloc, stmt.on_miss);
            },
            .str_match_set => |stmt| {
                try work.append(alloc, stmt.on_miss);
                const arms = store.getStrMatchArms(stmt.arms);
                for (0..GuardedList.borrowLen(arms)) |i| {
                    try work.append(alloc, GuardedList.at(arms, i).on_match);
                }
            },
            .jump, .ret, .crash, .expect_err, .runtime_error, .comptime_exhaustiveness_failed => {},
        }
    }

    return stats;
}

fn runApp(lowered: *const lir.CheckedPipeline.LoweredProgram) RunError!void {
    var host = eval.RuntimeHostEnv.init(std.testing.allocator);
    defer host.deinit();
    const program = &lowered.lir_result;
    var static_data = try harness.interpreterStaticData(lowered);
    defer if (static_data) |*data| data.deinit();
    var static_strings = try eval.LirInterpreter.buildStaticStrings(std.testing.allocator, &program.store);
    defer static_strings.deinit();
    var interpreter = try eval.LirInterpreter.init(std.testing.allocator, &program.store, &program.layouts, static_strings.view(), host.get_ops());
    defer interpreter.deinit();
    if (static_data) |*data| {
        data.install(&interpreter);
        data.ownByInterpreter(&interpreter);
    }
    const root_id = program.root_procs.items[0];
    const root = program.store.getProcSpec(root_id);
    const args = program.store.getLocalSpan(root.args);
    const arg_layout = program.store.getLocal(GuardedList.at(args, 0)).layout_idx;
    var empty_args = [_]usize{ 0, 0, 0 };
    var exit_code: i8 = -1;
    _ = try interpreter.eval(.{
        .proc_id = root_id,
        .arg_layouts = &.{arg_layout},
        .ret_layout = root.ret_layout,
        .arg_ptr = @ptrCast(&empty_args),
        .ret_ptr = @ptrCast(&exit_code),
    });
    try std.testing.expectEqual(@as(i8, 0), exit_code);
    try host.checkForLeaks();
}

fn inspectRepro(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const store = &lowered.lir_result.store;
    const layouts = &lowered.lir_result.layouts;

    var saw_normalized_view = false;
    for (0..store.procSpecCount()) |i| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@as(u32, @intCast(i)));
        const stats = try countProcStats(store, layouts, proc_id);
        if (stats.payload_struct_views > 0) {
            saw_normalized_view = true;
            try std.testing.expectEqual(@as(usize, 0), stats.list_increfs);
        }
    }
    try std.testing.expect(saw_normalized_view);

    runApp(lowered) catch |err| {
        std.log.err("issue 13697 repro run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

fn inspectWholeUse(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    runApp(lowered) catch |err| {
        std.log.err("issue 13697 whole-use run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

test "issue 13697: Try(State, [Stopped]) unpack normalizes to tag_payload_struct and avoids list increfs" {
    try harness.runLoweredInspection(
        issue_13697_repro,
        .{ .optimized_lir = true },
        inspectRepro,
    );
}

test "issue 13697: Try(State, [Stopped]) used whole after field read stays sound and leak-free" {
    try harness.runLoweredInspection(
        issue_13697_whole_use,
        .{ .optimized_lir = true },
        inspectWholeUse,
    );
}
