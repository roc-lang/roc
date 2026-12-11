//! Regression test for https://github.com/roc-lang/roc/issues/13447.
//!
//! When one call passes the same value to an owned parameter on its last use
//! and to a borrowed parameter (directly or through a field), the callee must
//! still see the borrowed argument unchanged while it consumes the owned one.
//! Each program exits 0 only when every call computes its correct result.

const std = @import("std");
const lir = @import("lir");
const eval = @import("eval");
const base = @import("base");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error || eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual };

/// `Dict.remove_all(d, d)` takes `d` owned and borrowed; removing every key
/// leaves an empty dict.
const dict_remove_all_self =
    \\main! = |args| {
    \\    z = args.len() * 0.U64
    \\    d = Dict.from_list([(1.U64 + z, 1.U64), (2.U64, 2.U64), (3.U64, 3.U64), (4.U64, 4.U64)])
    \\    r = Dict.remove_all(d, d)
    \\    if Dict.len(r) == 0 Ok({}) else Err(Exit(1))
    \\}
;

/// `List.fold` borrows the list and owns the initial state, which here is
/// the list itself; dropping each element in turn leaves an empty list.
const fold_list_into_itself =
    \\main! = |args| {
    \\    xs = [1.U64, 2, 3, 4, 5, 6].map(|i| i * 10 + args.len() * 0)
    \\    t = xs.fold(xs, |acc, x| acc.drop_if(|y| y == x))
    \\    if t.len() == 0 Ok({}) else Err(Exit(1))
    \\}
;

/// The borrowed list is a field of the owned initial state.
const fold_field_of_state =
    \\main! = |args| {
    \\    s = { items: [1.U64, 2, 3, 4, 5, 6].map(|i| i * 10 + args.len() * 0), steps: 0.U64 }
    \\    t = s.items.fold(s, |acc, x| { ..acc, items: acc.items.drop_if(|y| y == x), steps: acc.steps + 1 })
    \\    if t.items.len() == 0 and t.steps == 6 Ok({}) else Err(Exit(1))
    \\}
;

/// `append_sublist` owns `list` and borrows `src`, which is a slice of the
/// same list at a non-zero offset.
const append_sublist_of_self_slice =
    \\main! = |args| {
    \\    base = [1.U64, 2, 3, 4].map(|i| i + args.len() * 0)
    \\    slice = base.sublist({ start: 2, len: 2 })
    \\    r = base.append_sublist(slice, { start: 0, len: 2 })
    \\    if r == [1, 2, 3, 4, 3, 4] Ok({}) else Err(Exit(1))
    \\}
;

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
    // A zeroed RocList is the empty args list.
    var empty_args = [_]usize{ 0, 0, 0 };
    var exit_code: i8 = -1;
    _ = try interpreter.eval(.{ .proc_id = root_id, .arg_layouts = &.{arg_layout}, .ret_layout = root.ret_layout, .arg_ptr = @ptrCast(&empty_args), .ret_ptr = @ptrCast(&exit_code) });
    try std.testing.expectEqual(@as(i8, 0), exit_code);
    try host.checkForLeaks();
}

fn inspect(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    runApp(lowered) catch |err| {
        std.log.err("issue 13447 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

fn expectCorrectUnderBothStrategies(source: []const u8) harness.LowerToLirHarnessError!void {
    inline for (.{ base.SpecializationStrategy.lss, base.SpecializationStrategy.boxy }) |strategy| {
        try harness.runLoweredInspection(source, .{ .specialization_strategy = strategy }, inspect);
    }
}

test "issue 13447: Dict.remove_all of a dict with itself removes every key" {
    try expectCorrectUnderBothStrategies(dict_remove_all_self);
}

test "issue 13447: List.fold of a list with itself as the initial state sees every element" {
    try expectCorrectUnderBothStrategies(fold_list_into_itself);
}

test "issue 13447: List.fold of a field of its own initial state sees every element" {
    try expectCorrectUnderBothStrategies(fold_field_of_state);
}

test "issue 13447: append_sublist of a slice of the owned list copies the slice's elements" {
    try expectCorrectUnderBothStrategies(append_sublist_of_self_slice);
}
