//! Regression test for https://github.com/roc-lang/roc/issues/14355.
//!
//! A top-level constant can hold a recursive local function whose definition
//! is the result of a call. Compile-time evaluation stores that constant, and
//! `main!` reads it back and calls it. Each program exits 0 only when the
//! stored function computes its correct result.

const std = @import("std");
const lir = @import("lir");
const eval = @import("eval");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error || error{ TestUnexpectedResult, TestExpectedEqual };

const constant_function =
    \\same = |f| f
    \\
    \\make = |k| {
    \\    count = same(|n| if n == 0 { k } else { count(n - 1) + 1 })
    \\    count
    \\}
    \\
    \\c = make(7.U64)
    \\
    \\main! = |_args| {
    \\    if c(4) == 11 Ok({}) else Err(Exit(1))
    \\}
;

const constant_record_of_function =
    \\id = |x| x
    \\
    \\make = |items| {
    \\    total = id(|n| if n == 0 { items.len() } else { total(n - 1) + n })
    \\    { a: total }
    \\}
    \\
    \\counter : { a : U64 -> U64 }
    \\counter = make(["a"])
    \\
    \\main! = |_args| {
    \\    if (counter.a)(4) == 11 Ok({}) else Err(Exit(1))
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
}

fn inspect(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    runApp(lowered) catch |err| {
        std.log.err("issue 14355 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

test "issue 14355: a constant holds a recursive function returned by a call" {
    try harness.runLoweredInspection(constant_function, .{ .specialization_strategy = .boxy }, inspect);
}

test "issue 14355: a constant record holds a recursive function returned by a call" {
    try harness.runLoweredInspection(constant_record_of_function, .{ .specialization_strategy = .boxy }, inspect);
}
