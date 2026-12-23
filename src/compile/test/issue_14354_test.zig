//! Regression test for https://github.com/roc-lang/roc/issues/14354.
//!
//! A local function whose definition is the result of a call can refer to
//! itself by name in the lambda it passes to that call. Such a program lowers
//! under both specialization strategies, and its recursive calls reach the
//! function the call returned. Each program exits 0 only when the recursive
//! function computes its correct result.

const std = @import("std");
const lir = @import("lir");
const eval = @import("eval");
const base = @import("base");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error || error{ TestUnexpectedResult, TestExpectedEqual };

const recursive_through_identity =
    \\same = |f| f
    \\
    \\main! = |_args| {
    \\    count = same(|n| if n == 0 { 0.U64 } else { count(n - 1) + 1 })
    \\    if count(4) == 4 Ok({}) else Err(Exit(1))
    \\}
;

const recursive_through_wrapper =
    \\memo : (U64 -> U64) -> (U64 -> U64)
    \\memo = |f| |n| f(n)
    \\
    \\main! = |_args| {
    \\    fib : U64 -> U64
    \\    fib = memo(|n| if n < 2 { n } else { fib(n - 1) + fib(n - 2) })
    \\    if fib(10) == 55 Ok({}) else Err(Exit(1))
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
        std.log.err("issue 14354 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

fn expectCorrectUnderBothStrategies(source: []const u8) harness.LowerToLirHarnessError!void {
    inline for (.{ base.SpecializationStrategy.boxy, base.SpecializationStrategy.lss }) |strategy| {
        try harness.runLoweredInspection(source, .{ .specialization_strategy = strategy }, inspect);
    }
}

test "issue 14354: a local function returned by an identity call calls itself by name" {
    try expectCorrectUnderBothStrategies(recursive_through_identity);
}

test "issue 14354: a local function returned by a wrapping call calls itself by name" {
    try expectCorrectUnderBothStrategies(recursive_through_wrapper);
}
