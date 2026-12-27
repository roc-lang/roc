//! Regression tests for https://github.com/roc-lang/roc/issues/14333.
//!
//! A nested function can use `?` and also `return` the result of a generic
//! call while its caller handles the error. Specializing the program finishes,
//! and every path returns its own value.
const std = @import("std");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error ||
    eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual };

/// Run the lowered app's `main!`, which exits nonzero when a value comes
/// back wrong.
fn runApp(lowered: *const lir.CheckedPipeline.LoweredProgram) RunError!void {
    var host = eval.RuntimeHostEnv.init(std.testing.allocator);
    defer host.deinit();
    const program = &lowered.lir_result;
    var static_data = try harness.interpreterStaticData(lowered);
    defer if (static_data) |*data| data.deinit();
    var static_strings = try eval.LirInterpreter.buildStaticStrings(std.testing.allocator, &program.store);
    defer static_strings.deinit();
    var interpreter = try eval.LirInterpreter.init(
        std.testing.allocator,
        &program.store,
        &program.layouts,
        static_strings.view(),
        host.get_ops(),
    );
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

fn expectAppRuns(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    runApp(lowered) catch |err| {
        std.log.err("issue 14333 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

test "issue 14333: a nested function using ? lowers when it returns Try.on_err's result" {
    try harness.runLoweredInspection(
        \\f = |n| {
        \\    inner = |p| {
        \\        if Err(Denied)? > n {
        \\            return Try.on_err(Ok(p), |_| Ok(p))
        \\        }
        \\        Ok(p)
        \\    }
        \\    inner(9.I64) ?? n
        \\}
        \\
        \\main! = |_args| {
        \\    if Str.inspect(f(2)) == "2" { Ok({}) } else { Err(Exit(1)) }
        \\}
    , .{ .specialization_strategy = .lss }, expectAppRuns);
}

test "issue 14333: a nested function using ? lowers when it returns map_try's result" {
    try harness.runLoweredInspection(
        \\check = |n| if n > 100.I64 { Err(TooBig) } else { Ok(n) }
        \\
        \\total = |list, limit| {
        \\    add = |n| {
        \\        if check(n)? > limit {
        \\            return [n, n].map_try(|x| Ok(x))
        \\        }
        \\        Ok([n])
        \\    }
        \\    list.map(|n| add(n) ?? []).join()
        \\}
        \\
        \\main! = |_args| {
        \\    if Str.inspect(total([1, 20, 300], 10)) == "[1, 20, 20]" { Ok({}) } else { Err(Exit(1)) }
        \\}
    , .{ .specialization_strategy = .lss }, expectAppRuns);
}
