//! Regression tests for https://github.com/roc-lang/roc/issues/14331.
//!
//! An unannotated function can `return` the result of a generic call that
//! produces no error on one path and return an error on another. Specializing
//! it gives both paths the function's one result type, so the program lowers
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
        std.log.err("issue 14331 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

test "issue 14331: an early return of an infallible generic call lowers beside an error with a payload" {
    try harness.runLoweredInspection(
        \\check = |n| if n > 3.I64 { Err(TooBig(n)) } else { Ok(n) }
        \\
        \\f = |n| {
        \\    if check(n)? > 1 {
        \\        return ["a"].map_try(|s| Ok(s))
        \\    }
        \\    Ok([])
        \\}
        \\
        \\main! = |_args| {
        \\    if Str.inspect(f(2)) == "Ok([\"a\"])" { Ok({}) } else { Err(Exit(1)) }
        \\}
    , .{ .specialization_strategy = .lss }, expectAppRuns);
}

test "issue 14331: an early return of an infallible generic call keeps an error without a payload" {
    try harness.runLoweredInspection(
        \\check = |n| if n > 3.I64 { Err(Neg) } else { Ok(n) }
        \\
        \\f = |n| {
        \\    if n == 1.I64 {
        \\        return ["a"].map_try(|s| Ok(s))
        \\    }
        \\    _v = check(n)?
        \\    Ok([])
        \\}
        \\
        \\main! = |_args| {
        \\    out = Str.concat(Str.inspect(f(2)), Str.inspect(f(9)))
        \\    if out == "Ok([])Err(Neg)" { Ok({}) } else { Err(Exit(1)) }
        \\}
    , .{ .specialization_strategy = .lss }, expectAppRuns);
}
