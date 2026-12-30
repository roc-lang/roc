//! Regression test for https://github.com/roc-lang/roc/issues/15304.
//!
//! A function that passes on another function's errors with `?` and then
//! returns its own argument returns that argument unchanged, under both
//! specialization strategies: `g(src("y"))` is `Ok("y")`.
const std = @import("std");
const base = @import("base");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error ||
    eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual };

/// Run the lowered app's `main!`, which exits with 0 only when `g` returns
/// its argument.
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
        std.log.err("issue 15304 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

/// Exits with 0 when `g(src("y"))` is `Ok("y")`, with 1 when it is
/// `Err(Tc("y"))`, and with 2 when it is anything else.
const app =
    \\src : Str -> Try(Str, _)
    \\src = |name| if name == "x" Err(Tc(name)) else Ok(name)
    \\
    \\f = |p0| {
    \\    v = p0.map_err(|_| Tb)?
    \\    loc = || if v == "q" Err(Tb) else Ok(v)
    \\    loc()
    \\}
    \\
    \\g = |p0| {
    \\    _ = f(p0)?
    \\    p0
    \\}
    \\
    \\main! = |_args| {
    \\    shown = Str.inspect(g(src("y")))
    \\    if shown == "Ok(\"y\")" {
    \\        Ok({})
    \\    } else if shown == "Err(Tc(\"y\"))" {
    \\        Err(Exit(1))
    \\    } else {
    \\        Err(Exit(2))
    \\    }
    \\}
;

test "issue 15304: a function returns its own argument after `?` passes on another function's errors without specialization" {
    try harness.runLoweredInspection(app, .{ .specialization_strategy = .boxy }, expectAppRuns);
}

test "issue 15304: a function returns its own argument after `?` passes on another function's errors with specialization" {
    try harness.runLoweredInspection(app, .{ .specialization_strategy = .lss }, expectAppRuns);
}
