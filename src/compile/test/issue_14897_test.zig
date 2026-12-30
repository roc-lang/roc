//! Regression test for https://github.com/roc-lang/roc/issues/14897.
//!
//! Unannotated, non-recursive methods that pass a list through other methods
//! of the same nominal lower and run under both specialization strategies, and
//! the list that comes back has the right length.
const std = @import("std");
const base = @import("base");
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
        std.log.err("issue 14897 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

/// Lower and run `source` with each strategy. `--specialize=no` is `.boxy` and
/// `--specialize=yes` is `.lss`.
fn expectRunsWithBothStrategies(source: []const u8) harness.LowerToLirHarnessError!void {
    for ([_]base.SpecializationStrategy{ .boxy, .lss }) |strategy| {
        try harness.runLoweredInspection(source, .{ .specialization_strategy = strategy }, expectAppRuns);
    }
}

/// An app whose `wrap` returns its list argument through every method of `T`.
/// The method calls inside `both`, two calls below `wrap`, meet at a type that
/// only the innermost method, `last`, determines.
fn app(comptime last: []const u8) []const u8 {
    return "T := [T].{\n" ++ last ++
        \\    a = |t, x| t.last(x)
        \\    b = |t, x| t.last(x)
        \\    both = |t, x| t.a(t.b(x))
        \\    outer = |t, x| t.both(x)
        \\    wrap = |t, x| t.outer(x)
        \\}
        \\
        \\main! = |_args| {
        \\    r = T.T.wrap(["a"])
        \\    if r.len() == 1 { Ok({}) } else { Err(Exit(1)) }
        \\}
    ;
}

test "issue 14897: a list passed through nested unannotated methods keeps its type" {
    try expectRunsWithBothStrategies(comptime app(
        \\    last = |_, x| x
        \\
    ));
}

test "issue 14897: a list passed through nested methods to an annotated one keeps its type" {
    try expectRunsWithBothStrategies(comptime app(
        \\    last : T, List(i) -> List(i)
        \\    last = |_, x| x
        \\
    ));
}
