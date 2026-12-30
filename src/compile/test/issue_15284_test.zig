//! Regression test for https://github.com/roc-lang/roc/issues/15284.
//!
//! A function that returns a tag inside another tag, called where the inner
//! union allows more tags, gives its caller the tag it returned, under both
//! specialization strategies.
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
        std.log.err("issue 15284 app run failed: {s}", .{@errorName(err)});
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

/// An app whose `wide` returns `wrap`'s result at a union that also allows
/// `Green`, which sorts between `Blue` and `Red`. `main!` gets an empty args
/// list, so `wrap` takes a number known only at run time. The app exits nonzero
/// unless `result` inspects as `expected`.
fn app(comptime result: []const u8, comptime expected: []const u8) []const u8 {
    return
    \\wrap = |n| {
    \\    c : [Red, Blue]
    \\    c = if n == 0.U64 { Red } else { Blue }
    \\    One(c)
    \\}
    \\
    \\wide : U64 -> [One([Red, Blue, Green])]
    \\wide = |n| wrap(n)
    \\
    \\main! = |args| {
    \\
    ++ "    shown = Str.inspect(" ++ result ++ ")\n" ++
        "    if shown == \"" ++ expected ++ "\" { Ok({}) } else { Err(Exit(1)) }\n}\n";
}

test "issue 15284: Red inside another tag stays Red where more tags are allowed" {
    try expectRunsWithBothStrategies(comptime app("wide(args.len())", "One(Red)"));
}

test "issue 15284: Blue inside another tag stays Blue where more tags are allowed" {
    try expectRunsWithBothStrategies(comptime app("wide(args.len() + 1)", "One(Blue)"));
}
