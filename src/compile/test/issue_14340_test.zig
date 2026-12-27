//! Regression tests for https://github.com/roc-lang/roc/issues/14340.
//!
//! Two functions that call each other can leave out their type annotations,
//! on both or on only one of them. The literals in their bodies take the types
//! the functions are used at, so the program checks cleanly and runs to the
//! right value.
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
    _ = interpreter.eval(.{
        .proc_id = root_id,
        .arg_layouts = &.{arg_layout},
        .ret_layout = root.ret_layout,
        .arg_ptr = @ptrCast(&empty_args),
        .ret_ptr = @ptrCast(&exit_code),
    }) catch |err| {
        switch (err) {
            error.Crash => std.debug.print("issue 14340 app crashed with message: \"{s}\"\n", .{interpreter.getCrashMessage()}),
            else => {},
        }
        return err;
    };
    try std.testing.expectEqual(@as(i8, 0), exit_code);
    try host.checkForLeaks();
}

fn expectAppRuns(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    runApp(lowered) catch |err| {
        std.debug.print("issue 14340 app run failed: {s}\n", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

fn expectRunsWithEveryStrategy(source: []const u8) harness.LowerToLirHarnessError!void {
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        try harness.runLoweredInspection(source, .{ .specialization_strategy = strategy }, expectAppRuns);
    }
}

test "issue 14340: two unannotated functions that call each other run" {
    // The argument depends on `args`, so the calls happen when the app runs.
    try expectRunsWithEveryStrategy(
        \\label = |n| if is_big(n) "big" else "small"
        \\
        \\is_big = |n| n > 1.U64 and label(n - 1) == "small"
        \\
        \\main! = |args| {
        \\    if label(args.len() + 2) == "big" { Ok({}) } else { Err(Exit(1)) }
        \\}
    );
}

test "issue 14340: an unannotated function and an annotated one that call each other run" {
    // The word list depends on `args`, so the calls happen when the app runs.
    try expectRunsWithEveryStrategy(
        \\lines : List(Str) -> List(Str)
        \\lines = |words| match words {
        \\    [] => []
        \\    [first, .. as rest] => fill(rest, first, 1)
        \\}
        \\
        \\fill = |words, line, count| match words {
        \\    [next, .. as rest] if count < 3 => fill(rest, "${line} ${next}", count + 1)
        \\    _ => lines(words).prepend(line)
        \\}
        \\
        \\main! = |args| {
        \\    out = lines(args.concat(["a", "b", "c", "d"]))
        \\    if out == ["a b c", "d"] { Ok({}) } else { Err(Exit(1)) }
        \\}
    );
}
