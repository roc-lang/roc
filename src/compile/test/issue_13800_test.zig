//! Regression test for https://github.com/roc-lang/roc/issues/13800.
//!
//! A function that destructures a top-level tuple constant holding a tag
//! reads that constant like any other: the program checks and lowers to LIR
//! under both specialization strategies.
const std = @import("std");
const base = @import("base");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

test "issue 13800: a function destructuring a top-level tuple holding a tag lowers" {
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        try harness.expectLowersToLirWithOptions(
            \\pair = ("a", Clicked)
            \\
            \\first = |{}| {
            \\    (s, _) = pair
            \\    s
            \\}
            \\
            \\main! = |_args| {
            \\    echo!(first({}))
            \\    Ok({})
            \\}
        , .{ .specialization_strategy = strategy });
    }
}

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
    // The interpreter writes the whole result through `ret_ptr`.
    try std.testing.expectEqual(@as(u32, @sizeOf(@TypeOf(exit_code))), program.layouts.layoutSize(program.layouts.getLayout(root.ret_layout)));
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
        std.log.err("issue 13800 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

test "issue 13800: names a destructuring binds read the constant's values, whether or not their types have variables" {
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        try harness.runLoweredInspection(
            \\pair = ("a", Clicked)
            \\rec = { s: "b", t: Clicked(1.U8) }
            \\
            \\first = |{}| {
            \\    (s, _) = pair
            \\    s
            \\}
            \\
            \\field = |{}| {
            \\    { s, t: _ } = rec
            \\    s
            \\}
            \\
            \\both = |{}| {
            \\    (s, t) = pair
            \\    match t {
            \\        Clicked => s
            \\        _ => "wrong"
            \\    }
            \\}
            \\
            \\main! = |_args| {
            \\    out = Str.concat(Str.concat(first({}), field({})), both({}))
            \\    if out == "aba" { Ok({}) } else { Err(Exit(1)) }
            \\}
        , .{ .specialization_strategy = strategy }, expectAppRuns);
    }
}

test "issue 13800: a function destructuring an imported tuple constant holding a tag reads its value" {
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        try harness.runAppPathLoweredInspection(
            "test/postcheck/issue_13800_imported_destructure/app.roc",
            .{ .specialization_strategy = strategy },
            expectAppRuns,
        );
    }
}
