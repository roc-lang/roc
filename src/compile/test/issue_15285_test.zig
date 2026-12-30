//! Regression tests for https://github.com/roc-lang/roc/issues/15285.
//!
//! A function that returns its argument inside a tag can be called where the
//! tag's payload allows more tags than the argument's type has. Under the
//! settings `--opt=dev --specialize=yes` uses, such a program must lower to
//! LIR and give the right value.
const std = @import("std");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error ||
    eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual };

/// The post-check settings `roc build --opt=dev --specialize=yes` uses.
const dev_options: harness.LirLoweringOptions = .{
    .specialization_strategy = .lss,
    .inline_mode = lir.CheckedPipeline.dev_inline_mode,
    .spec_constr_clone_inlining = lir.CheckedPipeline.dev_spec_constr_clone_inlining,
    .consume_dead_boxes = true,
    .dev_lir = true,
};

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

/// The app exits with 0 only when `wide` returns `One(Blue)`.
fn expectAppRunsSuccessfully(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    runApp(lowered) catch |err| {
        std.log.err("issue 15285 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

test "issue 15285: a matched argument returned inside a tag takes a wider payload row" {
    try harness.runLoweredInspection(
        \\wrap = |c| match c {
        \\    Red => One(c)
        \\    Blue => One(c)
        \\}
        \\
        \\wide : [Red, Blue] -> [One([Red, Blue, Green])]
        \\wide = |c| wrap(c)
        \\
        \\main! = |args| {
        \\    match wide(if args.len() > 5 { Red } else { Blue }) {
        \\        One(Blue) => Ok({})
        \\        One(Red) => Err(Exit(1))
        \\        One(Green) => Err(Exit(2))
        \\    }
        \\}
    , dev_options, expectAppRunsSuccessfully);
}

test "issue 15285: an argument with an annotated use returned inside a tag takes a wider payload row" {
    try harness.runLoweredInspection(
        \\same : [Red, Blue], [Red, Blue] -> U64
        \\same = |a, b| if a == b { 1 } else { 0 }
        \\
        \\wrap = |c| if same(c, c) == 1 { One(c) } else { Two }
        \\
        \\wide : [Red, Blue] -> [One([Red, Blue, Green]), Two]
        \\wide = |c| wrap(c)
        \\
        \\main! = |args| {
        \\    match wide(if args.len() > 5 { Red } else { Blue }) {
        \\        One(Blue) => Ok({})
        \\        One(Red) => Err(Exit(1))
        \\        One(Green) => Err(Exit(2))
        \\        Two => Err(Exit(3))
        \\    }
        \\}
    , dev_options, expectAppRunsSuccessfully);
}
