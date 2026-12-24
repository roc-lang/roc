//! Regression test for https://github.com/roc-lang/roc/issues/14373.
//!
//! A closure can call a block-local type's method through an alias of that
//! type when the method's definition is an expression that produces a function
//! rather than a lambda. The program checks without errors, lowers under both
//! specialization strategies, and the call returns `Counter(2.0)`.
const std = @import("std");
const base = @import("base");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error ||
    eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual };

/// `main!` exits nonzero when `offset` returns the wrong value.
const source =
    \\offset = |m| {
    \\    Counter := [Counter(U64)].{
    \\        wrap = { f: |n| Counter(n) }.f
    \\    }
    \\    Alias : Counter
    \\    add = |x| Alias.wrap(x)
    \\    add(m)
    \\}
    \\
    \\main! = |_args| {
    \\    if Str.inspect(offset(2)) == "Counter(2.0)" { Ok({}) } else { Err(Exit(1)) }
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
        std.log.err("issue 14373 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

fn expectOffsetReturnsCounter(strategy: base.SpecializationStrategy) harness.LowerToLirHarnessError!void {
    try harness.runLoweredInspection(source, .{ .specialization_strategy = strategy }, expectAppRuns);
}

test "issue 14373: a closure calls an aliased local type's expression-valued method, specialized" {
    try expectOffsetReturnsCounter(.lss);
}

test "issue 14373: a closure calls an aliased local type's expression-valued method, boxy" {
    try expectOffsetReturnsCounter(.boxy);
}
