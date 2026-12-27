//! Regression test for https://github.com/roc-lang/roc/issues/14334.
//!
//! A function returns its argument next to a lambda that calls a method on
//! that argument. A program that uses the function with a generic type at two
//! element types, and never calls the lambda, lowers under specialization and
//! each value's method gives its own element's result.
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
        std.log.err("issue 14334 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

test "issue 14334: a stored lambda that is never called lowers when it uses a generic type's method at two element types" {
    try harness.runLoweredInspection(
        \\Pack(a) := { item : a }.{
        \\    describe : Pack(a) -> Str where [a.describe : a -> Str]
        \\    describe = |p| p.item.describe()
        \\}
        \\
        \\A := { v : Str }.{
        \\    describe = |a| a.v
        \\}
        \\
        \\B := { n : I64 }.{
        \\    describe = |b| b.n.to_str()
        \\}
        \\
        \\view = |x| { item: x, describe: |pre| pre.concat(x.describe()) }
        \\
        \\main! = |_args| {
        \\    a = view(Pack.{ item: A.{ v: "a" } }).item.describe()
        \\    b = view(Pack.{ item: B.{ n: 1 } }).item.describe()
        \\    if Str.concat(a, b) == "a1" { Ok({}) } else { Err(Exit(1)) }
        \\}
    , .{ .specialization_strategy = .lss }, expectAppRuns);
}
