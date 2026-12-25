//! Regression test for https://github.com/roc-lang/roc/issues/14379.
//!
//! `==` on tags nested around a nominal value calls the nominal's custom
//! `is_eq`, including when that method's signature is the only thing that
//! fixes the nominal's type parameter. The program lowers, and the comparison
//! returns the custom method's result.
const std = @import("std");
const base = @import("base");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

/// `is_eq` accepts any two values, so the comparison is `True` although the
/// backing values differ. Exits 0 only when it is.
const source =
    \\W(a) := [V(U64)].{
    \\    is_eq : W(List(U8)), W(List(U8)) -> Bool
    \\    is_eq = |_, _| True
    \\}
    \\
    \\same = |a, b| a == b
    \\
    \\main! = |_args| {
    \\    if same(R(Ok(W.V(1))), R(Ok(W.V(2)))) { Ok({}) } else { Err(Exit(1)) }
    \\}
;

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error ||
    eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual };

/// Run the lowered app's `main!`, which exits nonzero when `==` does not
/// return the custom `is_eq`'s result.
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
        std.log.err("issue 14379 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

test "issue 14379: == uses a custom is_eq that alone fixes a type parameter, specialized" {
    try harness.runLoweredInspection(source, .{ .specialization_strategy = .lss }, expectAppRuns);
}

test "issue 14379: == uses a custom is_eq that alone fixes a type parameter, boxy" {
    try harness.runLoweredInspection(source, .{ .specialization_strategy = .boxy }, expectAppRuns);
}
