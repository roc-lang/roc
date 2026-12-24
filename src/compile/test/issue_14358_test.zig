//! Regression test for https://github.com/roc-lang/roc/issues/14358.
//!
//! The offset of a nominal record's named field depends on the size of a type
//! parameter that only an unnamed padding field has. A generic function made
//! by evaluating an expression reads that field at the offset the caller's
//! instance gives it, exactly as a plain lambda does. The test runs the
//! lowered program in the LIR interpreter under each specialization strategy.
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
        std.log.err("issue 14358 app failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

/// `sum` reads `w`, which `make` sets to 2, at two sizes of the padding.
/// The exit code is 0 when both reads are right, 11 when both read `x`, and 99
/// for any other result.
const app_body =
    \\Pad(p) := { x : U8, _ : p, w : U16 }.{
    \\    make : U8, U16 -> Pad(p)
    \\    make = |x, w| { x, w }
    \\
    \\    sum : Pad(p) -> U16
    \\    sum = { f: |s| s.w }.f
    \\}
    \\
    \\main! = |_args| {
    \\    a : Pad(U8)
    \\    a = Pad.make(1, 2)
    \\    b : Pad(U64)
    \\    b = Pad.make(1, 2)
    \\    match (a.sum(), b.sum()) {
    \\        (2, 2) => Ok({})
    \\        (1, 1) => Err(Exit(11))
    \\        _ => Err(Exit(99))
    \\    }
    \\}
;

test "issue 14358: Boxy reads a field after type parameter padding in a function made by an expression" {
    try harness.runLoweredInspection(app_body, .{ .specialization_strategy = .boxy }, expectAppRuns);
}

test "issue 14358: specialized lowering reads a field after type parameter padding in a function made by an expression" {
    try harness.runLoweredInspection(app_body, .{ .specialization_strategy = .lss }, expectAppRuns);
}
