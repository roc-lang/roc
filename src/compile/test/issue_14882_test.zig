//! Regression test for https://github.com/roc-lang/roc/issues/14882.
//!
//! An unannotated recursive method may call a method on the result of another
//! method whose own result type comes from a method call. The fixture's
//! `probe(n)` adds 7 for each of `n` recursive steps, so `probe(2)` is 14. The
//! test runs the lowered program in the LIR interpreter under both
//! specialization strategies.
const std = @import("std");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const fixture = "test/postcheck/issue_14882_recursive_chained_dispatch/app.roc";

fn probe(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const sum = runProbe(lowered, 2) catch |err| {
        std.log.err("issue 14882 probe failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
    std.testing.expectEqual(@as(u64, 14), sum) catch return error.TestUnexpectedResult;
}

fn runProbe(lowered: *const lir.CheckedPipeline.LoweredProgram, n: u64) (eval.LirInterpreter.Error || eval.RuntimeHostEnv.LeakError)!u64 {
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
    const arg_layout = program.store.getLocal(lir.LirStore.GuardedList.at(args, 0)).layout_idx;
    var arg = n;
    var sum: u64 = undefined;
    _ = interpreter.eval(.{
        .proc_id = root_id,
        .arg_layouts = &.{arg_layout},
        .ret_layout = root.ret_layout,
        .arg_ptr = @ptrCast(&arg),
        .ret_ptr = @ptrCast(&sum),
    }) catch |err| {
        switch (err) {
            error.Crash => std.log.err("issue 14882 probe crashed: {s}", .{interpreter.getCrashMessage()}),
            else => {},
        }
        return err;
    };
    try host.checkForLeaks();
    return sum;
}

test "issue 14882: Boxy runs a recursive method that calls a method on another method's result" {
    try harness.runAppPathLoweredInspection(fixture, .{ .specialization_strategy = .boxy }, probe);
}

test "issue 14882: specialized lowering runs a recursive method that calls a method on another method's result" {
    try harness.runAppPathLoweredInspection(fixture, .{ .specialization_strategy = .lss }, probe);
}
