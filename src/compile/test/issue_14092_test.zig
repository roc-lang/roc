//! Regression test for https://github.com/roc-lang/roc/issues/14092.
//!
//! A loop variable holding a refcounted nominal record is assigned to itself
//! through both branches of an `if` in the loop body. Boxy lowering under the
//! dev policy (`--opt=dev --specialize=no`) must keep the record alive across
//! each assignment: a Debug compiler's ARC certifier accepts the emitted
//! reference counting, and the program runs to completion without leaking.
const std = @import("std");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error ||
    eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual };

const source =
    \\T(a0, a1) := { r0 : a0, r1 : a1, r3 ?: U64 }
    \\
    \\f : () -> F32
    \\f = || {
    \\    var $n = 2.U64
    \\    var $acc = if False (T.{ r0: 0.U64, r1: Dict.empty() }) else (T.{ r0: 0.U64, r1: Dict.empty() })
    \\    while U64.is_gt($n, 0.U64) {
    \\        $n = U64.minus_wrap($n, 1.U64)
    \\        $acc = if False $acc else $acc
    \\    }
    \\    0.0.F32
    \\}
    \\
    \\main! = |_| {
    \\    _ = f()
    \\    Ok({})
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

fn expectAppRunsSuccessfully(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    runApp(lowered) catch |err| {
        std.log.err("issue 14092 run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

test "issue 14092: Boxy keeps a loop variable alive when a branch assigns it to itself" {
    try harness.runLoweredInspection(source, .{
        .specialization_strategy = .boxy,
        .inline_mode = lir.CheckedPipeline.dev_inline_mode,
        .spec_constr_clone_inlining = lir.CheckedPipeline.dev_spec_constr_clone_inlining,
    }, expectAppRunsSuccessfully);
}
