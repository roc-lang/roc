//! Regression test for https://github.com/roc-lang/roc/issues/15309.
//!
//! Reading the length a string had before an addition, after the addition in
//! source order, must not keep the string's bytes shared across the addition.
//! The fixture's loop therefore extends its string in place, and `n` rounds
//! allocate a number of times that grows less than linearly in `n`. The test
//! runs the lowered program in the LIR interpreter under several lowering
//! policies and compares the allocation counts at two sizes.
const std = @import("std");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const fixture = "test/postcheck/issue_15309_str_length_after_concat/app.roc";

const small_n: u64 = 100;
const large_n: u64 = 400;

const Run = struct {
    result: u64,
    allocations: u32,
};

fn probe(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const small = runProbe(lowered, small_n) catch |err| {
        std.log.err("issue 15309 probe failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
    const large = runProbe(lowered, large_n) catch |err| {
        std.log.err("issue 15309 probe failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
    std.testing.expectEqual(small_n * small_n + small_n, small.result) catch return error.TestUnexpectedResult;
    std.testing.expectEqual(large_n * large_n + large_n, large.result) catch return error.TestUnexpectedResult;
    // Extending in place grows the string geometrically, so four times the
    // rounds add only a few allocations. Copying the string on every round
    // makes the count proportional to the number of rounds.
    if (large.allocations >= 2 * small.allocations) {
        std.log.err(
            "issue 15309: {d} rounds allocated {d} times, {d} rounds allocated {d} times",
            .{ small_n, small.allocations, large_n, large.allocations },
        );
        return error.TestUnexpectedResult;
    }
}

fn runProbe(lowered: *const lir.CheckedPipeline.LoweredProgram, n: u64) (eval.LirInterpreter.Error || eval.RuntimeHostEnv.LeakError)!Run {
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
    var result: u64 = undefined;
    _ = try interpreter.eval(.{
        .proc_id = root_id,
        .arg_layouts = &.{arg_layout},
        .ret_layout = root.ret_layout,
        .arg_ptr = @ptrCast(&arg),
        .ret_ptr = @ptrCast(&result),
    });
    const allocations = host.allocationCallCount();
    try host.checkForLeaks();
    return .{ .result = result, .allocations = allocations };
}

test "issue 15309: Boxy under the dev inlining policy extends a string in place when its old length is read after the addition" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .boxy,
        .inline_mode = lir.CheckedPipeline.dev_inline_mode,
        .spec_constr_clone_inlining = lir.CheckedPipeline.dev_spec_constr_clone_inlining,
    }, probe);
}

test "issue 15309: Boxy under the optimized inlining policy extends a string in place when its old length is read after the addition" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .boxy,
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
    }, probe);
}

test "issue 15309: specialized lowering under the optimized inlining policy extends a string in place when its old length is read after the addition" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .lss,
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
    }, probe);
}

test "issue 15309: specialized lowering without inlining extends a string in place when its old length is read after the addition" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .lss,
        .inline_mode = .none,
    }, probe);
}
