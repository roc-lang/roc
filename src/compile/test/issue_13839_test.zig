//! Regression test for https://github.com/roc-lang/roc/issues/13839.
//!
//! Iterating a right-nested chain of `k` concatenated iterators must cost
//! amortized constant work per item, as a chain that drops each finished
//! side does, so summing `k` eight-item pieces is linear in `k`. The test
//! runs the program under specialized lowering (the `--opt=speed` default)
//! in the LIR interpreter, with and without inlining, and compares the
//! allocation counts at two sizes: four times the pieces may allocate at
//! most about four times as often.
const std = @import("std");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const fixture = "test/postcheck/issue_13839_right_nested_concat_chain/app.roc";

const small_k: u64 = 16;
const large_k: u64 = 64;

const Run = struct {
    sum: u64,
    allocations: u32,
};

fn expectedSum(k: u64) u64 {
    // Each piece is `0..<8`, which sums to 28.
    return 28 * k;
}

fn probe(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const small = runProbe(lowered, small_k) catch |err| {
        std.log.err("issue 13839 probe failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
    const large = runProbe(lowered, large_k) catch |err| {
        std.log.err("issue 13839 probe failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
    std.testing.expectEqual(expectedSum(small_k), small.sum) catch return error.TestUnexpectedResult;
    std.testing.expectEqual(expectedSum(large_k), large.sum) catch return error.TestUnexpectedResult;
    // Linear work makes four times the pieces allocate about four times as
    // often; this allows twice that. Work proportional to the chain depth per
    // item makes the count grow with the square of `k`, sixteen times.
    if (large.allocations > 8 * small.allocations) {
        std.log.err(
            "issue 13839: {d} pieces allocated {d} times, {d} pieces allocated {d} times",
            .{ small_k, small.allocations, large_k, large.allocations },
        );
        return error.TestUnexpectedResult;
    }
}

fn runProbe(lowered: *const lir.CheckedPipeline.LoweredProgram, k: u64) (eval.LirInterpreter.Error || eval.RuntimeHostEnv.LeakError)!Run {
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
    var arg = k;
    var sum: u64 = undefined;
    _ = try interpreter.eval(.{
        .proc_id = root_id,
        .arg_layouts = &.{arg_layout},
        .ret_layout = root.ret_layout,
        .arg_ptr = @ptrCast(&arg),
        .ret_ptr = @ptrCast(&sum),
    });
    const allocations = host.allocationCallCount();
    try host.checkForLeaks();
    return .{ .sum = sum, .allocations = allocations };
}

test "issue 13839: specialized lowering under the optimized inlining policy iterates a right-nested concat chain in linear work" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .lss,
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
    }, probe);
}

test "issue 13839: specialized lowering without inlining iterates a right-nested concat chain in linear work" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .lss,
        .inline_mode = .none,
    }, probe);
}
