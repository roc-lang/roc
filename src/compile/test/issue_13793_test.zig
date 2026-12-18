//! Regression test for https://github.com/roc-lang/roc/issues/13793.
//!
//! A record bound by `match list.last()` and read after `list.drop_last(1)`
//! must not keep the list shared across `drop_last`: the element owns its
//! own reference instead, so `drop_last` shrinks the list in place. The
//! first fixture's `append_to_last_group` drops the last record and appends
//! a rebuilt one whose list has one more element; the second pushes a record
//! onto a deep stack, pops it, and reads a field of the popped record. In
//! both, a loop of `n` calls allocates a number of times that grows less
//! than linearly in `n`. The test runs the lowered programs in the LIR
//! interpreter under each lowering policy the CLI uses and compares the
//! allocation counts at two sizes.
const std = @import("std");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const groups_fixture = "test/postcheck/issue_13793_last_record_after_drop_last/app.roc";
const stack_fixture = "test/postcheck/issue_13793_stack_top_read_after_drop_last/app.roc";

const small_n: u64 = 100;
const large_n: u64 = 400;

const Run = struct {
    result: u64,
    allocations: u32,
};

/// The last group holds one child per call.
fn groupsResult(n: u64) u64 {
    return n;
}

/// Each round adds the round number to the total.
fn stackResult(n: u64) u64 {
    return n * (n - 1) / 2;
}

fn Probe(comptime expected: fn (u64) u64) type {
    return struct {
        fn probe(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
            const small = runProbe(lowered, small_n) catch |err| {
                std.log.err("issue 13793 probe failed: {s}", .{@errorName(err)});
                return error.TestUnexpectedResult;
            };
            const large = runProbe(lowered, large_n) catch |err| {
                std.log.err("issue 13793 probe failed: {s}", .{@errorName(err)});
                return error.TestUnexpectedResult;
            };
            std.testing.expectEqual(expected(small_n), small.result) catch return error.TestUnexpectedResult;
            std.testing.expectEqual(expected(large_n), large.result) catch return error.TestUnexpectedResult;
            // Updating in place grows the lists geometrically, so four times
            // the calls add only a few allocations. Copying a list on every
            // call makes the count proportional to the number of calls.
            if (large.allocations >= 2 * small.allocations) {
                std.log.err(
                    "issue 13793: {d} calls allocated {d} times, {d} calls allocated {d} times",
                    .{ small_n, small.allocations, large_n, large.allocations },
                );
                return error.TestUnexpectedResult;
            }
        }
    };
}

const groups_probe = Probe(groupsResult).probe;
const stack_probe = Probe(stackResult).probe;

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

test "issue 13793: specialized lowering under the optimized inlining policy appends in place after drop_last" {
    try harness.runAppPathLoweredInspection(groups_fixture, .{
        .specialization_strategy = .lss,
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
    }, groups_probe);
}

test "issue 13793: specialized lowering under the dev inlining policy appends in place after drop_last" {
    try harness.runAppPathLoweredInspection(groups_fixture, .{
        .specialization_strategy = .lss,
        .inline_mode = lir.CheckedPipeline.dev_inline_mode,
        .spec_constr_clone_inlining = lir.CheckedPipeline.dev_spec_constr_clone_inlining,
    }, groups_probe);
}

test "issue 13793: Boxy under the optimized inlining policy appends in place after drop_last" {
    try harness.runAppPathLoweredInspection(groups_fixture, .{
        .specialization_strategy = .boxy,
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
    }, groups_probe);
}

test "issue 13793: Boxy under the dev inlining policy appends in place after drop_last" {
    try harness.runAppPathLoweredInspection(groups_fixture, .{
        .specialization_strategy = .boxy,
        .inline_mode = lir.CheckedPipeline.dev_inline_mode,
        .spec_constr_clone_inlining = lir.CheckedPipeline.dev_spec_constr_clone_inlining,
    }, groups_probe);
}

test "issue 13793: specialized lowering under the optimized inlining policy pops in place before reading the popped record" {
    try harness.runAppPathLoweredInspection(stack_fixture, .{
        .specialization_strategy = .lss,
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
    }, stack_probe);
}

test "issue 13793: specialized lowering under the dev inlining policy pops in place before reading the popped record" {
    try harness.runAppPathLoweredInspection(stack_fixture, .{
        .specialization_strategy = .lss,
        .inline_mode = lir.CheckedPipeline.dev_inline_mode,
        .spec_constr_clone_inlining = lir.CheckedPipeline.dev_spec_constr_clone_inlining,
    }, stack_probe);
}

test "issue 13793: Boxy under the optimized inlining policy pops in place before reading the popped record" {
    try harness.runAppPathLoweredInspection(stack_fixture, .{
        .specialization_strategy = .boxy,
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
    }, stack_probe);
}

test "issue 13793: Boxy under the dev inlining policy pops in place before reading the popped record" {
    try harness.runAppPathLoweredInspection(stack_fixture, .{
        .specialization_strategy = .boxy,
        .inline_mode = lir.CheckedPipeline.dev_inline_mode,
        .spec_constr_clone_inlining = lir.CheckedPipeline.dev_spec_constr_clone_inlining,
    }, stack_probe);
}
