//! Regression test for https://github.com/roc-lang/roc/issues/13793.
//!
//! A record bound by `match list.last()` and read after `list.drop_last(1)`
//! must not keep the list or the record's own list shared: the fixture's
//! `append_to_last_group` drops the last record and appends a rebuilt one
//! whose list has one more element, so both appends happen in place and a
//! loop of `n` calls allocates a number of times that grows less than
//! linearly in `n`. The test runs the lowered program in the LIR interpreter
//! under each lowering policy the CLI uses and compares the allocation counts
//! at two sizes.
const std = @import("std");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const fixture = "test/postcheck/issue_13793_last_record_after_drop_last/app.roc";

const small_n: u64 = 100;
const large_n: u64 = 400;

const Run = struct {
    len: u64,
    allocations: u32,
};

fn probe(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const small = runProbe(lowered, small_n) catch |err| {
        std.log.err("issue 13793 probe failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
    const large = runProbe(lowered, large_n) catch |err| {
        std.log.err("issue 13793 probe failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
    std.testing.expectEqual(small_n, small.len) catch return error.TestUnexpectedResult;
    std.testing.expectEqual(large_n, large.len) catch return error.TestUnexpectedResult;
    // Appending in place grows the lists geometrically, so four times the
    // calls add only a few allocations. Copying a list on every call makes
    // the count proportional to the number of calls.
    if (large.allocations >= 2 * small.allocations) {
        std.log.err(
            "issue 13793: {d} calls allocated {d} times, {d} calls allocated {d} times",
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
    var len: u64 = undefined;
    _ = try interpreter.eval(.{
        .proc_id = root_id,
        .arg_layouts = &.{arg_layout},
        .ret_layout = root.ret_layout,
        .arg_ptr = @ptrCast(&arg),
        .ret_ptr = @ptrCast(&len),
    });
    const allocations = host.allocationCallCount();
    try host.checkForLeaks();
    return .{ .len = len, .allocations = allocations };
}

test "issue 13793: specialized lowering under the optimized inlining policy appends in place after drop_last" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .lss,
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
    }, probe);
}

test "issue 13793: specialized lowering under the dev inlining policy appends in place after drop_last" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .lss,
        .inline_mode = lir.CheckedPipeline.dev_inline_mode,
        .spec_constr_clone_inlining = lir.CheckedPipeline.dev_spec_constr_clone_inlining,
    }, probe);
}

test "issue 13793: Boxy under the optimized inlining policy appends in place after drop_last" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .boxy,
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
    }, probe);
}

test "issue 13793: Boxy under the dev inlining policy appends in place after drop_last" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .boxy,
        .inline_mode = lir.CheckedPipeline.dev_inline_mode,
        .spec_constr_clone_inlining = lir.CheckedPipeline.dev_spec_constr_clone_inlining,
    }, probe);
}
