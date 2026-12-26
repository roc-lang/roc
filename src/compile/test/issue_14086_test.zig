//! Regression test for https://github.com/roc-lang/roc/issues/14086.
//!
//! `Dict.clear` must not allocate when the dictionary has its own entry list
//! but shares its bucket table with another live dictionary. Overwriting a key
//! of a shared dictionary, or mapping its values, produces such a dictionary.
//! The test runs the fixture's `probe` in the LIR interpreter with and without
//! the clear, and requires the clear to add no allocations.
const std = @import("std");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const fixture = "test/postcheck/issue_14086_clear_shared_buckets/app.roc";

const forms = [_][]const u8{ "Dict.insert over an existing key", "Dict.map" };

/// The host's `{ clear : U64, form : U64, key : U64 }` argument.
const Input = extern struct {
    clear: u64,
    form: u64,
    key: u64,
};

fn probe(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    var failed = false;
    for (forms, 0..) |name, form| {
        var allocations: [2]u32 = undefined;
        for (&allocations, 0..) |*allocation_count, clear| {
            allocation_count.* = runProbe(lowered, .{ .clear = clear, .form = form, .key = 7 }) catch |err| {
                std.log.err("issue 14086 {s} probe failed: {s}", .{ name, @errorName(err) });
                return error.TestUnexpectedResult;
            };
        }
        if (allocations[1] > allocations[0]) {
            std.log.err(
                "issue 14086 Dict.clear after {s}: {d} allocations with the clear, {d} without it",
                .{ name, allocations[1], allocations[0] },
            );
            failed = true;
        }
    }
    if (failed) return error.TestUnexpectedResult;
}

fn runProbe(
    lowered: *const lir.CheckedPipeline.LoweredProgram,
    probe_input: Input,
) (eval.LirInterpreter.Error || eval.RuntimeHostEnv.LeakError || error{TestExpectedEqual})!u32 {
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
    var input = probe_input;
    var final_len: u64 = undefined;
    _ = try interpreter.eval(.{
        .proc_id = root_id,
        .arg_layouts = &.{arg_layout},
        .ret_layout = root.ret_layout,
        .arg_ptr = @ptrCast(&input),
        .ret_ptr = @ptrCast(&final_len),
    });
    const allocations = host.allocationCallCount();
    try std.testing.expectEqual(1 - probe_input.clear, final_len);
    try host.checkForLeaks();
    return allocations;
}

test "issue 14086: Boxy under the dev inlining policy clears a Dict with a shared bucket table without allocating" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .boxy,
        .inline_mode = lir.CheckedPipeline.dev_inline_mode,
        .spec_constr_clone_inlining = lir.CheckedPipeline.dev_spec_constr_clone_inlining,
    }, probe);
}

test "issue 14086: specialized lowering under the optimized inlining policy clears a Dict with a shared bucket table without allocating" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .lss,
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
    }, probe);
}
