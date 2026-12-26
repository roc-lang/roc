//! Regression test for https://github.com/roc-lang/roc/issues/14081.
//!
//! Filtering an empty `Set` or `Dict` must not allocate a bucket table, even
//! when the collection once reserved room and a filter then removed everything.
//! The fixture's `probe` filters one such collection `count` times while it
//! stays in use. The test runs the lowered program in the LIR interpreter and
//! requires each filter to allocate no more for a collection that once held
//! room than for one that started empty.
const std = @import("std");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const fixture = "test/postcheck/issue_14081_filter_empty_shrunk_set/app.roc";

const forms = [_][]const u8{
    "Set.intersection",
    "Set.difference",
    "Set.keep_if",
    "Set.drop_if",
    "Dict.keep_if",
    "Dict.drop_if",
};

const filter_count: u64 = 8;
/// Reserving this much room takes a 256-bucket table.
const reserved_capacity: u64 = 103;

/// The host's `{ capacity : U64, count : U64, form : U64 }` argument.
const Input = extern struct {
    capacity: u64,
    count: u64,
    form: u64,
};

fn probe(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    var failed = false;
    for (forms, 0..) |name, form| {
        const started_empty = try filterAllocations(lowered, name, form, 0);
        const once_reserved = try filterAllocations(lowered, name, form, reserved_capacity);
        if (once_reserved > started_empty) {
            std.log.err(
                "issue 14081 {s}: {d} filters of an empty collection allocated {d} times after it had reserved room, {d} times when it started empty",
                .{ name, filter_count, once_reserved, started_empty },
            );
            failed = true;
        }
    }
    if (failed) return error.TestUnexpectedResult;
}

/// How many allocations the filters make, without those that build the
/// collection they filter.
fn filterAllocations(
    lowered: *const lir.CheckedPipeline.LoweredProgram,
    name: []const u8,
    form: usize,
    capacity: u64,
) harness.LowerToLirHarnessError!u32 {
    var allocations: [2]u32 = undefined;
    for (&allocations, [_]u64{ 0, filter_count }) |*allocation_count, count| {
        allocation_count.* = runProbe(lowered, .{ .capacity = capacity, .count = count, .form = form }) catch |err| {
            std.log.err("issue 14081 {s} probe failed: {s}", .{ name, @errorName(err) });
            return error.TestUnexpectedResult;
        };
    }
    return allocations[1] -| allocations[0];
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
    var total_len: u64 = undefined;
    _ = try interpreter.eval(.{
        .proc_id = root_id,
        .arg_layouts = &.{arg_layout},
        .ret_layout = root.ret_layout,
        .arg_ptr = @ptrCast(&input),
        .ret_ptr = @ptrCast(&total_len),
    });
    const allocations = host.allocationCallCount();
    try std.testing.expectEqual(@as(u64, 0), total_len);
    try host.checkForLeaks();
    return allocations;
}

test "issue 14081: Boxy under the dev inlining policy filters an emptied Set or Dict without allocating buckets" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .boxy,
        .inline_mode = lir.CheckedPipeline.dev_inline_mode,
        .spec_constr_clone_inlining = lir.CheckedPipeline.dev_spec_constr_clone_inlining,
    }, probe);
}

test "issue 14081: specialized lowering under the optimized inlining policy filters an emptied Set or Dict without allocating buckets" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .lss,
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
    }, probe);
}
