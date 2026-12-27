//! Regression test for https://github.com/roc-lang/roc/issues/14072.
//!
//! A polymorphic closure that captures a uniquely owned collection and is
//! called once hands that collection to its body, so an update there happens
//! in place exactly as it does outside a closure. The fixture's `probe` adds
//! one item to a list or set with spare capacity, either directly or inside
//! such a closure. The test runs the lowered program in the LIR interpreter
//! under each lowering policy the CLI uses and compares how many
//! collection-sized blocks the two forms allocate; the closure's own small
//! allocations are not counted.
const std = @import("std");
const builtins = @import("builtins");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const RocOps = builtins.host_abi.RocOps;

const fixture = "test/postcheck/issue_14072_captured_collection_uniqueness/app.roc";

const count: u64 = 1000;

/// Every array backing a collection of `count` items is at least this large,
/// and no closure in the fixture is.
const collection_bytes: usize = 4 * count;

const Form = enum(u64) { list_direct, list_captured, set_direct, set_captured };

const Comparison = struct { name: []const u8, direct: Form, captured: Form };

const comparisons = [_]Comparison{
    .{ .name = "List.append", .direct = .list_direct, .captured = .list_captured },
    .{ .name = "Set.insert", .direct = .set_direct, .captured = .set_captured },
};

/// The host's `{ count : U64, form : U64 }` argument.
const Input = extern struct {
    count: u64,
    form: u64,
};

fn probe(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    var failed = false;
    for (comparisons) |comparison| {
        const direct = try collectionAllocations(lowered, comparison.direct);
        const captured = try collectionAllocations(lowered, comparison.captured);
        // Building the collection allocates its arrays in both forms.
        try std.testing.expect(direct > 0);
        if (captured != direct) {
            std.log.err(
                "issue 14072 {s}: {d} collection-sized allocations when called directly, {d} inside a closure capturing the collection",
                .{ comparison.name, direct, captured },
            );
            failed = true;
        }
    }
    if (failed) return error.TestUnexpectedResult;
}

fn collectionAllocations(lowered: *const lir.CheckedPipeline.LoweredProgram, form: Form) harness.LowerToLirHarnessError!usize {
    return runProbe(lowered, form) catch |err| {
        std.log.err("issue 14072 {s} probe failed: {s}", .{ @tagName(form), @errorName(err) });
        return error.TestUnexpectedResult;
    };
}

fn runProbe(lowered: *const lir.CheckedPipeline.LoweredProgram, form: Form) (eval.LirInterpreter.Error || eval.RuntimeHostEnv.LeakError || error{TestExpectedEqual})!usize {
    var host = eval.RuntimeHostEnv.init(std.testing.allocator);
    defer host.deinit();
    CollectionCounter.install(host.get_ops());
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
    var input = Input{ .count = count, .form = @backingInt(form) };
    var len: u64 = undefined;
    _ = try interpreter.eval(.{
        .proc_id = root_id,
        .arg_layouts = &.{arg_layout},
        .ret_layout = root.ret_layout,
        .arg_ptr = @ptrCast(&input),
        .ret_ptr = @ptrCast(&len),
    });
    try std.testing.expectEqual(count + 1, len);
    const allocations = CollectionCounter.active.allocations;
    try host.checkForLeaks();
    return allocations;
}

/// Counts the collection-sized blocks a Roc host hands out, forwarding every
/// request to the host's own callbacks.
const CollectionCounter = struct {
    allocations: usize = 0,
    host_alloc: *const fn (*RocOps, usize, usize) callconv(.c) *anyopaque,
    host_realloc: *const fn (*RocOps, *anyopaque, usize, usize) callconv(.c) *anyopaque,

    threadlocal var active: CollectionCounter = undefined;

    fn install(ops: *RocOps) void {
        active = .{ .host_alloc = ops.roc_alloc, .host_realloc = ops.roc_realloc };
        ops.roc_alloc = alloc;
        ops.roc_realloc = realloc;
    }

    fn alloc(ops: *RocOps, length: usize, alignment: usize) callconv(.c) *anyopaque {
        if (length >= collection_bytes) active.allocations += 1;
        return active.host_alloc(ops, length, alignment);
    }

    fn realloc(ops: *RocOps, ptr: *anyopaque, new_length: usize, alignment: usize) callconv(.c) *anyopaque {
        if (new_length >= collection_bytes) active.allocations += 1;
        return active.host_realloc(ops, ptr, new_length, alignment);
    }
};

test "issue 14072: Boxy under the dev inlining policy updates a uniquely owned captured collection in place" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .boxy,
        .inline_mode = lir.CheckedPipeline.dev_inline_mode,
        .spec_constr_clone_inlining = lir.CheckedPipeline.dev_spec_constr_clone_inlining,
    }, probe);
}

test "issue 14072: Boxy under the optimized inlining policy updates a uniquely owned captured collection in place" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .boxy,
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
        .optimized_lir = true,
    }, probe);
}

test "issue 14072: specialized lowering updates a uniquely owned captured collection in place" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .lss,
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
        .optimized_lir = true,
    }, probe);
}
