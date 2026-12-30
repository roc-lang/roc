//! Regression test for https://github.com/roc-lang/roc/issues/15161.
//!
//! The fixture's `push` takes a record holding a list inside two nested tag
//! unions, beside another list, and appends to the inner list. Its caller never
//! uses the record again, so the append must happen in place. Copying the list
//! on every call makes the bytes allocated grow with the square of the number
//! of calls. The test runs the lowered program in the LIR interpreter under the
//! post-check settings of each build mode and compares the bytes allocated at
//! two sizes.
const std = @import("std");
const builtins = @import("builtins");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const RocOps = builtins.host_abi.RocOps;

const fixture = "test/postcheck/issue_15161_append_in_nested_tag_unions/app.roc";

const small_n: u64 = 100;
const large_n: u64 = 400;

const Run = struct {
    len: u64,
    allocated_bytes: u64,
};

/// Host operations that total the bytes the program requests, then forward
/// each request to `host`.
const CountingOps = struct {
    ops: RocOps,
    host: *RocOps,
    allocated_bytes: u64 = 0,

    fn init(host: *RocOps) CountingOps {
        var ops = host.*;
        ops.roc_alloc = alloc;
        ops.roc_realloc = realloc;
        return .{ .ops = ops, .host = host };
    }

    fn alloc(ops: *RocOps, length: usize, alignment: usize) callconv(.c) *anyopaque {
        const self: *CountingOps = @alignCast(@fieldParentPtr("ops", ops));
        self.allocated_bytes += length;
        return self.host.roc_alloc(self.host, length, alignment);
    }

    fn realloc(ops: *RocOps, ptr: *anyopaque, new_length: usize, alignment: usize) callconv(.c) *anyopaque {
        const self: *CountingOps = @alignCast(@fieldParentPtr("ops", ops));
        self.allocated_bytes += new_length;
        return self.host.roc_realloc(self.host, ptr, new_length, alignment);
    }
};

fn probe(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const small = runProbe(lowered, small_n) catch |err| {
        std.log.err("issue 15161 probe failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
    const large = runProbe(lowered, large_n) catch |err| {
        std.log.err("issue 15161 probe failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
    std.testing.expectEqual(small_n, small.len) catch return error.TestUnexpectedResult;
    std.testing.expectEqual(large_n, large.len) catch return error.TestUnexpectedResult;
    // Four times the calls need about four times the bytes when the list grows
    // geometrically, and about sixteen times when every call copies it. Eight
    // leaves room for where the list's growth steps fall.
    if (large.allocated_bytes >= 8 * small.allocated_bytes) {
        std.log.err(
            "issue 15161: {d} calls allocated {d} bytes, {d} calls allocated {d} bytes",
            .{ small_n, small.allocated_bytes, large_n, large.allocated_bytes },
        );
        return error.TestUnexpectedResult;
    }
}

fn runProbe(lowered: *const lir.CheckedPipeline.LoweredProgram, n: u64) (eval.LirInterpreter.Error || eval.RuntimeHostEnv.LeakError)!Run {
    var host = eval.RuntimeHostEnv.init(std.testing.allocator);
    defer host.deinit();
    var counting = CountingOps.init(host.get_ops());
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
        &counting.ops,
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
    var count = n;
    var len: u64 = undefined;
    _ = try interpreter.eval(.{
        .proc_id = root_id,
        .arg_layouts = &.{arg_layout},
        .ret_layout = root.ret_layout,
        .arg_ptr = @ptrCast(&count),
        .ret_ptr = @ptrCast(&len),
    });
    try host.checkForLeaks();
    return .{ .len = len, .allocated_bytes = counting.allocated_bytes };
}

test "issue 15161: --opt=size --specialize=no appends in place to a list in nested tag unions" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .boxy,
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
        .spec_constr_call_pattern_copies = .replacing_original,
        .consume_dead_boxes = true,
        .list_in_place_map = true,
        .prove_ranges = true,
        .optimized_lir = true,
    }, probe);
}

test "issue 15161: --opt=size --specialize=yes appends in place to a list in nested tag unions" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .lss,
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
        .spec_constr_call_pattern_copies = .replacing_original,
        .consume_dead_boxes = true,
        .list_in_place_map = true,
        .prove_ranges = true,
        .optimized_lir = true,
    }, probe);
}

test "issue 15161: --opt=speed --specialize=no appends in place to a list in nested tag unions" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .boxy,
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
        .spec_constr_call_pattern_copies = .beside_original,
        .consume_dead_boxes = true,
        .list_in_place_map = true,
        .prove_ranges = true,
        .optimized_lir = true,
    }, probe);
}

test "issue 15161: --opt=speed --specialize=yes appends in place to a list in nested tag unions" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .lss,
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
        .spec_constr_call_pattern_copies = .beside_original,
        .consume_dead_boxes = true,
        .list_in_place_map = true,
        .prove_ranges = true,
        .optimized_lir = true,
    }, probe);
}

test "issue 15161: --opt=dev --specialize=no appends in place to a list in nested tag unions" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .boxy,
        .inline_mode = lir.CheckedPipeline.dev_inline_mode,
        .spec_constr_clone_inlining = lir.CheckedPipeline.dev_spec_constr_clone_inlining,
        .consume_dead_boxes = true,
        .list_in_place_map = true,
        .dev_lir = true,
    }, probe);
}

test "issue 15161: --opt=dev --specialize=yes appends in place to a list in nested tag unions" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .lss,
        .inline_mode = lir.CheckedPipeline.dev_inline_mode,
        .spec_constr_clone_inlining = lir.CheckedPipeline.dev_spec_constr_clone_inlining,
        .consume_dead_boxes = true,
        .list_in_place_map = false,
        .dev_lir = true,
    }, probe);
}
