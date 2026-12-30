//! Regression test for https://github.com/roc-lang/roc/issues/15161.
//!
//! Each of the fixture's forms takes a record holding a tag union, whose payload
//! is a record holding a list, beside another list, and appends to the inner
//! list. Its caller never uses the record again, so the append must happen in
//! place. Copying the list on every call makes the bytes allocated grow with the
//! square of the number of calls. The test runs the lowered program in the LIR
//! interpreter under both specialization strategies and compares the bytes
//! allocated at two sizes.
const std = @import("std");
const builtins = @import("builtins");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const RocOps = builtins.host_abi.RocOps;

const fixture = "test/postcheck/issue_15161_append_in_union_record_payloads/app.roc";

const small_n: u64 = 100;
const large_n: u64 = 400;

const forms = [_][]const u8{
    "record with one list",
    "record with two lists",
    "record with two lists in two unions",
    "record with two lists in a union in a record in a union",
    "record with two lists beside an arm using the whole argument",
};

/// The fixture's form that matches a union again inside a match on it. It reads
/// the list after the inner match, so the test checks only its result and that
/// every allocation is released exactly once.
const nested_match_form = forms.len;

/// The host's `{ count : U64, form : U64 }` argument.
const Input = extern struct {
    count: u64,
    form: u64,
};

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
    var failed = false;
    for (forms, 0..) |name, form| {
        const small = runProbe(lowered, form, small_n) catch |err| {
            std.log.err("issue 15161 {s} probe failed: {s}", .{ name, @errorName(err) });
            return error.TestUnexpectedResult;
        };
        const large = runProbe(lowered, form, large_n) catch |err| {
            std.log.err("issue 15161 {s} probe failed: {s}", .{ name, @errorName(err) });
            return error.TestUnexpectedResult;
        };
        std.testing.expectEqual(small_n, small.len) catch return error.TestUnexpectedResult;
        std.testing.expectEqual(large_n, large.len) catch return error.TestUnexpectedResult;
        // Four times the calls need about four times the bytes when the list
        // grows geometrically, and about sixteen times when every call copies
        // it. Eight leaves room for where the list's growth steps fall.
        if (large.allocated_bytes >= 8 * small.allocated_bytes) {
            std.log.err(
                "issue 15161 {s}: {d} calls allocated {d} bytes, {d} calls allocated {d} bytes",
                .{ name, small_n, small.allocated_bytes, large_n, large.allocated_bytes },
            );
            failed = true;
        }
    }
    const nested = runProbe(lowered, nested_match_form, small_n) catch |err| {
        std.log.err("issue 15161 nested match probe failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
    std.testing.expectEqual(small_n, nested.len) catch return error.TestUnexpectedResult;
    if (failed) return error.TestUnexpectedResult;
}

fn runProbe(lowered: *const lir.CheckedPipeline.LoweredProgram, form: usize, n: u64) (eval.LirInterpreter.Error || eval.RuntimeHostEnv.LeakError)!Run {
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
    var input = Input{ .count = n, .form = form };
    var len: u64 = undefined;
    _ = try interpreter.eval(.{
        .proc_id = root_id,
        .arg_layouts = &.{arg_layout},
        .ret_layout = root.ret_layout,
        .arg_ptr = @ptrCast(&input),
        .ret_ptr = @ptrCast(&len),
    });
    try host.checkForLeaks();
    return .{ .len = len, .allocated_bytes = counting.allocated_bytes };
}

test "issue 15161: without specialization, appends in place to a list in a union's record payload" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .boxy,
        .inline_mode = lir.CheckedPipeline.dev_inline_mode,
        .spec_constr_clone_inlining = lir.CheckedPipeline.dev_spec_constr_clone_inlining,
        .consume_dead_boxes = true,
        .list_in_place_map = true,
        .dev_lir = true,
    }, probe);
}

test "issue 15161: with specialization, appends in place to a list in a union's record payload" {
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
