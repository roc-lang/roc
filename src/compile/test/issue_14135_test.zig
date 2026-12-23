//! Regression test for https://github.com/roc-lang/roc/issues/14135.
//!
//! The JSON encoder appends to one output buffer. Encoding a tag that carries
//! one payload must hand that buffer on uniquely owned, so each append happens
//! in place. Copying the buffer at every tag makes the bytes allocated grow
//! with the square of the number of tags. The fixture encodes tags nested in
//! each other and tags side by side in a list. The test runs the lowered
//! program in the LIR interpreter under each lowering policy the CLI uses and
//! compares the bytes each form allocates at two sizes.
const std = @import("std");
const builtins = @import("builtins");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const RocOps = builtins.host_abi.RocOps;

const fixture = "test/postcheck/issue_14135_json_encode_tag_payloads/app.roc";

const Form = struct {
    name: []const u8,
    /// JSON bytes each tag adds, and the bytes that do not depend on the count.
    bytes_per_tag: u64,
    fixed_bytes: u64,
    /// Tags to encode; `large_n` is four times `small_n`.
    small_n: u64,
    large_n: u64,
};

const forms = [_]Form{
    // `{"Link":` and `}` around each level, with `"End"` innermost. Each level
    // nests several calls, and the interpreter limits how deep calls may nest.
    .{ .name = "nested", .bytes_per_tag = 9, .fixed_bytes = 5, .small_n = 20, .large_n = 80 },
    // `{"Byte":1}` and a comma per item, less one comma, plus `[` and `]`.
    .{ .name = "flat", .bytes_per_tag = 11, .fixed_bytes = 1, .small_n = 200, .large_n = 800 },
};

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
    for (forms, 0..) |form, form_index| {
        const small = runProbe(lowered, form_index, form.small_n) catch |err| {
            std.log.err("issue 14135 {s} probe failed: {s}", .{ form.name, @errorName(err) });
            return error.TestUnexpectedResult;
        };
        const large = runProbe(lowered, form_index, form.large_n) catch |err| {
            std.log.err("issue 14135 {s} probe failed: {s}", .{ form.name, @errorName(err) });
            return error.TestUnexpectedResult;
        };
        std.testing.expectEqual(form.bytes_per_tag * form.small_n + form.fixed_bytes, small.len) catch return error.TestUnexpectedResult;
        std.testing.expectEqual(form.bytes_per_tag * form.large_n + form.fixed_bytes, large.len) catch return error.TestUnexpectedResult;
        // Four times the tags need about four times the bytes when the buffer
        // grows geometrically, and about sixteen times when every tag copies
        // it. Eight leaves room for where the buffer's growth steps fall.
        if (large.allocated_bytes >= 8 * small.allocated_bytes) {
            std.log.err(
                "issue 14135 {s}: encoding {d} tags allocated {d} bytes, encoding {d} tags allocated {d} bytes",
                .{ form.name, form.small_n, small.allocated_bytes, form.large_n, large.allocated_bytes },
            );
            failed = true;
        }
    }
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

test "issue 14135: Boxy under the dev inlining policy encodes tag payloads to JSON in linear space" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .boxy,
        .inline_mode = lir.CheckedPipeline.dev_inline_mode,
        .spec_constr_clone_inlining = lir.CheckedPipeline.dev_spec_constr_clone_inlining,
    }, probe);
}

test "issue 14135: Boxy under the optimized inlining policy encodes tag payloads to JSON in linear space" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .boxy,
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
    }, probe);
}

test "issue 14135: specialized lowering under the optimized inlining policy encodes tag payloads to JSON in linear space" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .lss,
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
    }, probe);
}

test "issue 14135: specialized lowering without inlining encodes tag payloads to JSON in linear space" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .lss,
        .inline_mode = .none,
    }, probe);
}
