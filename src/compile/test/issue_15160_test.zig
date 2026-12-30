//! Regression test for https://github.com/roc-lang/roc/issues/15160.
//!
//! A function that takes a list out of a list of lists and appends to it must
//! append in place when its caller is done with the outer list. Copying the
//! inner list at every call makes the bytes allocated grow with the square of
//! the number of calls. The fixture grows one inner list by an item per call,
//! reading it with `List.first` or `List.get`. The test runs the lowered
//! program in the LIR interpreter under each lowering policy the CLI uses and
//! compares the bytes each form allocates at two sizes.
const std = @import("std");
const base = @import("base");
const builtins = @import("builtins");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const RocOps = builtins.host_abi.RocOps;

const fixture = "test/postcheck/issue_15160_append_to_inner_list/app.roc";

const forms = [_][]const u8{ "List.first", "List.get" };

/// Items to append; `large_n` is four times `small_n`.
const small_n: u64 = 500;
const large_n: u64 = 4 * small_n;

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
            std.log.err("issue 15160 {s} probe failed: {s}", .{ name, @errorName(err) });
            return error.TestUnexpectedResult;
        };
        const large = runProbe(lowered, form, large_n) catch |err| {
            std.log.err("issue 15160 {s} probe failed: {s}", .{ name, @errorName(err) });
            return error.TestUnexpectedResult;
        };
        try std.testing.expectEqual(small_n, small.len);
        try std.testing.expectEqual(large_n, large.len);
        // Four times the appends need about four times the bytes when the inner
        // list grows geometrically, and about sixteen times when every append
        // copies it. Eight leaves room for where the list's growth steps fall.
        if (large.allocated_bytes >= 8 * small.allocated_bytes) {
            std.log.err(
                "issue 15160 {s}: {d} appends allocated {d} bytes, {d} appends allocated {d} bytes",
                .{ name, small_n, small.allocated_bytes, large_n, large.allocated_bytes },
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

/// The lowering settings of `--opt=speed`, and of `--opt=size` with
/// `call_pattern_copies` set to `.replacing_original`.
fn optimizedOptions(
    strategy: base.SpecializationStrategy,
    call_pattern_copies: lir.CheckedPipeline.SpecConstrCallPatternCopies,
) harness.LirLoweringOptions {
    return .{
        .specialization_strategy = strategy,
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
        .spec_constr_call_pattern_copies = call_pattern_copies,
        .consume_dead_boxes = true,
        .list_in_place_map = true,
        .optimized_lir = true,
        .prove_ranges = true,
    };
}

/// The lowering settings of `--opt=dev`.
fn devOptions(strategy: base.SpecializationStrategy) harness.LirLoweringOptions {
    return .{
        .specialization_strategy = strategy,
        .inline_mode = lir.CheckedPipeline.dev_inline_mode,
        .spec_constr_clone_inlining = lir.CheckedPipeline.dev_spec_constr_clone_inlining,
        .consume_dead_boxes = true,
        .list_in_place_map = strategy == .boxy,
        .dev_lir = true,
    };
}

test "issue 15160: --opt=speed --specialize=yes appends in place to a list taken out of a dying list of lists" {
    try harness.runAppPathLoweredInspection(fixture, optimizedOptions(.lss, .beside_original), probe);
}

test "issue 15160: --opt=speed --specialize=no appends in place to a list taken out of a dying list of lists" {
    try harness.runAppPathLoweredInspection(fixture, optimizedOptions(.boxy, .beside_original), probe);
}

test "issue 15160: --opt=size --specialize=yes appends in place to a list taken out of a dying list of lists" {
    try harness.runAppPathLoweredInspection(fixture, optimizedOptions(.lss, .replacing_original), probe);
}

test "issue 15160: --opt=size --specialize=no appends in place to a list taken out of a dying list of lists" {
    try harness.runAppPathLoweredInspection(fixture, optimizedOptions(.boxy, .replacing_original), probe);
}

test "issue 15160: --opt=dev --specialize=yes appends in place to a list taken out of a dying list of lists" {
    try harness.runAppPathLoweredInspection(fixture, devOptions(.lss), probe);
}

test "issue 15160: --opt=dev --specialize=no appends in place to a list taken out of a dying list of lists" {
    try harness.runAppPathLoweredInspection(fixture, devOptions(.boxy), probe);
}
