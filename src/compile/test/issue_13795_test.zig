//! Regression test for https://github.com/roc-lang/roc/issues/13795.
//!
//! A loop that builds a `Try` holding `$list.append($i)` and unwraps it back
//! into `$list`, keeping the old list on `Err`, must append in place whether
//! the unwrap is written as `?? $list`, as a `match` expression whose `Err`
//! branch is `$list`, or as a `match` statement whose `Err` branch leaves
//! `$list` alone. The fixture's `probe` selects the form, and the host passes a
//! `limit` past `count` so every step is `Ok`. The test runs the lowered
//! program in the LIR interpreter under each lowering policy the CLI uses and
//! compares each form's allocation counts at two sizes.
const std = @import("std");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const fixture = "test/postcheck/issue_13795_match_err_keeps_old_list/app.roc";

const small_n: u64 = 100;
const large_n: u64 = 400;
const limit: u64 = 1_000_000_000_000;

const forms = [_][]const u8{ "fallback", "match_expression", "match_statement", "fallback_always_ok" };

/// The host's `{ count : U64, form : U64, limit : U64 }` argument.
const Input = extern struct {
    count: u64,
    form: u64,
    limit: u64,
};

const Run = struct {
    len: u64,
    allocations: u32,
};

fn probe(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    var failed = false;
    for (forms, 0..) |name, form| {
        const small = runProbe(lowered, form, small_n) catch |err| {
            std.log.err("issue 13795 {s} probe failed: {s}", .{ name, @errorName(err) });
            return error.TestUnexpectedResult;
        };
        const large = runProbe(lowered, form, large_n) catch |err| {
            std.log.err("issue 13795 {s} probe failed: {s}", .{ name, @errorName(err) });
            return error.TestUnexpectedResult;
        };
        std.testing.expectEqual(small_n, small.len) catch return error.TestUnexpectedResult;
        std.testing.expectEqual(large_n, large.len) catch return error.TestUnexpectedResult;
        // Appending in place grows the list geometrically, so four times the
        // appends add only a few allocations. Copying the list on every
        // append makes the count proportional to the number of appends.
        if (large.allocations >= 2 * small.allocations) {
            std.log.err(
                "issue 13795 {s}: {d} appends allocated {d} times, {d} appends allocated {d} times",
                .{ name, small_n, small.allocations, large_n, large.allocations },
            );
            failed = true;
        }
    }
    if (failed) return error.TestUnexpectedResult;
}

fn runProbe(lowered: *const lir.CheckedPipeline.LoweredProgram, form: usize, n: u64) (eval.LirInterpreter.Error || eval.RuntimeHostEnv.LeakError)!Run {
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
    var input = Input{ .count = n, .form = form, .limit = limit };
    var len: u64 = undefined;
    _ = try interpreter.eval(.{
        .proc_id = root_id,
        .arg_layouts = &.{arg_layout},
        .ret_layout = root.ret_layout,
        .arg_ptr = @ptrCast(&input),
        .ret_ptr = @ptrCast(&len),
    });
    const allocations = host.allocationCallCount();
    try host.checkForLeaks();
    return .{ .len = len, .allocations = allocations };
}

test "issue 13795: Boxy under the dev inlining policy keeps the old list on Err and appends in place" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .boxy,
        .inline_mode = lir.CheckedPipeline.dev_inline_mode,
        .spec_constr_clone_inlining = lir.CheckedPipeline.dev_spec_constr_clone_inlining,
    }, probe);
}

test "issue 13795: Boxy under the optimized inlining policy keeps the old list on Err and appends in place" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .boxy,
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
    }, probe);
}

test "issue 13795: specialized lowering under the optimized inlining policy keeps the old list on Err and appends in place" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .lss,
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
    }, probe);
}

test "issue 13795: specialized lowering without inlining keeps the old list on Err and appends in place" {
    try harness.runAppPathLoweredInspection(fixture, .{
        .specialization_strategy = .lss,
        .inline_mode = .none,
    }, probe);
}
