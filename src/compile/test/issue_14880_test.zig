//! Regression test for https://github.com/roc-lang/roc/issues/14880.
//!
//! An inner `while` loop starts at an index its outer loop just checked is in
//! bounds, and steps that index until it reaches the list's length. The range
//! prover must keep the inner loop's `$end < items.len()` test: it is known to
//! hold only when the loop is entered, and it is what ends the loop at the end
//! of the list. The test runs the program in the LIR interpreter, where
//! `groups` must return 2, the length of the list, rather than read past it.
const std = @import("std");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const source =
    \\groups : List(U64) -> U64
    \\groups = |items| {
    \\    var $start = 0
    \\    while $start < items.len() {
    \\        var $end = $start
    \\        while $end < items.len() and at(items, $end) == at(items, $start) {
    \\            $end = $end + 1
    \\        }
    \\        $start = $end
    \\    }
    \\    $start
    \\}
    \\
    \\at : List(U64), U64 -> U64
    \\at = |items, index| match items.get(index) {
    \\    Ok(value) => value
    \\    Err(_) => crash "out of bounds"
    \\}
    \\
    \\main! = |args| {
    \\    if groups([1, args.len()]) == 2 {
    \\        Ok({})
    \\    } else {
    \\        Err(Exit(1))
    \\    }
    \\}
;

fn runMain(lowered: *const lir.CheckedPipeline.LoweredProgram) (eval.LirInterpreter.Error || eval.RuntimeHostEnv.LeakError)!i8 {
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
    // A zeroed RocList is the empty args list.
    var empty_args = [_]usize{ 0, 0, 0 };
    var exit_code: i8 = -1;
    _ = interpreter.eval(.{
        .proc_id = root_id,
        .arg_layouts = &.{arg_layout},
        .ret_layout = root.ret_layout,
        .arg_ptr = @ptrCast(&empty_args),
        .ret_ptr = @ptrCast(&exit_code),
    }) catch |err| {
        switch (err) {
            error.Crash => std.debug.print("issue 14880 program crashed with message: \"{s}\"\n", .{interpreter.getCrashMessage()}),
            else => {},
        }
        return err;
    };
    try host.checkForLeaks();
    return exit_code;
}

fn expectExitsZero(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const exit_code = runMain(lowered) catch |err| {
        std.debug.print("issue 14880 program failed: {s}\n", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
    std.testing.expectEqual(@as(i8, 0), exit_code) catch return error.TestUnexpectedResult;
}

/// The post-check settings `roc build` uses at `--opt=size`, whose default
/// specialization strategy is Boxy.
fn sizeOptions(prove_ranges: bool) harness.LirLoweringOptions {
    return .{
        .specialization_strategy = .boxy,
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
        .consume_dead_boxes = true,
        .list_in_place_map = true,
        .optimized_lir = true,
        .prove_ranges = prove_ranges,
    };
}

test "issue 14880: a nested loop stops at the end of its list without range proving" {
    try harness.runLoweredInspection(source, sizeOptions(false), expectExitsZero);
}

test "issue 14880: range proving keeps the length test of a loop entered at an index in bounds" {
    try harness.runLoweredInspection(source, sizeOptions(true), expectExitsZero);
}
