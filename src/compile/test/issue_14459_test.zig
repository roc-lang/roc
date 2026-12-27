//! Regression test for https://github.com/roc-lang/roc/issues/14459.
//!
//! A generic function that calls itself in tail position becomes a loop whose
//! variables are its parameters. A list made inside the loop and passed to the
//! next round must stay alive for as long as the loop variable holding it is
//! used. The test lowers the program with Boxy (`--specialize=no`), which
//! certifies its reference counting, then runs it in the LIR interpreter, where
//! `main!` returns `Ok({})` only if both lists have their expected contents.
//! `test/echo/issue_14459_generic_queue.roc` covers a queue of lists.
const std = @import("std");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

/// The app runs with no arguments, so `args.len()` is 0. Reading it keeps the
/// call to `last_pair` out of compile-time evaluation.
const source =
    \\last_pair : List(a), Try(List(a), [None]) -> List(a)
    \\last_pair = |list, seen| match list {
    \\    [a, b, .. as rest] => last_pair(rest, Ok([a, b]))
    \\    _ => seen ?? []
    \\}
    \\
    \\main! = |args| {
    \\    one = args.len() + 1
    \\    first = last_pair([one, one, one, one], Err(None))
    \\    second = [args.len() + 104, 7]
    \\    if first == [1, 1] and second == [104, 7] {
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
            error.Crash => std.debug.print("issue 14459 program crashed with message: \"{s}\"\n", .{interpreter.getCrashMessage()}),
            else => {},
        }
        return err;
    };
    try host.checkForLeaks();
    return exit_code;
}

fn expectExitsZero(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const exit_code = runMain(lowered) catch |err| {
        std.debug.print("issue 14459 program failed: {s}\n", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
    std.testing.expectEqual(@as(i8, 0), exit_code) catch return error.TestUnexpectedResult;
}

/// The post-check settings `roc` uses at `--opt=dev --specialize=no`.
const dev_options: harness.LirLoweringOptions = .{
    .specialization_strategy = .boxy,
    .inline_mode = lir.CheckedPipeline.dev_inline_mode,
    .spec_constr_clone_inlining = lir.CheckedPipeline.dev_spec_constr_clone_inlining,
    .dev_lir = true,
};

test "issue 14459: a generic function that calls itself with a new list in a tag keeps that list alive" {
    try harness.runLoweredInspection(source, dev_options, expectExitsZero);
}
