//! Issue 15224: a literal in a generic function has a type mentioning the
//! function's type parameter, and the function is called from another one at a
//! tag union an exhaustive match closed. The literal's compile-time root then
//! has a type holding a tag union a use could still make a nominal type, and
//! Boxy (`--specialize=no`, the `--opt=dev` default) must compose the root's
//! callable all the same. The test runs the program in the LIR interpreter,
//! where `main!` returns `Ok({})` only if the literal kept its text.
const std = @import("std");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

/// The app runs with no arguments, so `args.len()` is 0. Reading it keeps the
/// comparison out of compile-time evaluation. The literal is 6 bytes long.
const source =
    \\Label(ctx) :: { read : ctx -> U64 }.{
    \\    from_quote : Str -> Try(Label(ctx), [BadQuotedBytes(Str)])
    \\    from_quote = |raw| Ok({ read: |_| raw.count_utf8_bytes() })
    \\
    \\    measure : Label(ctx), ctx -> U64
    \\    measure = |label, value| (label.read)(value)
    \\}
    \\
    \\measured : a -> U64
    \\measured = |value| {
    \\    label : Label(a)
    \\    label = "Fetch1"
    \\    label.measure(value)
    \\}
    \\
    \\run_it = |r| {
    \\    _ = match r {
    \\        NoRef => 0
    \\        Ref(_) => 1
    \\    }
    \\    measured(r)
    \\}
    \\
    \\main! = |args| {
    \\    if run_it(NoRef) == args.len() + 6 {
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
            error.Crash => std.debug.print("issue 15224 program crashed with message: \"{s}\"\n", .{interpreter.getCrashMessage()}),
            else => {},
        }
        return err;
    };
    try host.checkForLeaks();
    return exit_code;
}

fn expectExitsZero(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const exit_code = runMain(lowered) catch |err| {
        std.debug.print("issue 15224 program failed: {s}\n", .{@errorName(err)});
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

test "issue 15224: a literal in a generic function called at a match-closed tag union lowers and converts" {
    try harness.runLoweredInspection(source, dev_options, expectExitsZero);
}
