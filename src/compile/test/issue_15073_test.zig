//! Regression test for https://github.com/roc-lang/roc/issues/15073.
//!
//! `check` takes a `Try` with an inferred error type, uses `?` on it, and
//! contains a local function, and its caller `run` also passes on errors of
//! its own. Lowered with specialization, as `--specialize=yes` lowers it, the
//! program must lower without a compiler panic. The test then runs the program
//! in the LIR interpreter, where `run` must return `Ok({})`.
const std = @import("std");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const source =
    \\context : Str -> Try(Str, _)
    \\context = |name| if name == "none" Err(NoContext) else Ok(name)
    \\
    \\evaluate : Str -> Try(Str, _)
    \\evaluate = |ctx| if ctx == "bad" Err(BadSpec) else Ok(ctx)
    \\
    \\host : Str -> Try({}, [NoHost])
    \\host = |name| if name == "" Err(NoHost) else Ok({})
    \\
    \\check : Try(Str, _), Str -> Try({}, _)
    \\check = |loaded, ctx| {
    \\    _ = loaded?
    \\    host(ctx).map_err(|_| Failed(ctx))
    \\}
    \\
    \\run = |loaded, prepared| {
    \\    ctx = prepared?
    \\    _ = loaded?
    \\    check(loaded, ctx)
    \\}
    \\
    \\main! = |args| {
    \\    found = context("x${args.len().to_str()}")
    \\    loaded = match found {
    \\        Ok(ctx) => evaluate(ctx)
    \\        Err(err) => Err(err)
    \\    }
    \\    match run(loaded, found) {
    \\        Ok({}) => Ok({})
    \\        Err(_) => Err(Exit(1))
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
    _ = try interpreter.eval(.{
        .proc_id = root_id,
        .arg_layouts = &.{arg_layout},
        .ret_layout = root.ret_layout,
        .arg_ptr = @ptrCast(&empty_args),
        .ret_ptr = @ptrCast(&exit_code),
    });
    try host.checkForLeaks();
    return exit_code;
}

fn expectExitsZero(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const exit_code = runMain(lowered) catch |err| {
        std.debug.print("issue 15073 program failed: {s}\n", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
    std.testing.expectEqual(@as(i8, 0), exit_code) catch return error.TestUnexpectedResult;
}

test "issue 15073: a function that uses ? on a Try argument and contains a local function specializes and runs" {
    try harness.runLoweredInspection(source, .{ .specialization_strategy = .lss }, expectExitsZero);
}
