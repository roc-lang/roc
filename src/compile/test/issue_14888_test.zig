//! repro for https://github.com/roc-lang/roc/issues/14888
//!
//! A lambda written directly in a top-level list may use `?` on a call that
//! takes both of its parameters. The program passes ARC insertion, and calling
//! the lambda through the list returns its result.
const std = @import("std");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error ||
    eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual };

/// Run the lowered app's `main!`, which exits nonzero when a value comes
/// back wrong.
fn runApp(lowered: *const lir.CheckedPipeline.LoweredProgram) RunError!void {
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
    const arg_layout = program.store.getLocal(GuardedList.at(args, 0)).layout_idx;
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
    try std.testing.expectEqual(@as(i8, 0), exit_code);
    try host.checkForLeaks();
}

fn expectAppRuns(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    runApp(lowered) catch |err| {
        std.log.err("issue 14888 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

const source =
    \\Pos : { line : U64, column : U64 }
    \\Sx := [Sym(Str, Pos), Int(U64, Pos)]
    \\
    \\unsigned : Sx, Str -> Try(U64, Str)
    \\unsigned = |sx, what| match sx {
    \\    Int(n, _) => Ok(n)
    \\    _ => Err("${what} must be a number")
    \\}
    \\
    \\arity : Sx, List(Sx), U64 -> Try(List(Sx), Str)
    \\arity = |_form, args, n| if args.len() == n Ok(args) else Err("takes ${n.to_str()}")
    \\
    \\arg : List(Sx), U64 -> Sx
    \\arg = |args, i| args.get(i) ?? crash "arity"
    \\
    \\forms : List((Sx, List(Sx) -> Try([Saves(U64)], Str)))
    \\forms = [
    \\    |form, args| Ok(Saves(unsigned(arg(arity(form, args, 1)?, 0), "count")?)),
    \\]
    \\
    \\main! = |_args| {
    \\    var $out = ""
    \\    for form in forms {
    \\        pos = { line: 1, column: 1 }
    \\        $out = Str.concat($out, Str.inspect(form(Sym("a", pos), [Int(3, pos)])))
    \\    }
    \\    if $out == "Ok(Saves(3))" { Ok({}) } else { Err(Exit(1)) }
    \\}
;

test "issue 14888: a lambda in a top-level list runs, specialized" {
    try harness.runLoweredInspection(source, .{ .specialization_strategy = .lss }, expectAppRuns);
}

test "issue 14888: a lambda in a top-level list runs, boxy" {
    try harness.runLoweredInspection(source, .{ .specialization_strategy = .boxy }, expectAppRuns);
}
