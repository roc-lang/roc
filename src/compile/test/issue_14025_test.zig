//! Regression test for https://github.com/roc-lang/roc/issues/14025.
//!
//! A record's tag-union field that one `match` arm takes a list out of, and
//! that the code after the `match` reads again, stays alive until that later
//! read: the program passes ARC certification and the later read sees the
//! field's original contents.
const std = @import("std");
const base = @import("base");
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
        std.log.err("issue 14025 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

test "issue 14025: a record field read again after a match arm takes a list out of it stays alive" {
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        try harness.runLoweredInspection(
            \\Expr := [Name(Str), Nest({ parts : List(Str), name : Str }), In(Expr, Expr)].{
            \\}
            \\
            \\make : Str, U64 -> { next : U64, stmt : Expr }
            \\make = |s, n| if s == "" { next: n, stmt: Name("x${n.to_str()}") } else { next: n + 1, stmt: Nest({ parts: ["a long enough string on the heap ${s}"], name: s }) }
            \\
            \\use : Str, U64 -> Expr
            \\use = |s, n| {
            \\    nested = make(s, n)
            \\    parts = match nested.stmt {
            \\        Nest(q) => q.parts
            \\        _ => []
            \\    }
            \\    if parts.len() == 7 {
            \\        Name("z${nested.next.to_str()}")
            \\    } else {
            \\        In(nested.stmt, Name(nested.next.to_str()))
            \\    }
            \\}
            \\
            \\main! = |args| {
            \\    out = Str.inspect(use("b", args.len()))
            \\    if out == "In(Nest({ name: \"b\", parts: [\"a long enough string on the heap b\"] }), Name(\"1\"))" { Ok({}) } else { Err(Exit(1)) }
            \\}
        , .{ .specialization_strategy = strategy }, expectAppRuns);
    }
}
