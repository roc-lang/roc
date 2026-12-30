//! repro for https://github.com/roc-lang/roc/issues/15137
//!
//! A type defined inside a function with a `where` clause can have a method
//! that is another name for a function with its own `where` clause. Calling the
//! method dispatches each requirement to the type that supplies it: the
//! format's `tag` and the captured value's `status`, giving "tagstatus".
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
        std.log.err("issue 15137 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

const types =
    \\Job := [Pending].{
    \\    status : Job -> Str
    \\    status = |_| "status"
    \\}
    \\
    \\Format := [Default].{
    \\    tag : Format -> Str
    \\    tag = |_| "tag"
    \\}
    \\
    \\
;

/// Exits with 1 when both requirements ran `status`, and with 2 for any other
/// wrong result.
const main =
    \\
    \\
    \\main! = |_args| {
    \\    match describe(Job.Pending) {
    \\        "tagstatus" => Ok({})
    \\        "statusstatus" => Err(Exit(1))
    \\        _ => Err(Exit(2))
    \\    }
    \\}
;

const direct_call = types ++
    \\describe : a -> Str where [a.status : a -> Str]
    \\describe = |x| {
    \\    Inner := [In(a)].{
    \\        show : Inner, Format -> Str
    \\        show = show_with
    \\
    \\        show_with : Inner, f -> Str where [f.tag : f -> Str]
    \\        show_with = |In(v), format| Str.concat(format.tag(), v.status())
    \\    }
    \\    Inner.In(x).show(Format.Default)
    \\}
++ main;

const call_through_where = types ++
    \\describe : a -> Str where [a.status : a -> Str]
    \\describe = |x| {
    \\    Inner := [In(a)].{
    \\        show : Format -> (Inner -> Str)
    \\        show = show_with
    \\
    \\        show_with : f -> (Inner -> Str) where [f.tag : f -> Str]
    \\        show_with = |format| |In(v)| Str.concat(format.tag(), v.status())
    \\    }
    \\    show_of : value -> (value -> Str) where [value.show : Format -> (value -> Str)]
    \\    show_of = |_| {
    \\        Shape : value
    \\        |v| Shape.show(Format.Default)(v)
    \\    }
    \\    inner = Inner.In(x)
    \\    show_of(inner)(inner)
    \\}
++ main;

test "issue 15137: a local type's method alias dispatches its target's own requirement, specialized" {
    try harness.runLoweredInspection(direct_call, .{ .specialization_strategy = .lss }, expectAppRuns);
}

test "issue 15137: a local type's method alias dispatches its target's own requirement, boxy" {
    try harness.runLoweredInspection(direct_call, .{ .specialization_strategy = .boxy }, expectAppRuns);
}

test "issue 15137: a local type's method alias called through a where clause, specialized" {
    try harness.runLoweredInspection(call_through_where, .{ .specialization_strategy = .lss }, expectAppRuns);
}
