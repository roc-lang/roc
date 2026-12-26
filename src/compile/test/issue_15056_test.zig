//! repro for https://github.com/roc-lang/roc/issues/15056
//!
//! `Str.inspect` calls a nominal type's `to_inspect` in a function without an
//! annotation, including when the inspected value's type is mentioned only by
//! the function's method requirements, as an item of `ss` is in
//! `|ss| ss.map(show)`. Each program sends the text it built to the host with
//! `dbg`, and both specialization strategies must produce the type's own text
//! rather than the fields or tags the type hides.

const std = @import("std");
const base = @import("base");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error ||
    eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual };

/// Runs the lowered app's `main!` and expects exactly one `dbg`, of the `Str`
/// whose rendering is `expected`.
fn runApp(lowered: *const lir.CheckedPipeline.LoweredProgram, expected: []const u8) RunError!void {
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
    var run = try host.snapshot(std.testing.allocator);
    defer run.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 1), run.events.len);
    try std.testing.expect(run.events[0] == .dbg);
    try std.testing.expectEqualStrings(expected, run.events[0].bytes());
    try host.checkForLeaks();
}

fn expectDbg(comptime source: []const u8, comptime expected: []const u8) harness.LowerToLirHarnessError!void {
    const inspector = struct {
        fn inspect(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
            runApp(lowered, expected) catch |err| {
                std.log.err("issue 15056 app run failed: {s}", .{@errorName(err)});
                return error.TestUnexpectedResult;
            };
        }
    };
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        errdefer std.debug.print("specialization strategy: {s}\n", .{@tagName(strategy)});
        try harness.runLoweredInspection(source, .{ .specialization_strategy = strategy }, inspector.inspect);
    }
}

const light_decls =
    \\Light := [Red, Blue].{
    \\    to_inspect = |_| "light"
    \\}
    \\
    \\show = |c| match c {
    \\    Red => Str.inspect(c)
    \\    Blue => Str.inspect(c)
    \\}
    \\
    \\
;

test "issue 15056: inspecting a record reached only through a method call uses its to_inspect" {
    try expectDbg(
        \\Secret := { id : U64, key : Str }.{
        \\    to_inspect = |_| "<secret>"
        \\}
        \\
        \\show = |s| "${s.id.to_str()}: ${Str.inspect(s)}"
        \\
        \\show_all = |ss| ss.map(show)
        \\
        \\main! = |_args| {
        \\    secret : Secret
        \\    secret = { id: 1, key: "hunter2" }
        \\    dbg Str.join_with(show_all([secret]), ",")
        \\    Ok({})
        \\}
    , "\"1: <secret>\"");
}

test "issue 15056: inspecting a tag union reached only through a method call uses its to_inspect" {
    try expectDbg(light_decls ++
        \\show_all = |cs| cs.map(show)
        \\
        \\main! = |_args| {
        \\    light : Light
        \\    light = Red
        \\    dbg Str.join_with(show_all([light]), ",")
        \\    Ok({})
        \\}
    , "\"light\"");
}

test "issue 15056: inspecting an item of a for loop over an unannotated parameter uses its to_inspect" {
    try expectDbg(light_decls ++
        \\show_all = |cs| {
        \\    var $out = ""
        \\    for c in cs {
        \\        $out = Str.concat($out, show(c))
        \\    }
        \\    $out
        \\}
        \\
        \\main! = |_args| {
        \\    light : Light
        \\    light = Red
        \\    dbg show_all([light])
        \\    Ok({})
        \\}
    , "\"light\"");
}

test "issue 15056: inspecting the result of a method of an unannotated parameter uses its to_inspect" {
    try expectDbg(light_decls ++
        \\Holder := { light : Light }.{
        \\    get : Holder -> Light
        \\    get = |h| h.light
        \\}
        \\
        \\show_held = |h| show(h.get())
        \\
        \\main! = |_args| {
        \\    holder : Holder
        \\    holder = { light: Red }
        \\    dbg show_held(holder)
        \\    Ok({})
        \\}
    , "\"light\"");
}
