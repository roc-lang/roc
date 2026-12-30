//! repro for https://github.com/roc-lang/roc/issues/15075
//!
//! A loop takes the text out of a list item through two helper functions, then
//! passes the item itself to another function, once or twice. Under
//! `--opt=size --specialize=yes` settings this must lower to LIR that passes
//! ARC certification, and the program must echo the right sizes without
//! leaking.
const std = @import("std");
const builtins = @import("builtins");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RocStr = builtins.str.RocStr;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error ||
    eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual };

/// The post-check settings `roc build --opt=size --specialize=yes` uses.
const size_options: harness.LirLoweringOptions = .{
    .specialization_strategy = .lss,
    .inline_mode = .wrappers,
    .spec_constr_clone_inlining = .all_calls,
    .spec_constr_call_pattern_copies = .replacing_original,
    .consume_dead_boxes = true,
    .list_in_place_map = true,
    .prove_ranges = true,
    .optimized_lir = true,
    .include_internal_static_data = true,
};

const declarations =
    \\Name : [Utf8(Str), Unix(U64)]
    \\
    \\checked = |name| match name {
    \\    Utf8(str) => if str.is_empty() Err(Empty) else Ok(name)
    \\    Unix(_) => Ok(name)
    \\}
    \\
    \\to_str = |name| match name {
    \\    Utf8(str) => Ok(str)
    \\    Unix(_) => Err(Raw)
    \\}
    \\
    \\size : Name -> U64
    \\size = |name| match name {
    \\    Utf8(str) => str.count_utf8_bytes()
    \\    Unix(n) => n
    \\}
    \\
    \\show! : Name, Name => {}
    \\show! = |from, to| echo!("${size(from).to_str()} ${size(to).to_str()}\n")
    \\
    \\show_all! : List(Name) => Try({}, _)
    \\show_all! = |names| {
    \\    for item in names {
    \\        text = to_str(checked(item)?)?
    \\
;

const rest =
    \\    }
    \\    Ok({})
    \\}
    \\
    \\main! = |args| {
    \\    dir = "a directory name that is too long to be stored inline ${args.len().to_str()}"
    \\    _ = show_all!([Utf8(dir), Unix(3)])
    \\    Ok({})
    \\}
;

const shown_once = declarations ++
    \\        show!(item, Utf8("${text}!"))
    \\
++ rest;

const shown_twice = declarations ++
    \\        show!(item, Utf8("${text}!"))
    \\        show!(item, Utf8("${text}??"))
    \\
++ rest;

/// Stands in for the platform's `Echo.line!`, collecting what the app echoes.
const EchoHost = struct {
    ops: *builtins.host_abi.RocOps,
    output: std.ArrayList(u8) = .empty,

    fn dispatch(context: *anyopaque, call: eval.LirInterpreter.HostedCall) eval.LirInterpreter.Error!void {
        const self: *EchoHost = @ptrCast(@alignCast(context));
        std.debug.assert(std.mem.eql(u8, call.symbol, "roc_echo_line"));
        const message = std.mem.bytesToValue(RocStr, call.args[call.arg_offsets[0]..][0..@sizeOf(RocStr)]);
        // A hosted function owns its arguments.
        defer message.decref(self.ops);
        try self.output.appendSlice(std.testing.allocator, message.asSlice());
    }
};

fn runApp(lowered: *const lir.CheckedPipeline.LoweredProgram, expected: []const u8) RunError!void {
    var host = eval.RuntimeHostEnv.init(std.testing.allocator);
    defer host.deinit();
    const program = &lowered.lir_result;
    var static_data = try harness.interpreterStaticData(lowered);
    defer if (static_data) |*data| data.deinit();
    var static_strings = try eval.LirInterpreter.buildStaticStrings(std.testing.allocator, &program.store);
    defer static_strings.deinit();
    var echo_host: EchoHost = .{ .ops = host.get_ops() };
    defer echo_host.output.deinit(std.testing.allocator);
    var interpreter = try eval.LirInterpreter.initWithHostedCallHandler(
        std.testing.allocator,
        &program.store,
        &program.layouts,
        static_strings.view(),
        host.get_ops(),
        .{ .context = &echo_host, .dispatch = EchoHost.dispatch },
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
    try std.testing.expectEqualStrings(expected, echo_host.output.items);
    try host.checkForLeaks();
}

/// An inspection that runs the lowered app, which must echo `expected`, exit
/// with 0, and leak nothing.
fn expectEcho(comptime expected: []const u8) fn (*const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    return struct {
        fn inspect(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
            runApp(lowered, expected) catch |err| {
                std.log.err("list item reread run failed: {s}", .{@errorName(err)});
                return error.TestUnexpectedResult;
            };
        }
    }.inspect;
}

// The first name is 55 bytes. The second name has no text, so the loop returns
// before showing it.
test "issue 15075: a list item is passed to a function after its text is taken out (size)" {
    try harness.runLoweredInspection(shown_once, size_options, expectEcho("55 56\n"));
}

test "issue 15075: a list item is passed to two calls after its text is taken out (size)" {
    try harness.runLoweredInspection(shown_twice, size_options, expectEcho("55 56\n55 57\n"));
}
