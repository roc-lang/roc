//! Regression tests for https://github.com/roc-lang/roc/issues/14377.
//!
//! A function read out of a record by an expression can be a method, and can
//! make the value of an opaque type that holds a function. Such programs are
//! valid: specialized lowering accepts them, including when the opaque value
//! is a top-level constant, and they print the value the function returns.
//! Each test runs its program in the LIR interpreter and compares its output.
const std = @import("std");
const builtins = @import("builtins");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error ||
    eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual };

var echo_host_ops: *builtins.host_abi.RocOps = undefined;
var echoed_buffer: [64]u8 = undefined;
var echoed_len: usize = 0;

/// The platform's `Echo.line!`, which records what the program prints.
fn echoLine(text: builtins.str.RocStr) callconv(.c) void {
    const bytes = text.asSlice();
    const len = @min(bytes.len, echoed_buffer.len - echoed_len);
    @memcpy(echoed_buffer[echoed_len..][0..len], bytes[0..len]);
    echoed_len += len;
    text.decref(echo_host_ops);
}

fn runApp(lowered: *const lir.CheckedPipeline.LoweredProgram) RunError!void {
    var host = eval.RuntimeHostEnv.init(std.testing.allocator);
    defer host.deinit();
    var hosted_fns = [_]builtins.host_abi.HostedFn{builtins.host_abi.hostedFn(&echoLine)};
    echo_host_ops = host.get_ops();
    echo_host_ops.hosted_fns = .{ .count = 1, .fns = &hosted_fns };
    echoed_len = 0;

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
        echo_host_ops,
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

fn expectSpecializedOutput(comptime app_body: []const u8, comptime expected: []const u8) harness.LowerToLirHarnessError!void {
    const Inspect = struct {
        fn run(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
            runApp(lowered) catch |err| {
                std.log.err("issue 14377 program failed: {s}", .{@errorName(err)});
                return error.TestUnexpectedResult;
            };
            try std.testing.expectEqualStrings(expected, echoed_buffer[0..echoed_len]);
        }
    };
    try harness.runLoweredInspection(app_body, .{ .specialization_strategy = .lss }, Inspect.run);
}

test "issue 14377: a constant of an opaque type holding a function, made by a method an expression yields" {
    try expectSpecializedOutput(
        \\Show(a) :: { run : a -> Str }.{
        \\    new = { f: |g| { run: g } }.f
        \\}
        \\
        \\show : Show(U64)
        \\show = Show.new(|n| n.to_str())
        \\
        \\main! = |_args| {
        \\    echo!(Str.inspect((show.run)(5)))
        \\    Ok({})
        \\}
    , "\"5\"");
}

test "issue 14377: a constant of an opaque type is the receiver of a method an expression yields" {
    try expectSpecializedOutput(
        \\Show(a) :: { run : a -> Str }.{
        \\    new = { f: |g| { run: g } }.f
        \\
        \\    go = { f: |s, x| (s.run)(x) }.f
        \\}
        \\
        \\show : Show(U64)
        \\show = Show.new(|n| n.to_str())
        \\
        \\main! = |_args| {
        \\    echo!(Str.inspect(show.go(5)))
        \\    Ok({})
        \\}
    , "\"5\"");
}

test "issue 14377: a function returns an opaque value made by a method an expression yields" {
    try expectSpecializedOutput(
        \\Show(a) :: { run : a -> Str }.{
        \\    new = { f: |g| { run: g } }.f
        \\}
        \\
        \\show : {} -> Show(U64)
        \\show = |_| Show.new(|n| n.to_str())
        \\
        \\main! = |_args| {
        \\    echo!(Str.inspect((show({}).run)(5)))
        \\    Ok({})
        \\}
    , "\"5\"");
}

test "issue 14377: a constant of an opaque type is another constant's record holding a function" {
    try expectSpecializedOutput(
        \\S :: { run : U64 -> Str }
        \\
        \\r = { run: |_| "z" }
        \\
        \\s : S
        \\s = r
        \\
        \\main! = |_args| {
        \\    echo!(Str.inspect((s.run)(4)))
        \\    Ok({})
        \\}
    , "\"z\"");
}

test "issue 14377: a constant of a nominal type is the receiver of a method an expression yields" {
    try expectSpecializedOutput(
        \\S := { n : U64 }.{
        \\    id = { f: |x| x.n }.f
        \\}
        \\
        \\s1 : S
        \\s1 = { n: 1 }
        \\
        \\main! = |_args| {
        \\    echo!(Str.inspect(s1.id()))
        \\    Ok({})
        \\}
    , "1");
}
