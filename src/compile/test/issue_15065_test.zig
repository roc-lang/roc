//! Regression test for https://github.com/roc-lang/roc/issues/15065.
//!
//! A function held by a top-level constant inspects its argument at the type
//! of each use, so `Str.inspect` calls the argument's custom `to_inspect`
//! whether the function is taken out of the constant by a pattern or is a
//! lambda written inside it, under both specialization strategies. The tests
//! run the lowered apps in the LIR interpreter and compare what they echo.
const std = @import("std");
const base = @import("base");
const builtins = @import("builtins");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error ||
    eval.RuntimeHostEnv.LeakError || error{ TestExpectedEqual, TestUnexpectedResult };

var host_ops: *builtins.host_abi.RocOps = undefined;
var echoed_buf: [64]u8 = undefined;
var echoed_len: usize = 0;
var echo_count: usize = 0;

fn echoLine(text: builtins.str.RocStr) callconv(.c) void {
    var owned = text;
    defer owned.decref(host_ops);
    const line = owned.asSlice();
    echoed_len = @min(line.len, echoed_buf.len);
    @memcpy(echoed_buf[0..echoed_len], line[0..echoed_len]);
    echo_count += 1;
}

/// Run the lowered app's `main!`, which echoes the inspected value once.
fn runApp(lowered: *const lir.CheckedPipeline.LoweredProgram) RunError!void {
    var host = eval.RuntimeHostEnv.init(std.testing.allocator);
    defer host.deinit();
    host_ops = host.get_ops();
    var hosted_fns = [_]builtins.host_abi.HostedFn{builtins.host_abi.hostedFn(&echoLine)};
    host_ops.hosted_fns = .{ .count = hosted_fns.len, .fns = &hosted_fns };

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
        host_ops,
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
    echoed_len = 0;
    echo_count = 0;
    _ = try interpreter.eval(.{
        .proc_id = root_id,
        .arg_layouts = &.{arg_layout},
        .ret_layout = root.ret_layout,
        .arg_ptr = @ptrCast(&empty_args),
        .ret_ptr = @ptrCast(&exit_code),
    });
    try std.testing.expectEqual(@as(i8, 0), exit_code);
    try std.testing.expectEqual(@as(usize, 1), echo_count);
    try std.testing.expectEqualStrings("a light", echoed_buf[0..echoed_len]);
    try host.checkForLeaks();
}

fn expectCustomInspect(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    runApp(lowered) catch |err| {
        std.log.err("issue 15065 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

/// `show` is unannotated and matches every tag of its argument.
const light_and_show =
    \\Light := [Red, Blue].{
    \\    to_inspect : Light -> Str
    \\    to_inspect = |_| "a light"
    \\}
    \\
    \\show = |c| match c {
    \\    Red => Str.inspect(c)
    \\    Blue => Str.inspect(c)
    \\}
    \\
    \\
;

const taken_out_by_pattern = light_and_show ++
    \\pair = (show, 1.U64)
    \\
    \\main! = |_args| {
    \\    light : Light
    \\    light = Blue
    \\    (shown, _) = pair
    \\    echo!(shown(light))
    \\    Ok({})
    \\}
;

const written_as_lambda = light_and_show ++
    \\fns = { f: |c| show(c) }
    \\
    \\main! = |_args| {
    \\    light : Light
    \\    light = Blue
    \\    echo!((fns.f)(light))
    \\    Ok({})
    \\}
;

fn expectAppUsesCustomInspect(app_body: []const u8, strategy: base.SpecializationStrategy) harness.LowerToLirHarnessError!void {
    try harness.runLoweredInspection(app_body, .{ .specialization_strategy = strategy }, expectCustomInspect);
}

test "issue 15065: Boxy uses to_inspect in a function a pattern takes out of a constant" {
    try expectAppUsesCustomInspect(taken_out_by_pattern, .boxy);
}

test "issue 15065: Boxy uses to_inspect in a function called by a lambda written in a constant" {
    try expectAppUsesCustomInspect(written_as_lambda, .boxy);
}

test "issue 15065: specialized lowering uses to_inspect in a function a pattern takes out of a constant" {
    try expectAppUsesCustomInspect(taken_out_by_pattern, .lss);
}

test "issue 15065: specialized lowering uses to_inspect in a function called by a lambda written in a constant" {
    try expectAppUsesCustomInspect(written_as_lambda, .lss);
}
