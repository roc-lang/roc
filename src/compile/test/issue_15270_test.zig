//! Regression test for https://github.com/roc-lang/roc/issues/15270.
//!
//! Functions whose results share one tag, at two different `Try` payloads and a
//! plain `[Ok(Str)]` payload, lower and run under both specialization
//! strategies in every definition order, and each builds its own value.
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
        std.log.err("issue 15270 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

/// Lower and run `source` with each strategy. `--specialize=no` is `.boxy` and
/// `--specialize=yes` is `.lss`.
fn expectRunsWithBothStrategies(source: []const u8) harness.LowerToLirHarnessError!void {
    for ([_]base.SpecializationStrategy{ .boxy, .lss }) |strategy| {
        try harness.runLoweredInspection(source, .{ .specialization_strategy = strategy }, expectAppRuns);
    }
}

/// `ask` joins the result rows of `a`, `p` and `q`, which name `Stop` at three
/// payload types.
const shared =
    \\send : {} -> [Mid([Text])]
    \\send = |_| Mid(Text)
    \\
    \\ask : ({} -> [Mid([Text])]) -> [Mid([Text])]
    \\ask = |make| make({})
    \\
    \\
;

const def_a =
    \\a : Bool -> [Mid([Text]), Stop([Ok(Str)])]
    \\a = |b| if b {
    \\    Stop(Ok("a"))
    \\} else {
    \\    ask(send)
    \\}
    \\
    \\
;

const def_p =
    \\p : Bool -> [Mid([Text]), Stop(Try(Str, U64))]
    \\p = |b| if b {
    \\    Stop(Ok("p"))
    \\} else {
    \\    ask(send)
    \\}
    \\
    \\
;

const def_q =
    \\q : Bool -> [Mid([Text]), Stop(Try(U64, U64))]
    \\q = |b| if b {
    \\    Stop(Ok(2))
    \\} else {
    \\    ask(send)
    \\}
    \\
    \\
;

/// Exits nonzero unless `a`, `p` and `q` return the values they build.
const main_def =
    \\main! = |args| {
    \\    b = List.len(args) < 100
    \\    text = match a(b) {
    \\        Stop(Ok(s)) => s
    \\        Mid(_) => "mid"
    \\    }
    \\    shown = "${text} ${Str.inspect((p(b), q(b)))}"
    \\    if shown == "a (Stop(Ok(\"p\")), Stop(Ok(2)))" { Ok({}) } else { Err(Exit(1)) }
    \\}
;

test "issue 15270: one tag at a plain tag union and two Try payloads, defined in order a, p, q" {
    try expectRunsWithBothStrategies(shared ++ def_a ++ def_p ++ def_q ++ main_def);
}

test "issue 15270: one tag at a plain tag union and two Try payloads, defined in order a, q, p" {
    try expectRunsWithBothStrategies(shared ++ def_a ++ def_q ++ def_p ++ main_def);
}

test "issue 15270: one tag at a plain tag union and two Try payloads, defined in order p, a, q" {
    try expectRunsWithBothStrategies(shared ++ def_p ++ def_a ++ def_q ++ main_def);
}

test "issue 15270: one tag at a plain tag union and two Try payloads, defined in order p, q, a" {
    try expectRunsWithBothStrategies(shared ++ def_p ++ def_q ++ def_a ++ main_def);
}

test "issue 15270: one tag at a plain tag union and two Try payloads, defined in order q, a, p" {
    try expectRunsWithBothStrategies(shared ++ def_q ++ def_a ++ def_p ++ main_def);
}

test "issue 15270: one tag at a plain tag union and two Try payloads, defined in order q, p, a" {
    try expectRunsWithBothStrategies(shared ++ def_q ++ def_p ++ def_a ++ main_def);
}
