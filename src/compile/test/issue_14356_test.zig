//! Regression test for https://github.com/roc-lang/roc/issues/14356.
//!
//! A lambda may call a recursive method that has no annotation and returns a
//! number literal. The number's type is not fixed by the program, so it
//! defaults to `Dec`, and the program lowers and runs under both
//! specialization strategies. It exits 0 only when the call returns `0.0`.
const std = @import("std");
const base = @import("base");
const eval = @import("eval");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error ||
    eval.RuntimeHostEnv.LeakError || error{ TestUnexpectedResult, TestExpectedEqual };

const app_body =
    \\Chain := [End, Link(Chain)].{
    \\    depth = |c| match c {
    \\        End => 0
    \\        Link(inner) => inner.depth()
    \\    }
    \\}
    \\
    \\main! = |_args| {
    \\    chain = Chain.End
    \\    get = || chain.depth()
    \\    if get().to_str() == "0.0" { Ok({}) } else { Err(Exit(1)) }
    \\}
;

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
        std.log.err("issue 14356 app run failed: {s}", .{@errorName(err)});
        return error.TestUnexpectedResult;
    };
}

test "issue 14356: a lambda calls an unannotated recursive method returning a number literal (specialized)" {
    try harness.runLoweredInspection(app_body, .{ .specialization_strategy = base.SpecializationStrategy.lss }, expectAppRuns);
}

test "issue 14356: a lambda calls an unannotated recursive method returning a number literal (boxy)" {
    try harness.runLoweredInspection(app_body, .{ .specialization_strategy = base.SpecializationStrategy.boxy }, expectAppRuns);
}

/// Each app exits 0 only when every call returns its literal at both types
/// it is used at.
fn expectRunsUnderBothStrategies(source: []const u8) harness.LowerToLirHarnessError!void {
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        try harness.runLoweredInspection(source, .{ .specialization_strategy = strategy }, expectAppRuns);
    }
}

test "issue 14356: mutually recursive methods forward a number literal through a generic function" {
    try expectRunsUnderBothStrategies(
        \\A := [EndA, LinkA(B)].{
        \\    size = |c| match c {
        \\        EndA => 3
        \\        LinkA(inner) => inner.count()
        \\    }
        \\}
        \\
        \\B := [EndB, LinkB(A)].{
        \\    count = |c| match c {
        \\        EndB => 5
        \\        LinkB(inner) => inner.size()
        \\    }
        \\}
        \\
        \\measure = |{}| A.LinkA(B.LinkB(A.LinkA(B.EndB))).size()
        \\
        \\main! = |_args| {
        \\    if measure({}) == 5.U8 and measure({}) == 5.I64 { Ok({}) } else { Err(Exit(1)) }
        \\}
    );
}

test "issue 14356: a recursive method returns a polymorphic constant through a generic function" {
    try expectRunsUnderBothStrategies(
        \\empty = []
        \\
        \\Chain := [End, Link(Chain)].{
        \\    items = |c| match c {
        \\        End => empty
        \\        Link(inner) => inner.items()
        \\    }
        \\}
        \\
        \\collect = |{}| Chain.Link(Chain.End).items()
        \\
        \\main! = |_args| {
        \\    if collect({}).append(1.U8) == [1] and collect({}).append("x") == ["x"] { Ok({}) } else { Err(Exit(1)) }
        \\}
    );
}

test "issue 14356: a recursive method of a local type returns a number literal through a generic function" {
    try expectRunsUnderBothStrategies(
        \\measure = |{}| {
        \\    Chain := [End, Link(Chain)].{
        \\        depth = |c| match c {
        \\            End => 6
        \\            Link(inner) => inner.depth()
        \\        }
        \\    }
        \\    Chain.Link(Chain.End).depth()
        \\}
        \\
        \\main! = |_args| {
        \\    if measure({}) == 6.U8 and measure({}) == 6.I64 { Ok({}) } else { Err(Exit(1)) }
        \\}
    );
}

test "issue 14356: a recursive method bound to a procedure alias returns a number literal" {
    try expectRunsUnderBothStrategies(
        \\walk = |c| match c {
        \\    End => 9
        \\    Link(inner) => inner.depth()
        \\}
        \\
        \\Chain := [End, Link(Chain)].{
        \\    depth = walk
        \\}
        \\
        \\measure = |{}| Chain.Link(Chain.End).depth()
        \\
        \\main! = |_args| {
        \\    if measure({}) == 9.U8 and measure({}) == 9.I64 { Ok({}) } else { Err(Exit(1)) }
        \\}
    );
}
