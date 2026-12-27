//! Recursive local lambdas that capture values of the function around them,
//! read at run time or from a constant.
//!
//! Every program runs under both specialization strategies, exits 0 only when
//! it computes the right result, and frees everything it allocates.

const std = @import("std");
const lir = @import("lir");
const eval = @import("eval");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = lir.LirStore.GuardedList;
const RunError = std.mem.Allocator.Error || eval.LirInterpreter.Error || error{ TestUnexpectedResult, TestExpectedEqual };

fn runApp(lowered: *const lir.CheckedPipeline.LoweredProgram) RunError!void {
    var host = eval.RuntimeHostEnv.init(std.testing.allocator);
    defer host.deinit();
    const program = &lowered.lir_result;
    var static_data = try harness.interpreterStaticData(lowered);
    defer if (static_data) |*data| data.deinit();
    var static_strings = try eval.LirInterpreter.buildStaticStrings(std.testing.allocator, &program.store);
    defer static_strings.deinit();
    var interpreter = try eval.LirInterpreter.init(std.testing.allocator, &program.store, &program.layouts, static_strings.view(), host.get_ops());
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
    _ = try interpreter.eval(.{ .proc_id = root_id, .arg_layouts = &.{arg_layout}, .ret_layout = root.ret_layout, .arg_ptr = @ptrCast(&empty_args), .ret_ptr = @ptrCast(&exit_code) });
    try std.testing.expectEqual(@as(i8, 0), exit_code);
    try std.testing.expectEqual(@as(usize, 0), host.live_count);
}

fn expectRuns(app: []const u8) harness.LowerToLirHarnessError!void {
    try harness.runLoweredInspection(app, .{ .specialization_strategy = .boxy }, expectExitZero);
    try harness.runLoweredInspection(app, .{ .specialization_strategy = .lss }, expectExitZero);
}

fn expectExitZero(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    runApp(lowered) catch return error.TestUnexpectedResult;
}

test "recursive local lambda: a lambda capturing a generic value" {
    try expectRuns(
        \\make = |k| {
        \\    count = |n| if n == 0 { k } else { count(n - 1) + 1 }
        \\    count
        \\}
        \\
        \\main! = |args| {
        \\    f = make(args.len() + 7)
        \\    if f(4) == 11 Ok({}) else Err(Exit(1))
        \\}
    );
}

test "recursive local lambda: a constant function capturing a generic value" {
    try expectRuns(
        \\make = |k| {
        \\    count = |n| if n == 0 { k } else { count(n - 1) + 1 }
        \\    count
        \\}
        \\
        \\c = make(7.U64)
        \\
        \\main! = |_args| if c(4) == 11 Ok({}) else Err(Exit(1))
    );
}

test "recursive local lambda: a constant record holding one lambda twice" {
    try expectRuns(
        \\make = |items| {
        \\    total = |n| if n == 0 { items.len() } else { total(n - 1) + n }
        \\    { a: total, b: total, items }
        \\}
        \\
        \\counter : { a : U64 -> U64, b : U64 -> U64, items : List(Str) }
        \\counter = make(["a long enough string to be on the heap", "b"])
        \\
        \\main! = |_args| if (counter.a)(4) + (counter.b)(1) + counter.items.len() == 17 Ok({}) else Err(Exit(1))
    );
}

test "recursive local lambda: a constant list holding one polymorphic lambda twice" {
    try expectRuns(
        \\make : a, U64 -> List(U64 -> List(a))
        \\make = |x, k| {
        \\    count = |n| if n == k { [x] } else { count(n - 1).append(x) }
        \\    [count, count]
        \\}
        \\
        \\cs : List(U64 -> List(Str))
        \\cs = make("a long enough string to be on the heap", 2)
        \\
        \\main! = |_args| match cs {
        \\    [f, g] => if f(4).len() + g(3).len() == 5 Ok({}) else Err(Exit(1))
        \\    _ => Err(Exit(2))
        \\}
    );
}
