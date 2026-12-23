//! Local values that refer to themselves through a function they hold, bound
//! by each form of declaration and read at run time or from a constant.
//!
//! Every program runs under both specialization strategies and exits 0 only
//! when it computes the right result.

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
}

fn expectRuns(app: []const u8) harness.LowerToLirHarnessError!void {
    try harness.runLoweredInspection(app, .{ .specialization_strategy = .boxy }, expectExitZero);
    try harness.runLoweredInspection(app, .{ .specialization_strategy = .lss }, expectExitZero);
}

fn expectExitZero(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    runApp(lowered) catch return error.TestUnexpectedResult;
}

test "recursive local value: a call returning its argument" {
    try expectRuns(
        \\same = |f| f
        \\
        \\main! = |args| {
        \\    k = args.len()
        \\    count = same(|n| if n == k { 0.U64 } else { count(n - 1) + 1 })
        \\    if count(k + 4) == 4 Ok({}) else Err(Exit(1))
        \\}
    );
}

test "recursive local value: a method call" {
    try expectRuns(
        \\Wrap := [Wrap].{
        \\    keep : Wrap, (U64 -> U64) -> (U64 -> U64)
        \\    keep = |_, f| |n| f(n)
        \\}
        \\
        \\main! = |args| {
        \\    k = args.len()
        \\    w = Wrap.Wrap
        \\    count : U64 -> U64
        \\    count = w.keep(|n| if n == k { 0 } else { count(n - 1) + 1 })
        \\    if count(k + 4) == 4 Ok({}) else Err(Exit(1))
        \\}
    );
}

test "recursive local value: a destructured call given mutually recursive functions" {
    try expectRuns(
        \\both : (U64 -> Bool), (U64 -> Bool) -> { even : U64 -> Bool, odd : U64 -> Bool }
        \\both = |even, odd| { even, odd }
        \\
        \\main! = |args| {
        \\    k = args.len()
        \\    { even, odd } = both(
        \\        |x| if x == k Bool.True else odd(x - 1),
        \\        |x| if x == k Bool.False else even(x - 1),
        \\    )
        \\    if even(k + 4) and !odd(k + 4) Ok({}) else Err(Exit(1))
        \\}
    );
}

test "recursive local value: a call in each branch of an if" {
    try expectRuns(
        \\same = |f| f
        \\
        \\main! = |args| {
        \\    k = args.len()
        \\    count = if k == 0 { same(|n| if n == 0 { 0.U64 } else { count(n - 1) + 1 }) } else { same(|_| 9) }
        \\    if count(4) == 4 Ok({}) else Err(Exit(1))
        \\}
    );
}

test "recursive local value: nested calls" {
    try expectRuns(
        \\same = |f| f
        \\
        \\main! = |args| {
        \\    k = args.len()
        \\    count = same(same(|n| if n == k { 0.U64 } else { [n].fold(0, |acc, m| acc + count(m - 1)) + 1 }))
        \\    if count(k + 4) == 4 Ok({}) else Err(Exit(1))
        \\}
    );
}

test "recursive local value: a call that never returns" {
    try expectRuns(
        \\never : ({} -> []) -> []
        \\never = |f| f({})
        \\
        \\pick = |args| {
        \\    if args.len() == 0 { 3.U64 } else {
        \\        x : []
        \\        x = never(|{}| x)
        \\        _ = x
        \\        4
        \\    }
        \\}
        \\
        \\main! = |args| if pick(args) == 3 Ok({}) else Err(Exit(1))
    );
}

test "recursive local value: a destructured call that never returns" {
    try expectRuns(
        \\never : ({} -> []) -> (U64, [])
        \\never = |f| (1, f({}))
        \\
        \\pick = |args| {
        \\    if args.len() == 0 { 3.U64 } else {
        \\        (_, x) = never(|{}| x)
        \\        _ = x
        \\        4
        \\    }
        \\}
        \\
        \\main! = |args| if pick(args) == 3 Ok({}) else Err(Exit(1))
    );
}

test "recursive local value: a lambda capturing a generic value" {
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

test "recursive local value: a constant function capturing a generic value" {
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

test "recursive local value: a constant function made by a call" {
    try expectRuns(
        \\same = |f| f
        \\
        \\make = |k| {
        \\    count = same(|n| if n == 0 { k } else { count(n - 1) + 1 })
        \\    count
        \\}
        \\
        \\c = make(7.U64)
        \\
        \\main! = |_args| if c(4) == 11 Ok({}) else Err(Exit(1))
    );
}

test "recursive local value: a constant record holding one function twice" {
    try expectRuns(
        \\id = |x| x
        \\
        \\make = |items| {
        \\    total = id(|n| if n == 0 { items.len() } else { total(n - 1) + n })
        \\    { a: total, b: total, items }
        \\}
        \\
        \\counter : { a : U64 -> U64, b : U64 -> U64, items : List(Str) }
        \\counter = make(["a long enough string to be on the heap", "b"])
        \\
        \\main! = |_args| if (counter.a)(4) + (counter.b)(1) + counter.items.len() == 17 Ok({}) else Err(Exit(1))
    );
}

test "recursive local value: a constant record of mutually recursive functions" {
    try expectRuns(
        \\make : U64 -> { even : U64 -> Bool, odd : U64 -> Bool }
        \\make = |k| {
        \\    { even, odd } = {
        \\        even: |x| if x == k Bool.True else odd(x - 1),
        \\        odd: |x| if x == k Bool.False else even(x - 1),
        \\    }
        \\    { even, odd }
        \\}
        \\
        \\p : { even : U64 -> Bool, odd : U64 -> Bool }
        \\p = make(2)
        \\
        \\main! = |_args| if (p.even)(6) and !(p.odd)(6) Ok({}) else Err(Exit(1))
    );
}

test "recursive local value: a constant nominal value holding itself" {
    try expectRuns(
        \\Thing := { call : {} -> [Again(Thing), Done], name : Str }
        \\
        \\make : Str -> Thing
        \\make = |name| {
        \\    thing : Thing
        \\    thing = { call: |{}| Again(thing), name: name.concat("!") }
        \\    thing
        \\}
        \\
        \\t : Thing
        \\t = make("a long enough string to be on the heap")
        \\
        \\main! = |_args| match (t.call)({}) {
        \\    Again(next) => if next.name == t.name Ok({}) else Err(Exit(1))
        \\    Done => Err(Exit(2))
        \\}
    );
}

test "recursive local value: a constant list holding one polymorphic function twice" {
    try expectRuns(
        \\same = |f| f
        \\
        \\make : a, U64 -> List(U64 -> List(a))
        \\make = |x, k| {
        \\    count = same(|n| if n == k { [x] } else { count(n - 1).append(x) })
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
