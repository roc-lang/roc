//! Tests for the rule that a recursive function is defined either at the top
//! level or as a plain lambda (design.md "Recursive Definitions").

const std = @import("std");
const TestEnv = @import("./TestEnv.zig");

/// Definitions the bodies under test use.
const helpers =
    \\same = |f| f
    \\
    \\both = |f, _tag| f
    \\
    \\Wrap := [Wrap].{
    \\    keep : Wrap, (U64 -> U64) -> (U64 -> U64)
    \\    keep = |_, f| |n| f(n)
    \\}
    \\
    \\log! : U64 => {}
    \\
    \\effectful! : (U64 -> U64) => (U64 -> U64)
    \\effectful! = |f| {
    \\    log!(0)
    \\    f
    \\}
    \\
;

/// Expect a function body holding only `definition` to have one error, whose
/// report has this title and contains each of `expected` and none of
/// `unexpected`.
fn expectReport(definition: []const u8, title: []const u8, expected: []const []const u8, unexpected: []const []const u8) TestEnv.TestEnvError!void {
    const source = try std.mem.concat(std.testing.allocator, u8, &.{ helpers, "main! = |x| {\n    ", definition, "\n    x\n}\n" });
    defer std.testing.allocator.free(source);
    try expectSourceReport(source, title, expected, unexpected);
}

fn expectSourceReport(source: []const u8, title: []const u8, expected: []const []const u8, unexpected: []const []const u8) TestEnv.TestEnvError!void {
    errdefer std.debug.print("in:\n{s}\n", .{source});
    var test_env = try TestEnv.initHosted("Test", source);
    defer test_env.deinit();

    const message = try test_env.allocOneTypeErrorMsg(title);
    defer test_env.gpa.free(message);
    errdefer std.debug.print("reported:\n{s}\n", .{message});
    for (expected) |text| try std.testing.expect(std.mem.find(u8, message, text) != null);
    for (unexpected) |text| try std.testing.expect(std.mem.find(u8, message, text) == null);
}

fn expectNoErrors(source: []const u8) TestEnv.TestEnvError!void {
    errdefer std.debug.print("in:\n{s}\n", .{source});
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "issue 14354: a local function made by a call is invalid recursion" {
    // https://github.com/roc-lang/roc/issues/14354
    try expectSourceReport(
        \\same = |f| f
        \\
        \\main! = |_args| {
        \\    count = same(|n| if n == 0 { 0.U64 } else { count(n - 1) + 1 })
        \\    if count(4) == 4 Ok({}) else Err(Exit(1))
        \\}
    , "Invalid Recursion", &.{
        "but it is not defined using a plain lambda.",
        "Recursive functions must always be defined either at the top level or as plain lambdas.",
        "count = |arg| same(|n| if n == 0 { 0.U64 } else { count(n - 1) + 1 })(arg)",
    }, &.{});
    try expectSourceReport(
        \\memo : (U64 -> U64) -> (U64 -> U64)
        \\memo = |f| |n| f(n)
        \\
        \\main! = |_args| {
        \\    fib : U64 -> U64
        \\    fib = memo(|n| if n < 2 { n } else { fib(n - 1) + fib(n - 2) })
        \\    if fib(10) == 55 Ok({}) else Err(Exit(1))
        \\}
    , "Invalid Recursion", &.{"fib = |arg| memo(|n| if n < 2 { n } else { fib(n - 1) + fib(n - 2) })(arg)"}, &.{});
}

test "issue 14355: a constant holding a local function made by a call is invalid recursion" {
    // https://github.com/roc-lang/roc/issues/14355
    try expectSourceReport(
        \\same = |f| f
        \\
        \\make = |k| {
        \\    count = same(|n| if n == 0 { k } else { count(n - 1) + 1 })
        \\    count
        \\}
        \\
        \\c = make(7.U64)
        \\
        \\main! = |_args| {
        \\    if c(4) == 11 Ok({}) else Err(Exit(1))
        \\}
    , "Invalid Recursion", &.{"count = |arg| same(|n| if n == 0 { k } else { count(n - 1) + 1 })(arg)"}, &.{});
    try expectSourceReport(
        \\id = |x| x
        \\
        \\make = |items| {
        \\    total = id(|n| if n == 0 { items.len() } else { total(n - 1) + n })
        \\    { a: total }
        \\}
        \\
        \\counter : { a : U64 -> U64 }
        \\counter = make(["a"])
        \\
        \\main! = |_args| {
        \\    if (counter.a)(4) == 11 Ok({}) else Err(Exit(1))
        \\}
    , "Invalid Recursion", &.{"total = |arg| id("}, &.{});
}

test "issue 11992: a local value holding a function that refers to it is a recursive value" {
    // https://github.com/roc-lang/roc/issues/11992
    try expectSourceReport(
        \\Thing := { call : {} -> [Again(Thing), Done] }
        \\
        \\main! = |_args| {
        \\    thing : Thing
        \\    thing = { call: |{}| Again(thing) }
        \\    match (thing.call)({}) {
        \\        Again(_) => Ok({})
        \\        Done => Err(Exit(1))
        \\    }
        \\}
    , "Recursive Value", &.{
        "references itself, but it is not a function:",
        "Only functions may refer to themselves.",
    }, &.{"Tip"});
}

test "invalid recursion: the tip repeats the definition around the function's own arguments" {
    // Several arguments are numbered, and none need no name.
    try expectReport("add = same(|a, b| if a == 0.U64 b else add(a - 1, b + 1.U64))", "Invalid Recursion", &.{
        "passes its arguments on",
        "add = |arg1, arg2| same(|a, b| if a == 0.U64 b else add(a - 1, b + 1.U64))(arg1, arg2)",
    }, &.{});
    try expectReport("zero = same(|| if x zero() else 1.U64)", "Invalid Recursion", &.{
        "in a lambda that calls it",
        "zero = || same(|| if x zero() else 1.U64)()",
    }, &.{});
    // The new argument avoids names the module uses.
    try expectReport("count = same(|arg| if arg == 0.U64 0.U64 else count(arg - 1))", "Invalid Recursion", &.{
        "count = |arg1| same(|arg| if arg == 0.U64 0.U64 else count(arg - 1))(arg1)",
    }, &.{});
    // Anything but a call of a name is parenthesized to be called.
    try expectReport("keep = Wrap.Wrap.keep(|n| if n == 0 0 else keep(n - 1))", "Invalid Recursion", &.{
        "keep = |arg| (Wrap.Wrap.keep(|n| if n == 0 0 else keep(n - 1)))(arg)",
    }, &.{});
    try expectReport("step = if x { |_| 7.U64 } else { |m| if m == 0.U64 0.U64 else step(m - 1) }", "Invalid Recursion", &.{
        "step = |arg| (if x { |_| 7.U64 } else { |m| if m == 0.U64 0.U64 else step(m - 1) })(arg)",
    }, &.{});
}

test "invalid recursion: the tip names an associated item as its definition does" {
    try expectReport(
        \\Local := [A].{
        \\        count = same(|n| if n == 0.U64 0.U64 else Local.count(n - 1))
        \\    }
    , "Invalid Recursion", &.{" count = |arg| same(|n| if n == 0.U64 0.U64 else Local.count(n - 1))(arg)"}, &.{});
}

test "invalid recursion: an associated item refers to itself through its type or by its own name" {
    try expectReport(
        \\Local := [A].{
        \\        count = same(|n| if n == 0.U64 0.U64 else count(n - 1))
        \\    }
    , "Invalid Recursion", &.{"calls itself"}, &.{});
    try expectReport(
        \\Local := [A].{
        \\        Inner := [B].{
        \\            count = same(|n| if n == 0.U64 0.U64 else Local.Inner.count(n - 1))
        \\        }
        \\    }
    , "Invalid Recursion", &.{"calls itself"}, &.{});
    try expectReport(
        \\Local := [A].{
        \\        Inner := [B].{
        \\            count = same(|n| if n == 0.U64 0.U64 else Inner.count(n - 1))
        \\        }
        \\    }
    , "Invalid Recursion", &.{"calls itself"}, &.{});
}

test "invalid recursion: the tip stands in for a definition of several lines" {
    try expectReport(
        \\lines = both(
        \\        |n| if n == 0.U64 0.U64 else lines(n - 1),
        \\        "tag",
        \\    )
    , "Invalid Recursion", &.{ "lines = |arg| (...)(arg)", "stands for the current definition." }, &.{});
}

test "invalid recursion: there is no tip when wrapping the definition would change the program" {
    // The definition's effect would run again at each call.
    try expectReport("count = effectful!(|n| if n == 0 0 else count(n - 1))", "Invalid Recursion", &.{"calls itself"}, &.{"Tip"});
    // The definition returns from the function around it.
    try expectReport("count = same(if x { return x } else { |n| if n == 0.U64 0.U64 else count(n - 1) })", "Invalid Recursion", &.{"calls itself"}, &.{"Tip"});
    // The definition binds another name too.
    try expectReport("(f, _n) = (|m| if m == 0.U64 0.U64 else f(m - 1), 41.U64)", "Invalid Recursion", &.{"refers to itself"}, &.{"Tip"});
}

test "invalid recursion: a function's return inside the definition keeps the tip" {
    try expectReport("count = same(|n| { if n == 0.U64 { return 0.U64 } count(n - 1) })", "Invalid Recursion", &.{"Tip"}, &.{});
}

test "invalid recursion: a function that is mentioned but not called refers to itself" {
    try expectReport("total = same(|ns| if ns.is_empty() 0.U64 else [ns.drop_first(1)].map(total).sum())", "Invalid Recursion", &.{"refers to itself"}, &.{"calls itself"});
}

test "recursive value: a name bound beside the function that refers to it" {
    try expectReport("(f, n) = (|{}| n + 1, 41.U64)\n    _ = f", "Recursive Value", &.{"references itself"}, &.{});
}

test "recursive definitions: each name is reported once, at its first reference, in source order" {
    var test_env = try TestEnv.init("Test",
        \\same = |f| f
        \\
        \\main = |x| {
        \\    fib = same(|n| if n < 2.U64 n else fib(n - 1) + fib(n - 2))
        \\    (even, odd) = (|m| if m == 0.U64 True else odd(m - 1), |m| if m == 0.U64 False else even(m - 1))
        \\    pair = (|{}| pair, x)
        \\    _ = (fib, even, odd, pair)
        \\    x
        \\}
    );
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{ "Invalid Recursion", "Invalid Recursion", "Invalid Recursion", "Recursive Value" });
}

test "recursive definitions: plain lambdas and top-level definitions are accepted" {
    try expectNoErrors(
        \\same = |f| f
        \\
        \\Thing := { call : {} -> [Again(Thing), Done] }
        \\
        \\top = same(|n| if n == 0.U64 0.U64 else top(n - 1) + 1)
        \\
        \\thing : Thing
        \\thing = { call: |{}| Again(thing) }
        \\
        \\Counter := [Counter].{
        \\    count = same(|n| if n == 0.U64 0.U64 else Counter.count(n - 1) + 1)
        \\}
        \\
        \\main = |x| {
        \\    plain = |n| if n == 0.U64 x else plain(n - 1) + 1
        \\    parenthesized = (|n| if n == 0.U64 x else parenthesized(n - 1) + 1)
        \\    made = same(|n| {
        \\        again = |m| if m == 0.U64 n else again(m - 1)
        \\        again(x)
        \\    })
        \\    plain(1) + parenthesized(2) + made(3) + top(4) + Counter.count(5)
        \\}
    );
}
