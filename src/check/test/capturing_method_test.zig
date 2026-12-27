//! Tests for the rule that a method of a type declared in a function body
//! never captures a value of that function body.

const std = @import("std");
const TestEnv = @import("./TestEnv.zig");

const capture_title = "Method Captures a Local Value";

/// Expect one capture report per entry of `references`, in order, each
/// highlighting that source text and naming the value it reaches.
fn expectCapturesAt(source: []const u8, references: []const []const u8, captured: []const []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    const titles = try std.testing.allocator.alloc([]const u8, references.len);
    defer std.testing.allocator.free(titles);
    @memset(titles, capture_title);
    try test_env.assertTypeErrorTitles(titles);
    const idents = test_env.module_env.getIdentStoreConst();
    for (test_env.checker.problems.problems.items, references, captured) |problem, reference, value| {
        const capture = problem.capturing_method;
        try std.testing.expectEqualStrings(reference, source[capture.region.start.offset..capture.region.end.offset]);
        try std.testing.expectEqualStrings(value, idents.getText(capture.captured_name));
    }
}

fn expectNoErrors(source: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "method using a value of the enclosing body is reported at the use" {
    try expectCapturesAt(
        \\make = |n| {
        \\    offset = n * 2
        \\    Counter := { count : U64 }.{
        \\        value = |counter| counter.count + offset
        \\    }
        \\    Counter.{ count: n }.value()
        \\}
    , &.{"offset"}, &.{"offset"});
}

test "method using a parameter of the enclosing function is reported" {
    try expectCapturesAt(
        \\make = |offset, n| {
        \\    Counter := { count : U64 }.{
        \\        value = |counter| counter.count + offset
        \\    }
        \\    Counter.{ count: n }.value()
        \\}
    , &.{"offset"}, &.{"offset"});
}

test "each enclosing value a method uses is reported once, at its first use" {
    try expectCapturesAt(
        \\make = |offset, scale, n| {
        \\    Counter := { count : U64 }.{
        \\        value = |counter| counter.count * scale + offset + scale
        \\    }
        \\    Counter.{ count: n }.value()
        \\}
    , &.{ "scale", "offset" }, &.{ "scale", "offset" });
}

test "closure inside a method using an enclosing value is reported" {
    try expectCapturesAt(
        \\make = |offset, n| {
        \\    Counter := { count : U64 }.{
        \\        value = |counter| {
        \\            add = |x| x + offset
        \\            add(counter.count)
        \\        }
        \\    }
        \\    Counter.{ count: n }.value()
        \\}
    , &.{"offset"}, &.{"offset"});
}

test "method calling a local function that captures is reported at the call" {
    try expectCapturesAt(
        \\make = |offset, n| {
        \\    shift = |x| x + offset
        \\    Counter := { count : U64 }.{
        \\        value = |counter| shift(counter.count)
        \\    }
        \\    Counter.{ count: n }.value()
        \\}
    , &.{"shift"}, &.{"offset"});
}

test "method calling a local function that captures through another is reported" {
    try expectCapturesAt(
        \\make = |offset, n| {
        \\    shift = |x| x + offset
        \\    twice = |x| shift(shift(x))
        \\    Counter := { count : U64 }.{
        \\        value = |counter| twice(counter.count)
        \\    }
        \\    Counter.{ count: n }.value()
        \\}
    , &.{"twice"}, &.{"offset"});
}

test "method bound to a capturing local function is reported at the binding" {
    try expectCapturesAt(
        \\make = |offset, n| {
        \\    helper = |c| c.count + offset
        \\    alias = helper
        \\    Counter := { count : U64 }.{
        \\        value = alias
        \\    }
        \\    Counter.{ count: n }.value()
        \\}
    , &.{"alias"}, &.{"offset"});
}

test "associated value that is no local procedure may use an enclosing value" {
    try expectNoErrors(
        \\make = |offset| {
        \\    Counter := { count : U64 }.{
        \\        start = Counter.{ count: offset }
        \\    }
        \\    Counter.start.count
        \\}
    );
}

test "capturing to_inspect is reported" {
    try expectCapturesAt(
        \\describe = |offset, n| {
        \\    Counter := { count : U64 }.{
        \\        to_inspect : Counter -> Str
        \\        to_inspect = |counter| (counter.count + offset).to_str()
        \\    }
        \\    Str.inspect(Counter.{ count: n })
        \\}
    , &.{"offset"}, &.{"offset"});
}

test "method calling a capturing sibling method reports only the sibling" {
    try expectCapturesAt(
        \\make = |offset, n| {
        \\    Counter := { count : U64 }.{
        \\        value : Counter -> U64
        \\        value = |counter| Counter.helper(counter) + counter.helper()
        \\        helper : Counter -> U64
        \\        helper = |counter| counter.count + offset
        \\    }
        \\    Counter.{ count: n }.value()
        \\}
    , &.{"offset"}, &.{"offset"});
}

test "methods may use their own parameters and locals, top-level values, sibling methods, and local functions that capture nothing" {
    var test_env = try TestEnv.init("Test",
        \\base = 10
        \\
        \\make = |n| {
        \\    double = |x| x * 2
        \\    Counter := { count : U64 }.{
        \\        value : Counter -> U64
        \\        value = |counter| {
        \\            local = counter.count + base
        \\            inner = |y| y + local
        \\            double(inner(1)) + counter.helper()
        \\        }
        \\        helper : Counter -> U64
        \\        helper = |counter| counter.count + 1
        \\    }
        \\    Counter.{ count: n }.value()
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 3), test_env.checker.promotedLocalProcedures().len);
}

test "a method and a local function it calls read local names for functions and constants" {
    var test_env = try TestEnv.init("Test",
        \\helper = |x| x
        \\limit = 5.U64
        \\
        \\make = |n| {
        \\    again = helper
        \\    chained = again
        \\    most = limit
        \\    call = |x| chained(x)
        \\    Counter := { count : U64 }.{
        \\        value = |counter| later(call(again(counter.count + most)))
        \\        later = chained
        \\    }
        \\    Counter.{ count: n }
        \\}
        \\main = make(1).value()
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try test_env.assertDefType("main", "U64");
    try std.testing.expectEqual(@as(usize, 2), test_env.checker.promotedLocalProcedures().len);
}

test "a local name's annotation holds where a method reads the name" {
    var test_env = try TestEnv.init("Test",
        \\helper = |x| x
        \\
        \\make = |n| {
        \\    again : U8 -> U8
        \\    again = helper
        \\    renamed = again
        \\    Counter := { count : U64 }.{
        \\        early = |_counter| (again(0), later(1))
        \\        later : U16 -> U16
        \\        later = helper
        \\        value = |counter| (renamed(2), helper(counter.count))
        \\    }
        \\    Counter.{ count: n }
        \\}
        \\main = (make(1).early(), make(1).value())
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try test_env.assertDefType("main", "((U8, U16), (U8, U64))");
}

test "a method using a local name against its annotation is a type mismatch" {
    var test_env = try TestEnv.init("Test",
        \\helper = |x| x
        \\
        \\make = |n| {
        \\    again : U8 -> U8
        \\    again = helper
        \\    Counter := { count : U64 }.{
        \\        value : Counter -> U8
        \\        value = |counter| again(counter.count)
        \\    }
        \\    Counter.{ count: n }
        \\}
    );
    defer test_env.deinit();

    try test_env.assertOneTypeError("Type Mismatch");
}

test "method naming an enclosing type variable captures nothing" {
    var test_env = try TestEnv.init("Test",
        \\wrap : a -> List(a)
        \\wrap = |x| {
        \\    Holder := { v : a }.{
        \\        get : Holder -> a
        \\        get = |h| h.v
        \\    }
        \\    [Holder.{ v: x }.get()]
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.promotedLocalProcedures().len);
}

test "a method that uses a local name for a function is promoted like one naming the function" {
    var test_env = try TestEnv.init("Test",
        \\make = |n| {
        \\    wrap = |v| [v]
        \\    name = wrap
        \\    again = name
        \\    T := [T(U64)].{
        \\        key = |T(k)| (again(k), T.size(["q"]))
        \\        size = List.len
        \\    }
        \\    T.T(n).key()
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 2), test_env.checker.promotedLocalProcedures().len);
}

test "a method that uses a name annotated with an enclosing type variable is not promoted" {
    var test_env = try TestEnv.init("Test",
        \\make : a -> U64
        \\make = |x| {
        \\    count : List(a) -> U64
        \\    count = List.len
        \\    T := [T(U64)].{
        \\        size = |T(k), items| count(items) + k
        \\    }
        \\    T.T(1).size([x])
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.promotedLocalProcedures().len);
}

test "ordinary local functions and closures may capture" {
    try expectNoErrors(
        \\make = |offset, n| {
        \\    shift = |x| x + offset
        \\    twice = |x| shift(shift(x))
        \\    Counter := { count : U64 }.{
        \\        value = |counter| counter.count + 1
        \\    }
        \\    c = Counter.{ count: n }
        \\    adder = |x| x + c.value() + offset
        \\    twice(adder(n))
        \\}
    );
}

test "a value of a function-body type may leave its block" {
    try expectNoErrors(
        \\make = |n| {
        \\    Counter := { count : U64 }.{
        \\        value = |counter| counter.count + 1
        \\    }
        \\    Counter.{ count: n }
        \\}
        \\
        \\main = make(1).value()
    );
}

test "method calling a sibling that names a function from another module or the top level is accepted" {
    try expectNoErrors(
        \\top = |n| n + 1
        \\run = |x| {
        \\    trim = Str.trim
        \\    T := { n : U64 }.{
        \\        size = List.len
        \\        next = top
        \\        clean = trim
        \\        all = |t| (T.size(["a"]), T.next(t.n), T.clean(" b "))
        \\    }
        \\    T.{ n: x }.all()
        \\}
    );
}

/// Expect exactly the reports `titles` names, in order.
fn expectTitles(source: []const u8, titles: []const []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(titles);
}

test "an enclosing value a method uses only inside a rejected expression is reported" {
    try expectTitles(
        \\make = |n| {
        \\    Counter := [Counter].{
        \\        value = |_| n.foo
        \\    }
        \\    _ = n + 1.U64
        \\    Counter.Counter.value()
        \\}
    , &.{ "Type Mismatch", capture_title });
}

test "an enclosing value a local function uses only inside a rejected expression is reported at the method" {
    try expectTitles(
        \\make = |n| {
        \\    shift = |_| n.foo
        \\    Counter := [Counter].{
        \\        value = |_| shift(1)
        \\    }
        \\    _ = n + 1.U64
        \\    Counter.Counter.value()
        \\}
    , &.{ "Type Mismatch", capture_title });
}

test "a rejected expression reading only names the method binds captures nothing" {
    try expectTitles(
        \\make = |n| {
        \\    Counter := [Counter].{
        \\        value = |_, pair| {
        \\            (left, right) = pair
        \\            match left {
        \\                other => (other + 1.U64).foo + (right + 1.U64).bar
        \\            }
        \\        }
        \\    }
        \\    _ = n + 1.U64
        \\    Counter.Counter.value((1.U64, 2.U64))
        \\}
    , &.{ "Type Mismatch", "Type Mismatch" });
}

test "a method calling a rejected local function that captures nothing is not a capture" {
    try expectTitles(
        \\make = |n| {
        \\    broken = |_| 1.U64.foo
        \\    Counter := [Counter].{
        \\        value = |_| broken(1)
        \\    }
        \\    _ = n + 1.U64
        \\    Counter.Counter.value()
        \\}
    , &.{"Type Mismatch"});
}

test "a declaration with no implementation is no value a method captures, directly or through a local function" {
    try expectTitles(
        \\make = |n| {
        \\    d : U64
        \\    shift = |x| x + d
        \\    Counter := [Counter].{
        \\        value = |_| shift(1)
        \\        direct = |_| d
        \\    }
        \\    _ = n + 1.U64
        \\    Counter.Counter.value() + Counter.Counter.direct()
        \\}
    , &.{ "Declaration Has No Value", "Reference Has No Value", "Reference Has No Value" });
}
