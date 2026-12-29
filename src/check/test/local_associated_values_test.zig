//! Values in the associated block of a type declared in a function body may read
//! one another in any order, so long as no value needs itself to be computed.
const TestEnv = @import("TestEnv.zig");

const circular = "Circular Value Definition";

fn expectTitles(source: []const u8, expected: []const []const u8) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertTypeErrorTitles(expected);
}

test "local associated values: two values reading each other are circular" {
    try expectTitles(
        \\offset = |m| {
        \\    C := [C(U64)].{
        \\        a = C.b + m
        \\        b = C.a + m
        \\    }
        \\    C.a
        \\}
    , &.{ circular, circular });
}

test "local associated values: two values reading each other through an alias are circular" {
    try expectTitles(
        \\offset = |m| {
        \\    C := [C(U64)].{
        \\        Self : C
        \\        a = Self.b + m
        \\        b = Self.a + m
        \\    }
        \\    C.a
        \\}
    , &.{ circular, circular });
}

test "local associated values: a value reading itself through an alias is circular" {
    try expectTitles(
        \\offset = |m| {
        \\    C := [C(U64)].{
        \\        Self : C
        \\        a = Self.a + m
        \\    }
        \\    C.a
        \\}
    , &.{circular});
}

test "local associated values: two values naming each other as functions are circular" {
    try expectTitles(
        \\offset = |_m| {
        \\    C := [C(U64)].{
        \\        f = C.g
        \\        g = C.f
        \\    }
        \\    C.f
        \\}
    , &.{ circular, circular });
}

test "local associated values: two values whose functions call each other are circular" {
    try expectTitles(
        \\offset = |m| {
        \\    C := [C(U64)].{
        \\        a = { f: |n| if n == 0 { m } else { (C.b.f)(n - 1) } }
        \\        b = { f: |n| if n == 0 { m } else { (C.a.f)(n - 1) } }
        \\    }
        \\    (C.a.f)(3)
        \\}
    , &.{ circular, circular });
}

test "local associated values: a value whose function calls that value refers to itself" {
    try expectTitles(
        \\offset = |m| {
        \\    C := [C(U64)].{
        \\        a = { f: |n| if n == 0 { m } else { (C.a.f)(n - 1) } }
        \\    }
        \\    (C.a.f)(3)
        \\}
    , &.{"Recursive Value"});
}

test "local associated values: a value whose function calls that value through an alias refers to itself" {
    try expectTitles(
        \\offset = |m| {
        \\    C := [C(U64)].{
        \\        Self : C
        \\        a = { f: |n| if n == 0 { m } else { (Self.a.f)(n - 1) } }
        \\    }
        \\    (C.a.f)(3)
        \\}
    , &.{"Recursive Value"});
}

test "local associated values: a function made by a call that calls itself through an alias is invalid recursion" {
    try expectTitles(
        \\same = |f| f
        \\offset = |m| {
        \\    C := [C(U64)].{
        \\        Self : C
        \\        a = same(|n| if n == 0 { m } else { Self.a(n - 1) })
        \\    }
        \\    C.a(3)
        \\}
    , &.{"Invalid Recursion"});
}

test "local associated values: a value that dispatches to a method declared after it is accepted" {
    var env = try TestEnv.init("Test",
        \\run = |x| {
        \\    T := { n : U64 }.{
        \\        two = T.one.next()
        \\        one = T.{ n: x }
        \\        next = |t| T.{ n: t.n + 1 }
        \\    }
        \\    T.two.n
        \\}
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "local associated values: a dispatch to a later annotated method leaves the enclosing function generic" {
    var env = try TestEnv.init("Test",
        \\poly : a -> (U64, Str)
        \\poly = |x| {
        \\    T := [T(a)].{
        \\        step : T, U64 -> (U64, Str)
        \\        step = |t, n| (t.next(n), t.next("s"))
        \\        next : T, b -> b
        \\        next = |_, n| n
        \\    }
        \\    T.step(T.T(x), 3)
        \\}
        \\
        \\both = (poly("a"), poly(2.U8))
    );
    defer env.deinit();

    try env.assertNoErrors();
}

test "local associated values: methods calling each other leave the enclosing function generic" {
    var env = try TestEnv.init("Test",
        \\poly : a -> U64
        \\poly = |x| {
        \\    T := [T(a)].{
        \\        step : T, U64 -> U64
        \\        step = |t, n| if n == 0 { 0 } else { T.next(t, n) }
        \\        next = |t, n| T.step(t, n - 1) + 1
        \\    }
        \\    T.T(x).step(3)
        \\}
        \\
        \\both = (poly("a"), poly(2.U8))
    );
    defer env.deinit();

    try env.assertNoErrors();
}

test "local associated values: a use of a later annotated method is checked against its annotation" {
    try expectTitles(
        \\poly : a -> U64
        \\poly = |x| {
        \\    T := [T(a)].{
        \\        step : T -> U64
        \\        step = |t| t.next("s")
        \\        next : T, U64 -> U64
        \\        next = |_, n| n
        \\    }
        \\    T.step(T.T(x))
        \\}
    , &.{"Type Mismatch"});
}
