//! Tests for declarations with no implementation inside a function body: an
//! annotation-only declaration names no value, and a derived method of a type
//! declared there names a dispatch.

const TestEnv = @import("./TestEnv.zig");

const unused = "Declaration Has No Value";
const read = "Reference Has No Value";

fn expectTitles(source: []const u8, titles: []const []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(titles);
}

fn expectNoErrors(source: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "a local annotation-only declaration is reported once" {
    try expectTitles(
        \\make = |n| {
        \\    m = n + 1
        \\    d : U64
        \\    m
        \\}
    , &.{unused});
}

test "each read of a local annotation-only declaration is reported, in or out of a closure" {
    try expectTitles(
        \\make = |n| {
        \\    m = n + 1.U64
        \\    d : U64
        \\    f = |x| x + d
        \\    f(m) + d
        \\}
    , &.{ unused, read, read });
}

test "an annotation-only associated value of a local type is reported where it is read" {
    try expectTitles(
        \\make = |n| {
        \\    T := [A].{
        \\        g : U64
        \\    }
        \\    f = |x| x + T.g
        \\    f(n) + T.g
        \\}
    , &.{ unused, read, read });
}

test "a method reading an annotation-only sibling reads no value, whichever is declared first" {
    try expectTitles(
        \\make = |n| {
        \\    T := [A].{
        \\        g : U64 -> U64
        \\        f = |x| T.g(x)
        \\    }
        \\    T.f(n)
        \\}
    , &.{ unused, read });
    try expectTitles(
        \\make = |n| {
        \\    T := [A].{
        \\        f = |x| T.g(x)
        \\        g : U64 -> U64
        \\    }
        \\    T.f(n)
        \\}
    , &.{ read, unused });
}

test "a derived method of a local type is callable by name" {
    try expectNoErrors(
        \\make = |b| {
        \\    T := [A(U64), B].{
        \\        is_eq : _
        \\    }
        \\    f = |x| T.is_eq(T.A(b), x)
        \\    (T.is_eq(T.A(b), T.B), f(T.A(1)))
        \\}
    );
}

test "a method calls a derived sibling by name, whichever is declared first" {
    try expectNoErrors(
        \\make = |b| {
        \\    T := [A(U64), B].{
        \\        is_eq : _
        \\        same = |x, y| T.is_eq(x, y)
        \\    }
        \\    T.same(T.A(b), T.B)
        \\}
    );
    try expectNoErrors(
        \\make = |b| {
        \\    T := [A(U64), B].{
        \\        same = |x, y| T.is_eq(x, y)
        \\        is_eq : _
        \\    }
        \\    T.same(T.A(b), T.B)
        \\}
    );
}

test "a derived method of a local type is not a value" {
    try expectTitles(
        \\make = |b| {
        \\    T := [A(U64), B].{
        \\        is_eq : _
        \\    }
        \\    f = || T.is_eq
        \\    f()(T.A(b), T.B)
        \\}
    , &.{"Derived Method Used As Value"});
}

test "a local annotation-only declaration of an undeclared type still reports that it has no value" {
    try expectTitles(
        \\make = |n| {
        \\    m = n + 1.U64
        \\    d : Nope -> U64
        \\    f = |x| x + d(x)
        \\    f(m)
        \\}
    , &.{ unused, read });
}

test "a local annotation-only declaration may name the enclosing function's type variable" {
    try expectTitles(
        \\f : a, a -> Bool where [a.is_eq : a, a -> Bool]
        \\f = |x, y| {
        \\    n = x
        \\    d : a
        \\    n == y
        \\}
        \\
        \\r = (f(1.U64, 1), f("a", "b"))
    , &.{ "Unused Variable", unused });
}
