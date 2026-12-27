//! Regression tests for https://github.com/roc-lang/roc/issues/14075.
//!
//! A closure that captures a local annotation-only declaration (one with a
//! type annotation but no value) reports "Reference Has No Value" and still
//! lowers to LIR under both specialization strategies.

const harness = @import("lower_to_lir_harness.zig");

const source =
    \\main! = |_args| {
    \\    _ = 1
    \\    d : U64
    \\    _ = (|| d)()
    \\    Ok({})
    \\}
;

test "issue 14075: a closure capturing a local annotation-only declaration lowers under boxy" {
    try harness.expectLowersToLirWithOptions(source, .{
        .specialization_strategy = .boxy,
        .allow_user_errors = true,
        .expected_report_title = "Reference Has No Value",
    });
}

test "issue 14075: a closure capturing a local annotation-only declaration lowers under lss" {
    try harness.expectLowersToLirWithOptions(source, .{
        .specialization_strategy = .lss,
        .allow_user_errors = true,
        .expected_report_title = "Reference Has No Value",
    });
}

fn expectLowers(app: []const u8, expected_report_title: ?[]const u8) harness.LowerToLirHarnessError!void {
    for ([_]harness.LirLoweringOptions{
        .{ .specialization_strategy = .boxy },
        .{ .specialization_strategy = .lss },
    }) |strategy| {
        var options = strategy;
        options.allow_user_errors = expected_report_title != null;
        options.expected_report_title = expected_report_title;
        try harness.expectLowersToLirWithOptions(app, options);
    }
}

test "a local function and a nested closure using a local annotation-only declaration lower" {
    try expectLowers(
        \\main! = |args| {
        \\    n = List.len(args)
        \\    d : U64
        \\    f = |x| {
        \\        g = |y| (|z| z + d + n)(y)
        \\        g(x)
        \\    }
        \\    _ = f(1)
        \\    Ok({})
        \\}
    , "Reference Has No Value");
}

test "a polymorphic annotation-only declaration captured inside a generalized lambda lowers" {
    try expectLowers(
        \\o = {
        \\    || {
        \\        _ = {}
        \\        d : i
        \\        || d
        \\    }
        \\}
        \\
        \\main! = |_args| Ok({})
    , "Reference Has No Value");
}

test "annotation-only associated declarations of a local type lower wherever they are read" {
    try expectLowers(
        \\main! = |_args| {
        \\    T := [A].{
        \\        f = |x| T.g(x)
        \\        g : U64 -> U64
        \\        v : U64
        \\    }
        \\    h = |x| T.g(x) + T.v
        \\    _ = h(1)
        \\    _ = T.f(1)
        \\    _ = T.v
        \\    Ok({})
        \\}
    , "Reference Has No Value");
}

test "a derived method of a local type called by name lowers" {
    try expectLowers(
        \\main! = |_args| {
        \\    T := [A, B].{
        \\        same = |x, y| T.is_eq(x, y)
        \\        is_eq : _
        \\    }
        \\    a : T
        \\    a = A
        \\    f = |b| T.is_eq(a, b)
        \\    _ = f(B)
        \\    _ = T.is_eq(a, A)
        \\    _ = T.same(a, B)
        \\    Ok({})
        \\}
    , null);
}

test "a closure over a var lowers, however the closure is used" {
    try expectLowers(
        \\main! = |_args| {
        \\    var $x = "before"
        \\    f = |s| Str.concat(s, $x)
        \\    $x = "after"
        \\    _ = f("called")
        \\    _ = ["a", "b"].map(f)
        \\    _ = ["a", "b"].map(|s| (|t| Str.concat(t, $x))(s))
        \\    Ok({})
        \\}
    , "Closing Over A Var");
}

test "a closure over a constant that holds a var's value lowers" {
    try expectLowers(
        \\main! = |_args| {
        \\    var $x = "before"
        \\    x = $x
        \\    f = |s| Str.concat(s, x)
        \\    $x = "after"
        \\    _ = f($x)
        \\    _ = ["a", "b"].map(f)
        \\    Ok({})
        \\}
    , null);
}

test "a closure over an uninitialized var lowers" {
    try expectLowers(
        \\main! = |_args| {
        \\    var $x : Str
        \\    f = || $x
        \\    $x = "assigned after the closure was created"
        \\    _ = f()
        \\    Ok({})
        \\}
    , "Closing Over A Var");
}

test "a function that calls itself through the var it is assigned to lowers" {
    try expectLowers(
        \\main! = |_args| {
        \\    var $fact
        \\    $fact = |n| if n == 0.U64 1.U64 else n * $fact(n - 1)
        \\    _ = $fact(5)
        \\    Ok({})
        \\}
    , "Closing Over A Var");
}

test "a method of a local type that reads a var lowers" {
    try expectLowers(
        \\main! = |_args| {
        \\    var $x = 1.U64
        \\    T := [A].{
        \\        f : T -> U64
        \\        f = |_| $x
        \\    }
        \\    a : T
        \\    a = A
        \\    $x = $x + 1
        \\    _ = a.f()
        \\    Ok({})
        \\}
    , "Closing Over A Var");
}

test "a function-typed var declared without a value lowers in a body with no other function value" {
    try expectLowers(
        \\main! = |_args| {
        \\    var $f
        \\    $f = |n| n + 1.U64
        \\    _ = $f(5)
        \\    Ok({})
        \\}
    , null);
}

test "a closure that reads an outer var only in unreachable code lowers" {
    try expectLowers(
        \\main! = |_args| {
        \\    var $x : Str
        \\    f = |b| {
        \\        g = |y, z| Str.concat(y, z("q"))
        \\        g({ return b }, |q| Str.concat(q, $x))
        \\    }
        \\    var $y : Bool
        \\    h = |b| { return b } and $y
        \\    $x = "abc"
        \\    $y = Bool.False
        \\    _ = f("one")
        \\    _ = h(Bool.True)
        \\    Ok({})
        \\}
    , "Closing Over A Var");
}

test "local declarations with no implementation whose types are erroneous lower" {
    try expectLowers(
        \\main! = |_args| {
        \\    _ = 1
        \\    d : Nope -> U64
        \\    l : List(Nope)
        \\    T := [A].{
        \\        g : Nope -> U64
        \\        h = |x| T.g(x)
        \\    }
        \\    f = |x| d(x)
        \\    _ = f(1)
        \\    _ = T.h(1)
        \\    Ok({})
        \\}
    , "Undeclared Type");
}

test "calling a derived method of a type with an erroneous payload lowers" {
    try expectLowers(
        \\main! = |_args| {
        \\    T := [A(Nope), B].{
        \\        is_eq : _
        \\    }
        \\    f = |x| T.is_eq(x, T.B)
        \\    _ = f(T.B)
        \\    _ = T.is_eq(T.B, T.B)
        \\    Ok({})
        \\}
    , "Undeclared Type");
    try expectLowers(
        \\T := [A(Nope), B].{
        \\    is_eq : _
        \\}
        \\
        \\main! = |_args| {
        \\    _ = T.is_eq(T.B, T.B)
        \\    Ok({})
        \\}
    , "Undeclared Type");
}
