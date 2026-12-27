//! A nominal type's row argument may repeat a tag its declaration already
//! lists. The occurrences are one tag (design.md "Row Union Normalization"),
//! so one branch for that tag covers it.

const std = @import("std");
const TestEnv = @import("./TestEnv.zig");

test "issue 15079: a match covers a tag repeated by a nominal type's row argument" {
    const source =
        \\T(r) := [A, ..r]
        \\
        \\show : T([A, B(Str)]) -> Str
        \\show = |t| match t {
        \\    A => "a"
        \\    B(s) => s
        \\}
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();

    try env.assertNoErrors();
}

test "issue 15079: a repeated tag with payloads is covered at the top of a pattern and inside one" {
    const source =
        \\T(r) := [A(Str), C, ..r]
        \\
        \\show : T([B(Str), A(Str), D(U64, U64)]) -> Str
        \\show = |t| match t {
        \\    A(s) => s
        \\    B(s) => s
        \\    C => "c"
        \\    D(_, _) => "d"
        \\}
        \\
        \\held : [Hold(T([B(Str), A(Str)])), Not] -> Str
        \\held = |h| match h {
        \\    Hold(A(s)) => s
        \\    Hold(B(s)) => s
        \\    Hold(C) => "c"
        \\    Not => "not"
        \\}
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();

    try env.assertNoErrors();
}

test "issue 15079: an uncovered repeated tag is reported missing once" {
    const source =
        \\T(r) := [A(Str), ..r]
        \\
        \\show : T([A(Str), B(Str)]) -> Str
        \\show = |t| match t {
        \\    B(s) => s
        \\}
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();

    try env.assertOneTypeError("Non Exhaustive Match");
}

test "issue 15079: a repeated tag no value can have needs no branch" {
    // The declaration's occurrence takes its payload from the inferred
    // argument and the row argument's occurrence states it.
    const sources = [_][]const u8{
        \\T(a, r) := [A(a), ..r]
        \\
        \\only : [Hold(T(_, [A([])])), Not] -> Str
        \\only = |w| match w {
        \\    Not => "not"
        \\}
        ,
        \\T(r) := [A([]), ..r]
        \\
        \\only : [Hold(T([A(_)])), Not] -> Str
        \\only = |w| match w {
        \\    Not => "not"
        \\}
    };
    for (sources) |source| {
        var env = try TestEnv.init("Test", source);
        defer env.deinit();

        try env.assertNoErrors();
    }
}

test "issue 15079: a conflicting payload of a repeated label is reported once however it is used" {
    const Case = struct { title: []const u8, source: []const u8 };
    const cases = [_]Case{
        .{ .title = "Conflicting Tag", .source =
        \\T(r) := [A(Str), ..r]
        \\
        \\show : T([A(U64), B(Str)]) -> Str
        \\show = |t| match t {
        \\    A(s) => s
        \\    B(s) => s
        \\}
        },
        .{ .title = "Conflicting Tag", .source =
        \\T(r) := [A(Str), ..r]
        \\
        \\make : {} -> T([A(U64), B(Str)])
        \\make = |_| B("x")
        },
        .{ .title = "Conflicting Field", .source =
        \\R(r) := { a : Str, ..r }
        \\
        \\get : R({ a : U64, b : Str }) -> Str
        \\get = |{ a: _, b }| b
        },
        .{ .title = "Conflicting Field", .source =
        \\R(r) := { a : Str, ..r }
        \\
        \\get : R({ a : U64, b : Str }) -> Str
        \\get = |r| r.a
        },
        .{ .title = "Conflicting Field", .source =
        \\R(r) := { a : Str, ..r }
        \\
        \\make : Str -> R({ a : U64, b : Str })
        \\make = |a| { a, b: "b" }
        },
        // Each use of a declaration copies its type.
        .{ .title = "Conflicting Tag", .source =
        \\T(r) := [A(Str), ..r]
        \\
        \\show : T([A(U64), B(Str)]) -> Str
        \\show = |t| match t {
        \\    A(s) => s
        \\    B(s) => s
        \\}
        \\
        \\first = show(A("x"))
        \\second = show(B("x"))
        },
    };
    for (cases) |case| {
        var env = try TestEnv.init("Test", case.source);
        defer env.deinit();

        try env.assertOneTypeError(case.title);
    }
}

test "issue 15079: a tag that a type with a repeated tag lacks is a mismatch" {
    const sources = [_][]const u8{
        \\T(r) := [A(Str), ..r]
        \\
        \\show : T([A(Str), B(Str)]) -> Str
        \\show = |t| match t {
        \\    A(s) => s
        \\    B(s) => s
        \\    Z(s) => s
        \\}
        ,
        \\T(r) := [A(Str), ..r]
        \\
        \\show : T([A(Str), B(Str)]) -> Str
        \\show = |_| "x"
        \\
        \\shown = {
        \\    zs = [Z]
        \\    match zs {
        \\        [z] => show(z)
        \\        _ => ""
        \\    }
        \\}
    };
    for (sources) |source| {
        var env = try TestEnv.init("Test", source);
        defer env.deinit();

        try env.assertFirstTypeError("Type Mismatch");
    }
}

test "issue 15079: a conflicting application is reported once wherever the module writes it" {
    const Case = struct { title: []const u8, source: []const u8 };
    const cases = [_]Case{
        // Uses of an alias share its type.
        .{ .title = "Conflicting Tag", .source =
        \\T(r) := [A(Str), ..r]
        \\
        \\Al : T([A(U64), B(Str)])
        \\
        \\show : Al -> Str
        \\show = |t| match t {
        \\    A(_) => "a"
        \\    B(s) => s
        \\}
        },
        .{ .title = "Conflicting Tag", .source =
        \\Pair : (Al, Al)
        \\
        \\Al : T([A(U64), B(Str)])
        \\
        \\count : Pair, Al -> U64
        \\count = |_, _| 1
        \\
        \\T(r) := [A(Str), ..r]
        },
        .{ .title = "Conflicting Field", .source =
        \\R(r) := { a : Str, ..r }
        \\
        \\Al : R({ a : U64, b : Str })
        \\
        \\get : Al -> Str
        \\get = |r| r.b
        },
        // No value has the type.
        .{ .title = "Conflicting Tag", .source =
        \\T(r) := [A(Str), ..r]
        \\
        \\Al : T([A(U64), B(Str)])
        },
        .{ .title = "Conflicting Tag", .source =
        \\T(r) := [A(Str), ..r]
        \\
        \\N := [Held(T([A(U64), B(Str)]))]
        },
        .{ .title = "Conflicting Tag", .source =
        \\T(r) := [A(Str), ..r]
        \\
        \\N(r) := [Held(T([A(U64), ..r]))]
        },
        // A declaration holds for every argument it can get.
        .{ .title = "Conflicting Tag", .source =
        \\T(a, r) := [A(a), ..r]
        \\
        \\Al(b, c) : T(b, [A(c)])
        },
        // Declarations that name each other.
        .{ .title = "Conflicting Tag", .source =
        \\T(r) := [A(Str), ..r]
        \\
        \\Left := [Right(Right), LeftEnd]
        \\
        \\Right := [Left(Left), Held(T([A(U64)]))]
        },
        // Nested in another application.
        .{ .title = "Conflicting Tag", .source =
        \\T(r) := [A(Str), ..r]
        \\
        \\W(a) := [Wrap(T(a))]
        \\
        \\show : W([A(U64), B(Str)]) -> Str
        \\show = |w| match w {
        \\    Wrap(_) => "w"
        \\}
        },
        // In a function whose type variable the declaration names.
        .{ .title = "Conflicting Tag", .source =
        \\T(r) := [A(Str), ..r]
        \\
        \\wrap : a -> Str
        \\wrap = |_| {
        \\    Local := [Held(T([A(a)])), Empty]
        \\    l : Local
        \\    l = Empty
        \\    match l {
        \\        Held(_) => "h"
        \\        Empty => "e"
        \\    }
        \\}
        },
        .{ .title = "Conflicting Tag", .source =
        \\T(a, r) := [A(a), ..r]
        \\
        \\wrap : a, b -> Str
        \\wrap = |_, _| {
        \\    Local : T(a, [A(b)])
        \\    show : Local -> Str
        \\    show = |_| "x"
        \\    ""
        \\}
        },
    };
    for (cases) |case| {
        var env = try TestEnv.init("Test", case.source);
        defer env.deinit();

        try env.assertOneTypeError(case.title);
    }
}

test "issue 15079: every use of an alias for a type with a repeated tag checks" {
    const source =
        \\Al : T([A(Str), B(Str)])
        \\
        \\show : Al -> Str
        \\show = |t| match t {
        \\    A(s) => s
        \\    B(s) => s
        \\}
        \\
        \\both : (Al, Al) -> Str
        \\both = |(a, _)| show(a)
        \\
        \\T(r) := [A(Str), ..r]
        \\
        \\shown = both((A("x"), B("y")))
        \\
        \\G(a, r) := [A(a), ..r]
        \\
        \\Same(b) : G(b, [A(b), C])
        \\
        \\Held(b) := [Hold(Same(b)), Empty]
        \\
        \\held : Held(Str) -> Str
        \\held = |h| match h {
        \\    Hold(A(s)) => s
        \\    Hold(C) => "c"
        \\    Empty => ""
        \\}
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();

    try env.assertNoErrors();
}

test "issue 15079: a reference to an invalid alias does not read an earlier instance of it" {
    // The nominal declaration instantiates the alias before it is found
    // invalid, and the where alias refers to it at the same kind of position
    // afterwards.
    const source =
        \\e.Encodes : where [e.encode : (U8, Mixed) -> U8]
        \\
        \\Mixed : (missing, List(U8), T([A(U64)]))
        \\
        \\Holder := [Holds(Mixed)]
        \\
        \\T(r) := [A(Str), ..r]
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();

    try env.assertOneCanError("Undeclared Type Variable");
}

test "issue 15079: a declaration inside a function repeats a tag that holds the function's type variable" {
    const source =
        \\T(a, r) := [A(a), ..r]
        \\
        \\wrap : a, (a -> Str) -> Str
        \\wrap = |x, show| {
        \\    Local := [Held(T(a, [A(a), B])), Empty]
        \\    text : Local -> Str
        \\    text = |l| match l {
        \\        Held(A(v)) => show(v)
        \\        Held(B) => "b"
        \\        Empty => "e"
        \\    }
        \\    text(Held(A(x)))
        \\}
        \\
        \\shown = wrap("x", |s| s)
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();

    try env.assertNoErrors();
}

test "issue 15079: a repeated label whose payload is an error is not reported as a conflict" {
    const sources = [_][]const u8{
        \\T(r) := [A(Str), ..r]
        \\
        \\show : T([A(Missing), B]) -> Str
        \\show = |t| match t {
        \\    A(_) => "a"
        \\    B => "b"
        \\}
        ,
        \\R(r) := { a : List(Str), ..r }
        \\
        \\Al : R({ a : List(Missing), b : Str })
        \\
        \\get : Al -> Str
        \\get = |r| r.b
        ,
    };
    for (sources) |source| {
        var env = try TestEnv.init("Test", source);
        defer env.deinit();

        try env.assertOneCanError("Undeclared Type");
        try std.testing.expectEqual(@as(usize, 0), env.checker.problems.problems.items.len);
    }
}

test "issue 15079: a conflicting label is reported next to one whose payload is an error" {
    const source =
        \\T(r) := [A(Str), B(Str), ..r]
        \\
        \\show : T([A(Missing), B(U64)]) -> Str
        \\show = |_| ""
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();

    try std.testing.expectEqual(@as(usize, 1), env.checker.problems.problems.items.len);
    try std.testing.expect(env.checker.problems.problems.items[0] == .row_label_conflict);
}
