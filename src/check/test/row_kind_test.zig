//! A row variable is one kind of row (design.md "Row Kinds"): a variable a
//! program writes after a record's `..` is a record wherever it stands, and
//! one written after a tag union's `..` is a tag union. Each test pins where
//! a non-row, or a row of the other kind, is rejected.

const std = @import("std");
const TestEnv = @import("./TestEnv.zig");

test "row kinds: a nominal's record row formal rejects a non-record argument at the argument" {
    var env = try TestEnv.init("Test",
        \\T(b) := { x : U8, ..b }
        \\
        \\f : T(U8) -> U8
        \\f = |_| 0
    );
    defer env.deinit();
    try env.assertOneTypeErrorHighlightsWithin("Type Mismatch", .{ .line = 3, .start_column = 7, .end_column = 9 });
}

test "row kinds: a nominal's tag row formal rejects a non-tag-union argument at the argument" {
    var env = try TestEnv.init("Test",
        \\T(b) := [A, ..b]
        \\
        \\v : T(U8)
        \\v = T.A
    );
    defer env.deinit();
    try env.assertOneTypeErrorHighlightsWithin("Type Mismatch", .{ .line = 3, .start_column = 7, .end_column = 9 });
}

test "row kinds: a nominal's record row formal accepts a record argument" {
    var env = try TestEnv.init("Test",
        \\T(b) := { x : U8, ..b }
        \\
        \\v : T({ y : Str })
        \\v = T.{ x: 1, y: "y" }
        \\
        \\w : T
        \\w = T.{ x: 2 }
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "row kinds: a variable argument for a record row formal takes the record kind" {
    var env = try TestEnv.init("Test",
        \\T(b) := { x : U8, ..b }
        \\
        \\g : T(v), v -> U8
        \\g = |_, _| 0
        \\
        \\h = g(T.{ x: 1 }, 5)
    );
    defer env.deinit();
    try env.assertOneTypeErrorHighlightsWithin("Type Mismatch", .{ .line = 6, .start_column = 19, .end_column = 20 });
}

test "row kinds: a declaration using one formal as both kinds of row is rejected and invalid" {
    var env = try TestEnv.init("Test",
        \\T(v) := { r : [A, ..v], ..v }
        \\
        \\w : T
        \\w = crash "unreachable"
    );
    defer env.deinit();
    try env.assertOneTypeErrorHighlightsWithin("Type Mismatch", .{ .line = 1, .start_column = 27, .end_column = 28 });
    try env.assertNominalDeclValidity("T", false);
}

test "row kinds: an annotation using one variable as both kinds of row is rejected" {
    var env = try TestEnv.init("Test",
        \\f : { r : [A, ..v], ..v } -> U8
        \\f = |_| 0
    );
    defer env.deinit();
    try env.assertOneTypeErrorHighlightsWithin("Type Mismatch", .{ .line = 1, .start_column = 23, .end_column = 24 });
}

test "row kinds: a record rest binder is a record, not a number" {
    var env = try TestEnv.init("Test",
        \\f = |{ a, ..r }| match r {
        \\    307 => a
        \\    _ => 0
        \\}
    );
    defer env.deinit();
    try env.assertOneTypeErrorHighlightsWithin("Type Mismatch", .{ .line = 2, .start_column = 5, .end_column = 8 });
}

test "row kinds: a literal is rejected where a row variable is expected, at the literal" {
    var record = try TestEnv.init("Test",
        \\g : { r : U8, ..v }, v -> U8
        \\g = |_, _| 0
        \\
        \\h = g({ r: 1 }, 5)
    );
    defer record.deinit();
    try record.assertOneTypeErrorHighlightsWithin("Type Mismatch", .{ .line = 4, .start_column = 17, .end_column = 18 });

    var tag = try TestEnv.init("Test",
        \\g : [A, ..v], v -> U8
        \\g = |_, _| 0
        \\
        \\h = g(A, 5)
    );
    defer tag.deinit();
    try tag.assertOneTypeErrorHighlightsWithin("Type Mismatch", .{ .line = 4, .start_column = 10, .end_column = 11 });
}

test "row kinds: an imported nominal's record row formal rejects a non-record argument" {
    var dep = try TestEnv.init("Dep",
        \\Dep :: [].{
        \\    T(b) := { x : U8, ..b }
        \\}
    );
    defer dep.deinit();
    try dep.assertNoErrors();
    var env = try TestEnv.initWithImport("Test",
        \\import Dep
        \\
        \\f : Dep.T(U8) -> U8
        \\f = |_| 0
    , "Dep", &dep);
    defer env.deinit();
    try env.assertOneTypeErrorHighlightsWithin("Type Mismatch", .{ .line = 3, .start_column = 11, .end_column = 13 });
}
