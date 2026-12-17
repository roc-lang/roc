//! Regression tests for https://github.com/roc-lang/roc/issues/13766.
//!
//! A platform `requires` signature has no body, so its type reaches
//! publication without any relation checking it. A variable it writes after
//! both a record's `..` and a tag union's `..` must be reported where it
//! ends the second row (design.md "Row Kinds").

const TestEnv = @import("./TestEnv.zig");

fn expectRowKindConflict(source: []const u8, start_column: u32) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Platform", source);
    defer env.deinit();
    try env.assertOneTypeErrorHighlightsWithin("Type Mismatch", .{ .line = 2, .start_column = start_column, .end_column = start_column + 1 });
}

test "issue 13766: a requires function's argument and result share a row variable of both kinds" {
    try expectRowKindConflict(
        \\platform ""
        \\    requires { [Model : r] for main : { ..r } -> [A, ..r] }
        \\    exposes []
        \\    packages {}
        \\    provides {}
    , 56);
}

test "issue 13766: a requires tuple's elements share a row variable of both kinds" {
    try expectRowKindConflict(
        \\platform ""
        \\    requires { [Model : r] for main : ({ a : U8, ..r }, [A, ..r]) }
        \\    exposes []
        \\    packages {}
        \\    provides {}
    , 63);
}

test "issue 13766: a requires record's fields share a row variable of both kinds" {
    try expectRowKindConflict(
        \\platform ""
        \\    requires { [Model : r] for main : { r : { a : U8, ..r }, t : [A, ..r] } }
        \\    exposes []
        \\    packages {}
        \\    provides {}
    , 72);
}

test "issue 13766: a requires row variable of one kind is accepted" {
    var env = try TestEnv.init("Platform",
        \\platform ""
        \\    requires { [Model : r] for main : { a : U8, ..r } -> { b : U8, ..r } }
        \\    exposes []
        \\    packages {}
        \\    provides {}
    );
    defer env.deinit();
    try env.assertNoErrors();
}
