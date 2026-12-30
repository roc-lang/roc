//! Regression tests for issue 15279. A recursive method without an annotation
//! may return a constant whose type contains a record, whether or not the
//! constant has an annotation: the method is accepted and its result has the
//! constant's type.

const TestEnv = @import("./TestEnv.zig");

/// Checks a recursive method whose base case is `base_case`, in a module that
/// defines `empty` with `constant`, and expects calls of it to be `result_type`.
fn expectItemsType(comptime constant: []const u8, comptime base_case: []const u8, result_type: []const u8) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Test", constant ++ "\n\n" ++
        "Chain := [End, Link(Chain)].{\n" ++
        "    items = |c| match c {\n" ++
        "        End => " ++ base_case ++ "\n" ++
        "        Link(inner) => inner.items()\n" ++
        "    }\n" ++
        "}\n\n" ++
        "main = Chain.Link(Chain.End).items()\n");
    defer env.deinit();
    try env.assertNoErrors();
    try env.assertDefType("main", result_type);
}

test "issue 15279: a recursive method returns an annotated record constant" {
    try expectItemsType("empty : { s : Str }\nempty = { s: \"a\" }", "empty", "{ s: Str }");
}

test "issue 15279: a recursive method returns a record constant without an annotation" {
    try expectItemsType("empty = { s: \"a\" }", "empty", "{ s: Str }");
}

test "issue 15279: a recursive method returns a constant list of records without an annotation" {
    try expectItemsType("empty = [{ s: \"a\" }]", "empty", "List({ s: Str })");
}

test "issue 15279: a recursive method returns an update of a record constant without an annotation" {
    try expectItemsType("empty = { s: \"a\" }", "{ ..empty, s: \"b\" }", "{ s: Str }");
}

test "issue 15279: a recursive method returns a constant record in a tag without an annotation" {
    try expectItemsType("empty = Ok({ s: \"a\" })", "empty", "Try({ s: Str }, _err)");
}

test "issue 15279: mutually recursive methods return a record constant without an annotation" {
    var env = try TestEnv.init("Test",
        \\empty = { s: "a" }
        \\
        \\Chain := [End, Link(Chain)].{
        \\    even = |c| match c {
        \\        End => empty
        \\        Link(inner) => inner.odd()
        \\    }
        \\    odd = |c| match c {
        \\        End => { ..empty, s: "odd" }
        \\        Link(inner) => inner.even()
        \\    }
        \\}
        \\
        \\main = Chain.Link(Chain.End).even()
    );
    defer env.deinit();
    try env.assertNoErrors();
    try env.assertDefType("main", "{ s: Str }");
}

/// Checks a constant that passes `argument` through a recursive method without
/// an annotation, and expects the constant to be `result_type`.
fn expectKeptType(comptime argument: []const u8, result_type: []const u8) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Test", "Chain := [End, Link(Chain)].{\n" ++
        "    keep = |c, x| match c {\n" ++
        "        End => x\n" ++
        "        Link(inner) => inner.keep(x)\n" ++
        "    }\n" ++
        "}\n\n" ++
        "main = Chain.Link(Chain.End).keep(" ++ argument ++ ")\n");
    defer env.deinit();
    try env.assertNoErrors();
    try env.assertDefType("main", result_type);
}

test "issue 15279: a constant passes a record through a recursive method" {
    try expectKeptType("{ s: \"a\" }", "{ s: Str }");
}

test "issue 15279: a constant passes a tag through a recursive method" {
    try expectKeptType("Red", "[Red]");
}
