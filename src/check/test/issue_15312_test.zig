//! Regression tests for https://github.com/roc-lang/roc/issues/15312.
//!
//! A recursive method without an annotation may pass a record or tag literal
//! to itself. The recursive call is the same dispatch as the call it repeats,
//! so the program checks without errors and has the type it has when the
//! method is annotated.

const TestEnv = @import("./TestEnv.zig");

fn expectDefType(source: []const u8, def_name: []const u8, expected: []const u8) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertDefType(def_name, expected);
}

test "issue 15312: an annotated recursive method passes a record literal to itself" {
    try expectDefType(
        \\Chain := [End, Link(Chain)].{
        \\    walk : Chain, { count : U64, name : Str } -> { count : U64, name : Str }
        \\    walk = |c, state| match c {
        \\        End => state
        \\        Link(inner) => inner.walk({ count: state.count + 1, name: Str.concat(state.name, "x") })
        \\    }
        \\}
        \\
        \\answer = Chain.Link(Chain.Link(Chain.End)).walk({ count: 0.U64, name: "" })
    , "answer", "{ count: U64, name: Str }");
}

test "issue 15312: an unannotated recursive method passes a record literal to itself" {
    try expectDefType(
        \\Chain := [End, Link(Chain)].{
        \\    walk = |c, state| match c {
        \\        End => state
        \\        Link(inner) => inner.walk({ count: state.count + 1, name: Str.concat(state.name, "x") })
        \\    }
        \\}
        \\
        \\answer = Chain.Link(Chain.Link(Chain.End)).walk({ count: 0.U64, name: "" })
    , "answer", "{ count: U64, name: Str }");
}

test "issue 15312: an unannotated recursive method passes a tag literal to itself, called from a function" {
    try expectDefType(
        \\Chain := [End, Link(Chain)].{
        \\    depth = |c, _x| match c {
        \\        End => 0.U64
        \\        Link(inner) => inner.depth(Red) + 1
        \\    }
        \\}
        \\
        \\answer = |{}| Chain.Link(Chain.End).depth(Red)
    , "answer", "{} -> U64");
}

test "issue 15312: an unannotated recursive method passes a tag literal to itself, called from a constant" {
    try expectDefType(
        \\Chain := [End, Link(Chain)].{
        \\    depth = |c, _x| match c {
        \\        End => 0.U64
        \\        Link(inner) => inner.depth(Red) + 1
        \\    }
        \\}
        \\
        \\answer = Chain.Link(Chain.End).depth(Red)
    , "answer", "U64");
}
