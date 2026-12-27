//! Regression tests for https://github.com/roc-lang/roc/issues/13767.
//!
//! An arithmetic or unary-minus operand that is a lambda literal is consumed
//! by its operator without being instantiated, so it is not generalized. An
//! operator expression holding one, stored inside an aggregate (tuple, list,
//! record, tag payload), is checked the same way as the bare operator
//! `|q| q + (|| 0)`: checking reports one `Missing Method` problem (a
//! function has no `plus`/`times`/`negate` method).

const TestEnv = @import("./TestEnv.zig");

fn expectOneMissingMethod(source: []const u8) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertTypeErrorTitles(&.{"Missing Method"});
}

test "issue 13767: bare binop with a lambda operand reports a missing method" {
    try expectOneMissingMethod("p = |q| q + (|| 0)");
}

test "issue 13767: lambda operand of + inside a tuple" {
    try expectOneMissingMethod("p = |q| (q + (|| 0), 1)");
}

test "issue 13767: lambda operand of + inside a list" {
    try expectOneMissingMethod("p = |q| [q + (|| 0)]");
}

test "issue 13767: lambda operand of + inside a record" {
    try expectOneMissingMethod("p = |q| { a: q + (|| 0) }");
}

test "issue 13767: lambda operand of + inside a tag payload" {
    try expectOneMissingMethod("p = |q| Ok(q + (|| 0))");
}

test "issue 13767: lambda left operand of * inside a list" {
    try expectOneMissingMethod("p = |q| [(|| 0) * q]");
}

test "issue 13767: lambda operand of unary minus inside a tuple" {
    try expectOneMissingMethod("p = |q| (-(|| 0), q)");
}

test "issue 13767: identity lambda operand of + inside a tuple" {
    try expectOneMissingMethod("p = |q| ((|x| x) + q, 1)");
}
