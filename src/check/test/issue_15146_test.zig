//! Regression tests for https://github.com/roc-lang/roc/issues/15146.
//!
//! When uses of a tuple's or record's parts reject two of its literals, each
//! literal has its own type mismatch, reported at that literal. Neither
//! report is a consequence of the other.

const TestEnv = @import("./TestEnv.zig");

fn expectReports(source: []const u8, expected: []const []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertTypeErrorsContain(expected);
}

test "issue 15146: two numbers in one tuple that are both used as Str are both reported" {
    try expectReports(
        \\used = {
        \\    (a, b) = (1, 2)
        \\    _x = Str.is_empty(a)
        \\    _y = Str.is_empty(b)
        \\    {}
        \\}
    , &.{
        \\**Type Mismatch**
        \\This number is being used where a non-number type is needed.
        \\```roc
        \\    (a, b) = (1, 2)
        \\```
        \\              ^
        \\
        ,
        \\**Type Mismatch**
        \\This number is being used where a non-number type is needed.
        \\```roc
        \\    (a, b) = (1, 2)
        \\```
        \\                 ^
        \\
    });
}

test "issue 15146: two numbers in one record that are both used as Str are both reported" {
    try expectReports(
        \\used = {
        \\    r = { q: 1, s: 2 }
        \\    _x = Str.is_empty(r.q)
        \\    _y = Str.is_empty(r.s)
        \\    {}
        \\}
    , &.{
        \\**Type Mismatch**
        \\This number is being used where a non-number type is needed.
        \\```roc
        \\    r = { q: 1, s: 2 }
        \\```
        \\             ^
        \\
        ,
        \\**Type Mismatch**
        \\This number is being used where a non-number type is needed.
        \\```roc
        \\    r = { q: 1, s: 2 }
        \\```
        \\                   ^
        \\
    });
}

test "issue 15146: two string literals in one tuple that are both used as U64 are both reported" {
    try expectReports(
        \\used = {
        \\    (a, b) = ("x", "y")
        \\    _x = U64.to_str(a)
        \\    _y = U64.to_str(b)
        \\    {}
        \\}
    , &.{
        \\**Type Mismatch**
        \\This string literal is being used where a non-string type is needed.
        \\```roc
        \\    (a, b) = ("x", "y")
        \\```
        \\              ^^^
        \\
        ,
        \\**Type Mismatch**
        \\This string literal is being used where a non-string type is needed.
        \\```roc
        \\    (a, b) = ("x", "y")
        \\```
        \\                   ^^^
        \\
    });
}
