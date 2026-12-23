//! Regression tests for https://github.com/roc-lang/roc/issues/14083.
//!
//! A local recursive function that uses itself as a binary operator's operand
//! opposite an inline lambda, and then refers to itself again, must finish
//! checking and report the program's own type error. The report is the same one
//! given when the inline lambda captures a local value.

const std = @import("std");
const TestEnv = @import("./TestEnv.zig");

test "issue 14083: recursive local function compared to an inline lambda in an if condition" {
    // `o` would have to return both `{}` (from the comparison) and itself.
    const source =
        \\main! = |_| {
        \\    o = || if o == (|| {}) o else o
        \\    {}
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Type Mismatch");
}

test "issue 14083: recursive local function on the left of == with an inline lambda" {
    const source =
        \\main = |_| {
        \\    o = || {
        \\        _ = o == (|| {})
        \\        o()
        \\    }
        \\    o()
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Type Does Not Support Equality");
}

test "issue 14083: recursive local function on the right of == with an inline lambda" {
    const source =
        \\main = |_| {
        \\    o = || {
        \\        _ = (|| {}) == o
        \\        o()
        \\    }
        \\    o()
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Type Does Not Support Equality");
}

test "issue 14083: an inline lambda operand of any operator stays at the enclosing rank" {
    inline for (.{ "==", "!=", "<", ">", "<=", ">=", "+", "-", "*", "/", "//", "%", "..<", "..=" }) |op| {
        inline for (.{ "o " ++ op ++ " (|| {})", "(|| {}) " ++ op ++ " o" }) |operation| {
            var test_env = try TestEnv.init("Test",
                \\main = |_| {
                \\    o = || {
                \\        _ =
            ++ " " ++ operation ++ "\n" ++
                \\        o()
                \\    }
                \\    o()
                \\}
            );
            defer test_env.deinit();
            try std.testing.expectEqual(@as(usize, 1), test_env.checker.problems.problems.items.len);
        }
    }
}

test "issue 14083: a mutable function reassigned in a loop has one type" {
    // Were `$f` generalized, its second call would run `|n| n + 1.U8` on a `Str`.
    var test_env = try TestEnv.init("Test",
        \\main = |_| {
        \\    var $f = |x| x
        \\    var $i = 0.U8
        \\    while $i < 2 {
        \\        _ = $f("hello")
        \\        $f = |n| n + 1.U8
        \\        $i = $i + 1
        \\    }
        \\    $i
        \\}
    );
    defer test_env.deinit();
    try test_env.assertOneTypeError("Type Mismatch");
}

test "issue 14083: reassigning a mutable variable holding a recursive local function" {
    var test_env = try TestEnv.init("Test",
        \\main = |_| {
        \\    o = |n| {
        \\        var $g = o
        \\        $g = |x| x
        \\        _ = $g
        \\        o(n)
        \\    }
        \\    o(1.U8)
        \\}
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "issue 14083: a mutable function is called at one type" {
    var test_env = try TestEnv.init("Test",
        \\main = |_| {
        \\    var $f = |x| x
        \\    ($f(1.U8), $f("s"))
        \\}
    );
    defer test_env.deinit();
    try test_env.assertOneTypeError("Type Mismatch");
}

test "issue 14083: a function returned early stays at the enclosing rank" {
    var test_env = try TestEnv.init("Test",
        \\main = |_| {
        \\    pick = |n| {
        \\        if n { return |x| x }
        \\        pick(n)
        \\    }
        \\    pick(Bool.True)(1.U8)
        \\}
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "issue 14083: a function a match inspects has one type" {
    var test_env = try TestEnv.init("Test",
        \\main = |_| match |x| x {
        \\    f => (f(1.U8), f("s"))
        \\}
    );
    defer test_env.deinit();
    try test_env.assertOneTypeError("Type Mismatch");
}

test "issue 14083: a function stored in a value is still used at two types" {
    var test_env = try TestEnv.init("Test",
        \\Holder(a) := { f : a -> a }
        \\
        \\id = |x| x
        \\
        \\main = |_| {
        \\    fs = [|x| x, id]
        \\    r = { f: |x| x }
        \\    b : Holder(U8)
        \\    b = Holder.{ f: |x| x }
        \\    (fs, (r.f)(1.U8), (|x| x, "s"), Tag(|x| x), b)
        \\}
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
}
