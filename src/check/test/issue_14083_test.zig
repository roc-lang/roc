//! Regression tests for https://github.com/roc-lang/roc/issues/14083.
//!
//! A local recursive function that uses itself as a binary operator's operand
//! opposite an inline lambda, and then refers to itself again, must finish
//! checking and report the program's own type errors. When that operator is `==`
//! or `!=`, one of them is that functions cannot be compared (design.md "Function
//! equality rejection").

const std = @import("std");
const TestEnv = @import("./TestEnv.zig");

test "issue 14083: recursive local function compared to an inline lambda in an if condition" {
    // `o` compares functions, and would have to return itself.
    const source =
        \\main! = |_| {
        \\    o = || if o == (|| {}) o else o
        \\    {}
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertTypeErrorTitles(&.{ "Type Does Not Support Equality", "Infinite Type" });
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

/// Check that comparing functions in `statements`, the body of `main`, reports
/// one error, that functions cannot be compared, and nothing else.
fn expectOnlyFunctionEqualityError(comptime statements: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", "main = |_| {\n" ++ statements ++ "    {}\n}");
    defer test_env.deinit();
    try test_env.assertTypeErrorTitles(&.{"Type Does Not Support Equality"});
    try test_env.assertTypeErrorsContain(&.{"Functions cannot be compared for equality."});
}

test "issue 14083: comparing functions of any shape is an equality error" {
    inline for (.{ "==", "!=" }) |op| {
        // An inline function on either side, on both, and on neither.
        try expectOnlyFunctionEqualityError("    _ = (|| {}) " ++ op ++ " (|| {})\n");
        try expectOnlyFunctionEqualityError("    f = || {}\n    _ = f " ++ op ++ " (|| {})\n");
        try expectOnlyFunctionEqualityError("    f = || {}\n    _ = (|| {}) " ++ op ++ " f\n");
        try expectOnlyFunctionEqualityError("    f = || {}\n    g = || {}\n    _ = f " ++ op ++ " g\n");
        // Inline functions that capture a local value.
        try expectOnlyFunctionEqualityError("    n = 1.U8\n    _ = (|| n) " ++ op ++ " (|| n)\n");
        // Functions of different types.
        try expectOnlyFunctionEqualityError("    f = |a| a + 1.U8\n    _ = f " ++ op ++ " (|| {})\n");
        // Only one operand is a function.
        try expectOnlyFunctionEqualityError("    f = || 1.U8\n    _ = f " ++ op ++ " 5.U8\n");
        try expectOnlyFunctionEqualityError("    f = || 1.U8\n    _ = 5.U8 " ++ op ++ " f\n");
        // One operand's type is not known.
        try expectOnlyFunctionEqualityError("    h = |g| g " ++ op ++ " (|| {})\n    _ = h\n");
        // One operand is a function only by its type.
        try expectOnlyFunctionEqualityError("    pick = |n| |_| n\n    _ = pick(1.U8) " ++ op ++ " pick(2)\n");
        // A function that a later use makes one.
        try expectOnlyFunctionEqualityError("    h = |g| {\n        same = g " ++ op ++ " g\n        _ = g(1.U8)\n        same\n    }\n    _ = h\n");
    }
}

test "issue 14083: comparing a recursive local function while its body is checked is an equality error" {
    inline for (.{ "==", "!=" }) |op| {
        inline for (.{ "o " ++ op ++ " (|| {})", "(|| {}) " ++ op ++ " o", "o " ++ op ++ " o" }) |comparison| {
            // The function's own type is otherwise fine.
            try expectOnlyFunctionEqualityError("    o = |n| if " ++ comparison ++ " n else n\n    _ = o(1.U8)\n");
            // The function would have to return itself, which is reported too.
            var test_env = try TestEnv.init("Test", "main = |_| {\n    o = || if " ++ comparison ++ " o else o\n    {}\n}");
            defer test_env.deinit();
            try test_env.assertTypeErrorTitles(&.{ "Type Does Not Support Equality", "Infinite Type" });
        }
    }
}

test "issue 14083: a comparison in one function of a function in its recursive group is an equality error" {
    inline for (.{ "==", "!=" }) |op| {
        // `is_odd` is not checked yet when `is_even` compares it.
        var test_env = try TestEnv.init("Test", "is_even = |n| if is_even " ++ op ++ " is_odd n else is_odd(n)\n\nis_odd = |n| if n is_even(n) else n\n\nmain = |_| is_even(Bool.True)");
        defer test_env.deinit();
        try test_env.assertTypeErrorTitles(&.{"Type Does Not Support Equality"});
        try test_env.assertTypeErrorsContain(&.{"Functions cannot be compared for equality."});
    }
}

test "issue 14083: a recursive function compares values that are not functions" {
    var test_env = try TestEnv.init("Test",
        \\main = |_| {
        \\    count = |n| if n == 0.U8 n else count(n - 1)
        \\    count(3) != 1
        \\}
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
}
