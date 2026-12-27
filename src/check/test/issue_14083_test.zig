//! Regression tests for https://github.com/roc-lang/roc/issues/14083.
//!
//! A local recursive function that uses itself as a binary operator's operand
//! opposite an inline lambda, and then refers to itself again, must finish
//! checking and report the program's own type errors. One of them is that the
//! operator does not work on functions, which every operator reports for a
//! function operand (design.md "Function operand rejection").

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

/// Check that `operation`, written in the body of `main` after `definitions`,
/// reports that `symbol` does not work on functions, and nothing else.
fn expectOnlyFunctionOperandError(comptime symbol: []const u8, comptime definitions: []const u8, comptime operation: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", "main = |_| {\n" ++ definitions ++ "    _ = " ++ operation ++ "\n    {}\n}");
    defer test_env.deinit();
    errdefer std.debug.print("operation: {s}\n", .{operation});
    try test_env.assertTypeErrorTitles(&.{"Operator Used On Function"});
    try test_env.assertTypeErrorsContain(&.{"The `" ++ symbol ++ "` operator doesn't work on functions."});
}

test "issue 14083: every binary operator rejects a function on either side" {
    inline for (.{
        .{ "+", "5.U8" },
        .{ "-", "5.U8" },
        .{ "*", "5.U8" },
        .{ "/", "5.U8" },
        .{ "//", "5.U8" },
        .{ "%", "5.U8" },
        .{ "<", "5.U8" },
        .{ ">", "5.U8" },
        .{ "<=", "5.U8" },
        .{ ">=", "5.U8" },
        .{ "..<", "5.U8" },
        .{ "..=", "5.U8" },
        .{ "and", "Bool.True" },
        .{ "or", "Bool.True" },
    }) |case| {
        const op, const other = case;
        const named = "    f = |a| a\n";
        // A named function, and an inline one.
        try expectOnlyFunctionOperandError(op, named, "f " ++ op ++ " " ++ other);
        try expectOnlyFunctionOperandError(op, named, other ++ " " ++ op ++ " f");
        try expectOnlyFunctionOperandError(op, "", "(|a| a) " ++ op ++ " " ++ other);
        try expectOnlyFunctionOperandError(op, "", other ++ " " ++ op ++ " (|a| a)");
        // An inline function that captures a local value.
        try expectOnlyFunctionOperandError(op, "    n = 1.U8\n", "(|| n) " ++ op ++ " " ++ other);
        // A function only by its type.
        try expectOnlyFunctionOperandError(op, "    pick = |n| |_| n\n", "pick(1.U8) " ++ op ++ " " ++ other);
        try expectOnlyFunctionOperandError(op, "    pick = |n| |_| n\n", other ++ " " ++ op ++ " pick(1.U8)");
        // The other operand's type is not known.
        try expectOnlyFunctionOperandError(op, named, "|g| g " ++ op ++ " f");
        try expectOnlyFunctionOperandError(op, named, "|g| f " ++ op ++ " g");
        // A recursive function whose body is still being checked.
        inline for (.{ "o " ++ op ++ " " ++ other, other ++ " " ++ op ++ " o" }) |operation| {
            try expectOnlyFunctionOperandError(op, "    o = |n| {\n        _ = " ++ operation ++ "\n        o(n)\n    }\n", "o");
        }
    }
}

test "issue 14083: an operator between two functions is rejected once" {
    inline for (.{ "+", "-", "*", "/", "//", "%", "<", ">", "<=", ">=", "..<", "..=" }) |op| {
        try expectOnlyFunctionOperandError(op, "    f = |a| a\n    g = || {}\n", "f " ++ op ++ " f");
        try expectOnlyFunctionOperandError(op, "    f = |a| a\n    g = || {}\n", "f " ++ op ++ " g");
        try expectOnlyFunctionOperandError(op, "", "(|| {}) " ++ op ++ " (|| {})");
    }
}

test "issue 14083: and and or judge each operand on its own" {
    inline for (.{ "and", "or" }) |op| {
        var test_env = try TestEnv.init("Test", "main = |_| {\n    f = |a| a\n    f " ++ op ++ " f\n}");
        defer test_env.deinit();
        try test_env.assertTypeErrorTitles(&.{ "Operator Used On Function", "Operator Used On Function" });
    }
}

test "issue 14083: an operand that a later use makes a function is reported the same way" {
    inline for (.{ "+", "-", "*", "/", "//", "%", "<", ">", "<=", ">=", "..<", "..=" }) |op| {
        try expectOnlyFunctionOperandError(op, "    h = |g| {\n        y = g " ++ op ++ " g\n        _ = g(1.U8)\n        y\n    }\n", "h");
    }
    try expectOnlyFunctionOperandError("-", "    h = |g| {\n        y = -g\n        _ = g(1.U8)\n        y\n    }\n", "h");
}

test "issue 14083: every unary operator rejects a function" {
    inline for (.{ "-", "!" }) |op| {
        try expectOnlyFunctionOperandError(op, "    f = |a| a\n", op ++ "f");
        try expectOnlyFunctionOperandError(op, "", op ++ "(|a| a)");
        try expectOnlyFunctionOperandError(op, "    pick = |n| |_| n\n", op ++ "(pick(1.U8))");
        try expectOnlyFunctionOperandError(op, "    o = |n| {\n        _ = " ++ op ++ "o\n        o(n)\n    }\n", "o");
    }
}

test "issue 14083: ? and ?? reject a function before them" {
    inline for (.{ .{ "?", "?" }, .{ "?", " ? |e| e" }, .{ "?", " ? Wrapped" }, .{ "??", " ?? 5.U8" }, .{ "??", " ?? (|a| a)" } }) |case| {
        const op, const suffix = case;
        inline for (.{ .{ "    f = |a| a\n", "f" }, .{ "", "(|a| a)" }, .{ "    pick = |n| |_| n\n", "pick(1.U8)" } }) |operand| {
            var test_env = try TestEnv.init("Test", "main = |_| {\n" ++ operand[0] ++ "    x = " ++ operand[1] ++ suffix ++ "\n    Ok(x)\n}");
            defer test_env.deinit();
            errdefer std.debug.print("operation: {s}{s}\n", .{ operand[1], suffix });
            try test_env.assertTypeErrorTitles(&.{"Operator Used On Function"});
            try test_env.assertTypeErrorsContain(&.{"The `" ++ op ++ "` operator needs a `Try` before it, not a function."});
        }
    }
}

test "issue 14083: ? takes a function as its handler, and ?? as its default" {
    var test_env = try TestEnv.init("Test",
        \\handler = |e| Wrapped(e)
        \\
        \\first : Try(U8, Str) -> Try(U8, [Wrapped(Str)])
        \\first = |r| {
        \\    n = r ? handler
        \\    m = r ? |e| Wrapped(e)
        \\    Ok(n + m)
        \\}
        \\
        \\pick : Try((U8 -> U8), Str) -> (U8 -> U8)
        \\pick = |r| r ?? |n| n + 1
        \\
        \\main = |_| (first(Ok(1)), pick(Err("none"))(2))
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "issue 14083: operators work on what functions return and on types that hold functions" {
    var test_env = try TestEnv.init("Test",
        \\Chain := { run : U8 -> U8 }.{
        \\    plus : Chain, Chain -> Chain
        \\    plus = |a, b| Chain.{ run: |n| (b.run)((a.run)(n)) }
        \\
        \\    negate : Chain -> Chain
        \\    negate = |a| a
        \\}
        \\
        \\f = |n| n + 1.U8
        \\
        \\is_small = |n| n < 10.U8
        \\
        \\main = |_| {
        \\    c = Chain.{ run: f }
        \\    (f(1) + f(2), f(1) < f(2), f(1) == f(2), is_small(1) and !is_small(2), -c + c)
        \\}
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "issue 14083: an operand that is neither a number nor a function is reported against the number opposite it" {
    inline for (.{ .{ "{ a: 1.U8 } + 2", "left" }, .{ "2 + { a: 1.U8 }", "right" } }) |case| {
        var test_env = try TestEnv.init("Test", "x = " ++ case[0]);
        defer test_env.deinit();
        try test_env.assertTypeErrorTitles(&.{"Type Mismatch"});
        try test_env.assertTypeErrorsContain(&.{"The other side of `+` is a number, so the " ++ case[1] ++ " side must be a number too"});
    }
}
