//! Regression tests for issue 14123: a function that matches only the `Ok` of
//! a method result on an unannotated string defined outside it checks exactly
//! as it does when the string is annotated `Str`.
//!
//! The method returns a `Try`, so each program's one problem is its pattern's
//! missing `Err(_)`, with no type mismatch at the definition or at any use.
//! Where the value is constant, compile-time evaluation decides that problem;
//! checking alone does not run it, so these tests see it as pending.
//! `test/cli/Issue14123OkDestructureOuterString.roc` runs the constant programs
//! through evaluation.

const TestEnv = @import("./TestEnv.zig");

// https://github.com/roc-lang/roc/issues/14123
//
// The smallest program: the string's type is decided at the module's end, after
// `f` has generalized, and both `f` and its use must meet `first`'s `Try`.
test "issue 14123: unannotated top-level string's method result destructured in a function" {
    var test_env = try TestEnv.init("Test",
        \\str = "12"
        \\
        \\f = |_| {
        \\    Ok(x) = str.to_utf8().first()
        \\    x
        \\}
        \\
        \\result = f({})
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Non Exhaustive Destructure", "Err(_)");
    try test_env.assertDefTypeOptions("result", "U8", .{ .allow_type_errors = true });
}

// The index is a parameter, so the destructure runs at runtime and its missing
// `Err` is reported against `get`'s `Try`.
test "issue 14123: function argument reaches the method on a top-level string" {
    var test_env = try TestEnv.init("Test",
        \\str = "12"
        \\
        \\at = |i| {
        \\    Ok(x) = str.to_utf8().get(i)
        \\    x
        \\}
        \\
        \\result = at(0)
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Non Exhaustive Destructure", "Err(_)");
    try test_env.assertDefTypeOptions("result", "U8", .{ .allow_type_errors = true });
}

// A `match` waits for the same method choice a destructure does.
test "issue 14123: match on a top-level string's method result in a function" {
    var test_env = try TestEnv.init("Test",
        \\str = "12"
        \\
        \\at = |i| match str.to_utf8().get(i) {
        \\    Ok(x) => x
        \\}
        \\
        \\result = at(0)
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Non Exhaustive Match", "Err(_)");
    try test_env.assertDefTypeOptions("result", "U8", .{ .allow_type_errors = true });
}

// `convert` chooses the element type, so each use of `parse` has its own, while
// the string they share is one `Str`.
test "issue 14123: callback-chosen method result used at two types" {
    var test_env = try TestEnv.init("Test",
        \\str = "12"
        \\
        \\parse = |convert| {
        \\    Ok(xs) = str.split_on(",").map_try(convert)
        \\    xs
        \\}
        \\
        \\numbers = parse(|_| Ok(1.U8))
        \\
        \\result = parse(|_| Ok("a"))
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Non Exhaustive Destructure", "Err(_)");
    try test_env.assertDefTypeOptions("result", "List(Str)", .{ .allow_type_errors = true });
}

// The function that destructures is itself inside another function.
test "issue 14123: top-level string's method result destructured in a nested function" {
    var test_env = try TestEnv.init("Test",
        \\str = "12"
        \\
        \\nested = |k| {
        \\    g = |_| {
        \\        Ok(x) = str.to_utf8().first()
        \\        x
        \\    }
        \\    g(k)
        \\}
        \\
        \\result = nested({})
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Non Exhaustive Destructure", "Err(_)");
    try test_env.assertDefTypeOptions("result", "U8", .{ .allow_type_errors = true });
}

// The string belongs to an enclosing function rather than to the top level.
test "issue 14123: enclosing function's string destructured in a nested function" {
    var test_env = try TestEnv.init("Test",
        \\in_fn = |k| {
        \\    s = "12"
        \\    g = |i| {
        \\        Ok(x) = s.to_utf8().get(i)
        \\        x
        \\    }
        \\    g(k)
        \\}
        \\
        \\result = in_fn(0)
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Non Exhaustive Destructure", "Err(_)");
    try test_env.assertDefTypeOptions("result", "U8", .{ .allow_type_errors = true });
}

// `outer` quantifies the receiver, so its scheme requires a `get` whose result
// holds only `Ok`, even though the pattern sits in a function inside it. A
// type whose `get` can also return `Err` does not meet that requirement.
test "issue 14123: enclosing function's parameter requires an Ok-only method" {
    const definitions =
        \\outer = |s| {
        \\    g = |_| {
        \\        Ok(x) = s.get()
        \\        x
        \\    }
        \\    g({})
        \\}
        \\
        \\A := [A].{
        \\    get : A -> Try(U8, [Bad])
        \\    get = |_| Err(Bad)
        \\}
        \\
        \\B := [B].{
        \\    get : B -> [Ok(U8)]
        \\    get = |_| Ok(7)
        \\}
        \\
    ;
    {
        var test_env = try TestEnv.init("Test", definitions ++
            \\
            \\result = outer(B.B)
        );
        defer test_env.deinit();
        try test_env.assertDefType("result", "U8");
    }
    {
        var test_env = try TestEnv.init("Test", definitions ++
            \\
            \\result = outer(A.A)
        );
        defer test_env.deinit();
        try test_env.assertOneTypeProblemMsgContains("Type Mismatch", "But I need it to have the type:");
    }
}

// Each use of `f` copies the method's result, and `g` copies a copy. Every one
// of them holds both of `first`'s tags once the string is a `Str`.
test "issue 14123: method result returned whole from a function that destructures it" {
    var test_env = try TestEnv.init("Test",
        \\str = "12"
        \\
        \\f = |_| {
        \\    r = str.to_utf8().first()
        \\    Ok(_) = r
        \\    r
        \\}
        \\
        \\g = |k| f(k)
        \\
        \\result = match g({}) {
        \\    Ok(x) => x
        \\    Err(ListWasEmpty) => 0
        \\}
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Non Exhaustive Destructure", "Err(_)");
    try test_env.assertDefTypeOptions("result", "U8", .{ .allow_type_errors = true });
}

// Two functions between the string's scope and the pattern: the site waits
// through both of their boundaries for the one that owns the string.
test "issue 14123: enclosing string's method result destructured two functions deeper" {
    var test_env = try TestEnv.init("Test",
        \\top = |k| {
        \\    s = "12"
        \\    a = |_| {
        \\        b = |i| {
        \\            Ok(x) = s.to_utf8().get(i)
        \\            x
        \\        }
        \\        b(k) + b(1)
        \\    }
        \\    a({}) + a({})
        \\}
        \\
        \\result = top(0)
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Non Exhaustive Destructure", "Err(_)");
    try test_env.assertDefTypeOptions("result", "U8", .{ .allow_type_errors = true });
}

// A use of `outer`'s own `g` asks its copy of the result for a tag that `g`'s
// pattern leaves out, so the mismatch is that use's, reported once.
test "issue 14123: use needs a tag the enclosing definition's pattern leaves out" {
    var test_env = try TestEnv.init("Test",
        \\outer = |s| {
        \\    g = |_| {
        \\        r = s.get()
        \\        Ok(_) = r
        \\        r
        \\    }
        \\    match g({}) {
        \\        Ok(n) => n
        \\        Bad => 0
        \\    }
        \\}
        \\
        \\B := [B].{
        \\    get : B -> [Ok(U8), Bad]
        \\    get = |_| Bad
        \\}
        \\
        \\result = outer(B.B)
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Type Mismatch", "But you are trying to use it as:");
}

// Each use's copy meets the same declared type, and each use is a mismatch of
// its own.
test "issue 14123: every use that needs a tag the definition leaves out is reported" {
    var test_env = try TestEnv.init("Test",
        \\Got : [Ok(U8), Bad]
        \\
        \\outer = |s| {
        \\    g = |_| {
        \\        r = s.get()
        \\        Ok(_) = r
        \\        r
        \\    }
        \\    first : Got
        \\    first = g(1.U8)
        \\    second : Got
        \\    second = g(2.U8)
        \\    third : Got
        \\    third = g(3.U8)
        \\    (first, second, third)
        \\}
    );
    defer test_env.deinit();
    try test_env.assertTypeErrorsContain(&.{ "first = g(1.U8)", "second = g(2.U8)", "third = g(3.U8)" });
}

// `fold` leaves its state's row open, so `f`'s pattern closes it once `str` is
// a `Str`. By then every use has settled at one type, and each is a mismatch.
test "issue 14123: identical uses that need a tag the definition leaves out are each reported" {
    var test_env = try TestEnv.init("Test",
        \\Got : [Ok(U8), Bad]
        \\
        \\str = "12"
        \\
        \\f = |start| {
        \\    r = str.to_utf8().fold(Ok(start), |_, byte| Ok(byte))
        \\    Ok(_) = r
        \\    r
        \\}
        \\
        \\first : U8 -> Got
        \\first = |n| f(n)
        \\
        \\second : U8 -> Got
        \\second = |n| f(n)
        \\
        \\third : U8 -> Got
        \\third = |n| f(n)
        \\
        \\fits : U8 -> [Ok(U8)]
        \\fits = |n| f(n)
    );
    defer test_env.deinit();
    try test_env.assertTypeErrorsContain(&.{ "first = |n| f(n)", "second = |n| f(n)", "third = |n| f(n)" });
}

// `get` decides what `r` is, so `is_ok` is `Try`'s method, not one looked up
// on the plain tag union the branches name.
test "issue 14123: method called on a matched result of a top-level string's method" {
    var test_env = try TestEnv.init("Test",
        \\str = "12"
        \\
        \\f = |i| {
        \\    r = str.to_utf8().get(i)
        \\    n = match r { Ok(x) => x, Err(OutOfBounds) => 0 }
        \\    if r.is_ok() n else 1
        \\}
        \\
        \\result = f(0)
    );
    defer test_env.deinit();
    try test_env.assertDefType("result", "U8");
}

// `a` and `b` have one result type, which the method `b` calls decides, so a
// use of `a` needs that method's requirement as much as a use of `b` does.
test "issue 14123: recursive function whose peer calls a top-level string's method" {
    var test_env = try TestEnv.init("Test",
        \\str = "12"
        \\
        \\a = |n| if n == 0 b(n) else a(n - 1)
        \\
        \\b = |n| if n > 5 a(n - 1) else str.count_utf8_bytes()
        \\
        \\result = a(3.U64)
    );
    defer test_env.deinit();
    try test_env.assertDefType("result", "U64");
}
