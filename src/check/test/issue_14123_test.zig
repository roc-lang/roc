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
