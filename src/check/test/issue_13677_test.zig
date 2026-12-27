//! Regression tests for issue 13677: an exhaustiveness check must not close a
//! tag row that a pending method choice decides (design.md "Exhaustiveness
//! Waits For Pending Method Choices").
//!
//! A top-level or other compile-time destructure is decided by compile-time
//! evaluation, which checking alone does not run, so these tests see its
//! pending diagnostic as a problem: they assert that it is the destructure's
//! own obligation against the method's settled `Try`, and no type mismatch.
//! `test/cli/Issue13677OkDestructureMethodResult.roc` runs the same programs
//! through evaluation.

const TestEnv = @import("./TestEnv.zig");

// https://github.com/roc-lang/roc/issues/13677
//
// `map_try`'s receiver is the result of `split_on` on a string literal whose
// type is decided at the module's end, so the `Ok` pattern meets `map_try`'s
// `Try` result only then.
test "issue 13677: unannotated top-level Ok destructure of map_try result" {
    var test_env = try TestEnv.init("Test",
        \\str = "1234,5678,9012"
        \\
        \\Ok(ids) = str.split_on(",").map_try(U64.from_str)
        \\
        \\result = ids
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Non Exhaustive Destructure", "Err(_)");
    try test_env.assertDefTypeOptions("result", "List(U64)", .{ .allow_type_errors = true });
}

test "issue 13677: unannotated top-level Ok destructure of a separately bound map_try result" {
    var test_env = try TestEnv.init("Test",
        \\str = "1234,5678,9012"
        \\
        \\maybe_ids = str.split_on(",").map_try(U64.from_str)
        \\
        \\Ok(ids) = maybe_ids
        \\
        \\result = ids
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Non Exhaustive Destructure", "Err(_)");
    try test_env.assertDefTypeOptions("result", "List(U64)", .{ .allow_type_errors = true });
}

// A `match` waits for the same method choice: its branches covering only
// `Ok` do not close the row the method's `Try` result will fill.
test "issue 13677: top-level match on a method result decided after literal defaulting" {
    var test_env = try TestEnv.init("Test",
        \\result = match "12".to_utf8().first() {
        \\    Ok(n) => n
        \\}
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Non Exhaustive Match", "Err(_)");
    try test_env.assertDefTypeOptions("result", "U8", .{ .allow_type_errors = true });
}

// A destructure inside a function body waits for the function's own
// generalization boundary, where its literal receiver is defaulted.
test "issue 13677: local destructure of a method result decided at the function's boundary" {
    var test_env = try TestEnv.init("Test",
        \\first_byte = |_| {
        \\    Ok(n) = "12".to_utf8().first()
        \\    n
        \\}
        \\
        \\result = first_byte({})
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Non Exhaustive Destructure", "Err(_)");
    try test_env.assertDefTypeOptions("result", "U8", .{ .allow_type_errors = true });
}

// The method's receiver is a value an earlier definition binds, so the
// pending choice was recorded before this definition began.
test "issue 13677: destructure of an earlier value awaiting its method choice" {
    var test_env = try TestEnv.init("Test",
        \\first = "12".to_utf8().first()
        \\
        \\Ok(n) = first
        \\
        \\result = n
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Non Exhaustive Destructure", "Err(_)");
    try test_env.assertDefTypeOptions("result", "U8", .{ .allow_type_errors = true });
}

// A destructure of a value that depends on a parameter runs at runtime, so
// once the method's `Try` result settles, its missing `Err` is reported
// against that settled type.
test "issue 13677: runtime destructure reports the settled missing Err" {
    var test_env = try TestEnv.init("Test",
        \\first_byte = |suffix| {
        \\    Ok(n) = "x".concat(suffix).to_utf8().first()
        \\    n
        \\}
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Non Exhaustive Destructure", "Try(U8, [ListWasEmpty])");
}

test "issue 13677: runtime match reports the settled missing Err" {
    var test_env = try TestEnv.init("Test",
        \\first_byte = |suffix| match "x".concat(suffix).to_utf8().first() {
        \\    Ok(n) => n
        \\}
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Non Exhaustive Match", "Try(U8, [ListWasEmpty])");
}

// The settled `Try` has an error row nothing produces, so `Ok` alone covers
// it, and the provisional diagnostic is withdrawn.
test "issue 13677: runtime destructure covered once the method's result settles" {
    var test_env = try TestEnv.init("Test",
        \\parse = |suffix| {
        \\    Ok(ids) = "1,2".concat(suffix).split_on(",").map_try(|_| Ok(1.U8))
        \\    ids
        \\}
    );
    defer test_env.deinit();
    try test_env.assertDefType("parse", "Str -> List(U8)");
}

// When the method choice stays pending into a function's scheme, the
// function's boundary closes the row as the patterns cover it: the `where`
// requirement's result is `[Ok(_)]`, and the body is exhaustive.
test "issue 13677: a choice left to the scheme closes its row at the boundary" {
    var test_env = try TestEnv.init("Test",
        \\get_ok = |source| {
        \\    Ok(n) = source.get()
        \\    n
        \\}
    );
    defer test_env.deinit();
    try test_env.assertDefType("get_ok", "a -> b where [a.get : a -> [Ok(b)]]");
}

// Only the row a pending method choice decides waits. The parameter's row is
// the patterns' to close before the function generalizes, so a use that
// passes a tag no branch covers is rejected.
test "issue 13677: a waiting match closes the parameter row no method choice decides" {
    var test_env = try TestEnv.init("Test",
        \\maybe = "12".to_utf8().first()
        \\
        \\f = |e| match (maybe, e) {
        \\    (Ok(a), Ok(b)) => a + b
        \\    (Err(_), Ok(b)) => b
        \\}
        \\
        \\result = f(Err(Bad))
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Type Mismatch", "[Err([Bad])]");
}

// A caller of the inner function chooses its parameter's `Err` payload, so
// that payload stays open when the match is judged after the function has
// been checked, and the match's missing `Err` is reported.
test "issue 13677: a waiting match leaves an inner function's parameter payload to its callers" {
    var test_env = try TestEnv.init("Test",
        \\maybe = "12".to_utf8().first()
        \\
        \\outer = |_| {
        \\    g = |e| {
        \\        seen = match e {
        \\            Ok(_) => 1.U8
        \\            Err(_) => 0
        \\        }
        \\        match (maybe, e) {
        \\            (Ok(a), Ok(b)) => a + b + seen
        \\            (Err(_), _) => seen
        \\        }
        \\    }
        \\    g(Err("bad"))
        \\}
    );
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Non Exhaustive Match", "(Ok(_), Err(_))");
}
