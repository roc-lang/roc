//! Regression tests for https://github.com/roc-lang/roc/issues/13599.
//! An effect diagnostic on a function must highlight the effectful call that
//! makes the function effectful, in addition to the function's name or
//! annotation, so the programmer can find the cause directly.

const TestEnv = @import("TestEnv.zig");

test "issue 13599: effectful function name warning highlights the effectful call" {
    const source =
        \\greet = |name| {
        \\    echo!("Hello, ${name}!")
        \\    name
        \\}
        \\
        \\main! = |_| {
        \\    _name = greet("Roc")
        \\    Ok({})
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeWarning("Effectful Function Name");
    // `echo!("Hello, ${name}!")` occupies line 2, columns 5 through 28.
    try test_env.assertOneTypeProblemAlsoHighlightsWithin(.{ .line = 2, .start_column = 5, .end_column = 29 });
}

test "issue 13599: pure annotation on an effectful function highlights the effectful call" {
    const source =
        \\greet : Str -> Str
        \\greet = |name| {
        \\    echo!("Hello, ${name}!")
        \\    name
        \\}
        \\
        \\main! = |_| {
        \\    _name = greet("Roc")
        \\    Ok({})
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    // `echo!("Hello, ${name}!")` occupies line 3, columns 5 through 28.
    try test_env.assertOneTypeProblemAlsoHighlightsWithin(.{ .line = 3, .start_column = 5, .end_column = 29 });
}
