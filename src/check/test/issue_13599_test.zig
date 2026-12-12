//! Regression tests for https://github.com/roc-lang/roc/issues/13599.
//! An effect diagnostic on a function must highlight what makes the function
//! effectful (an effectful call or a `for!` loop) and name which of the two it
//! is, in addition to the function's name or annotation, so the programmer can
//! find the cause directly.

const std = @import("std");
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
    try test_env.assertOneTypeProblemMsgContains("Effectful Function Name", "This function calls an effectful function, so there must be a `!` at the end of its name.");
    try test_env.assertOneTypeProblemMsgContains("Effectful Function Name", "It calls an effectful function here:");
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
    const title = "Effectful Function Annotated As Pure";
    try test_env.assertOneTypeProblemMsgContains(title, "This function is annotated as pure, but its body calls an effectful function.");
    try test_env.assertOneTypeProblemMsgContains(title, "and add `!` to the end of its name.");
    // `echo!("Hello, ${name}!")` occupies line 3, columns 5 through 28.
    try test_env.assertOneTypeProblemAlsoHighlightsWithin(.{ .line = 3, .start_column = 5, .end_column = 29 });
    // The annotation's type, `Str -> Str`, occupies line 1, columns 9 through 18.
    try test_env.assertOneTypeProblemAlsoHighlightsWithin(.{ .line = 1, .start_column = 9, .end_column = 19 });
}

test "issue 13599: pure annotation on an effectful function whose name ends in ! asks only for =>" {
    const source =
        \\greet! : Str -> Str
        \\greet! = |name| {
        \\    echo!("Hello, ${name}!")
        \\    name
        \\}
        \\
        \\main! = |_| {
        \\    _name = greet!("Roc")
        \\    Ok({})
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    const title = "Effectful Function Annotated As Pure";
    const rendered = try test_env.allocOneTypeProblemMsg(title);
    defer test_env.gpa.free(rendered);
    try std.testing.expect(std.mem.find(u8, rendered, "in the annotation. Otherwise, remove the effect from its body.") != null);
    try std.testing.expect(std.mem.find(u8, rendered, "to the end of its name") == null);
}

test "issue 13599: effectful function name warning names a for! loop as the cause" {
    const source =
        \\sum : Stream(U64) => U64
        \\sum = |s| {
        \\    var $total = 0
        \\    for! n in s {
        \\        $total = $total + n
        \\    }
        \\    $total
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeWarning("Effectful Function Name");
    try test_env.assertOneTypeProblemMsgContains("Effectful Function Name", "This function runs a `for!` loop, so there must be a `!` at the end of its name.");
    // The loop's header, `for! n in s`, occupies line 4, columns 5 through 15.
    try test_env.assertOneTypeProblemAlsoHighlightsWithin(.{ .line = 4, .start_column = 5, .end_column = 16 });
}

test "issue 13599: an effectful lambda passed where a pure function is expected highlights the effectful call" {
    const source =
        \\main! = |_| {
        \\    _names = List.map(["Roc"], |name| {
        \\        echo!(name)
        \\        name
        \\    })
        \\    Ok({})
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Type Mismatch", "It calls an effectful function here:");
    // `echo!(name)` occupies line 3, columns 9 through 19.
    try test_env.assertOneTypeProblemAlsoHighlightsWithin(.{ .line = 3, .start_column = 9, .end_column = 20 });
}

test "issue 13599: an effectful lambda passed to a method where a pure function is expected highlights the effectful call" {
    const source =
        \\main! = |_| {
        \\    _names = ["Roc"].map(|name| {
        \\        echo!(name)
        \\        name
        \\    })
        \\    Ok({})
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Type Mismatch", "It calls an effectful function here:");
    // `echo!(name)` occupies line 3, columns 9 through 19.
    try test_env.assertOneTypeProblemAlsoHighlightsWithin(.{ .line = 3, .start_column = 9, .end_column = 20 });
}
