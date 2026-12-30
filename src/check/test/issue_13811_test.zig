//! Regression test for issue 13811.

const TestEnv = @import("./TestEnv.zig");

// repro for https://github.com/roc-lang/roc/issues/13811
//
// When the unused value of a statement is a `Try`, the report mentions the `?`
// syntax, which unwraps the `Ok` value and returns early on `Err`. The checked
// text ends in a backtick so that it matches `?` in inline code, either alone
// or as a suffix of an expression, and not a question mark in prose.

test "issue 13811: the report for an unused Try statement value mentions the ? syntax" {
    const source =
        \\line : Str -> Try({}, [Interrupted, StdoutErr(Str)])
        \\line = |_| Ok({})
        \\
        \\run : () -> Try({}, [Interrupted, StdoutErr(Str)])
        \\run = || {
        \\    line("mpc pause")
        \\    Ok({})
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Type Mismatch", "?`");
}
