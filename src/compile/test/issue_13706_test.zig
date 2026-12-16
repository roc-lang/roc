//! Regression tests for https://github.com/roc-lang/roc/issues/13706.
//!
//! A closure that captures a binder whose value is erroneous, inside an
//! anonymous lambda that a top-level value evaluates, reports the mistake that
//! made the binder erroneous and still lowers to LIR.

const harness = @import("lower_to_lir_harness.zig");

test "issue 13706: an applied lambda whose nested closure captures an undefined name lowers" {
    try harness.expectLowersToLirWithOptions(
        \\value = (|| {
        \\    x = missing
        \\    _same = |_| x
        \\    1
        \\})()
        \\
        \\main! = |_args| {
        \\    _ = value
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Name Not In Scope" });
}

test "issue 13706: a passed lambda whose nested closure captures a type mismatch lowers" {
    try harness.expectLowersToLirWithOptions(
        \\run : (U64 -> U64) -> U64
        \\run = |apply| apply(3)
        \\
        \\value = run(|from| {
        \\    bad = 5.I64 + from
        \\    tick = || bad
        \\    tick()
        \\})
        \\
        \\main! = |_args| {
        \\    _ = value
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Type Mismatch" });
}
