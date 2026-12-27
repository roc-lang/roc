//! Regression test for https://github.com/roc-lang/roc/issues/14073.
//!
//! A non-exhaustive destructure inside a lambda that a block in a function
//! body evaluates to is a user error: checking reports it once and the
//! program still lowers, without violating a compile-time finalization
//! invariant.

const harness = @import("lower_to_lir_harness.zig");

test "issue 14073: destructure in a block-wrapped lambda in main! reports its missing case once" {
    try harness.expectLowersToLirWithOptions(
        \\main! = |_| {
        \\    _ = {
        \\        |_| {
        \\            D() = B
        \\            {}
        \\        }
        \\    }
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Non Exhaustive Destructure", .expected_report_count = 1 });
}

test "issue 14073: destructure in a block-wrapped lambda in a pure function reports its missing case once" {
    try harness.expectLowersToLirWithOptions(
        \\o = || {
        \\    _ = {
        \\        |_| {
        \\            D() = B
        \\            {}
        \\        }
        \\    }
        \\    {}
        \\}
        \\
        \\main! = |_| {
        \\    o()
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Non Exhaustive Destructure", .expected_report_count = 1 });
}
