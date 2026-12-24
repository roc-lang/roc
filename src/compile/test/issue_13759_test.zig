//! Regression tests for https://github.com/roc-lang/roc/issues/13759.
//!
//! A local definition that is not a lambda and that a function inside it
//! refers to is an error, and Boxy lowers a program holding one even when the
//! definition has another error or never finishes.

const harness = @import("lower_to_lir_harness.zig");

test "issue 13759: a local whose self-referencing lambda has a malformed parameter lowers under boxy" {
    try harness.expectLowersToLirWithOptions(
        \\p = {
        \\    t = { |=| t }
        \\}
        \\
        \\main! = |_args| Ok({})
    , .{
        .specialization_strategy = .boxy,
        .allow_user_errors = true,
        .expected_report_title = "Invalid Pattern Argument",
    });
}

test "issue 13759: a local whose self-referencing definition crashes lowers under boxy" {
    try harness.expectLowersToLirWithOptions(
        \\main! = |_args| {
        \\    t = {
        \\        _f = |_| t
        \\        crash "unreachable"
        \\    }
        \\    Ok({})
        \\}
    , .{
        .specialization_strategy = .boxy,
        .allow_user_errors = true,
        .expected_report_title = "Recursive Value",
    });
}
