//! Regression tests for https://github.com/roc-lang/roc/issues/13759.
//!
//! A recursive local value, one referenced from a lambda inside its own
//! right-hand side, whose right-hand side diverges binds nothing, and Boxy
//! lowering must not try to fill its recursive slot.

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

test "issue 13759: a recursive local whose value crashes lowers under boxy" {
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
    });
}
