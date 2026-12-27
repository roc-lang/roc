//! Regression tests for https://github.com/roc-lang/roc/issues/13754.
//!
//! A top-level value that compares a tag with a later sibling definition in
//! the same SCC (`r = C == a`, `a = || r`) is rejected, and the program still
//! lowers under both specialization strategies: the rejected comparison is a
//! checked crash, so post-check lowering never reads an erroneous checked type.
//! `==` reports that the lambda cannot be compared for equality, and `<` that
//! it does not work on functions.

const harness = @import("lower_to_lir_harness.zig");

const equality_source =
    \\r = C == a
    \\a = || r
    \\
    \\main! = |_args| {
    \\    _ = r
    \\    Ok({})
    \\}
;

const less_than_source =
    \\r = C < a
    \\a = || r
    \\
    \\main! = |_args| {
    \\    _ = r
    \\    Ok({})
    \\}
;

test "issue 13754: Boxy lowers a tag compared with == to a later SCC sibling lambda" {
    try harness.expectLowersToLirWithOptions(equality_source, .{
        .specialization_strategy = .boxy,
        .allow_user_errors = true,
        .expected_report_title = "Type Does Not Support Equality",
    });
}

test "issue 13754: Monotype lowers a tag compared with == to a later SCC sibling lambda" {
    try harness.expectLowersToLirWithOptions(equality_source, .{
        .specialization_strategy = .lss,
        .allow_user_errors = true,
        .expected_report_title = "Type Does Not Support Equality",
    });
}

test "issue 13754: Boxy lowers a tag compared with < to a later SCC sibling lambda" {
    try harness.expectLowersToLirWithOptions(less_than_source, .{
        .specialization_strategy = .boxy,
        .allow_user_errors = true,
        .expected_report_title = "Operator Used On Function",
    });
}

test "issue 13754: Monotype lowers a tag compared with < to a later SCC sibling lambda" {
    try harness.expectLowersToLirWithOptions(less_than_source, .{
        .specialization_strategy = .lss,
        .allow_user_errors = true,
        .expected_report_title = "Operator Used On Function",
    });
}
