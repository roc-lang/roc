//! Regression tests for https://github.com/roc-lang/roc/issues/13757.
//!
//! An optional field access on a later sibling definition in the same SCC
//! (`a = f.?x`, `f = |_| a`) reports the type mismatch between the record
//! access and the lambda, and the program still lowers under both
//! specialization strategies: rejecting `f`'s body retires `f` without making
//! the already-checked access's receiver erroneous.

const harness = @import("lower_to_lir_harness.zig");

const source =
    \\a = f.?x
    \\f = |_| a
    \\
    \\main! = |_args| {
    \\    _ = a
    \\    Ok({})
    \\}
;

test "issue 13757: Boxy lowers an optional field access on a later SCC sibling lambda" {
    try harness.expectLowersToLirWithOptions(source, .{
        .specialization_strategy = .boxy,
        .allow_user_errors = true,
        .expected_report_title = "Type Mismatch",
    });
}

test "issue 13757: Monotype lowers an optional field access on a later SCC sibling lambda" {
    try harness.expectLowersToLirWithOptions(source, .{
        .specialization_strategy = .lss,
        .allow_user_errors = true,
        .expected_report_title = "Type Mismatch",
    });
}
