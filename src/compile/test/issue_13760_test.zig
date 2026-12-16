//! Repro test for https://github.com/roc-lang/roc/issues/13760
//!
//! A closed record pattern that does not match the fields of a top-level
//! record constant holding a numeral is a type mismatch. The program reports
//! it, and Boxy still lowers the constant and a field read of it to LIR.
const harness = @import("lower_to_lir_harness.zig");

test "issue 13760: Boxy lowers a numeric field read of a constant whose record destructure is rejected" {
    try harness.expectLowersToLirWithOptions(
        \\rec = { a: 1, c: Bad }
        \\x = rec.a
        \\{ c } = rec
        \\
        \\main! = |_args| {
        \\    Ok({})
        \\}
    , .{
        .specialization_strategy = .boxy,
        .allow_user_errors = true,
        .expected_report_title = "Type Mismatch",
    });
}
