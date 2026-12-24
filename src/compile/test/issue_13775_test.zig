//! Regression coverage for https://github.com/roc-lang/roc/issues/13775.
//! A nested interpolation whose inner part is a number, in a string that a
//! `match` on a `Str` pattern requires to be `Str`, reports the number as a
//! type mismatch. Every interpolation whose builtin `Str` dispatch checking
//! rejects is retired, so publication and lowering never meet a rejected
//! builtin `Str` interpolation in a checked body.

const harness = @import("lower_to_lir_harness.zig");

const source =
    \\x = "${"${1}"}"
    \\y = match x { "" => 1 }
    \\
    \\main! = |_args| {
    \\    echo!("")
    \\    Ok({})
    \\}
;

test "issue 13775: rejected nested number interpolation reports a type mismatch and lowers" {
    try harness.expectLowersToLirWithOptions(source, .{
        .allow_user_errors = true,
        .expected_report_title = "Type Mismatch",
    });
}

test "issue 13775: rejected nested number interpolation reports a type mismatch and lowers with boxy" {
    try harness.expectLowersToLirWithOptions(source, .{
        .specialization_strategy = .boxy,
        .allow_user_errors = true,
        .expected_report_title = "Type Mismatch",
    });
}
