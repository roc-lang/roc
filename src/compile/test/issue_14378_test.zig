//! Repro for https://github.com/roc-lang/roc/issues/14378
//!
//! A derived encoder can reach a method that checking rejected. Checking
//! reports the rejected method, and the program still lowers under both
//! specialization strategies, so a build shows the report.

const harness = @import("lower_to_lir_harness.zig");

/// `T`'s `encoder_for` is not a function, so the encoder derived for the
/// record holding a `T` calls a rejected method.
const source =
    \\T := [A].{
    \\    encoder_for = 5
    \\}
    \\
    \\unused = |_| Json.to_str({ a: T.A })
    \\
    \\main! = |_args| {
    \\    echo!("hi")
    \\    Ok({})
    \\}
;

test "issue 14378: Boxy lowers a derived encoder that calls a rejected method" {
    try harness.expectLowersToLirWithOptions(source, .{
        .specialization_strategy = .boxy,
        .allow_user_errors = true,
        .expected_report_title = "Type Mismatch",
    });
}

test "issue 14378: Monotype lowers a derived encoder that calls a rejected method" {
    try harness.expectLowersToLirWithOptions(source, .{
        .specialization_strategy = .lss,
        .allow_user_errors = true,
        .expected_report_title = "Type Mismatch",
    });
}
