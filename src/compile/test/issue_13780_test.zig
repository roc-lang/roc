//! Regression test for https://github.com/roc-lang/roc/issues/13780.
//!
//! A local function that checking promotes to its own procedure can sit inside
//! an expression that a late checking step (the post-check strict value cycle
//! rejection, or the effectful-expect rejection) replaces with a runtime
//! error. Checking must report the rejection's diagnostic, and publishing the
//! checked artifact must not reference the promoted lambda that is no longer
//! reachable.

const base = @import("base");
const harness = @import("lower_to_lir_harness.zig");

test "issue 13780: promoted local fn inside a strict value cycle reports a circular value definition" {
    for ([_]base.SpecializationStrategy{ .boxy, .lss }) |strategy| {
        try harness.expectLowersToLirWithOptions(
            \\a = {
            \\    p = |_| a
            \\    for _ in [] {}
            \\    0
            \\}
            \\
            \\main! = |_args| Ok({})
        , .{
            .specialization_strategy = strategy,
            .allow_user_errors = true,
            .expected_report_title = "Circular Value Definition",
        });
    }
}

test "issue 13780: promoted local fn inside an effectful expect reports an effectful expect" {
    for ([_]base.SpecializationStrategy{ .boxy, .lss }) |strategy| {
        try harness.expectLowersToLirWithOptions(
            \\expect {
            \\    f = |_| 0
            \\    for! _ in [] {}
            \\    Bool.True
            \\}
            \\
            \\main! = |_args| Ok({})
        , .{
            .specialization_strategy = strategy,
            .allow_user_errors = true,
            .expected_report_title = "Effectful Expect",
        });
    }
}

test "issue 13780: promoted local fn beside a constant inside a strict value cycle reports a circular value definition" {
    for ([_]base.SpecializationStrategy{ .boxy, .lss }) |strategy| {
        try harness.expectLowersToLirWithOptions(
            \\a = {
            \\    n = List.len([1, 2, 3])
            \\    q = |_| a
            \\    for _ in [] {}
            \\    n
            \\}
            \\
            \\main! = |_args| Ok({})
        , .{
            .specialization_strategy = strategy,
            .allow_user_errors = true,
            .expected_report_title = "Circular Value Definition",
        });
    }
}
