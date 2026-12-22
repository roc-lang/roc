//! Regression tests for https://github.com/roc-lang/roc/issues/13676.
//!
//! A top-level value that pairs a polymorphic top-level constant with an
//! undefined name always crashes, so it binds nothing and its right-hand side
//! is evaluated once by a valueless-binding root. Each program reports
//! `Name Not In Scope` once and lowers through boxy lowering, which reads the
//! constant's instance at that root's closed type.

const harness = @import("lower_to_lir_harness.zig");

test "issue 13676: a tuple of a tag constant and an undefined name reports the name and lowers" {
    try harness.expectLowersToLirWithOptions(
        \\tag = A
        \\
        \\entry = (tag, nope)
        \\
        \\main! = |_args| {
        \\    echo!("hi")
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Name Not In Scope", .expected_report_count = 1, .specialization_strategy = .boxy });
}

test "issue 13676: a tuple of an empty list constant and an undefined name reports the name and lowers" {
    try harness.expectLowersToLirWithOptions(
        \\empty = []
        \\
        \\entry = (empty, nope)
        \\
        \\main! = |_args| {
        \\    echo!("hi")
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Name Not In Scope", .expected_report_count = 1, .specialization_strategy = .boxy });
}

test "issue 13676: an annotated open tag constant beside an undefined name reports the name and lowers" {
    try harness.expectLowersToLirWithOptions(
        \\tag : [A]
        \\tag = A
        \\
        \\entry = { x: tag, y: nope }
        \\
        \\main! = |_args| {
        \\    echo!("hi")
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Name Not In Scope", .expected_report_count = 1, .specialization_strategy = .boxy });
}

test "issue 13676: polymorphic constants read inside a lambda beside an undefined name report the name and lower" {
    try harness.expectLowersToLirWithOptions(
        \\tag = A
        \\empty = []
        \\
        \\entry = (List.map([tag], |t| (t, empty)), nope)
        \\
        \\main! = |_args| {
        \\    echo!("hi")
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Name Not In Scope", .expected_report_count = 1, .specialization_strategy = .boxy });
}
