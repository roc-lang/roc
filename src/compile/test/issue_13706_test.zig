//! Regression tests for https://github.com/roc-lang/roc/issues/13706.
//!
//! A closure that captures a binder whose value is erroneous, inside an
//! anonymous lambda that a top-level value evaluates, reports the mistake that
//! made the binder erroneous and still lowers to LIR, under both
//! specialization strategies.

const base = @import("base");
const harness = @import("lower_to_lir_harness.zig");

const undefined_name_source =
    \\value = (|| {
    \\    x = missing
    \\    _same = |_| x
    \\    1
    \\})()
    \\
    \\main! = |_args| {
    \\    _ = value
    \\    Ok({})
    \\}
;

const type_mismatch_source =
    \\run : (U64 -> U64) -> U64
    \\run = |apply| apply(3)
    \\
    \\value = run(|from| {
    \\    bad = 5.I64 + from
    \\    tick = || bad
    \\    tick()
    \\})
    \\
    \\main! = |_args| {
    \\    _ = value
    \\    Ok({})
    \\}
;

fn expectUndefinedNameLowers(strategy: base.SpecializationStrategy) harness.LowerToLirHarnessError!void {
    try harness.expectLowersToLirWithOptions(undefined_name_source, .{
        .allow_user_errors = true,
        .expected_report_title = "Name Not In Scope",
        .specialization_strategy = strategy,
    });
}

fn expectTypeMismatchLowers(strategy: base.SpecializationStrategy) harness.LowerToLirHarnessError!void {
    try harness.expectLowersToLirWithOptions(type_mismatch_source, .{
        .allow_user_errors = true,
        .expected_report_title = "Type Mismatch",
        .specialization_strategy = strategy,
    });
}

test "issue 13706: an applied lambda whose nested closure captures an undefined name lowers" {
    try expectUndefinedNameLowers(.lss);
}

test "issue 13706: an applied lambda whose nested closure captures an undefined name lowers under boxy" {
    try expectUndefinedNameLowers(.boxy);
}

test "issue 13706: a passed lambda whose nested closure captures a type mismatch lowers" {
    try expectTypeMismatchLowers(.lss);
}

test "issue 13706: a passed lambda whose nested closure captures a type mismatch lowers under boxy" {
    try expectTypeMismatchLowers(.boxy);
}
