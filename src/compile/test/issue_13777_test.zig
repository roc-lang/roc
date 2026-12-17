//! Regression tests for https://github.com/roc-lang/roc/issues/13777: a binder
//! from a top-level tuple destructure, matched first as a record and then,
//! nested inside that branch, against a rejected literal pattern, lowers under
//! both strategies. The use of the destructured constant must carry evidence
//! for every dictionary its constant template takes.

const expectLowersToLirWithOptions = @import("lower_to_lir_harness.zig").expectLowersToLirWithOptions;

const source =
    \\(a, _) = (crash "", {})
    \\b = match a {
    \\    { r } => match a {
    \\        "" => 1
    \\    }
    \\}
    \\
    \\main! = |_args| Ok({})
;

test "issue 13777: destructured constant matched against a rejected nested literal pattern lowers (lss)" {
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .specialization_strategy = .lss });
}

test "issue 13777: destructured constant matched against a rejected nested literal pattern lowers (boxy)" {
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .specialization_strategy = .boxy });
}
