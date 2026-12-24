//! Regression tests for https://github.com/roc-lang/roc/issues/14165: a `match`
//! whose exhaustiveness judgment was postponed and which a type error then
//! replaced with a runtime error is not judged.

const expectLowersToLirWithOptions = @import("lower_to_lir_harness.zig").expectLowersToLirWithOptions;

test "issue 14165: a rejected match with a postponed exhaustiveness judgment is reported" {
    const source =
        \\f : Str -> Try(a, [Bad, ..errs]) where [a.read : Str -> Try(a, [Bad, ..errs])]
        \\f = |s| {
        \\    T : a
        \\    T.read(s)
        \\}
        \\
        \\g : Str -> Try(a, Str) where [a.read : Str -> Try(a, [Bad, Gone])]
        \\g = |s|
        \\    match f(s) {
        \\        Ok(v) => Ok(v)
        \\        Err(Typo) => Err("gone")
        \\        Err(Bad) => Err("bad")
        \\    }
        \\
        \\main! = |_args| Ok({})
    ;
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Type Mismatch", .specialization_strategy = .lss });
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Type Mismatch", .specialization_strategy = .boxy });
}
