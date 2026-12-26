//! Regression tests for https://github.com/roc-lang/roc/issues/14164: checking
//! finishes when a `where` clause on an open row's variable writes a requirement
//! that is not a function.

const expectLowersToLirWithOptions = @import("lower_to_lir_harness.zig").expectLowersToLirWithOptions;

test "issue 14164: a concrete type required on an open row is reported" {
    const source =
        \\f : { id : U64, ..others } -> Str where [others.d : Str]
        \\f = |_| "y"
        \\
        \\x = f({ id: 1 })
        \\
        \\main! = |_args| Ok({})
    ;
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Where Requirement Not A Function", .specialization_strategy = .lss });
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Where Requirement Not A Function", .specialization_strategy = .boxy });
}

test "issue 14164: a type variable required on an open row is reported" {
    const source =
        \\f : { id : U64, ..others } -> Str where [others.d : b]
        \\f = |_| "y"
        \\
        \\x = f({ id: 1 })
        \\
        \\main! = |_args| Ok({})
    ;
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Where Requirement Not A Function", .specialization_strategy = .lss });
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Where Requirement Not A Function", .specialization_strategy = .boxy });
}

test "issue 14164: a hole required on an open row is decided at the call" {
    const source =
        \\f : { id : U64, ..others } -> Str where [others.d : _]
        \\f = |_| "y"
        \\
        \\x = f({ id: 1 })
        \\
        \\main! = |_args| Ok({})
    ;
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Missing Method", .specialization_strategy = .lss });
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Missing Method", .specialization_strategy = .boxy });
}
