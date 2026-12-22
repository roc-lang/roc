//! Regression test for https://github.com/roc-lang/roc/issues/14008.
//!
//! `both`'s where clause asks one type for two formats' `read` methods, which
//! checking rejects as a method conflict. Using `both` at a type that has the
//! first format's `read` reports that diagnostic and still lowers the program
//! (the rejected use becomes a checked runtime error) under both lowering
//! strategies.

const expectLowersToLirWithOptions = @import("lower_to_lir_harness.zig").expectLowersToLirWithOptions;

const source =
    \\Formats := [].{
    \\    Left := [L].{
    \\        a.Readable : where [a.read : Left -> a]
    \\    }
    \\
    \\    Right := [R].{
    \\        a.Readable : where [a.read : Right -> a]
    \\    }
    \\
    \\    both : {} -> a where [a.Left.Readable, a.Right.Readable]
    \\    both = |{}| crash "never called"
    \\}
    \\
    \\Thing := [T].{
    \\    read : Formats.Left -> Thing
    \\    read = |_| T
    \\}
    \\
    \\thing : Thing
    \\thing = Formats.both({})
    \\
    \\main! = |_args| {
    \\    echo!("reached main")
    \\    Ok({})
    \\}
;

test "issue 14008: using a definition whose where clause asks for two formats' read reports the conflict and lowers (boxy)" {
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Type Mismatch", .specialization_strategy = .boxy });
}

test "issue 14008: using a definition whose where clause asks for two formats' read reports the conflict and lowers (lss)" {
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Type Mismatch", .specialization_strategy = .lss });
}
