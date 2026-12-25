//! Rejecting an effectful top-level value retires its right-hand side as a
//! runtime error without writing `.err` into its solved class, which may be
//! shared with an imported/builtin nominal type (such as `Str`) or another
//! definition (design.md "Every Rejection Is Explicit Recovery").

const base = @import("base");
const harness = @import("lower_to_lir_harness.zig");

test "an effectful top-level value does not poison a shared nominal class used by other functions" {
    for ([_]base.SpecializationStrategy{ .boxy, .lss }) |strategy| {
        try harness.expectLowersToLirWithOptions(
            \\T := [A].{
            \\    f : Str -> Bool
            \\    f = |_| True
            \\
            \\    id! : a0, (a0 -> a1) => a0
            \\    id! = |x, _| x
            \\
            \\    g! : Str => Bool
            \\    g! = |_| T.id!(T.f(""), |_| False)
            \\}
            \\
            \\v = T.id!("", {
            \\    h : Str -> Str
            \\    h = |_| ""
            \\    h
            \\})
            \\
            \\main! = |_args| {
            \\    _ = T.g!("")
            \\    Ok({})
            \\}
        , .{
            .specialization_strategy = strategy,
            .allow_user_errors = true,
            .expected_report_title = "Effectful Top Level Value",
        });
    }
}

test "annotated and destructured effectful top-level values lower cleanly without poisoning Str" {
    for ([_]base.SpecializationStrategy{ .boxy, .lss }) |strategy| {
        try harness.expectLowersToLirWithOptions(
            \\T := [A].{
            \\    id! : a => a
            \\    id! = |x| x
            \\
            \\    f : Str -> Bool
            \\    f = |_| True
            \\}
            \\
            \\v : Str
            \\v = T.id!("")
            \\
            \\(a, _) = T.id!(("", ""))
            \\
            \\main! = |_args| {
            \\    _ = T.f("")
            \\    _ = v
            \\    _ = a
            \\    Ok({})
            \\}
        , .{
            .specialization_strategy = strategy,
            .allow_user_errors = true,
            .expected_report_title = "Effectful Top Level Value",
        });
    }
}
