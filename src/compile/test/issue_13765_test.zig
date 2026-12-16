//! Regression test for https://github.com/roc-lang/roc/issues/13765: an
//! associated alias inside a redeclared nested nominal that refers to that
//! nominal reports "Type Redeclared" and publishes its checked artifact,
//! rather than tripping the sealed-view invariant that every reached nominal
//! names a declaration whose owner publication resolves.

const expectLowersToLirWithOptions = @import("lower_to_lir_harness.zig").expectLowersToLirWithOptions;

test "issue 13765: an alias referring to a redeclared nested nominal reports the redeclaration" {
    const source =
        \\U := [].{
        \\    B : U8
        \\    a = {
        \\        U := [].{
        \\            B := [].{
        \\                I : B
        \\            }
        \\        }
        \\        0
        \\    }
        \\}
        \\
        \\main! = |_args| {
        \\    echo!("ok")
        \\    Ok({})
        \\}
    ;
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Type Redeclared", .specialization_strategy = .boxy });
}
