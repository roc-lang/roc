//! Regression tests for https://github.com/roc-lang/roc/issues/13765: types
//! nested in a block-local type are their own declarations. A block-local `U`
//! that shadows an outer `U` owns its own `U.B` rather than redeclaring the
//! outer one, the block names its nested types by their paths, and a nested
//! type that really is redeclared is still published for the members that
//! name it.

const expectLowersToLirWithOptions = @import("lower_to_lir_harness.zig").expectLowersToLirWithOptions;

test "issue 13765: an alias inside a nested type of a shadowing block-local type is not a redeclaration" {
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
    // The block-local `U` shadows the outer `U`, and its nested `B` shadows the
    // outer `B`. Both are "Type Shadowed" warnings: the inner `U.B` is its own
    // type, not a redeclaration of the outer `U.B`.
    try expectLowersToLirWithOptions(source, .{
        .allow_user_errors = true,
        .expected_report_title = "Type Shadowed",
        .expected_report_count = 2,
        .specialization_strategy = .boxy,
    });
}

test "issue 13765: a block names the nested types of its local types by their paths" {
    const source =
        \\U := [].{
        \\    B : U8
        \\    a : U8
        \\    a = {
        \\        U := [].{
        \\            B := [C, D].{
        \\                I : B
        \\            }
        \\        }
        \\        V := [].{
        \\            W := [].{
        \\                E := [F]
        \\            }
        \\        }
        \\        x : U.B
        \\        x = U.B.C
        \\        y : V.W.E
        \\        y = V.W.E.F
        \\        match (x, y) {
        \\            (U.B.C, V.W.E.F) => 1
        \\            _ => 2
        \\        }
        \\    }
        \\}
        \\
        \\main! = |_args| {
        \\    echo!(U.a.to_str())
        \\    Ok({})
        \\}
    ;
    try expectLowersToLirWithOptions(source, .{
        .expected_report_title = "Type Shadowed",
        .expected_report_count = 2,
        .specialization_strategy = .boxy,
    });
}

test "issue 13765: a member of a nested type redeclared in a block-local type names it" {
    const source =
        \\U := [].{
        \\    a = {
        \\        V := [].{
        \\            B : U8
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
    try expectLowersToLirWithOptions(source, .{
        .allow_user_errors = true,
        .expected_report_title = "Type Redeclared",
        .expected_report_count = 1,
        .specialization_strategy = .boxy,
    });
}
