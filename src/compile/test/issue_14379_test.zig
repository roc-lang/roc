//! Regression test for https://github.com/roc-lang/roc/issues/14379: `==` on
//! tags nested around a nominal value calls the nominal's custom `is_eq`, also
//! when that method's signature alone fixes the nominal's type parameter.

const expectLowersToLirWithOptions = @import("lower_to_lir_harness.zig").expectLowersToLirWithOptions;

const source =
    \\W(a) := [V(U64)].{
    \\    is_eq : W(List(U8)), W(List(U8)) -> Bool
    \\    is_eq = |_, _| True
    \\}
    \\
    \\same = |a, b| a == b
    \\
    \\main! = |_args| {
    \\    if same(R(Ok(W.V(1))), R(Ok(W.V(2)))) { Ok({}) } else { Err(Exit(1)) }
    \\}
;

test "issue 14379: a custom is_eq that alone fixes a type parameter lowers specialized" {
    try expectLowersToLirWithOptions(source, .{ .specialization_strategy = .lss });
}

test "issue 14379: a custom is_eq that alone fixes a type parameter lowers under boxy" {
    try expectLowersToLirWithOptions(source, .{ .specialization_strategy = .boxy });
}
