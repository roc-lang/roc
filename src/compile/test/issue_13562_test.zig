//! Regression tests for https://github.com/roc-lang/roc/issues/13562.
//!
//! A where-constrained method used at two dispatcher types resolves its
//! dispatch at each use separately, so the checked artifact records one
//! dispatch target per use.

const harness = @import("lower_to_lir_harness.zig");

test "issue 13562: a where-constrained method used at two dispatcher types lowers to LIR" {
    try harness.expectLowersToLir(
        \\Table(d) :: {}.{
        \\    first : Table(d) -> Str where [d.config : {} -> Str]
        \\    first = |_t| {
        \\        D : d
        \\        D.config({})
        \\    }
        \\}
        \\
        \\Pg :: {}.{
        \\    config : {} -> Str
        \\    config = |{}| "pg"
        \\}
        \\
        \\My :: {}.{
        \\    config : {} -> Str
        \\    config = |{}| "my"
        \\}
        \\
        \\pg : Table(Pg)
        \\pg = Table.({})
        \\
        \\my : Table(My)
        \\my = Table.({})
        \\
        \\main! = |_args| {
        \\    echo!(pg.first())
        \\    echo!(my.first())
        \\    Ok({})
        \\}
    );
}
