//! Regression test for https://github.com/roc-lang/roc/issues/13835.
//!
//! `Props(ctx)` has a field whose `??` default is a call returning a function
//! over `ctx`. A construction that omits the field materializes the default at
//! the field's type, so under lambda-set specialization (`--specialize=yes`)
//! the call inside the default is specialized at that type too.
const harness = @import("lower_to_lir_harness.zig");

test "issue 13835: an omitted default that calls a function returning a function lowers under lambda-set specialization" {
    try harness.expectLowersToLir(
        \\const : a -> (ctx -> a)
        \\const = |v| |_| v
        \\
        \\Props(ctx) := {
        \\    enabled : (ctx -> Bool) ?? const(Bool.True),
        \\}
        \\
        \\get : Props(ctx) -> (ctx -> Bool)
        \\get = |props| props.enabled
        \\
        \\main! = |_args| {
        \\    f : {} -> Bool
        \\    f = get({})
        \\    echo!(if f({}) "yes" else "no")
        \\    Ok({})
        \\}
    );
}
