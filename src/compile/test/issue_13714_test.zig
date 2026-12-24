//! Boxy lowering regression for https://github.com/roc-lang/roc/issues/13714.
//!
//! `holder` is a constant whose type is generic (`{ run : a -> a }`). A local
//! function whose type mentions only its enclosing function's type variable
//! reads `holder.run`; the program lowers to LIR under `.boxy` just as it does
//! under the default strategy.

const harness = @import("lower_to_lir_harness.zig");

test "issue 13714: Boxy lowers a generic constant's function read in a local function over the enclosing function's type variable" {
    try harness.expectLowersToLirWithOptions(
        \\holder = { run: |x| x }
        \\
        \\outer = |other| {
        \\    inner = |x| [other, (holder.run)(x)]
        \\    inner(other)
        \\}
        \\
        \\main! = |_args| {
        \\    echo!(Str.join_with(outer("a"), ","))
        \\    Ok({})
        \\}
    , .{ .specialization_strategy = .boxy });
}
