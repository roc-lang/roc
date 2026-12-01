//! A polymorphic constant read at a type naming a constrained variable that
//! no scheme quantifies and no use fixes is read at a sealed instance root
//! (design.md "Literal Arguments"). Found by `fuzz-canonicalize`.

const harness = @import("lower_to_lir_harness.zig");

test "monotype reads a sealed constant instance whose type names an unfixed variable" {
    // `items` reads `elem` at `[Elemm, Element(p)]`, where `tagged`'s where
    // clause constrains `p` and nothing fixes it.
    try harness.expectLowersToLirWithOptions(
        \\tagged : [Elemm, Element(p)] -> [Elemm, Element(p)] where [p.label : p -> Str]
        \\tagged = |e| e
        \\
        \\elem = Elemm
        \\
        \\items = match tagged(elem) {
        \\    Element(_) => 1.U64
        \\    _ => 0
        \\}
        \\
        \\main! = |_args| {
        \\    echo!(items.to_str())
        \\    Ok({})
        \\}
    , .{ .specialization_strategy = .lss });
}
