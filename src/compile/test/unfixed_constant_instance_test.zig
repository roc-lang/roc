//! A polymorphic constant read at a type naming a constrained variable that
//! no scheme quantifies and no use fixes is read at a sealed instance root
//! (design.md "Literal Arguments"). Found by `fuzz-canonicalize`.

const harness = @import("lower_to_lir_harness.zig");

/// `items` reads `elem` at `[Elemm, Element(p, x)]`: `items` quantifies `x`,
/// so the instance is forwarded to `count`'s use, which seals `p`.
const quantified_and_unfixed =
    \\tagged : [Elemm, Element(p, x)] -> [Elemm, Element(p, x)] where [p.label : p -> Str]
    \\tagged = |e| e
    \\
    \\elem = Elemm
    \\
    \\items = match tagged(elem) {
    \\    Element(_, x) => [x]
    \\    _ => []
    \\}
    \\
    \\count : List(U64)
    \\count = items
    \\
    \\main! = |_args| {
    \\    echo!(count.len().to_str())
    \\    Ok({})
    \\}
;

test "boxy evaluates a constant instance forwarded over a quantified variable beside an unfixed one" {
    try harness.expectLowersToLirWithOptions(quantified_and_unfixed, .{ .specialization_strategy = .boxy });
}

test "monotype reads a constant instance forwarded over a quantified variable beside an unfixed one" {
    try harness.expectLowersToLirWithOptions(quantified_and_unfixed, .{ .specialization_strategy = .lss });
}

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
