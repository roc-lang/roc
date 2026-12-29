//! A `where` requirement on a row variable is about the record ending in it
//! (design.md "Methods On Open Rows"), wherever the variable occurs in the
//! type.

const expectLowersToLirWithOptions = @import("lower_to_lir_harness.zig").expectLowersToLirWithOptions;

test "a requirement about a record holds where its row variable is first a type of its own" {
    const source =
        \\Foo := { a : U64, b : Str }.{
        \\    show : Foo -> Str
        \\    show = |foo| foo.b
        \\}
        \\
        \\T(v) : { a : U64, ..v }
        \\
        \\aliased : T(r) -> Str where [r.show : r -> Str]
        \\aliased = |x| x.show()
        \\
        \\rest_first : r, { a : U64, ..r } -> Str where [r.show : r -> Str]
        \\rest_first = |_, x| x.show()
        \\
        \\inferred = |r, x| {
        \\    { a, ..rest } = x
        \\    _ = [r, rest]
        \\    _ = a + 1.U64
        \\    x.show()
        \\}
        \\
        \\main! = |_args| {
        \\    foo : Foo
        \\    foo = { a: 1, b: "bee" }
        \\    _ = aliased(foo)
        \\    _ = rest_first({ b: "cat" }, foo)
        \\    _ = inferred({ b: "cat" }, foo)
        \\    Ok({})
        \\}
    ;
    try expectLowersToLirWithOptions(source, .{ .specialization_strategy = .lss });
    try expectLowersToLirWithOptions(source, .{ .specialization_strategy = .boxy });
}
