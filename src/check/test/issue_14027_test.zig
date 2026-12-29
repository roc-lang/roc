//! Regression tests for issue 14027.

const TestEnv = @import("./TestEnv.zig");

// https://github.com/roc-lang/roc/issues/14027
//
// `tags` has a default, so a record that leaves it out is a valid `Owner`,
// including inside a list argument of an unannotated wrapper around a method
// call, and including in code that follows a call of such a wrapper.

test "issue 14027: an unannotated method wrapper accepts a list of records that omit a defaulted field" {
    const source =
        \\Owner := { name : Str, tags : List(Str) ?? [] }
        \\
        \\Table := [Table].{
        \\    insert : Table, List(Owner) -> U64
        \\    insert = |_, rows| rows.len()
        \\}
        \\
        \\wrap = |t, rows| t.insert(rows)
        \\
        \\expect wrap(Table.Table, [{ name: "Ada" }]) == 1
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "issue 14027: a call of an unannotated method wrapper does not make later code refuse an omitted defaulted field" {
    const source =
        \\Owner := { name : Str, tags : List(Str) ?? [] }
        \\
        \\Table := [Table].{
        \\    insert : Table, List(Owner) -> U64
        \\    insert = |_, rows| rows.len()
        \\}
        \\
        \\wrap = |t, rows| t.insert(rows)
        \\
        \\get_name : Owner -> Str
        \\get_name = |owner| owner.name
        \\
        \\expect wrap(Table.Table, [{ name: "Ada", tags: [] }]) == 1
        \\
        \\expect get_name({ name: "Ada" }) == "Ada"
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "issue 14027: passing an existing value to one function does not make another refuse an omitted defaulted field" {
    const source =
        \\Owner := { name : Str, tags : List(Str) ?? [] }
        \\
        \\get_name : Owner -> Str
        \\get_name = |owner| owner.name
        \\
        \\other : Owner -> Str
        \\other = |owner| owner.name
        \\
        \\expect {
        \\    owner = { name: "Ada", tags: [] }
        \\    other(owner) == "Ada"
        \\}
        \\
        \\expect get_name({ name: "Ada" }) == "Ada"
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "issue 14027: an existing record value still cannot omit a defaulted field" {
    const source =
        \\Owner := { name : Str, tags : List(Str) ?? [] }
        \\
        \\Table := [Table].{
        \\    insert : Table, List(Owner) -> U64
        \\    insert = |_, rows| rows.len()
        \\}
        \\
        \\wrap = |t, rows| t.insert(rows)
        \\
        \\expect {
        \\    rows = [{ name: "Ada" }]
        \\    wrap(Table.Table, rows) == 1
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Type Mismatch");
}
