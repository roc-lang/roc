//! Regression tests for issue 13562.

const TestEnv = @import("./TestEnv.zig");

// https://github.com/roc-lang/roc/issues/13562
//
// A generic associated method with a `where` clause that calls a sibling
// method defined after it type-checks cleanly.

test "issue 13562: a where-constrained method calls a sibling defined after it" {
    const source =
        \\Db(dialect) :: {}
        \\
        \\Table(db) :: { name : Str }.{
        \\    make : Str -> Table(db)
        \\    make = |n| Table.({ name: n })
        \\
        \\    second : Table(Db(d)) -> Str where [d.sql_config : {} -> Str]
        \\    second = |tbl| tbl.first([])
        \\
        \\    first : Table(Db(d)), List(Str) -> Str where [d.sql_config : {} -> Str]
        \\    first = |Table.(t), extras| {
        \\        D : d
        \\        Str.concat(D.sql_config({}), Str.join_with(extras.append(t.name), ","))
        \\    }
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

