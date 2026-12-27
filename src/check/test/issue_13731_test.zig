//! Regression for https://github.com/roc-lang/roc/issues/13731.
//! A `fold` whose step wraps the accumulator in `Ok(...)` infers an anonymous
//! recursive type that runs through `Try`. Using it as a `Dict` key requires
//! `is_eq` and `to_hash` on it: `Try`'s methods require them of its payloads,
//! and the payloads' structural comparison requires them of the same `Try`
//! again. That component relation keeps the lineage of the comparison it
//! serves, so the lineage detectors stop the repetition, and checking
//! terminates with the reports the anonymous recursion causes. A nominal type
//! that recurses through `Try` legitimately still compares structurally.

const TestEnv = @import("./TestEnv.zig");

test "issue 13731: dbg of anonymously recursive fold result terminates checking" {
    var env = try TestEnv.init("Test",
        \\answer = |counts| {
        \\    ans = counts.values().fold(1, |acc, e| Ok(counts.get(e).map_ok(|n| n * acc)))
        \\    dbg ans
        \\    True
        \\}
        \\
        \\main = answer(d)
        \\
        \\d = Dict.empty().insert(1, 1)
    );
    defer env.deinit();

    try env.assertTypeErrorTitles(&.{ "Type Mismatch", "Type Mismatch", "Anonymous Recursion", "Missing Method" });
}

test "issue 13731: a nominal that recurses through Try still compares structurally" {
    var env = try TestEnv.init("Test",
        \\Foo := [A(Try(Foo, Str)), B].{ is_eq : _ }
        \\
        \\main = Foo.B == Foo.A(Ok(Foo.B))
    );
    defer env.deinit();

    try env.assertNoErrors();
}
