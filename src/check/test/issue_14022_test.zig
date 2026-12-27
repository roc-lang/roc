//! Regression tests for https://github.com/roc-lang/roc/issues/14022.
//!
//! A generic function may forward a `where` requirement about two open
//! records that end in one `..r` to another generic function with the same
//! requirement. Checking accepts such a forward with no problems.

const TestEnv = @import("./TestEnv.zig");

fn expectNoProblems(source: []const u8) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Repro", source);
    defer env.deinit();

    try env.assertNoErrors();
}

test "issue 14022 - an annotated forward of a where requirement on two different open records sharing ..r checks cleanly" {
    try expectNoProblems(
        \\Repro :: [].{}
        \\
        \\both : { id : Str, ..r }, { key : Str, ..r } -> Bool where [r.is_eq : r, r -> Bool]
        \\both = |a, b| a == a and b == b
        \\
        \\forward : { id : Str, ..r }, { key : Str, ..r } -> Bool where [r.is_eq : r, r -> Bool]
        \\forward = |a, b| both(a, b)
        \\
        \\answer = forward({ id: "i", name: "x" }, { key: "k", name: "x" })
    );
}

test "issue 14022 - an annotated forward of a where requirement on two same-shaped open records sharing ..r checks cleanly" {
    try expectNoProblems(
        \\Repro :: [].{}
        \\
        \\both : { id : Str, ..r }, { id : Str, ..r } -> Bool where [r.is_eq : r, r -> Bool]
        \\both = |a, b| a == a and b == b
        \\
        \\forward : { id : Str, ..r }, { id : Str, ..r } -> Bool where [r.is_eq : r, r -> Bool]
        \\forward = |a, b| both(a, b)
        \\
        \\answer = forward({ id: "i", name: "x" }, { id: "k", name: "x" })
    );
}

test "issue 14022 - an unannotated forward of a where requirement on two different open records sharing ..r checks cleanly" {
    try expectNoProblems(
        \\Repro :: [].{}
        \\
        \\both : { id : Str, ..r }, { key : Str, ..r } -> Bool where [r.is_eq : r, r -> Bool]
        \\both = |a, b| a == a and b == b
        \\
        \\forward = |a, b| both(a, b)
        \\
        \\answer = forward({ id: "i", name: "x" }, { key: "k", name: "x" })
    );
}

test "issue 14022 - List.contains on two same-shaped open records sharing ..r checks cleanly" {
    try expectNoProblems(
        \\Repro :: [].{}
        \\
        \\has : List({ id : U64, ..r }), { id : U64, ..r } -> Bool where [r.is_eq : r, r -> Bool]
        \\has = |items, item| items.contains(item)
        \\
        \\answer = has([{ id: 1, name: "x" }], { id: 1, name: "x" })
    );
}

test "issue 14022 - Set.from_list on an open record sharing ..r with the result checks cleanly" {
    try expectNoProblems(
        \\Repro :: [].{}
        \\
        \\distinct : List({ id : U64, ..r }) -> Set({ id : U64, ..r }) where [r.is_eq : r, r -> Bool, r.to_hash : r, Hasher -> Hasher]
        \\distinct = |items| Set.from_list(items)
        \\
        \\answer = distinct([{ id: 1, name: "x" }, { id: 1, name: "x" }]).len()
    );
}
