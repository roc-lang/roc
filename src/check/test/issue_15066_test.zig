//! Regression tests for https://github.com/roc-lang/roc/issues/15066.
//!
//! A record pattern's `..rest` holds the fields the pattern does not name, so
//! a rest never gains a field its pattern takes out (design.md "Row Union
//! Normalization"). A use of such a field on the rest itself is reported where
//! it is written, and any other way the rest could gain it makes the matched
//! record name the field twice, which is a conflicting field.

const TestEnv = @import("./TestEnv.zig");

fn expectMissingField(source: []const u8, line: u32, start_column: u32, end_column: u32) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertOneTypeErrorHighlightsWithin("Missing Field", .{ .line = line, .start_column = start_column, .end_column = end_column });
}

fn expectConflictingField(source: []const u8) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertTypeErrorTitles(&.{"Conflicting Field"});
}

fn expectNoErrors(source: []const u8) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertNoErrors();
}

test "issue 15066: updating a rest with a field its pattern takes out is a missing field" {
    try expectMissingField(
        \\push_rest = |{ items, ..rest }, x| { ..rest, items: items.append(x) }
    , 1, 46, 70);
}

test "issue 15066: a rest update's missing field report" {
    var env = try TestEnv.init("Test",
        \\push_rest = |{ items, ..rest }, x| { ..rest, items: items.append(x) }
    );
    defer env.deinit();
    try env.assertOneTypeErrorMsg(
        \\
    );
}

test "issue 15066: reading a field a pattern takes out of its rest is a missing field" {
    try expectMissingField(
        \\f = |{ items: _, ..rest }| rest.items
    , 1, 32, 38);
    try expectMissingField(
        \\f = |{ items: _, ..rest }| rest.items.len()
    , 1, 32, 38);
    try expectMissingField(
        \\f = |{ items: _, ..rest }| rest.?items
    , 1, 32, 39);
}

test "issue 15066: a rest lacks its pattern's fields in every pattern position" {
    try expectMissingField(
        \\f = |r| {
        \\    { items, ..rest } = r
        \\    { ..rest, items: items.append(1.U64) }
        \\}
    , 3, 15, 41);
    try expectMissingField(
        \\f = |r| match r {
        \\    { items, ..rest } => { ..rest, items: items.append(1.U64) }
        \\}
    , 2, 36, 62);
    try expectMissingField(
        \\f = |{ inner: { items, ..deep }, name }| ({ ..deep, items: items.append(1.U64) }, name)
    , 1, 53, 79);
    try expectMissingField(
        \\Bag(r) := { tag : Str, ..r }
        \\
        \\f = |Bag.{ tag, ..rest }| (tag, rest.tag)
    , 3, 37, 41);
}

test "issue 15066: a rest of a record with known fields lacks its pattern's fields the same way" {
    try expectMissingField(
        \\f = |x| {
        \\    { items, ..rest } = { items: [x], count: 1.U64 }
        \\    { ..rest, items: items.append(x) }
        \\}
    , 3, 15, 37);
}

test "issue 15066: a rest under another name cannot gain a field its pattern takes out" {
    try expectConflictingField(
        \\f = |{ items, ..rest }| {
        \\    others = rest
        \\    { ..others, items: items.append(1.U64) }
        \\}
    );
}

test "issue 15066: a rest passed to a function that needs a field its pattern takes out is rejected" {
    try expectConflictingField(
        \\f = |{ items: _, ..rest }| (|r| r.items)(rest)
    );
}

test "issue 15066: a rest returned from a function lacks the fields the function takes out" {
    try expectConflictingField(
        \\strip = |{ items: _, ..rest }| rest
        \\
        \\put_back = |r, x| { ..strip(r), items: r.items.append(x) }
    );
}

test "issue 15066: a rest returned from a function value lacks the fields the function takes out" {
    try expectConflictingField(
        \\strip = |{ items: _, ..rest }| rest
        \\
        \\restore = |f, r| { ..f(r), items: r.items.append("restored") }
        \\
        \\x = restore(strip, { items: [], count: 1.U64 })
    );
}

test "issue 15066: a record type's row variable never stands for a field written beside it" {
    try expectConflictingField(
        \\f : { items : List(Str), ..a }, { ..a } -> U64
        \\f = |r, _| r.items.len()
        \\
        \\g = |r| (r.items, f(r, r))
    );
    try expectConflictingField(
        \\T(r) := { a : U8, ..r }
        \\
        \\f : T({ a : U8, b : Str }) -> U8
        \\f = |_| 0
    );
}

test "issue 15066: a rest is updated with fields its pattern leaves in it" {
    try expectNoErrors(
        \\bump = |{ items: _, ..rest }| { ..rest, count: rest.count + 1.U64 }
        \\
        \\swap = |{ a, ..x }, { b, ..y }| ({ ..x, b: b + a }, { ..y, a: a + b })
        \\
        \\strip = |{ items: _, ..rest }| rest
        \\
        \\relabel = |r| { ..strip(r), count: r.count + 1.U64 }
        \\
        \\push = |r, x| { ..r, items: r.items.append(x) }
        \\
        \\x = bump({ items: ["a"], count: 1 })
        \\y = swap({ a: 1.U64, b: 2.U64 }, { a: 3.U64, b: 4.U64 })
        \\z = relabel(push({ items: ["a"], count: 1 }, "b"))
    );
}
