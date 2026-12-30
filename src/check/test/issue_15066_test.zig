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
        \\**Missing Field**
        \\The `rest` record does not have a field named `items`.
        \\```roc
        \\push_rest = |{ items, ..rest }, x| { ..rest, items: items.append(x) }
        \\```
        \\                                             ^^^^^^^^^^^^^^^^^^^^^^
        \\
        \\This pattern takes `items` out of the record, so `rest` holds only the other fields:
        \\```roc
        \\push_rest = |{ items, ..rest }, x| { ..rest, items: items.append(x) }
        \\```
        \\             ^^^^^^^^^^^^^^^^^
        \\
        \\__Note:__ You cannot add new fields to a record with the record update syntax.
        \\
        \\**Hint:** To change `items` and keep the other fields, give the whole record a name and update that.
        \\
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
        \\f = |{ items: _, ..rest }| {
        \\    others = rest
        \\    { ..others, items: [1.U64] }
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

fn expectTypeMismatch(source: []const u8) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertTypeErrorTitles(&.{"Type Mismatch"});
}

test "issue 15066: a record is never the rest of itself" {
    // Each recursive call passes a record without `items` where the pattern
    // needs one with it.
    try expectTypeMismatch(
        \\drop = |{ items, ..rest }, n| if n == 0.U64 items else drop(rest, n - 1)
    );
    try expectTypeMismatch(
        \\f : { items : List(Str), ..a }, a -> U64
        \\f = |r, _| r.items.len()
        \\
        \\g = |r| (r.items, f(r, r))
    );
}

test "issue 15066: a function that takes a record and its rest accepts the two" {
    try expectNoErrors(
        \\f : { items : List(Str), ..a }, a -> U64
        \\f = |r, _| r.items.len()
        \\
        \\g = |r| {
        \\    { items: _, ..rest } = r
        \\    f(r, rest)
        \\}
        \\
        \\x = g({ items: ["a"], count: 1.U64 })
    );
}

test "issue 15066: a nominal's record argument cannot repeat a declared field, however a value is used" {
    inline for (.{ "0", "t.a", "{ { a, .. } = t\n a }", "match t { { a, .. } => a }" }) |body| {
        inline for (.{ "U8", "Str" }) |field_type| {
            try expectConflictingField("T(r) := { a : U8, ..r }\n\nf : T({ a : " ++ field_type ++ ", b : Str }) -> U8\nf = |t| " ++ body ++ "\n");
        }
    }
}

test "issue 15066: a nominal's tag argument cannot repeat a declared tag with another payload, however a value is used" {
    inline for (.{ "0", "match t { A(n) => n\n _ => 0 }", "match t { T.A(n) => n\n _ => 0 }" }) |body| {
        var env = try TestEnv.init("Test", "T(r) := [A(U8), ..r]\n\nf : T([A(Str), B]) -> U8\nf = |t| " ++ body ++ "\n");
        defer env.deinit();
        try env.assertTypeErrorTitles(&.{"Conflicting Tag"});
    }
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
        \\bumped = bump({ items: ["a"], count: 1 })
        \\swapped = swap({ a: 1.U64, b: 2.U64 }, { a: 3.U64, b: 4.U64 })
        \\relabeled = relabel(push({ items: ["a"], count: 1 }, "b"))
    );
}
