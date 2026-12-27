//! Which types an error report names when a number literal was defaulted inside
//! the type it shows. See design.md "Diagnostics About Defaulted Types".
const std = @import("std");
const TestEnv = @import("TestEnv.zig");

/// `expectReportShows`, requiring instead that the report not hold `omitted`.
fn expectReportOmits(source: []const u8, title: []const u8, omitted: []const u8) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Test", source);
    defer env.deinit();

    const rendered = try env.allocOneTypeProblemMsg(title);
    defer env.gpa.free(rendered);

    errdefer std.debug.print("unexpected report:\n{s}\n", .{rendered});
    try std.testing.expect(std.mem.find(u8, rendered, omitted) == null);
}

/// Check `source`, whose one problem must be titled `title`, and require its
/// report to hold `shown`.
fn expectReportShows(source: []const u8, title: []const u8, shown: []const u8) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Test", source);
    defer env.deinit();

    const rendered = try env.allocOneTypeProblemMsg(title);
    defer env.gpa.free(rendered);

    errdefer std.debug.print("unexpected report:\n{s}\n", .{rendered});
    try std.testing.expect(std.mem.find(u8, rendered, shown) != null);
}

test "a defaulted number inside a record shows its literal conversion" {
    try expectReportShows(
        \\x = { z: 2 }.foo()
    , "Missing Method",
        \\    { z: a } where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)])]
    );
}

test "arithmetic on a defaulted number is among its requirements" {
    try expectReportShows(
        \\x = { z: 2 + 3 }.foo()
    , "Missing Method",
        \\    { z: a }
        \\      where [
        \\        a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)]),
        \\        a.plus : a, a -> a,
        \\      ]
    );
}

test "a Dec the program wrote is named beside a defaulted number" {
    try expectReportShows(
        \\x = { id: 1.5.Dec, z: 2 }.foo()
    , "Missing Method",
        \\    { id: Dec, z: a }
        \\      where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)])]
    );
}

test "a Dec the program determined is named when a defaulted number makes the same dispatch" {
    // Each function dispatches `plus` with the same shape, so the later
    // dispatches replay the first one's instance. `u1`, `u2` and `u3` are Dec
    // because `d` is, and only `o` and `p` are defaulted.
    try expectReportShows(
        \\g1 = |l, r| l.plus(r)
        \\
        \\g2 = |l, r| { a: l.plus(r) }
        \\
        \\g3 = |l, r| [l.plus(r)]
        \\
        \\g4 = |l, r| (l.plus(r), 1.U8)
        \\
        \\x = {
        \\    d : Dec
        \\    d = 1.5
        \\    u1 = 7
        \\    v1 = g1(d, u1)
        \\    u2 = 7
        \\    v2 = g2(d, u2)
        \\    u3 = 7
        \\    v3 = g3(d, u3)
        \\    o = 4
        \\    p = 5
        \\    i = g4(o, p)
        \\    { u1: u1, u2: u2, u3: u3, v1: v1, v2: v2, v3: v3, o: o, p: p, i: i }.foo()
        \\}
    , "Missing Method", "u1: Dec, u2: Dec, u3: Dec, v1: Dec, v2: { a: Dec }, v3: List(Dec) }");
}

test "a defaulted string inside a record is named" {
    try expectReportShows(
        \\x = { s: "a", z: 2 }.foo()
    , "Missing Method",
        \\    { s: Str, z: a }
        \\      where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)])]
    );
}

test "a method result is named when the method was selected on a default" {
    try expectReportShows(
        \\x = { s: 2.abs() }.foo()
    , "Missing Method",
        \\    { s: Dec }
    );
}

test "a type mismatch does not name the default type of a number inside a record" {
    // `l` is defaulted before `plus` is related to its argument, since the
    // receiver of `plus` is a method result of `l`.
    try expectReportShows(
        \\l = 2
        \\
        \\x = l.abs().plus({ z: l })
    , "Type Mismatch", "{ z: ");
    try expectReportOmits(
        \\l = 2
        \\
        \\x = l.abs().plus({ z: l })
    , "Type Mismatch", "{ z: Dec }");
}

test "a row variable's note does not name the default type of a number its requirements mention" {
    // `l` is defaulted before `plus` is related to `r`, which `plus` refuses
    // because `r` is a record's remaining fields.
    const source =
        \\l = 2
        \\
        \\f = |{ a, ..r }| (a, r.foo(l), l.abs().plus(r))
    ;
    try expectReportShows(source, "Type Mismatch", "stands for the rest of a record's fields");
    try expectReportShows(source, "Type Mismatch", "b.foo : b, c -> _ret");
    try expectReportOmits(source, "Type Mismatch", "b.foo : b, Dec -> _ret");
}

test "a row variable's note names it without its requirements" {
    const record =
        \\l = 2
        \\
        \\f = |{ a, ..r }| (a, r.foo(l), l.abs().plus(r))
    ;
    try expectReportShows(record, "Type Mismatch", "\n\n`b` stands for the rest of a record's fields, so it can only be a record type.");
    const tag_union =
        \\g : [A, ..v], v -> U8 where [v.is_eq : v, v -> Bool]
        \\g = |_, _| 0
        \\
        \\h = g(A, 5)
    ;
    try expectReportShows(tag_union, "Type Mismatch", "    v where [v.is_eq : v, v -> Bool]\n");
    try expectReportShows(tag_union, "Type Mismatch", "\n\n`v` stands for the rest of a tag union's tags, so it can only be a tag union type.");
}

test "a missing method hint names the type without its requirements" {
    const source =
        \\x = |h| { d: Box.box(2) }.to_hash(h)
    ;
    try expectReportShows(source, "Missing Method",
        \\    Box(item)
        \\      where [item.from_numeral : Numeral -> Try(item, [InvalidNumeral(Str)])]
    );
    try expectReportShows(source, "Missing Method", "For this to work, `Box(item)` would need to have a method named `to_hash` associated with it in its type's declaration.");
}

test "a type that derives a method is named without its requirements" {
    const to_hash =
        \\Wrap(a) := { d: a, b: Box(a) }.{
        \\    is_eq : _
        \\    to_hash : _
        \\}
        \\
        \\x = |h| Wrap.{ d: 2, b: Box.box(3) }.to_hash(h)
    ;
    try expectReportShows(to_hash, "Missing Method", "\n\n`Wrap(a)` gets its `to_hash` method by combining the `to_hash` methods of the types it contains, but it contains this type, which does not have a method named `to_hash`:");
    const is_eq =
        \\Wrap(a) := { d: a, b: Box(a) }.{
        \\    is_eq : _
        \\}
        \\
        \\x = |w| Wrap.{ d: 2, b: Box.box(3) } == w
    ;
    try expectReportShows(is_eq, "Type Does Not Support Equality",
        \\    Wrap(a) where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)])]
    );
    try expectReportShows(is_eq, "Type Does Not Support Equality", "\n\n`Wrap(a)` gets its `is_eq` method by combining the `is_eq` methods of the types it contains, but it contains this type, which does not have a method named `is_eq`:");
}

test "a type argument that is not a row is named without its requirements" {
    try expectReportShows(
        \\T(v) : { r : U8, ..v }
        \\
        \\f : T(List(a)) -> U8 where [a.foo : a -> U8]
        \\f = |_| 0
    , "Type Mismatch", "`T` uses this argument as the rest of a record's fields, so it has to be a record type. `List(a)` is not a record type.");
    try expectReportShows(
        \\T(v) : [A, ..v]
        \\
        \\f : T(List(a)) -> U8 where [a.foo : a -> U8]
        \\f = |_| 0
    , "Type Mismatch", "`T` uses this argument as the rest of a tag union's tags, so it has to be a tag union type. `List(a)` is not a tag union type.");
}

test "a variable used as the rest of two kinds of row is named without its requirements" {
    try expectReportShows(
        \\f : { r : U8, ..v }, [A, ..v] -> U8 where [v.foo : v -> U8]
        \\f = |_, _| 0
    , "Type Mismatch", "`v` can't be the rest of both a tag union and a record.");
    try expectReportShows(
        \\f : [A, ..v], { r : U8, ..v } -> U8 where [v.foo : v -> U8]
        \\f = |_, _| 0
    , "Type Mismatch", "`v` can't be the rest of both a tag union and a record.");
}

test "the parts that keep a type from supporting equality are listed without their requirements" {
    const title = "Type Does Not Support Equality";
    const record =
        \\x = { o: { g: |y| y, n: 2 } } == { o: { g: |y| y, n: 3 } }
    ;
    try expectReportShows(record, title,
        \\    { o: { g: a -> a, n: b } }
        \\      where [b.from_numeral : Numeral -> Try(b, [InvalidNumeral(Str)])]
    );
    try expectReportShows(record, title, "    **o**: _{ g: a -> a, n: b }_\n");
    const tuple =
        \\x = ({ g: |y| y, n: 2 }, 1.U8) == ({ g: |y| y, n: 3 }, 1.U8)
    ;
    try expectReportShows(tuple, title, "    element **0**: _{ g: a -> a, n: b }_\n");
    const tag_union =
        \\x = Foo({ g: |y| y, n: 2 }, 4.U8) == Foo({ g: |y| y, n: 3 }, 5.U8)
    ;
    try expectReportShows(tag_union, title, "    **Foo** (_{ g: a -> a, n: b }_, _U8_)\n");
}

test "the parts that keep a type from supporting equality name variables as the full type does" {
    const title = "Type Does Not Support Equality";
    const tag_union =
        \\x = Ok("hello")
        \\y = Validate(|n| n > 0)
        \\z = Transform(|s| s)
        \\w = Err("error")
        \\result = if True { x } else if True { y } else if True { z } else { w }
        \\expect result == result
    ;
    try expectReportShows(tag_union, title, "    [Err(Str), Ok(Str), Transform(a -> a), Validate(b -> Bool)]\n");
    try expectReportShows(tag_union, title, "    **Transform** (_a -> a_)\n");
    try expectReportShows(tag_union, title, "    **Validate** (_b -> Bool_)\n");
    const record =
        \\x = |w| { m: 2, t: (|y| y, 7) } == w
    ;
    try expectReportShows(record, title, "    { m: a, t: ((b -> b), c) }\n");
    try expectReportShows(record, title, "    **t**: _((b -> b), c)_\n");
    const tuple =
        \\x = |w| (2, { f: |y| y, n: 7 }) == w
    ;
    try expectReportShows(tuple, title, "    (a, { f: b -> b, n: c })\n");
    try expectReportShows(tuple, title, "    element **1**: _{ f: b -> b, n: c }_\n");
}

test "a variable written once in the full type is marked the same way in the parts that keep it from supporting equality" {
    const source =
        \\f : (a -> a), b, c -> Bool
        \\f = |g, y, z| { g: g, h: |_| y, y: y, z: z } == { g: g, h: |_| y, y: y, z: z }
    ;
    try expectReportShows(source, "Type Does Not Support Equality", "    { g: a -> a, h: _arg -> b, y: b, z: c }\n");
    try expectReportShows(source, "Type Does Not Support Equality", "    **h**: __arg -> b_\n");
}

test "a contained type that keeps a method from being derived names variables as the full type does" {
    const title = "Type Does Not Support Equality";
    const keep =
        \\Keep(item) := { x: item }.{
        \\    is_eq : _
        \\}
        \\
        \\x = |w| { a: Keep.{ x: 2 }, b: Box.box(3) } == w
    ;
    try expectReportShows(keep, title, "    { a: Keep(item), b: Box(c) }\n");
    try expectReportShows(keep, title,
        \\which does not have a method named `is_eq`:
        \\
        \\    Box(c) where [c.from_numeral : Numeral -> Try(c, [InvalidNumeral(Str)])]
    );
}

test "a contained type in a declaration's backing is shown with the receiver's arguments" {
    const equality = "Type Does Not Support Equality";
    const wrap =
        \\Wrap(a) := { d: a, b: Box(a) }.{
        \\    is_eq : _
        \\    to_hash : _
        \\}
        \\
    ;
    try expectReportShows(wrap ++
        \\
        \\f : Wrap(k), Wrap(k) -> Bool where [k.is_eq : k, k -> Bool]
        \\f = |x, y| x == y
    , equality,
        \\which does not have a method named `is_eq`:
        \\
        \\    Box(k) where [k.is_eq : k, k -> Bool]
    );
    try expectReportShows(wrap ++
        \\
        \\f : Wrap(Str), Wrap(Str) -> Bool
        \\f = |x, y| x == y
    , equality, "which does not have a method named `is_eq`:\n\n    Box(Str)");
    try expectReportShows(wrap ++
        \\
        \\f : Wrap(Str), _ -> _
        \\f = |x, h| x.to_hash(h)
    , "Missing Method", "For this to work, `Box(Str)` would need to have a method named `to_hash`");
    // `Outer` passes its own parameter on, inside a list.
    try expectReportShows(wrap ++
        \\
        \\Outer(b) := { w: Wrap(List(b)) }.{
        \\    is_eq : _
        \\}
        \\
        \\f : Outer(U8), Outer(U8) -> Bool
        \\f = |x, y| x == y
    , equality, "which does not have a method named `is_eq`:\n\n    Box(List(U8))");
    // The declaration refers to itself before it reaches the box.
    try expectReportShows(
        \\Nest(a) := [Deeper(Nest(a)), End(Box(a))].{
        \\    is_eq : _
        \\}
        \\
        \\f : Nest(U8), Nest(U8) -> Bool
        \\f = |x, y| x == y
    , equality, "which does not have a method named `is_eq`:\n\n    Box(U8)");
}

test "a contained type is shown with the receiver's arguments when the report waits for literals" {
    // A method of an open tag union is decided before the literals inside it
    // take their defaults, and what that rejects is reported after they do.
    const wrap =
        \\Wrap(a) := { d: a, b: Box(a) }.{
        \\    is_eq : _
        \\    to_hash : _
        \\}
        \\
    ;
    try expectReportShows(wrap ++
        \\
        \\f = || {
        \\    x = Ok(Wrap.{ d: "a", b: Box.box("b") })
        \\    x == x
        \\}
    , "Type Does Not Support Equality", "which does not have a method named `is_eq`:\n\n    Box(Str)");
    try expectReportShows(wrap ++
        \\
        \\f = |h| {
        \\    x = Ok(Wrap.{ d: "a", b: Box.box("b") })
        \\    x.to_hash(h)
        \\}
    , "Missing Method", "For this to work, `Box(Str)` would need to have a method named `to_hash`");
}

test "the contained type's explanation is its own paragraph after the parts and their hint" {
    try expectReportShows(
        \\x = |w| { a: Box.box(3), f: |y| y } == w
    , "Type Does Not Support Equality", " methods.\n\nThis type gets its `is_eq` method");
}

test "a row variable's note names it as the types above it do" {
    try expectReportShows(
        \\g : [A, ..v], { p : v, q : v } -> U8
        \\g = |_, _| 0
        \\
        \\h = |c| g(A, { p: c, q: 5 })
    , "Type Mismatch", "    { p: v, q: v }\n\n`v` stands for the rest of a tag union's tags,");
    try expectReportShows(
        \\l = 2
        \\
        \\f = |{ p, ..r }| (p, l.abs().plus(r))
    , "Type Mismatch", "    Dec, _arg -> _ret\n\n`_arg` stands for the rest of a record's fields,");
}

test "a loop pattern report does not name the default type of the list's items" {
    try expectReportShows(
        \\x = {
        \\    for 1 in [1, 2] {}
        \\}
    , "Non Exhaustive Destructure", "item.from_numeral : Numeral -> Try(item, [InvalidNumeral(Str)])");
}

test "a number literal that does not fit its default type names that type" {
    try expectReportShows(
        \\x = 99999999999999999999999999999999999999999999999999
    , "Invalid Number", "Dec");
}
