//! Accepted and rejected sides of uncommitted record and tag tails
//! (design.md "Uncommitted Record Tails", "Uncommitted Tag Tails"): which
//! anonymous structure can still be lifted into a nominal type or widened
//! with optional fields, and where it commits.
const std = @import("std");
const TestEnv = @import("TestEnv.zig");

fn expectOk(comptime source: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

fn expectDefType(comptime source: []const u8, def: []const u8, expected: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertDefType(def, expected);
}

fn expectOneMismatch(comptime source: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Type Mismatch");
}

const Refusal = @import("../problem.zig").RecordTailRefusal;

/// Expect exactly one type mismatch, refused because a use's record was asked
/// for more than its binding built or took apart.
fn expectRefusal(comptime source: []const u8, kind: Refusal.Kind, taken_apart: bool) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Type Mismatch");
    const refusal = test_env.checker.problems.problems.items[0].type_mismatch.record_tail_refusal orelse return error.TestUnexpectedResult;
    try std.testing.expectEqual(kind, std.meta.activeTag(refusal));
    try std.testing.expectEqual(taken_apart, refusal.takenApart());
}

const counter =
    \\Counter := { count : U64 }.{
    \\    describe : Counter -> Str
    \\    describe = |value| value.count.to_str()
    \\}
    \\
;

const light =
    \\Light := [Red, Green].{
    \\    describe : Light -> Str
    \\    describe = |_| "light"
    \\}
    \\
;

// Record literals

test "a record literal lifts into a nominal type" {
    try expectDefType(counter ++
        \\c : Counter
        \\c = { count: 1 }
    , "c", "Counter");
}

test "an empty record literal lifts into a nominal type with an empty backing" {
    try expectDefType(
        \\Token := {}
        \\t : Token
        \\t = {}
    , "t", "Token");
}

test "a record literal absorbs an omitted optional field" {
    try expectDefType(
        \\r : { a : U8, b ?: U8 }
        \\r = { a: 1 }
    , "r", "{ a: U8, b ?: U8 }");
}

test "a record literal commits closed: an extra required field is a mismatch" {
    try expectOneMismatch(
        \\r : { x : I64, y : Str }
        \\r = { x: 1 }
    );
}

test "a record literal renders as a closed record" {
    try expectDefType(
        \\make = |n| { count: n }
    , "make", "a -> { count: a }");
}

// Annotated records

test "an annotated record result never lifts" {
    try expectOneMismatch(counter ++
        \\make : U64 -> { count : U64 }
        \\make = |n| { count: n }
        \\c : Counter
        \\c = make(1)
    );
}

test "an annotated record result never widens" {
    try expectOneMismatch(
        \\make : U8 -> { a : U8 }
        \\make = |n| { a: n }
        \\r : { a : U8, b ?: U8 }
        \\r = make(1)
    );
}

test "an annotated record result rejects a nominal its body returns" {
    try expectOneMismatch(counter ++
        \\lift : U64 -> { count : U64 }
        \\lift = |n| {
        \\    c : Counter
        \\    c = { count: n }
        \\    c
        \\}
    );
}

// A record nobody wrote a type for stays open in its function's scheme. A use
// closes it or makes it a nominal type with exactly its fields stored the same
// way, wherever it sits in the function's type.

test "an unannotated function's result lifts at one call and stays a record at another" {
    try expectDefType(counter ++
        \\make = |n| { count: n }
        \\c : Counter
        \\c = make(1)
        \\p = make(2.U64)
    , "p", "{ count: U64 }");
}

test "two calls lift one function's result into two nominal types" {
    try expectOk(counter ++
        \\Other := { count : U64 }
        \\make = |n| { count: n }
        \\c : Counter
        \\c = make(1)
        \\o : Other
        \\o = make(2)
    );
}

test "a record nested in a returned list lifts at the call" {
    try expectOk(counter ++
        \\wrap = |n| [{ count: n }]
        \\xs : List(Counter)
        \\xs = wrap(1)
    );
}

test "a record passed to a callback argument lifts at the call" {
    try expectOk(counter ++
        \\apply = |f| f({ count: 1.U64 })
        \\s = apply(Counter.describe)
        \\n = apply(|r| r.count)
    );
}

test "a record a returned function returns lifts at the call" {
    try expectOk(counter ++
        \\reader = |n| |m| { count: n + m }
        \\c : Counter
        \\c = reader(1)(2)
        \\p = reader(3.U64)(4)
    );
}

test "a record pattern parameter of an unannotated function lifts at the call" {
    try expectOk(
        \\Point := { x : U64, y : U64 }
        \\get_x = |{ x, y }| x + y
        \\n = get_x(Point.{ x: 1, y: 2 })
        \\m = get_x({ x: 1, y: 2 })
    );
}

test "a record pattern still lifts inside an annotated function" {
    try expectOk(
        \\Rect := { w : U64, h : U64 }
        \\area : Rect -> U64
        \\area = |{ w, h }| w * h
    );
}

test "a tail on both sides of a function lifts at the call" {
    try expectDefType(counter ++
        \\both = |r| if r.count > 0 r else { count: 0 }
        \\c : Counter
        \\c = both({ count: 1 })
        \\p = both({ count: 2.U64 })
    , "p", "{ count: U64 }");
}

test "a tail both passed to a callback and taken as an argument lifts at the call" {
    try expectOk(counter ++
        \\pass = |f, r| f(if r.count > 0 r else { count: 0 })
        \\s = pass(Counter.describe, { count: 1 })
    );
}

test "a record pattern in a callback's own callback argument lifts at the call" {
    try expectOk(counter ++
        \\feed = |f| f(|{ count }| count)
        \\n = feed(|g| g(Counter.{ count: 1 }))
    );
}

test "a record only a static dispatch constraint holds lifts at the call" {
    try expectOk(counter ++
        \\Sink := {}.{
        \\    take : Sink, Counter -> U64
        \\    take = |_, c| c.count
        \\}
        \\make = |target, amount| target.take({ count: amount })
        \\sink : Sink
        \\sink = {}
        \\n = make(sink, 1)
    );
}

test "a record in a function stored in a list lifts at the call" {
    try expectOk(counter ++
        \\makers = |n| [|m| { count: n + m }]
        \\fs : List(U64 -> Counter)
        \\fs = makers(1)
    );
}

test "a record in a nominal type's argument lifts at the call" {
    try expectOk(counter ++
        \\Holder(a) := { item : a }
        \\hold = |n| Holder.{ item: { count: n } }
        \\h : Holder(Counter)
        \\h = hold(1)
    );
}

// A use's record never gains a field, and never becomes a nominal type stored
// differently from it

test "a use's record gains no optional field" {
    try expectRefusal(
        \\make = |value| { a: value }
        \\r : { a : U8, b ?: U8 }
        \\r = make(11)
    , .added_field, false);
}

test "a use's record gains no optional field beside one whose kind it pins" {
    try expectRefusal(
        \\make = |value| { a: value }
        \\r : { a ?: U8, b ?: U8 }
        \\r = make(5)
    , .added_field, false);
}

test "a use's record holding an iterator gains no optional field" {
    try expectRefusal(
        \\wrap = |items| { it: items.iter() }
        \\sum_it : List(U64) -> U64
        \\sum_it = |items| {
        \\    wrapped : { it : Iter(U64), unused ?: U64 }
        \\    wrapped = wrap(items)
        \\    var $sum = 0
        \\    for x in wrapped.it {
        \\        $sum = $sum + x
        \\    }
        \\    $sum + (wrapped.?unused ?? 0)
        \\}
    , .added_field, false);
}

test "a use's record pins an optional kind its binding left open" {
    try expectOk(
        \\make = |value| { a: value }
        \\r : { a ?: U8 }
        \\r = make(5)
    );
}

test "a use's record gains no optional field through its nominal" {
    try expectRefusal(
        \\Wide := { a : U8, note ?: Str }
        \\make = |value| { a: value }
        \\w : Wide
        \\w = make(1)
    , .added_field, false);
}

test "a use's record gains no defaulted field through its nominal" {
    try expectRefusal(
        \\Cfg := { a : U8, b : U8 ?? 7 }
        \\keep = |r| if r.a > 0 r else { a: 1.U8 }
        \\c : Cfg
        \\c = keep({ a: 2 })
    , .added_field, false);
}

test "a record a function takes apart gains no field from the nominal passed to it" {
    try expectRefusal(
        \\Wide := { x : U8, note ?: Str }
        \\get_x = |{ x }| x
        \\w : Wide
        \\w = { x: 1 }
        \\n = get_x(w)
    , .added_field, true);
}

test "a literal joined with a use's record keeps the use's restriction" {
    try expectRefusal(
        \\make = |n| { a: n }
        \\pick = |c| if c make(1.U8) else { a: 2 }
        \\x : { a : U8, b ?: U8 }
        \\x = pick(Bool.True)
    , .added_field, false);
}

test "a nominal whose backing supplies every defaulted field takes the record" {
    try expectOk(
        \\Cfg := { a : U8, b : U8 ?? 7 }
        \\make = |n| { a: n, b: n }
        \\c : Cfg
        \\c = make(1)
    );
}

test "a missing required field stays an ordinary mismatch" {
    try expectOneMismatch(counter ++
        \\Pair := { count : U64, more : U64 }
        \\make = |n| { count: n }
        \\p : Pair
        \\p = make(1)
    );
}

// Rejecting a padded nominal is deliberate: turning a record into a nominal
// type with unnamed fields would need its values rebuilt at every use, an
// extremely rare want whose only gain is slightly shorter code, and the
// compiler is faster for not doing that work (design.md "Uncommitted Record
// Tails").

test "a use's record does not become a padded nominal" {
    try expectRefusal(
        \\Row := { columns : U64, _ : U32, values : U64 }
        \\make = |c, v| { columns: c, values: v }
        \\r : Row
        \\r = make(1, 2)
    , .padded_nominal, false);
}

test "a padded nominal is not passed to a function that takes its record apart" {
    try expectRefusal(
        \\Row := { columns : U64, _ : U32, values : U64 }
        \\product = |{ columns, values }| columns * values
        \\row : Row
        \\row = { columns: 3, values: 4 }
        \\n = product(row)
    , .padded_nominal, true);
}

/// Expect the one refusal of `source` to be a padded nominal's, taken apart,
/// whose nominal has (`omits`) or lacks an optional or defaulted field the
/// pattern leaves out.
fn expectPaddedPatternRefusal(comptime source: []const u8, omits: bool) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Type Mismatch");
    const refusal = test_env.checker.problems.problems.items[0].type_mismatch.record_tail_refusal orelse return error.TestUnexpectedResult;
    const padded = switch (refusal) {
        .padded_nominal => |padded| padded,
        .added_field, .compared_plain, .compared_plain_tags, .plain_record, .plain_tag_union, .closed_tags_non_exhaustive => return error.TestUnexpectedResult,
    };
    try std.testing.expect(padded.taken_apart);
    try std.testing.expectEqual(omits, padded.omits_omittable_field);
}

test "a padded nominal's refusal says when the pattern leaves out a defaulted field" {
    try expectPaddedPatternRefusal(
        \\Row := { columns : U64, _ : U32, label : Str ?? "none" }
        \\width = |{ columns }| columns
        \\row : Row
        \\row = Row.{ columns: 3 }
        \\n = width(row)
    , true);
}

test "a padded nominal's refusal says nothing is left out when the pattern names every defaulted field" {
    try expectPaddedPatternRefusal(
        \\Row := { columns : U64, _ : U32, label : Str ?? "none" }
        \\width = |{ columns, label }| Str.count_utf8_bytes(label) + columns
        \\row : Row
        \\row = Row.{ columns: 3 }
        \\n = width(row)
    , false);
}

test "a record literal checked at a padded nominal is built at it" {
    try expectOk(
        \\Row := { columns : U64, _ : U32, values : U64 }
        \\row : Row
        \\row = { columns: 3, values: 4 }
    );
}

test "a field-use row still lifts at a call" {
    try expectOk(counter ++
        \\get = |r| r.count
        \\n = get(Counter.{ count: 1 })
    );
}

// Value bindings share one type

// A record literal's uncommitted tail is no open row, so a polymorphic
// constant keeps it weak and its uses share one lift (design.md "Polymorphic
// Constants"): the accepted side here, the rejected side below.
test "a value binding's uses share its lift" {
    try expectOk(counter ++
        \\shared = { count: 1.U64 }
        \\c : Counter
        \\c = shared
        \\d = shared.describe()
    );
}

test "a value binding committed by one use rejects another nominal" {
    try expectOneMismatch(counter ++
        \\Other := { count : U64 }
        \\shared = { count: 1.U64 }
        \\c : Counter
        \\c = shared
        \\o : Other
        \\o = shared
    );
}

test "an unresolved tail ends as a plain closed record" {
    try expectDefType(
        \\plain = { a: 1.U8 }
    , "plain", "{ a: U8 }");
}

// Defaulted fields

test "a record literal absorbs a defaulted field through its nominal" {
    try expectOk(
        \\Cfg := { a : U8, b : U8 ?? 7 }
        \\c : Cfg
        \\c = { a: 1 }
    );
}

test "a call's result never absorbs a defaulted field" {
    try expectOneMismatch(
        \\Cfg := { a : U8, b : U8 ?? 7 }
        \\make = |n| { a: n }
        \\outer : { c : Cfg }
        \\outer = { c: make(1) }
    );
}

// Tag unions

test "an annotated tag union result never lifts" {
    try expectOneMismatch(light ++
        \\pick : U64 -> [Red, Green]
        \\pick = |n| if n > 0 Red else Green
        \\l : Light
        \\l = pick(1)
    );
}

test "an annotated tag union result still widens" {
    try expectOk(
        \\pick : U64 -> [Red, Green]
        \\pick = |n| if n > 0 Red else Green
        \\c : [Red, Green, Blue]
        \\c = pick(1)
    );
}

test "an annotated local tag value never lifts" {
    try expectOneMismatch(light ++
        \\l = {
        \\    e : [Red, Green]
        \\    e = Red
        \\    lifted : Light
        \\    lifted = e
        \\    lifted
        \\}
    );
}

test "an unannotated tag function's result lifts at one call and stays anonymous at another" {
    try expectDefType(light ++
        \\pick = |n| if n > 0 Red else Green
        \\l : Light
        \\l = pick(1)
        \\p = pick(0)
    , "p", "[Green, Red]");
}

test "a union an exhaustive match closed still lifts" {
    try expectOk(
        \\is_ok = |r| match r {
        \\    Ok(_) => Bool.True
        \\    Err(_) => Bool.False
        \\}
        \\t : Try(U8, Str)
        \\t = Ok(1)
        \\a = is_ok(t)
        \\b = is_ok(Ok(1))
    );
}

test "a union an exhaustive match closed gains no tag" {
    try expectOneMismatch(
        \\f = |r, c| {
        \\    _ = match r {
        \\        A => 1.U8
        \\        B => 2
        \\    }
        \\    x : [A, B, C]
        \\    x = C
        \\    if c r else x
        \\}
    );
}

// A nominal type meeting a committed plain record or tag union

/// Expect exactly one type mismatch, refused because a nominal type met a
/// committed plain row of its own kind, with the side that was plain and
/// whether the nominal declares anonymous fields.
fn expectPlainRowRefusal(comptime source: []const u8, kind: Refusal.Kind, plain_side: Refusal.PlainRow.Side, padded: bool) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Type Mismatch");
    const refusal = test_env.checker.problems.problems.items[0].type_mismatch.record_tail_refusal orelse return error.TestUnexpectedResult;
    try std.testing.expectEqual(kind, std.meta.activeTag(refusal));
    const plain_row = switch (refusal) {
        .plain_record, .plain_tag_union => |plain_row| plain_row,
        .padded_nominal, .added_field, .compared_plain, .compared_plain_tags, .closed_tags_non_exhaustive => return error.TestUnexpectedResult,
    };
    try std.testing.expectEqual(plain_side, plain_row.plain_side);
    try std.testing.expectEqual(padded, plain_row.nominal_padded);
    try std.testing.expect(!plain_row.nominal_opaque);
}

/// Expect exactly one type mismatch that carries no refusal.
fn expectPlainMismatch(comptime source: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Type Mismatch");
    try std.testing.expect(test_env.checker.problems.problems.items[0].type_mismatch.record_tail_refusal == null);
}

test "a nominal argument where an annotation takes a plain record is refused as a plain record" {
    try expectPlainRowRefusal(
        \\Pt := { x : U64 }
        \\take : { x : U64 } -> U64
        \\take = |r| r.x
        \\p : Pt
        \\p = Pt.{ x: 1 }
        \\n = take(p)
    , .plain_record, .expected, false);
}

test "a padded nominal in a field where an annotation writes the empty record is refused as a plain record" {
    try expectPlainRowRefusal(
        \\Only := { _ : U64 }
        \\take : { k : {} } -> U64
        \\take = |_| 1
        \\beside : { k : Only }
        \\beside = { k: {} }
        \\n = take(beside)
    , .plain_record, .expected, true);
}

test "a nominal inside a List where an annotation takes plain records is refused as a plain record" {
    try expectPlainRowRefusal(
        \\Pt := { x : U64 }
        \\take : List({ x : U64 }) -> U64
        \\take = |l| List.len(l)
        \\p : Pt
        \\p = Pt.{ x: 1 }
        \\n = take([p])
    , .plain_record, .expected, false);
}

test "a nominal result where an annotation returns a plain record is refused as a plain record" {
    try expectPlainRowRefusal(
        \\Pt := { x : U64 }
        \\make : U64 -> { x : U64 }
        \\make = |n| Pt.{ x: n }
    , .plain_record, .expected, false);
}

test "a plain record an annotation writes passed where a nominal is expected is refused as a plain record" {
    try expectPlainRowRefusal(
        \\Pt := { x : U64 }
        \\take : Pt -> U64
        \\take = |Pt.{ x }| x
        \\r : { x : U64 }
        \\r = { x: 1 }
        \\n = take(r)
    , .plain_record, .actual, false);
}

test "an annotated empty record passed where a padded nominal is expected is refused as a plain record" {
    try expectPlainRowRefusal(
        \\Only := { _ : U64 }
        \\take : Only -> U64
        \\take = |_| 1
        \\r : {}
        \\r = {}
        \\n = take(r)
    , .plain_record, .actual, true);
}

test "a nominal tag union where an annotation takes a plain tag union is refused as a plain tag union" {
    try expectPlainRowRefusal(
        \\Color := [Red, Green]
        \\take : [Red, Green] -> U64
        \\take = |c| match c {
        \\    Red => 1
        \\    Green => 2
        \\}
        \\c : Color
        \\c = Red
        \\n = take(c)
    , .plain_tag_union, .expected, false);
}

test "a plain tag union an annotation writes passed where a nominal is expected is refused as a plain tag union" {
    try expectPlainRowRefusal(
        \\Color := [Red, Green]
        \\take : Color -> U64
        \\take = |c| match c {
        \\    Red => 1
        \\    Green => 2
        \\}
        \\t : [Red, Green]
        \\t = Red
        \\n = take(t)
    , .plain_tag_union, .actual, false);
}

test "a number where a plain record is expected carries no plain-row refusal" {
    try expectPlainMismatch(
        \\take : { x : U64 } -> U64
        \\take = |r| r.x
        \\n : U64
        \\n = 3
        \\m = take(n)
    );
}

test "a nominal over a tag union where a plain record is expected carries no plain-row refusal" {
    try expectPlainMismatch(
        \\Color := [Red, Green]
        \\take : { x : U64 } -> U64
        \\take = |r| r.x
        \\c : Color
        \\c = Red
        \\n = take(c)
    );
}

test "a record literal still lifts into a nominal where its own annotation is absent" {
    try expectOk(
        \\Pt := { x : U64 }
        \\take : Pt -> U64
        \\take = |Pt.{ x }| x
        \\n = take({ x: 1 })
    );
}

test "a plain tag union with a tag the nominal lacks carries no plain-row refusal" {
    try expectPlainMismatch(
        \\Color := [Red, Green]
        \\take : Color -> U64
        \\take = |c| match c {
        \\    Red => 1
        \\    Green => 2
        \\}
        \\t : [Blue]
        \\t = Blue
        \\n = take(t)
    );
}

test "a plain record with a field the nominal lacks carries no plain-row refusal" {
    try expectPlainMismatch(
        \\Pt := { x : U64 }
        \\take : Pt -> U64
        \\take = |Pt.{ x }| x
        \\r : { x : U64, y : U64 }
        \\r = { x: 1, y: 2 }
        \\n = take(r)
    );
}

test "a returned callback's tag pattern parameter lifts into its nominal type in an importer" {
    var wrap = try TestEnv.init("Wrap",
        \\Wrap := [W].{
        \\    mk = |_n| |W, s| s
        \\}
    );
    defer wrap.deinit();
    try wrap.assertNoErrors();

    var main = try TestEnv.initWithImport("Main",
        \\import Wrap
        \\
        \\Main := [].{
        \\    five : U64
        \\    five = Wrap.mk(1)(Wrap.W, 5)
        \\}
    , "Wrap", &wrap);
    defer main.deinit();
    try main.assertNoErrors();
}

test "a match-closed var returned directly or through branches/id lifts into nominal Try" {
    try expectOk(
        \\choose : List(Str) -> Try(Str, [IterWasEmpty])
        \\choose = |items| {
        \\    var $best = Err(IterWasEmpty)
        \\    for item in items {
        \\        match $best {
        \\            Err(_) => {
        \\                $best = Ok(item)
        \\            }
        \\            Ok(_) => {}
        \\        }
        \\    }
        \\    $best
        \\}
    );
    try expectOk(
        \\id = |x| x
        \\choose : Bool, List(Str) -> Try(Str, [IterWasEmpty])
        \\choose = |flag, items| {
        \\    var $best = Err(IterWasEmpty)
        \\    for item in items {
        \\        match $best {
        \\            Err(_) => {
        \\                $best = Ok(item)
        \\            }
        \\            Ok(_) => {}
        \\        }
        \\    }
        \\    if flag {
        \\        id($best)
        \\    } else {
        \\        Err(IterWasEmpty)
        \\    }
        \\}
    );
}

test "an annotated plain tag union returned directly where a nominal is expected is refused as plain_tag_union" {
    try expectPlainRowRefusal(
        \\Color := [Red, Green]
        \\make : [Red, Green] -> Color
        \\make = |t| t
    , .plain_tag_union, .actual, false);
}

test "an annotated plain tag union returned from an if branch where a nominal is expected is rejected" {
    try expectOneMismatch(
        \\Color := [Red, Green]
        \\make : Bool, [Red, Green] -> Color
        \\make = |flag, t| if flag { t } else { Red }
    );
}

test "an annotated plain tag union forwarded through id where a nominal is expected is refused as plain_tag_union" {
    try expectPlainRowRefusal(
        \\Color := [Red, Green]
        \\id = |x| x
        \\make : Bool, [Red, Green] -> Color
        \\make = |flag, t| id(if flag { t } else { Red })
    , .plain_tag_union, .actual, false);
}

test "outer kept-tail row widened into two-arg nominal does not leak rank when an inner lambda generalizes" {
    try expectOk(
        \\Choice(a, b) := [One(a), Two(b)]
        \\make_choice : [A] -> Choice([A], b)
        \\make_choice = |a| One(a)
        \\outer : Bool, [A] -> _
        \\outer = |flag, closed| {
        \\    v = One(closed)
        \\    if flag {
        \\        return v
        \\    }
        \\    c = make_choice(closed)
        \\    if !flag {
        \\        return c
        \\    }
        \\    inner = |z| z
        \\    _ = inner(1)
        \\    _ = inner("ok")
        \\    u : Choice([A], U64)
        \\    u = v
        \\    u
        \\}
        \\use_outer = outer(True, A)
    );
}

test "widened tag union lifts before literal defaulting and plain-row dispatch" {
    try expectOk(
        \\Boxed := [Wrap(U8)].{
        \\    unwrap_u8 : Boxed -> U8
        \\    unwrap_u8 = |Wrap(n)| n
        \\}
        \\make_box : () -> Boxed
        \\make_box = || Wrap(2)
        \\read_wrapped : Bool -> _
        \\read_wrapped = |flag| {
        \\    var $v = Wrap(1)
        \\    _ = match $v {
        \\        Wrap(_) => flag
        \\    }
        \\    if flag {
        \\        return $v
        \\    }
        \\    _ = $v.unwrap_u8()
        \\    make_box()
        \\}
    );
}

test "a match-closed var with an error payload inside an if branch does not hang" {
    var test_env = try TestEnv.init("Test",
        \\Choice(a, b) := [One(a), Two(b)]
        \\id = |x| x
        \\bad : Bool -> Choice(U64, Str)
        \\bad = |flag| {
        \\    var $v = One(if True { 1 } else { "nope" })
        \\    _ = match $v {
        \\        One(_) => flag
        \\        Two(_) => False
        \\    }
        \\    id(if flag { $v } else { Two("ok") })
        \\}
    );
    defer test_env.deinit();
    try test_env.assertHasTypeError("Type Mismatch");
}
