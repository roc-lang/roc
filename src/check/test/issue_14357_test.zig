//! Regression for https://github.com/roc-lang/roc/issues/14357.
//! A derived `to_hash` is `T, Hasher -> Hasher` with the Builtin `Hasher`, so
//! selecting it decides the type of a hasher that was still open, and any
//! other hasher is a type mismatch.

const TestEnv = @import("./TestEnv.zig");

fn expectType(source: []const u8, def: []const u8, expected: []const u8) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertDefType(def, expected);
}

fn expectOneMismatch(source: []const u8) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertOneTypeError("Type Mismatch");
}

test "issue 14357: hashing a tag from an unannotated function takes a Hasher" {
    try expectType(
        \\tagged = |n| if n == 0.U8 { A } else { B }
        \\
        \\hash = |n, h| tagged(n).to_hash(h)
    , "hash", "U8, Hasher -> Hasher");
}

test "issue 14357: hashing a tuple of a generic value takes a Hasher" {
    try expectType(
        \\hash = |value, h| (value, value).to_hash(h)
    , "hash", "a, Hasher -> Hasher where [a.to_hash : a, Hasher -> Hasher]");
}

test "issue 14357: hashing an empty record takes a Hasher" {
    try expectType(
        \\hash = |h| {}.to_hash(h)
    , "hash", "Hasher -> Hasher");
}

test "issue 14357: hashing a nominal type with a derived to_hash takes a Hasher" {
    try expectType(
        \\Color := [Red, Green].{ to_hash : _ }
        \\
        \\hash = |h| Color.Red.to_hash(h)
    , "hash", "Hasher -> Hasher");
}

test "issue 14357: a value that is not a Hasher cannot hash a tag" {
    try expectOneMismatch(
        \\hash : U64 -> U64
        \\hash = |n| {
        \\    t = A
        \\    t.to_hash(n)
        \\}
    );
}

test "issue 14357: a value that is not a Hasher cannot hash an empty record" {
    try expectOneMismatch(
        \\hash : Str -> Str
        \\hash = |s| {}.to_hash(s)
    );
}

test "issue 14357: a value that is not a Hasher cannot hash a derived nominal type" {
    try expectOneMismatch(
        \\Color := [Red, Green].{ to_hash : _ }
        \\
        \\hash : U64 -> U64
        \\hash = |n| Color.Red.to_hash(n)
    );
}

test "issue 14357: a wrong hasher for a tuple is reported once" {
    try expectOneMismatch(
        \\hash : U64 -> U64
        \\hash = |n| (1.U8, 2.U8).to_hash(n)
    );
}

test "issue 14357: a derived to_hash returns a Hasher" {
    try expectOneMismatch(
        \\hash : Hasher -> U64
        \\hash = |h| {
        \\    t = A
        \\    t.to_hash(h)
        \\}
    );
}

test "issue 14357: a wrong hasher given to a generic function is reported at the use" {
    const source =
        \\fed : a, b -> b where [a.to_hash : a, b -> b]
        \\fed = |x, h| x.to_hash(h)
        \\
        \\hash : U64 -> U64
        \\hash = |n| fed({}, n)
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertOneTypeErrorHighlightsWithin("Type Mismatch", .{ .line = 5, .start_column = 12, .end_column = 22 });
}

test "issue 14357: a wrong use of a generic comparison is reported at the use" {
    const source =
        \\same = |x, y| x.is_eq(y)
        \\
        \\main : Str
        \\main = same((1.U8, 2.U8), (1.U8, 2.U8))
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertOneTypeErrorHighlightsWithin("Type Mismatch", .{ .line = 4, .start_column = 8, .end_column = 40 });
}
