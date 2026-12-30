//! Regression for https://github.com/roc-lang/roc/issues/15162.
//! A record bound in a function belongs to that function, so only the end of
//! that function decides that it is a plain record. A nested function that
//! compares the record leaves it open to being used as a nominal type later in
//! the enclosing function, whether or not the record was already encoded.

const TestEnv = @import("./TestEnv.zig");

test "issue 15162: an encoded record compared in a nested function can still become nominal" {
    var env = try TestEnv.init("Test",
        \\Counter := { k : Str }.{
        \\    is_eq : _
        \\    encoder_for : _
        \\}
        \\
        \\f = |s| {
        \\    r = { z: [] }
        \\    encoded = Json.to_str(r)
        \\    is_one = |b| r == { z: [{ k: b }] }
        \\    same = is_one(s)
        \\    counters : List(Counter)
        \\    counters = r.z
        \\    (encoded, same, counters.len())
        \\}
        \\
        \\expect f("a") == ("{\"z\":[]}", False, 0)
    );
    defer env.deinit();

    try env.assertNoErrors();
}

test "issue 15162: an encoded record compared directly can still become nominal" {
    var env = try TestEnv.init("Test",
        \\Counter := { k : Str }.{
        \\    is_eq : _
        \\    encoder_for : _
        \\}
        \\
        \\f = |s| {
        \\    r = { z: [] }
        \\    encoded = Json.to_str(r)
        \\    same = r == { z: [{ k: s }] }
        \\    counters : List(Counter)
        \\    counters = r.z
        \\    (encoded, same, counters.len())
        \\}
        \\
        \\expect f("a") == ("{\"z\":[]}", False, 0)
    );
    defer env.deinit();

    try env.assertNoErrors();
}

test "issue 15162: a record compared in a nested function can still become nominal" {
    var env = try TestEnv.init("Test",
        \\Counter := { k : Str }.{ is_eq : _ }
        \\
        \\f = |s| {
        \\    items = []
        \\    is_one = |b| items == [{ k: b }]
        \\    same = is_one(s)
        \\    counters : List(Counter)
        \\    counters = items
        \\    (same, counters.len())
        \\}
    );
    defer env.deinit();

    try env.assertNoErrors();
}

test "issue 15162: a tuple holding a record compared in a nested function can still become nominal" {
    var env = try TestEnv.init("Test",
        \\Counter := { k : Str }.{ is_eq : _ }
        \\
        \\f = |s| {
        \\    items = []
        \\    is_one = |b| items == [([{ k: b }], 1.U8)]
        \\    same = is_one(s)
        \\    counters : List((List(Counter), U8))
        \\    counters = items
        \\    (same, counters.len())
        \\}
    );
    defer env.deinit();

    try env.assertNoErrors();
}

test "issue 15162: a record read in a nested function can still gain a field" {
    var env = try TestEnv.init("Test",
        \\pick : List(a) -> a
        \\pick = |list| match list.first() {
        \\    Ok(x) => x
        \\    Err(ListWasEmpty) => {
        \\        crash "empty"
        \\    }
        \\}
        \\
        \\f = || {
        \\    r = []
        \\    encoded = Json.to_str({ z: r })
        \\    first_k = |_| pick(r).k
        \\    k : Str
        \\    k = first_k({})
        \\    j : Str
        \\    j = pick(r).j
        \\    (encoded, k, j)
        \\}
    );
    defer env.deinit();

    try env.assertNoErrors();
}

test "issue 15162: a field destructured in a nested function can still be optional" {
    var env = try TestEnv.init("Test",
        \\pick : List(a) -> a
        \\pick = |list| match list.first() {
        \\    Ok(x) => x
        \\    Err(ListWasEmpty) => {
        \\        crash "empty"
        \\    }
        \\}
        \\
        \\f = |_s| {
        \\    xs = []
        \\    get = |_| {
        \\        { k } = pick(xs)
        \\        k
        \\    }
        \\    ys : List({ k ?: Str })
        \\    ys = xs
        \\    (ys.len(), get)
        \\}
    );
    defer env.deinit();

    try env.assertNoErrors();
}

test "issue 15162: a field updated in a nested function can still be optional" {
    var env = try TestEnv.init("Test",
        \\pick : List(a) -> a
        \\pick = |list| match list.first() {
        \\    Ok(x) => x
        \\    Err(ListWasEmpty) => {
        \\        crash "empty"
        \\    }
        \\}
        \\
        \\f = |s| {
        \\    xs = []
        \\    put = |v| {
        \\        row = pick(xs)
        \\        { ..row, k: v }
        \\    }
        \\    ys : List({ j : Str, k ?: Str })
        \\    ys = xs
        \\    (ys.len(), put(s))
        \\}
    );
    defer env.deinit();

    try env.assertNoErrors();
}

test "issue 15162: a method called at two types in a nested function waits for its receiver" {
    var env = try TestEnv.init("Test",
        \\T := [T].{
        \\    show : T, a -> U64
        \\    show = |_, _| 1
        \\}
        \\
        \\f = |t| {
        \\    xs = []
        \\    g = |v| {
        \\        _more = xs.concat([{ k: v }])
        \\        v.show(1.U8) + v.show([2.U8])
        \\    }
        \\    ys : List({ k : T })
        \\    ys = xs
        \\    (ys.len(), g(t))
        \\}
    );
    defer env.deinit();

    try env.assertNoErrors();
}

test "issue 15162: a tuple element read in a nested function has the element's type" {
    var env = try TestEnv.init("Test",
        \\f = |s| {
        \\    xs = []
        \\    g = |v| {
        \\        _same = xs == [{ k: v }]
        \\        v.0
        \\    }
        \\    n : Str
        \\    n = g((s, 1.U8))
        \\    ys : List({ k : (Str, U8) })
        \\    ys = xs
        \\    (n, ys.len())
        \\}
    );
    defer env.deinit();

    try env.assertNoErrors();
}

test "issue 15162: a tuple element read in a nested function does not take another type" {
    var env = try TestEnv.init("Test",
        \\f = |s| {
        \\    xs = []
        \\    g = |v| {
        \\        _same = xs == [{ k: v }]
        \\        v.0
        \\    }
        \\    n : U8
        \\    n = g((s, 1.U8))
        \\    ys : List({ k : (Str, U8) })
        \\    ys = xs
        \\    (n, ys.len())
        \\}
    );
    defer env.deinit();

    try env.assertOneTypeError("Type Mismatch");
}
