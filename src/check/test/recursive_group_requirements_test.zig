//! A definition of a recursive group requires what the definitions it refers
//! to require (design.md "Requirements Of A Recursive Group"). Where nothing
//! can determine the type a requirement needs, the reference that leaves it
//! undetermined is reported, exactly as a reference to a finished definition
//! is; a requirement that dispatches only on a value no one can make is not.

const TestEnv = @import("TestEnv.zig");

test "a recursive reference that leaves an encoded field undetermined is reported once, at the reference" {
    var test_env = try TestEnv.init("Test",
        \\to_json = |n, a, b| if n == 0.U64 Json.to_str({ a, b }) else relay(n - 1)
        \\relay = |n| if n == 9 "nine" else to_json(n, [], "x")
        \\main = relay(1)
    );
    defer test_env.deinit();

    try test_env.assertOneTypeErrorHighlightsWithin("Missing Method", .{ .line = 2, .start_column = 35, .end_column = 54 });
}

test "a recursive reference that leaves an encoded list item undetermined is reported once, at the reference" {
    var test_env = try TestEnv.init("Test",
        \\show = |n, a| if n == 0.U64 Json.to_str(a) else count(n - 1)
        \\count = |n| if n == 9 "x" else show(n - 1, [])
        \\main = count(1)
    );
    defer test_env.deinit();

    try test_env.assertOneTypeErrorHighlightsWithin("Missing Method", .{ .line = 2, .start_column = 32, .end_column = 47 });
}

test "a literal passed to a recursive definition must have the methods the definition calls" {
    var test_env = try TestEnv.init("Test",
        \\show = |n, a| if n == 0.U64 a.nope() else count(n - 1)
        \\count = |n| show(n, 41)
        \\main : Str
        \\main = count(1)
    );
    defer test_env.deinit();

    try test_env.assertOneTypeErrorHighlightsWithin("Missing Method", .{ .line = 2, .start_column = 21, .end_column = 23 });
}

test "a recursive reference whose argument never returns determines nothing and is accepted" {
    var test_env = try TestEnv.init("Test",
        \\show = |n, a| if n == 0.U64 "z" else if n == 5 a.to_str() else count(n - 1)
        \\count = |n| if n == 0 "x" else show(n, { crash "no" })
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "a definition that only mentions a recursive codec requires nothing of it" {
    var test_env = try TestEnv.init("Test",
        \\to_json = |n, a| if n == 0.U64 Json.to_str({ a: a }) else relay(n - 1)
        \\relay = |n| {
        \\    _ = to_json
        \\    n.to_str()
        \\}
        \\main = relay(1)
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "a definition's requirements on types its own type does not mention leave its type alone" {
    var test_env = try TestEnv.init("Test",
        \\show = |n, a| if n == 0.U64 Json.to_str({ v: a }) else count(n - 1)
        \\count = |n| show(n, 41)
    );
    defer test_env.deinit();

    try test_env.assertDefType("count", "U64 -> Str");
}

test "a recursion that grows a type through an unannotated definition is reported once" {
    var test_env = try TestEnv.init("Test",
        \\rec : a, U64 -> Str where [a.Json.Encodable([])]
        \\rec = |x, n| help(x, 7, n)
        \\help = |x, y, n| if n == 0 Json.to_str({ x, y }) else rec([x], n - 1)
    );
    defer test_env.deinit();

    try test_env.assertOneTypeError("Polymorphic Recursion");
}

test "a recursive use that changes the type of a method its target shares is a type mismatch" {
    var test_env = try TestEnv.init("Test",
        \\Upper := [Upper].{
        \\    encode_dec : Dec, Str -> Try(Str, [])
        \\    encode_dec = |d, out| Ok("${out}U${d.to_str()}")
        \\    encode_u8 : U8, Str -> Try(Str, [])
        \\    encode_u8 = |d, out| Ok("${out}U${d.to_str()}")
        \\}
        \\Lower := [Lower].{
        \\    encode_dec : Dec, Str -> Try(Str, [])
        \\    encode_dec = |d, out| Ok("${out}l${d.to_str()}")
        \\    encode_u8 : U8, Str -> Try(Str, [])
        \\    encode_u8 = |d, out| Ok("${out}l${d.to_str()}")
        \\}
        \\enc : v, fmt -> Str where [v.encoder_for : fmt -> (v, Str -> Try(Str, []))]
        \\enc = |v, fmt| {
        \\    V : v
        \\    Ok(s) = V.encoder_for(fmt)(v, "")
        \\    s
        \\}
        \\run : fmt, U64 -> Str where [fmt.encode_dec : Dec, Str -> Try(Str, []), fmt.encode_u8 : U8, Str -> Try(Str, [])]
        \\run = |f, n| go(f, 7, n)
        \\
        \\go = |f, y, n| if n == 0 enc(y, f) else run(Lower.Lower, n - 1)
    );
    defer test_env.deinit();

    try test_env.assertOneTypeError("Type Mismatch");
}

test "an annotated definition can encode its parameter beside a shared type for uses at several types" {
    var test_env = try TestEnv.init("Test",
        \\both = |m, w| if m == 0 (w, "") else (w, "${encode(0, 2.U8)} ${encode(0, 7.I32)} ${encode(0, "s")}")
        \\encode : U8, a -> Str where [a.Json.Encodable([])]
        \\encode = |n, v| if n == 0 Json.to_str({ x: both(0, 5).0, v: v }) else encode(0, 7.I32)
        \\main = both(1, 4.I64)
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try test_env.assertDefType("main", "(I64, Str)");
}

test "a method that takes turns with a function can compare a number they share" {
    var test_env = try TestEnv.init("Test",
        \\Hop := [Hop].{
        \\    enc = |_hop, n, a| if n == 0 Str.inspect(a) else bounce(n - 1, a)
        \\}
        \\bounce = |n, a| Hop.Hop.enc(n, a)
        \\main = bounce(1.U64, "s")
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "methods that call each other on a value can each encode a record of a type they share" {
    var test_env = try TestEnv.init("Test",
        \\Turn := [Turn].{
        \\    left = |Turn.Turn, n, x| if n == 0 Json.to_str({ left: x }) else Turn.Turn.right(n - 1, x)
        \\    right = |Turn.Turn, n, x| if n == 0 Json.to_str({ right: x }) else Turn.Turn.left(n - 1, x)
        \\}
        \\main = Turn.Turn.right(1.U64, "s")
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "a method that quantifies nothing before its group does keeps the record it encodes" {
    var test_env = try TestEnv.init("Test",
        \\Turn := [Turn].{
        \\    left = |Turn.Turn, n, x| if n == 0 "end" else Turn.Turn.right(n - 1, x)
        \\    right = |Turn.Turn, n, x| if n == 0 Json.to_str({ right: x }) else Turn.Turn.left(n - 1, x)
        \\}
        \\main = (Turn.Turn.right(1.U64, "s"), Turn.Turn.right(0.U64, 3.U8), Turn.Turn.left(1.U64, 4.U16))
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "a local type's method calls back into the function that declares the type" {
    var test_env = try TestEnv.init("Test",
        \\show = |n, v| {
        \\    Local := [L].{
        \\        encoder_for = |encoding| |_local, state| Str.encoder_for(encoding)(relay(0), state)
        \\    }
        \\    if n == 0 Json.to_str({ v: v }) else Json.to_str({ inner: Local.L, v: v })
        \\}
        \\relay = |n| show(n, 41)
        \\main = show(1.U8, 2.U64)
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "a local type's codec that a derived codec calls takes its own copy of what the group requires" {
    var test_env = try TestEnv.init("Test",
        \\sharing = |n, v| {
        \\    Local := [L].{
        \\        encoder_for = |encoding| |_local, state| {
        \\            y = picked(0)
        \\            Str.encoder_for(encoding)(Json.to_str({ y: y }), state)
        \\        }
        \\    }
        \\    if n == 0 Json.to_str({ v: v }) else Json.to_str({ inner: Local.L, v: v })
        \\}
        \\picked = |n| if sharing(n, 1.U8) == "" n else n
        \\main = sharing(1, 3.U8)
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
}
