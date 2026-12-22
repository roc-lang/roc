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
