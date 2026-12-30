//! The result of a method an open row holds is decided by that method, once
//! the row is decided against the plain type (design.md "Methods On Open
//! Rows"), and never by a pattern or tag it is compared with first (design.md
//! "Exhaustiveness Waits For Pending Method Choices").

const TestEnv = @import("./TestEnv.zig");

const Accepted = struct { source: []const u8, def: []const u8 = "v", type: []const u8 };

fn expectAccepted(cases: []const Accepted) TestEnv.TestEnvError!void {
    for (cases) |case| {
        var env = try TestEnv.init("Test", case.source);
        defer env.deinit();
        try env.assertDefType(case.def, case.type);
    }
}

test "held method result: a match on it waits until the module decides the row" {
    try expectAccepted(&.{
        .{ .type = "Str", .source =
        \\a = B
        \\v = match a.is_eq(a) {
        \\    True => "t"
        \\    False => "f"
        \\}
        },
        .{ .type = "Str", .source =
        \\a = B
        \\x = a.is_eq(a)
        \\v = match x {
        \\    True => "t"
        \\    False => "f"
        \\}
        },
        // The match closes the row that holds the method it then matches on.
        .{ .type = "Str", .source =
        \\a = B
        \\v = match a {
        \\    B => match a.is_eq(a) {
        \\        True => "t"
        \\        False => "f"
        \\    }
        \\}
        },
        .{ .type = "(Str, Str)", .source =
        \\a = B
        \\x = a.is_eq(a)
        \\y = match x {
        \\    True => "t"
        \\    False => "f"
        \\}
        \\z = match x.is_eq(x) {
        \\    True => "t"
        \\    False => "f"
        \\}
        \\v = (y, z)
        },
    });
}

test "held method result: a tag it is compared with does not decide it" {
    try expectAccepted(&.{
        .{ .type = "Bool", .source =
        \\a = B
        \\x = a.is_eq(a)
        \\v = x == True
        },
        .{ .type = "Bool", .source =
        \\f = |_| {
        \\    a = B
        \\    x = a.is_eq(a)
        \\    x == True
        \\}
        \\v = f({})
        },
        .{ .type = "Bool", .source =
        \\f = |a| {
        \\    x = a.is_eq(a)
        \\    x == True
        \\}
        \\v = f(B)
        },
        .{ .type = "List(Bool)", .source =
        \\a = B
        \\v = [a.is_eq(a), True]
        },
    });
}

test "held method result: a function leaves an enclosing scope's choice to that scope" {
    try expectAccepted(&.{
        .{ .type = "Str", .source =
        \\r = { a: B, b: 0.U64 }
        \\f = |_| {
        \\    { a, b: _ } = r
        \\    match a.is_eq(a) {
        \\        True => "t"
        \\        False => "f"
        \\    }
        \\}
        \\v = f({})
        },
        .{ .type = "Bool", .source =
        \\r = { a: B, b: 0.U64 }
        \\f = |_| {
        \\    { a, b: _ } = r
        \\    x = a.is_eq(a)
        \\    x == True
        \\}
        \\v = f({})
        },
        .{ .type = "Str", .source =
        \\r = { a: B, b: 0.U64 }
        \\f = |_| {
        \\    { a, b: _ } = r
        \\    a.is_eq(a)
        \\}
        \\k = |z| match f(z) {
        \\    True => "t"
        \\    False => "f"
        \\}
        \\v = k({})
        },
        // The enclosing scope quantifies the receiver, so each of its uses
        // makes the choice, and the inner function stays usable at two types.
        .{ .type = "(((U8, {}), (U8, U8)), ((Str, {}), (Str, U8)))", .source =
        \\outer = |s, d| {
        \\    inner = |y| match s.first() {
        \\        Ok(n) => (n, y)
        \\        Err(_) => (d, y)
        \\    }
        \\    (inner({}), inner(1.U8))
        \\}
        \\v = (outer([5.U8], 1), outer(["q"], "d"))
        },
    });
}

test "held method result: a branch for a tag it never has is rejected" {
    var env = try TestEnv.init("Test",
        \\a = B
        \\v = match a.is_eq(a) {
        \\    True => "t"
        \\    False => "f"
        \\    Maybe => "m"
        \\}
    );
    defer env.deinit();
    try env.assertHasTypeError("Type Mismatch");
}

test "held method result: a branch it needs is reported missing" {
    var env = try TestEnv.init("Test",
        \\f = |n| {
        \\    a = if n == 0.U8 { B } else { C }
        \\    match a.is_eq(a) {
        \\        True => 1.U8
        \\    }
        \\}
    );
    defer env.deinit();
    try env.assertOneTypeProblemMsgContains("Non Exhaustive Match", "False");
}
