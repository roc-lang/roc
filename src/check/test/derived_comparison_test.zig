//! Tests for the component evidence of derived comparisons (design.md
//! "Derived Comparison Evidence"): a component of a derived `is_eq` or
//! `to_hash` is checked as if the program had compared it itself.

const std = @import("std");
const can = @import("can");
const TestEnv = @import("TestEnv.zig");

const CIR = can.CIR;

test "a derived marker's component needs what the component's own method requires" {
    var test_env = try TestEnv.init("Test",
        \\Foo(a) := [L(a)].{
        \\    is_eq = |Foo.L(x), Foo.L(y)| x.to_str() == y.to_str()
        \\}
        \\Bar(a) := [B(Foo(a), U8)].{
        \\    is_eq : _
        \\}
        \\main = Bar.B(Foo.L({ x: 1.U8 }), 2) == Bar.B(Foo.L({ x: 1.U8 }), 2)
    );
    defer test_env.deinit();

    try test_env.assertOneTypeError("missing method");
}

test "a derived marker's component compares through the payload's method" {
    var test_env = try TestEnv.init("Test",
        \\Foo(a) := [L(a)].{
        \\    is_eq = |Foo.L(x), Foo.L(y)| x.to_str() == y.to_str()
        \\}
        \\Bar(a) := [B(Foo(a), U8)].{
        \\    is_eq : _
        \\}
        \\main = Bar.B(Foo.L(1.U8), 2) == Bar.B(Foo.L(1.U8), 2)
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "a function comparing a derived marker requires what its component requires" {
    var test_env = try TestEnv.init("Test",
        \\Foo(a) := [L(a)].{
        \\    is_eq = |Foo.L(x), Foo.L(y)| x.to_str() == y.to_str()
        \\}
        \\Bar(a) := [B(Foo(a), U8)].{
        \\    is_eq : _
        \\}
        \\same = |x, y| Bar.B(Foo.L(x), 1) == Bar.B(Foo.L(y), 1)
        \\main = same({ x: 1.U8 }, { x: 1.U8 })
    );
    defer test_env.deinit();

    try test_env.assertOneTypeError("missing method");
}

test "a comparison stays a dispatch only while its components need evidence" {
    var test_env = try TestEnv.init("Test",
        \\Foo(a) := [L(a)].{
        \\    is_eq = |Foo.L(x), Foo.L(y)| x.to_str() == y.to_str()
        \\}
        \\Closed := [C(U8)].{
        \\    is_eq = |Closed.C(x), Closed.C(y)| x == y
        \\}
        \\Grouped := [G(U8)].{
        \\    is_eq = |Grouped.G(_), Grouped.G(_)| show(0, 7) == "7"
        \\}
        \\show = |n, v| if n == 0 v.to_str() else if Grouped.G(1) == Grouped.G(2) v.to_str() else ""
        \\plain = { n: 1.U8, s: "s" } == { n: 2.U8, s: "s" }
        \\closed = { v: Closed.C(1), n: 1.U8 } == { v: Closed.C(2), n: 1.U8 }
        \\grouped = { v: Grouped.G(1), n: 1.U8 } == { v: Grouped.G(2), n: 1.U8 }
        \\needs = { v: Foo.L(1.U8) } == { v: Foo.L(1.U8) }
        \\payload_free = Some(Foo.L(1.U8)) == None
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    const env = test_env.module_env;
    const Expected = struct { name: []const u8, dispatches: bool };
    const expected = [_]Expected{
        .{ .name = "plain", .dispatches = false },
        .{ .name = "closed", .dispatches = false },
        .{ .name = "grouped", .dispatches = true },
        .{ .name = "needs", .dispatches = true },
        .{ .name = "payload_free", .dispatches = false },
    };
    var found: usize = 0;
    for (env.store.sliceDefs(env.all_defs)) |def_idx| {
        const def = env.store.getDef(def_idx);
        const pattern = env.store.getPattern(def.pattern);
        if (pattern != .assign) continue;
        for (expected) |want| {
            if (!std.mem.eql(u8, env.getIdent(pattern.assign.ident), want.name)) continue;
            found += 1;
            const form: CIR.Expr.Kind = if (want.dispatches) .e_method_eq else .e_structural_eq;
            try std.testing.expectEqual(form, env.store.exprKind(def.expr));
        }
    }
    try std.testing.expectEqual(expected.len, found);
}
