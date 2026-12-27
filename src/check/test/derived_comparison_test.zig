//! Tests for the component evidence of derived comparisons (design.md
//! "Derived Comparison Evidence"): a component of a derived `is_eq` or
//! `to_hash` is checked as if the program had compared it itself.

const std = @import("std");
const TestEnv = @import("TestEnv.zig");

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

    // The component's method calls `to_str` twice, and each call is a mistake
    // of its own.
    try test_env.assertTypeErrorTitles(&.{ "Missing Method", "Missing Method" });
}

test "a derived marker's component reports what comparing the component directly reports" {
    var test_env = try TestEnv.init("Test",
        \\Foo(a) := [L(a)].{
        \\    is_eq = |Foo.L(x), Foo.L(y)| x.to_str() == y.to_str()
        \\}
        \\main = Foo.L({ x: 1.U8 }) == Foo.L({ x: 1.U8 })
    );
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{ "Missing Method", "Missing Method" });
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

    try test_env.assertOneTypeError("Missing Method");
}

test "a comparison stays a dispatch while a component's method can need evidence" {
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
    var forms: std.ArrayListUnmanaged(u8) = .empty;
    defer forms.deinit(std.testing.allocator);
    for (env.store.sliceDefs(env.all_defs)) |def_idx| {
        const def = env.store.getDef(def_idx);
        const pattern = env.store.getPattern(def.pattern);
        if (pattern != .assign) continue;
        const kind = env.store.exprKind(def.expr);
        if (kind != .e_method_eq and kind != .e_structural_eq) continue;
        const form = if (kind == .e_method_eq) "dispatch" else "structural";
        try forms.print(std.testing.allocator, "{s}: {s}\n", .{ env.getIdent(pattern.assign.ident), form });
    }
    try std.testing.expectEqualStrings(
        \\plain: structural
        \\closed: dispatch
        \\grouped: dispatch
        \\needs: dispatch
        \\payload_free: structural
        \\
    , forms.items);
}

/// Check `definitions`, whose `limit` compares values holding a `Foo`, whose
/// comparison reads `limit`.
fn expectCircularLimit(comptime definitions: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test",
        \\Foo := [F(U64)].{
        \\    is_eq : Foo, Foo -> Bool
        \\    is_eq = |_, _| limit == 1.U64
        \\}
        \\
    ++ definitions);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Circular Value Definition");
}

test "a constant is circular when it compares records whose field's comparison reads it" {
    try expectCircularLimit("limit = if { f: Foo.F(1) } == { f: Foo.F(2) } 1 else 2");
}

test "a constant is circular when it calls is_eq on tuples whose item's comparison reads it" {
    try expectCircularLimit("limit = if (Foo.F(1), 1.U8).is_eq((Foo.F(2), 1)) 1 else 2");
}

test "a constant is circular when a generic function it calls compares values whose comparison reads it" {
    try expectCircularLimit(
        \\same = |a, b| { x: a } == { x: b }
        \\limit = if same(Foo.F(1), Foo.F(2)) 1 else 2
    );
}

test "a constant is circular when it compares tags whose payload's comparison reads it" {
    try expectCircularLimit("limit = if Ok({}) == Err(Foo.F(1)) 1 else 2");
}
