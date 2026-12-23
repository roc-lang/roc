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

    try test_env.assertOneTypeError("Missing Method");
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
    var forms: std.ArrayListUnmanaged(u8) = .empty;
    defer forms.deinit(std.testing.allocator);
    for (env.store.sliceDefs(env.all_defs)) |def_idx| {
        const def = env.store.getDef(def_idx);
        const pattern = env.store.getPattern(def.pattern);
        if (pattern != .assign) continue;
        const form = switch (env.store.exprKind(def.expr)) {
            .e_method_eq => "dispatch",
            .e_structural_eq => "structural",
            else => continue,
        };
        try forms.print(std.testing.allocator, "{s}: {s}\n", .{ env.getIdent(pattern.assign.ident), form });
    }
    for (env.scheme_uses.items(), 0..) |record, i| { // TEMP
        std.debug.print("REC kind={d} root={d} data={d} pairs={d}\n", .{ record.slot_kind, record.scheme_root, record.slot_data, env.schemeUsePairs(@intCast(i)).len });
    }
    for (test_env.checker.type_schemes.items) |scheme| for (scheme.dispatch_requirements.items) |req| {
        const r = env.types.resolveVar(req.receiver_var);
        std.debug.print("SCH root={d} method={s} origin={s} codec={any} so={any} content={s} rank={d} recv={d}\n", .{ @backingInt(scheme.root_var), env.getIdent(req.constraint.fn_name), @tagName(req.constraint.origin), req.deferred_generated_codec, req.structural_origin, @tagName(r.desc.content), @backingInt(r.desc.rank), @backingInt(r.var_) });
    };
    for (env.store.sliceDefs(env.all_defs)) |d| {
        const def = env.store.getDef(d);
        const pat = env.store.getPattern(def.pattern);
        std.debug.print("DEF pat={d} expr={d} name={s}\n", .{ @backingInt(def.pattern), @backingInt(def.expr), if (pat == .assign) env.getIdent(pat.assign.ident) else "?" });
    }
    try std.testing.expectEqualStrings(
        \\plain: structural
        \\closed: structural
        \\grouped: dispatch
        \\needs: dispatch
        \\payload_free: structural
        \\
    , forms.items);
}
