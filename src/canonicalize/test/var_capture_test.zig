//! Tests that a `var` can only be read by the function that declares it, and
//! that a constant holding its value can be captured instead.

const std = @import("std");
const testing = std.testing;

const TestEnv = @import("TestEnv.zig").TestEnv;

/// An expected `var_captured_by_function` diagnostic: the source text that
/// starts at its region, and the constant name it suggests.
const Read = struct { []const u8, []const u8 };

const VarCaptureTestError = std.mem.Allocator.Error || error{ TestUnexpectedResult, TestExpectedEqual };

/// Canonicalize `source` as an expression and expect a
/// `var_captured_by_function` diagnostic for each entry of `reads`, in order,
/// and nothing else.
fn expectVarCaptures(source: []const u8, reads: []const Read) VarCaptureTestError!void {
    var test_env = try TestEnv.init(source);
    defer test_env.deinit();
    _ = try test_env.canonicalizeExpr() orelse return error.TestUnexpectedResult;
    try testing.expect(!test_env.hasParseErrors());

    const diagnostics = try test_env.getDiagnostics();
    defer testing.allocator.free(diagnostics);
    try testing.expectEqual(reads.len, diagnostics.len);
    for (reads, diagnostics) |expected, diagnostic| {
        try testing.expectEqual(.var_captured_by_function, std.meta.activeTag(diagnostic));
        const capture = diagnostic.var_captured_by_function;
        try testing.expectEqualStrings(expected[0], source[capture.region.start.offset..][0..expected[0].len]);
        const name_len = capture.region.end.offset - capture.region.start.offset;
        try testing.expectEqualStrings(source[capture.region.start.offset..][0..name_len], test_env.getIdent(capture.ident));
        try testing.expectEqualStrings(expected[1], test_env.getIdent(capture.constant));
    }
}

test "a lambda cannot read a var declared outside it" {
    try expectVarCaptures(
        \\{
        \\    var $x = 1
        \\    f = |n| n + $x
        \\    f(2)
        \\}
    , &.{.{ "$x\n", "x" }});
}

test "a lambda cannot read a var even when the var is never reassigned after it" {
    try expectVarCaptures(
        \\{
        \\    var $x = 1
        \\    $x = 2
        \\    (|n| n + $x)(3)
        \\}
    , &.{.{ "$x)(3)", "x" }});
}

test "a lambda can capture a constant that holds a var's value" {
    const source =
        \\{
        \\    var $x = 1
        \\    x = $x
        \\    $x = 2
        \\    (|n| (n, x), $x)
        \\}
    ;
    try expectVarCaptures(source, &.{});

    var test_env = try TestEnv.init(source);
    defer test_env.deinit();
    const result = try test_env.canonicalizeExpr() orelse return error.TestUnexpectedResult;
    const store = &test_env.module_env.store;
    const elems = store.sliceExpr(store.getExpr(store.getExpr(result.get_idx()).e_block.final_expr).e_tuple.elems);
    const captures = store.sliceCaptures(store.getExpr(elems[0]).e_closure.captures);
    try testing.expectEqual(@as(usize, 1), captures.len);
    try testing.expectEqualStrings("x", test_env.getIdent(store.getCapture(captures[0]).name));
}

test "a function that reads an outer var captures nothing for it" {
    const source =
        \\{
        \\    y = 1
        \\    var $x = 1
        \\    || ($x, || $x, y)
        \\}
    ;
    var test_env = try TestEnv.init(source);
    defer test_env.deinit();
    const result = try test_env.canonicalizeExpr() orelse return error.TestUnexpectedResult;
    const store = &test_env.module_env.store;
    const closure = store.getExpr(store.getExpr(result.get_idx()).e_block.final_expr).e_closure;
    const captures = store.sliceCaptures(closure.captures);
    try testing.expectEqual(@as(usize, 1), captures.len);
    try testing.expectEqualStrings("y", test_env.getIdent(store.getCapture(captures[0]).name));
}

test "a function can read and reassign its own vars, in any nested block" {
    try expectVarCaptures(
        \\{
        \\    f = |n| {
        \\        var $x = n
        \\        while $x < 10 {
        \\            $x = if $x > 5 { $x + 2 } else { $x + 1 }
        \\        }
        \\        for i in [1, 2] {
        \\            $x = match $x { 0 => i, other if other > $x => $x, _ => $x + i }
        \\        }
        \\        expect $x > 0
        \\        dbg $x
        \\        $x
        \\    }
        \\    f(1)
        \\}
    , &.{});
}

test "every read of an outer var is reported, at any function depth" {
    try expectVarCaptures(
        \\{
        \\    var $x = 1
        \\    f = |a| {
        \\        var $y = a
        \\        g = |b| b + $x - $y
        \\        g($y) + $x * 2
        \\    }
        \\    f($x)
        \\}
    , &.{ .{ "$x - $y", "x" }, .{ "$y\n", "y" }, .{ "$x * 2", "x" } });
}

test "an outer var is rejected in every position a function can read it" {
    try expectVarCaptures(
        \\{
        \\    var $r = { a: 1 }
        \\    f = |b| {
        \\        s = $r.a
        \\        t = { ..$r, a: 2 }
        \\        u = $r.to_inspect()
        \\        v = "${$r}"
        \\        expect $r == t
        \\        for _ in $r {}
        \\        w = |c| match c { x if x == $r => { return b } and $r, _ => c }
        \\        (s, u, v, w)
        \\    }
        \\    (f, $r)
        \\}
    , &.{
        .{ "$r.a", "r" },    .{ "$r, a", "r" }, .{ "$r.to", "r" },   .{ "$r}", "r" },
        .{ "$r == t", "r" }, .{ "$r {}", "r" }, .{ "$r => {", "r" }, .{ "$r, _", "r" },
    });
}

test "a function assigned to a var cannot call itself through the var" {
    try expectVarCaptures(
        \\{
        \\    var $fact
        \\    $fact = |n| if n == 0 1 else n * $fact(n - 1)
        \\    $fact(5)
        \\}
    , &.{.{ "$fact(n - 1)", "fact" }});
}

test "an unassigned var read by a function is reported once" {
    try expectVarCaptures(
        \\{
        \\    var $x
        \\    f = || $x
        \\    $x = 2
        \\    f()
        \\}
    , &.{.{ "$x\n", "x" }});
}

test "the suggested constant avoids names that are taken or reserved" {
    try expectVarCaptures(
        \\{
        \\    items = [1]
        \\    var $items = items
        \\    var $item = 1
        \\    var $if = 2
        \\    f = |item| (item, $items, $item, $if)
        \\    (f, $items, $item, $if)
        \\}
    , &.{ .{ "$items, $item, $if)\n    (f", "current_items" }, .{ "$item, $if)\n    (f", "current_item" }, .{ "$if)\n    (f", "current_if" } });
    try expectVarCaptures(
        \\{
        \\    total = 1
        \\    current_total = 2
        \\    var $total = total + current_total
        \\    f = || $total
        \\    (f, $total)
        \\}
    , &.{.{ "$total\n", "current_current_total" }});
}

test "a method of a local type cannot read a var of the function around it, even through a constant" {
    const source =
        \\{
        \\    var $x = 1
        \\    T := [A].{
        \\        before = [1].map(|n| n + $x)
        \\        method = |_| {
        \\            var $own = 2
        \\            _ = [1].map(|n| n * $own)
        \\            [1].map(|n| n - $x)
        \\        }
        \\        value = $x
        \\        expect [1].map(|n| n / $x) == []
        \\    }
        \\    (T.method, $x)
        \\}
    ;
    var test_env = try TestEnv.init(source);
    defer test_env.deinit();
    _ = try test_env.canonicalizeExpr() orelse return error.TestUnexpectedResult;
    try testing.expect(!test_env.hasParseErrors());
    const diagnostics = try test_env.getDiagnostics();
    defer testing.allocator.free(diagnostics);
    const Tag = std.meta.Tag(@TypeOf(diagnostics[0]));
    const expected = [_]struct { Tag, []const u8 }{
        .{ .var_captured_by_function, "$x)\n        method" },
        .{ .var_captured_by_function, "$own)" },
        .{ .var_captured_by_method, "$x)\n        }" },
        .{ .var_captured_by_function, "$x) == []" },
    };
    try testing.expectEqual(expected.len, diagnostics.len);
    for (expected, diagnostics) |read, diagnostic| {
        try testing.expectEqual(read[0], std.meta.activeTag(diagnostic));
        try testing.expectEqualStrings(read[1], source[diagnostic.toRegion().start.offset..][0..read[1].len]);
    }
}

test "updating an outer var is reported as a write, not also as a read" {
    const source =
        \\{
        \\    var $x = [1]
        \\    f = |n| {
        \\        $x->append(n)
        \\        y = $x->pop()
        \\        y
        \\    }
        \\    (f, $x)
        \\}
    ;
    var test_env = try TestEnv.init(source);
    defer test_env.deinit();
    _ = try test_env.canonicalizeExpr() orelse return error.TestUnexpectedResult;
    const diagnostics = try test_env.getDiagnostics();
    defer testing.allocator.free(diagnostics);
    try testing.expectEqual(@as(usize, 2), diagnostics.len);
    for (diagnostics) |diagnostic| try testing.expectEqual(.var_across_function_boundary, std.meta.activeTag(diagnostic));
}
