//! Repro for https://github.com/roc-lang/roc/issues/13521
//!
//! Matching a `(K+1)`-tuple `([A, B], ..., [A, B], I64)` with `2K` diagonal
//! arms `(_, .., A, .., 2i)` / `(_, .., B, .., 2i+1)` needs coverage work
//! polynomial in `K`: the last column has no wildcards, and specializing on it
//! first isolates one arm per literal. Coverage storage must not grow
//! exponentially in the number of columns, whether or not the match is
//! exhaustive. Measure match-analysis storage, not time.

const std = @import("std");
const base = @import("base");
const ModuleEnv = @import("can").ModuleEnv;
const exhaustive = @import("../exhaustive.zig");
const TestEnv = @import("TestEnv.zig");

const MeasureError = TestEnv.TestEnvError || exhaustive.PatternResolveError;

/// Bytes the match check allocates for the diagonal match over `k` tag columns.
fn coverageBytes(k: usize, with_catch_all: bool) MeasureError!usize {
    var source = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer source.deinit();
    const w = &source.writer;
    try w.writeAll("value : (");
    for (0..k) |_| try w.writeAll("[A, B], ");
    try w.writeAll("I64) -> I64\nvalue = |t| match t {\n");
    for (0..k) |i| {
        for ([_][]const u8{ "A", "B" }, 0..) |tag, j| {
            try w.writeAll("    (");
            for (0..k) |c| try w.print("{s}, ", .{if (c == i) tag else "_"});
            try w.print("{d}) => {d}\n", .{ 2 * i + j, 2 * i + j });
        }
    }
    if (with_catch_all) try w.writeAll("    _ => -1\n");
    try w.writeAll("}\n");

    var env = try TestEnv.init("Test", source.written());
    defer env.deinit();
    if (with_catch_all) try env.assertNoErrors();

    // Replay just the read-only match check in a fresh arena.
    const module = env.module_env;
    const lambda = module.store.getExpr(try env.defExpr("value")).e_lambda;
    const match = module.store.getExpr(lambda.body).e_match;
    var open_cache = exhaustive.NominalOpenCache.init(env.gpa);
    defer open_cache.deinit();
    var counter = std.testing.FailingAllocator.init(env.gpa, .{});
    var arena = base.SingleThreadArena.init(counter.allocator());
    defer arena.deinit();
    const result = try exhaustive.checkMatch(&arena, &module.types, module, &module.store, .{
        .idents = module.getIdentStoreConst(),
        .open_cache = &open_cache,
        .builtin_module = module.idents.builtin_module,
        .list = module.idents.list,
        .builtin_list = module.idents.builtin_list,
    }, match.branches, ModuleEnv.varFrom(match.cond), module.store.getExprRegion(lambda.body), null);
    try std.testing.expectEqual(with_catch_all, result.is_exhaustive);
    try std.testing.expectEqual(0, result.redundant_rows.len);
    return counter.allocated_bytes;
}

fn expectPolynomialGrowth(with_catch_all: bool) MeasureError!void {
    const small = try coverageBytes(6, with_catch_all);
    const large = try coverageBytes(12, with_catch_all);
    // Twice the columns and arms; allow up to quartic growth (16x), not exponential.
    if (large > 16 * small) {
        std.debug.print("catch-all={}: K=6: {d} bytes; K=12: {d} bytes\n", .{ with_catch_all, small, large });
    }
    try std.testing.expect(large <= 16 * small);
}

test "issue 13521: exhaustive diagonal tuple match coverage grows polynomially in columns" {
    try expectPolynomialGrowth(true);
}

test "issue 13521: non-exhaustive diagonal tuple match coverage grows polynomially in columns" {
    try expectPolynomialGrowth(false);
}

test "issue 13521: a tag column after a literal column closes like one before it" {
    const source =
        \\tag_first = |x, n| match (x, n) {
        \\    (A, 0) => 1.I64
        \\    (B, 1) => 2
        \\}
        \\literal_first = |x, n| match (n, x) {
        \\    (0, A) => 1.I64
        \\    (1, B) => 2
        \\}
        \\str_first = |x, s| match (s, x) {
        \\    ("a", A) => 1.I64
        \\    ("b", B) => 2
        \\}
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    for ([_][]const u8{ "tag_first", "literal_first", "str_first" }) |name| {
        const def_type = try env.allocDefType(std.testing.allocator, name);
        defer std.testing.allocator.free(def_type);
        if (!std.mem.startsWith(u8, def_type, "[A, B], ")) std.debug.print("{s} : {s}\n", .{ name, def_type });
        try std.testing.expect(std.mem.startsWith(u8, def_type, "[A, B], "));
    }
}

test "issue 13521: a tag column closes the same way before or after a column a wildcard leaves unmatched" {
    // `(<other>, 1)` is unmatched with `x`'s other tag alone, so `x` closes
    // whichever column comes first, though with the number first the only
    // missing row, `(_, _)`, hides that tag under a wildcard.
    const source =
        \\tag_first = |x, n| match (x, n) {
        \\    (A, 0) => 1.I64
        \\    (_, 0) => 2
        \\}
        \\tag_second = |n, x| match (n, x) {
        \\    (0, A) => 1.I64
        \\    (0, _) => 2
        \\}
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    for ([_][]const u8{ "tag_first", "tag_second" }) |name| {
        const def_type = try env.allocDefType(std.testing.allocator, name);
        defer std.testing.allocator.free(def_type);
        errdefer std.debug.print("{s} : {s}\n", .{ name, def_type });
        try std.testing.expect(std.mem.find(u8, def_type, "[A]") != null);
        try std.testing.expect(std.mem.find(u8, def_type, "[A, ..]") == null);
    }
}

test "issue 13521: a tag column stays open the same way before or after a tail that explains the miss" {
    // Every unmatched value has another tag in `b`'s place, and `b` closing
    // alone covers them, so `b` closes and `x` stays open in both orders.
    const source =
        \\tag_first = |x, b| match (x, b) {
        \\    (A, True) => 1.I64
        \\    (_, True) => 2
        \\}
        \\tag_second = |b, x| match (b, x) {
        \\    (True, A) => 1.I64
        \\    (True, _) => 2
        \\}
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertDefType("tag_first", "[A, ..], [True] -> I64");
    try env.assertDefType("tag_second", "[True], [A, ..] -> I64");
}

test "issue 13521: a tail whose other tag is missed after the listed rows still closes" {
    // Thirteen rows are missed under `A` before the walk reaches `x`'s other
    // tag, more than a report lists.
    const source =
        \\late = |x, a, b, c, d| match (x, a, b, c, d) {
        \\    (A, 0, 0, 0, 0) => 1.I64
        \\    (A, 1, 1, 1, 1) => 2
        \\    (A, 2, 2, 2, 2) => 3
        \\    (A, 3, 3, 3, 3) => 4
        \\}
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    const def_type = try env.allocDefType(std.testing.allocator, "late");
    defer std.testing.allocator.free(def_type);
    if (!std.mem.startsWith(u8, def_type, "[A], ")) std.debug.print("late : {s}\n", .{def_type});
    try std.testing.expect(std.mem.startsWith(u8, def_type, "[A], "));
    // With `x` closed, the walk that lists missing rows stops at the ninth.
    try env.assertOneTypeProblemMsgContains("Non Exhaustive Match", "Here are some examples of missing patterns:");
}

test "issue 13521: a report calls a partial list of missing patterns examples" {
    const source =
        \\value : I64, I64, I64, I64 -> I64
        \\value = |a, b, c, d| match (a, b, c, d) {
        \\    (0, 0, 0, 0) => 1
        \\    (1, 1, 1, 1) => 2
        \\    (2, 2, 2, 2) => 3
        \\    (3, 3, 3, 3) => 4
        \\}
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    const rendered = try env.allocOneTypeProblemMsg("Non Exhaustive Match");
    defer env.gpa.free(rendered);
    errdefer std.debug.print("{s}\n", .{rendered});
    try std.testing.expect(std.mem.find(u8, rendered, "Here are some examples of missing patterns:") != null);
    try std.testing.expect(std.mem.find(u8, rendered, "more.") == null);
    try std.testing.expectEqual(@as(usize, 8), listedPatterns(rendered));
}

test "issue 13521: a report counts the missing patterns it does not list when the check saw them all" {
    // The ninth missing tag is the last one the check examines, so it
    // finishes and knows the exact count.
    const source =
        \\value : [A, B, C, D, E, F, G, H, I, J] -> I64
        \\value = |x| match x {
        \\    A => 1
        \\}
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    const rendered = try env.allocOneTypeProblemMsg("Non Exhaustive Match");
    defer env.gpa.free(rendered);
    errdefer std.debug.print("{s}\n", .{rendered});
    try std.testing.expect(std.mem.find(u8, rendered, "Missing patterns:") != null);
    try std.testing.expect(std.mem.find(u8, rendered, "Here are some examples") == null);
    try std.testing.expect(std.mem.find(u8, rendered, "...and 1 more.") != null);
}

/// The missing patterns a rendered report lists, one per line.
fn listedPatterns(rendered: []const u8) usize {
    var count: usize = 0;
    var lines = std.mem.splitScalar(u8, rendered, '\n');
    while (lines.next()) |line| {
        const trimmed = std.mem.trimStart(u8, line, " `");
        if (std.mem.startsWith(u8, trimmed, "(")) count += 1;
    }
    return count;
}

test "issue 13521: a guarded wildcard does not keep a tail open" {
    const source =
        \\guarded = |x, n| match x {
        \\    A => 1.I64
        \\    _ if n > 5.I64 => 2
        \\}
        \\unguarded = |x| match x {
        \\    A => 1.I64
        \\    _ => 2
        \\}
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertDefTypeOptions("guarded", "[A], I64 -> I64", .{ .allow_type_errors = true });
    try env.assertDefTypeOptions("unguarded", "[A, ..] -> I64", .{ .allow_type_errors = true });
}

test "issue 13521: one tail in two positions closes when either misses its other tag" {
    const source =
        \\both = |x| match (x, x) {
        \\    (A, _) => 1.I64
        \\    (_, A) => 2
        \\}
        \\covered = |x| match (x, x) {
        \\    (A, _) => 1.I64
        \\    (_, _) => 2
        \\}
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertDefType("both", "[A] -> I64");
    try env.assertDefType("covered", "[A, ..] -> I64");
}

test "issue 13521: a tail inside list items a wildcard covers closes when those lists are missed" {
    const source =
        \\items = |xs| match xs {
        \\    [] => 1.I64
        \\    [A] => 2
        \\    [_, _, ..] => 3
        \\}
        \\longer = |xs| match xs {
        \\    [] => 1.I64
        \\    [A, ..] => 2
        \\}
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertDefType("items", "List([A]) -> I64");
    try env.assertDefType("longer", "List([A]) -> I64");
}

test "issue 13521: a tail inside the items of a list a wildcard covers is shown in a missing value" {
    // The open alternative of `x` goes unmatched with any list, so the
    // search also finds the tail of the list's items under the wildcard.
    const source =
        \\pair = |x| match (x, [B]) {
        \\    (A, _) => 1.I64
        \\}
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertDefType("pair", "[A] -> I64");
}
