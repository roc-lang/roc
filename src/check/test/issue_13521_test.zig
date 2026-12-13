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
