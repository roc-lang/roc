//! Tests for canonicalizing vars declared without an initial value.

const std = @import("std");
const testing = std.testing;

const CIR = @import("../CIR.zig");
const TestEnv = @import("TestEnv.zig").TestEnv;

test "uninitialized var read becomes runtime error expression" {
    const source =
        \\{
        \\    var $value
        \\    $value
        \\}
    ;
    var test_env = try TestEnv.init(source);
    defer test_env.deinit();

    const canonical_expr = try test_env.canonicalizeExpr() orelse return error.TestUnexpectedResult;
    const block = test_env.module_env.store.getExpr(canonical_expr.get_idx());
    try testing.expectEqual(.e_block, std.meta.activeTag(block));

    const statements = test_env.module_env.store.sliceStatements(block.e_block.stmts);
    try testing.expectEqual(@as(usize, 1), statements.len);

    const var_stmt = test_env.module_env.store.getStatement(statements[0]);
    try testing.expectEqual(.s_var_uninitialized, std.meta.activeTag(var_stmt));

    const final_expr = test_env.module_env.store.getExpr(block.e_block.final_expr);
    try testing.expectEqual(.e_runtime_error, std.meta.activeTag(final_expr));

    const diag = test_env.module_env.store.getDiagnostic(final_expr.e_runtime_error.diagnostic);
    try testing.expectEqual(.read_uninitialized_var, std.meta.activeTag(diag));
    try testing.expectEqualStrings("$value", test_env.getIdent(diag.read_uninitialized_var.ident));
}

test "write occurrences retain each destructured target and exclude fresh binders" {
    const source =
        \\{
        \\    var $x = 0
        \\    var $y
        \\    $y = 1
        \\    (a, var $x, var $z) = (1, $x + 1, 2)
        \\    { value: var $x, extra: b } = { value: $x + a, extra: $z }
        \\    ($x, c) = ($x + b, 3)
        \\    $x + $y + c
        \\}
    ;
    var test_env = try TestEnv.init(source);
    defer test_env.deinit();
    const result = try test_env.canonicalizeExpr() orelse return error.TestUnexpectedResult;
    try testing.expect(!test_env.hasParseErrors());
    const store = &test_env.module_env.store;
    const block = store.getExpr(result.get_idx()).e_block;
    const statements = store.sliceStatements(block.stmts);
    const x = store.getStatement(statements[0]).s_var.pattern_idx;
    const y = store.getStatement(statements[1]).s_var_uninitialized.pattern_idx;
    const writes = store.write_occurrences.items();
    try testing.expectEqual(@as(usize, 4), writes.len);
    try testing.expectEqual(y, writes[0].pattern_idx);
    try testing.expectEqualStrings("$y", source[writes[0].start..writes[0].end]);
    for (writes[1..]) |write| {
        try testing.expectEqual(x, write.pattern_idx);
        try testing.expectEqualStrings("$x", source[write.start..write.end]);
        try testing.expect(write.start > store.getPatternRegion(x).end.offset);
    }
    try testing.expect(writes[1].start < writes[2].start);
    try testing.expect(writes[2].start < writes[3].start);
}

test "a local function's reads of an outside var name one snapshot bound before it" {
    const source =
        \\{
        \\    var $x = 0
        \\    f = |n| {
        \\        g = |m| m + $x
        \\        g(n) + $x
        \\    }
        \\    $x = 1
        \\    f($x)
        \\}
    ;
    var test_env = try TestEnv.init(source);
    defer test_env.deinit();
    const result = try test_env.canonicalizeExpr() orelse return error.TestUnexpectedResult;
    const store = &test_env.module_env.store;
    const block = store.getExpr(result.get_idx()).e_block;
    const statements = store.sliceStatements(block.stmts);
    // `var $x`, the snapshot, `f` and the reassignment.
    try testing.expectEqual(@as(usize, 4), statements.len);
    const x = store.getStatement(statements[0]).s_var.pattern_idx;

    try testing.expect(store.isVarSnapshotStatement(statements[1]));
    const snapshot = store.getStatement(statements[1]).s_decl;
    try testing.expectEqual(x, store.varOfSnapshot(snapshot.pattern));
    try testing.expectEqual(x, store.getExpr(snapshot.expr).e_lookup_local.pattern_idx);

    // Outside the function the `var` itself is read; inside it, only the
    // snapshot is, and its reads still say `$x` as written in source.
    var reads_of_var: usize = 0;
    var reads_of_snapshot: usize = 0;
    for (0..store.nodes.len()) |node| {
        const idx: CIR.Node.Idx = @fromBackingInt(@intCast(node));
        if (store.nodes.get(idx).tag != .expr_var) continue;
        const expr: CIR.Expr.Idx = @fromBackingInt(@intCast(node));
        const named = store.getExpr(expr).e_lookup_local.pattern_idx;
        if (named == x) reads_of_var += 1;
        if (named == snapshot.pattern) {
            reads_of_snapshot += 1;
            try testing.expectEqual(x, store.getSourceExpr(expr).e_lookup_local.pattern_idx);
        }
    }
    try testing.expectEqual(@as(usize, 2), reads_of_var);
    try testing.expectEqual(@as(usize, 2), reads_of_snapshot);
}

test "a local function reading a var that has no value yet is an error at the read" {
    const source =
        \\{
        \\    var $x
        \\    f = || $x
        \\    $x = 1
        \\    f()
        \\}
    ;
    var test_env = try TestEnv.init(source);
    defer test_env.deinit();
    _ = try test_env.canonicalizeExpr() orelse return error.TestUnexpectedResult;
    const diagnostics = try test_env.getDiagnostics();
    defer testing.allocator.free(diagnostics);
    try testing.expectEqual(@as(usize, 1), diagnostics.len);
    const read = diagnostics[0].read_uninitialized_var;
    try testing.expectEqualStrings("$x", source[read.region.start.offset..read.region.end.offset]);
    try testing.expect(read.region.start.offset > std.mem.indexOf(u8, source, "||").?);
}
