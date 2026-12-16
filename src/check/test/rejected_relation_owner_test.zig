//! Regression tests for rejected relations whose checker diagnostic must also
//! retire the exact owning node, so post-check lowering never instantiates the
//! rejected relation (https://github.com/roc-lang/roc/issues/12012,
//! https://github.com/roc-lang/roc/issues/12015,
//! https://github.com/roc-lang/roc/issues/12045), and whose rejection leaves
//! every shared solved class intact.

const std = @import("std");
const CIR = @import("can").CIR;
const TestEnv = @import("./TestEnv.zig");

fn liveRecordDestructureStatements(test_env: *TestEnv) usize {
    const store = &test_env.module_env.store;
    var count: usize = 0;
    var raw_node_idx: u32 = 0;
    while (raw_node_idx < store.nodes.len()) : (raw_node_idx += 1) {
        const node_idx: CIR.Node.Idx = @fromBackingInt(raw_node_idx);
        if (store.nodes.get(node_idx).tag != .statement_decl) continue;
        const stmt = store.getStatement(@fromBackingInt(raw_node_idx)).s_decl;
        if (store.getPattern(stmt.pattern) == .record_destructure) count += 1;
    }
    return count;
}

fn lambdaBody(test_env: *TestEnv, name: []const u8) TestEnv.TestEnvError!CIR.Expr {
    const store = &test_env.module_env.store;
    const def_expr = store.getExpr(try test_env.defExpr(name));
    const lambda_expr = if (def_expr == .e_closure) store.getExpr(def_expr.e_closure.lambda_idx) else def_expr;
    try std.testing.expect(lambda_expr == .e_lambda);
    return store.getExpr(lambda_expr.e_lambda.body);
}

test "a nested record destructure missing a field rejects its binding statement" {
    const source =
        \\run = || {
        \\    { a: { b } } = { a: {} }
        \\    b
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Type Mismatch");
    try std.testing.expectEqual(@as(usize, 0), liveRecordDestructureStatements(&test_env));
}

test "a destructured binder whose use demands another type rejects its binding statement" {
    const source =
        \\first_tag : { name : Str, tags : List(Str) } -> Str
        \\first_tag = |item| {
        \\    { tags, .. } = item
        \\    Str.concat(tags, "!")
        \\}
        \\
        \\name_of : { name : Str, tags : List(Str) } -> Str
        \\name_of = |item| {
        \\    { name, .. } = item
        \\    name
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Type Mismatch");
    // Only `first_tag`'s destructure is rejected; `name_of`'s stays live.
    try std.testing.expectEqual(@as(usize, 1), liveRecordDestructureStatements(&test_env));
    try std.testing.expect(try lambdaBody(&test_env, "name_of") == .e_block);
    // The rejected relation poisoned neither the destructured field nor the
    // binder's uses, so the annotation keeps its type.
    try test_env.assertDefTypeOptions("first_tag", "{ name: Str, tags: List(Str) } -> Str", .{ .allow_type_errors = true });
}

test "a top-level destructure whose binder relation is rejected retires the definition" {
    const source =
        \\{ a: { b } } = { a: { b: 1.U64, c: 2.U64 } }
        \\
        \\ok : U64
        \\ok = 5
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Type Mismatch");
    try test_env.assertDefTypeOptions("ok", "U64", .{ .allow_type_errors = true });
    const env = test_env.module_env;
    for (env.store.sliceDefs(env.all_defs)) |def_idx| {
        const def = env.store.getDef(def_idx);
        if (env.store.getPattern(def.pattern) != .record_destructure) continue;
        try std.testing.expect(env.store.getExpr(def.expr) == .e_runtime_error);
    }
}

test "an instantiated method constraint fails at its instantiating use, not inside the scheme" {
    const source =
        \\g = |r| r.is_ok()
        \\f = |a| g(a).x
        \\
        \\expect f([1].first())
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Type Mismatch");
    // Both helpers are valid for other receivers, so their bodies stay intact.
    try std.testing.expect(try lambdaBody(&test_env, "g") == .e_dispatch_call);
    try std.testing.expect(try lambdaBody(&test_env, "f") == .e_field_access);

    const env = test_env.module_env;
    var found_expect = false;
    for (env.store.sliceStatements(env.all_statements)) |stmt_idx| {
        const stmt = env.store.getStatement(stmt_idx);
        if (stmt != .s_expect) continue;
        found_expect = true;
        // The expect diagrams its call, so the call is the value bound by the
        // capture block in the condition of the expect's capture `if`.
        const root = env.store.getExpr(stmt.s_expect.body).e_block;
        const capture_if = env.store.getExpr(root.final_expr).e_if;
        try std.testing.expect(capture_if.origin == .expect_capture);
        const condition = env.store.getIfBranch(env.store.sliceIfBranches(capture_if.branches)[0]).cond;
        try std.testing.expect(env.blockIsExpectValueCapture(condition));
        const capture_stmts = env.store.sliceStatements(env.store.getExpr(condition).e_block.stmts);
        const body = env.store.getExpr(env.store.getStatement(capture_stmts[0]).s_decl.expr);
        const retired = body == .e_runtime_error or
            (body == .e_call and env.store.getExpr(body.e_call.func) == .e_runtime_error);
        try std.testing.expect(retired);
    }
    try std.testing.expect(found_expect);
}

const extend_error_row =
    \\f = |x| {
    \\    _v = x?
    \\    Err(B)
    \\}
;

test "issue 13296: a non-row error argument is rejected at the call" {
    var env = try TestEnv.init("Test", extend_error_row ++ "\n" ++
        \\u = |_| f(Err(1.U64))
    );
    defer env.deinit();
    try env.assertOneTypeErrorHighlightsWithin("Type Mismatch", .{ .line = 5, .start_column = 11, .end_column = 21 });
}

test "issue 13296: the matched call with a non-row error argument is retired before lowering" {
    var env = try TestEnv.init("Test", extend_error_row ++ "\n" ++
        \\u = |_| match f(Err(1.U64)) { _ => 2.U64 }
    );
    defer env.deinit();
    // The invalid scrutinee retires its enclosing match as well. Locate the
    // original call through the source view, then inspect its checked node.
    const store = &env.module_env.store;
    const def = store.getSourceExpr(try env.defExpr("u"));
    const lambda = if (def == .e_closure) store.getSourceExpr(def.e_closure.lambda_idx) else def;
    const match = store.getSourceExpr(lambda.e_lambda.body).e_match;
    const scrutinee = store.getExpr(match.cond);
    try std.testing.expectEqual(std.meta.Tag(CIR.Expr).e_runtime_error, std.meta.activeTag(scrutinee));
}

test "issue 13296: checking a row argument leaves valid uses of the same scheme intact" {
    var env = try TestEnv.init("Test",
        \\f : [D, ..b], b -> [D, ..b]
        \\f = |x, _other| x
        \\good = |_| f(D, E)
        \\bad = |_| match f(D, 1.U64) { _ => 0.U64 }
    );
    defer env.deinit();
    try env.assertOneTypeErrorHighlightsWithin("Type Mismatch", .{ .line = 4, .start_column = 22, .end_column = 27 });
    try std.testing.expect(try lambdaBody(&env, "good") == .e_call);
}

test "issue 13296: an alias preserves the kind of its row parameter at a call" {
    var env = try TestEnv.init("Test",
        \\Row(t) : [D, ..t]
        \\f : Row(b), b -> Row(b)
        \\f = |x, _other| x
        \\bad = |_| f(D, 1.U64)
    );
    defer env.deinit();
    try env.assertOneTypeErrorHighlightsWithin("Type Mismatch", .{ .line = 4, .start_column = 16, .end_column = 21 });
}

test "a non-Bool right operand of and retires the operator and leaves its callee's type intact" {
    const source =
        \\describe : U64 -> [Verbose(U64)]
        \\describe = |n| Verbose(n)
        \\
        \\f = |x| Bool.True and describe(x)
        \\
        \\g = |n| describe(n)
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertOneTypeErrorMsg(
        \\**Type Mismatch**
        \\I'm having trouble with this bool operation.
        \\```roc
        \\f = |x| Bool.True and describe(x)
        \\```
        \\                      ^^^^^^^^^^^
        \\
        \\Both sides of `and` must be `Bool` values, but the right side is:
        \\
        \\    [Verbose(U64)]
        \\
        \\__Note:__ Roc does not have "truthiness". You must convert values to bools yourself.
        \\
        \\
    );
    try test_env.assertDefTypeOptions("describe", "U64 -> [Verbose(U64)]", .{ .allow_type_errors = true });
    try test_env.assertDefTypeOptions("g", "U64 -> [Verbose(U64)]", .{ .allow_type_errors = true });
    try test_env.assertDefTypeOptions("f", "U64 -> Bool", .{ .allow_type_errors = true });
    try std.testing.expect(try lambdaBody(&test_env, "f") == .e_runtime_error);
}

test "a non-Bool left operand of or retires the operator" {
    const source =
        \\f = |_| Verbose or Bool.False
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Type Mismatch");
    try std.testing.expect(try lambdaBody(&test_env, "f") == .e_runtime_error);
}

test "Bool operands of and and or check" {
    const source =
        \\f : Bool, Bool -> Bool
        \\f = |a, b| (a and b) or !a
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertDefType("f", "Bool, Bool -> Bool");
}

test "binders of a rejected lambda parameter pattern add no reports of their own" {
    const source =
        \\Cents := [Cents(U64, U64)]
        \\
        \\show : Cents -> Str
        \\show = |Cents.Cents(c)| c.to_str()
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Invalid Nominal Tag");
    try std.testing.expect(test_env.module_env.store.getExpr(try test_env.defExpr("show")) == .e_runtime_error);
}

test "binders of a rejected match branch pattern add no reports of their own" {
    const source =
        \\Cents := [Cents(U64, U64)]
        \\
        \\show : Cents -> Str
        \\show = |x| match x {
        \\    Cents.Cents(c) => c.to_str()
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Invalid Nominal Tag");
    try std.testing.expect(try lambdaBody(&test_env, "show") == .e_runtime_error);
}

test "a literal pattern whose conversion fails rejects its binding statement" {
    const source =
        \\run : (U64, U64) -> U64
        \\run = |pair| {
        \\    ("bad", rest) = pair
        \\    rest
        \\}
        \\
        \\ok : U64
        \\ok = 5
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try std.testing.expect(try test_env.typeProblemCount() != 0);
    try test_env.assertDefTypeOptions("ok", "U64", .{ .allow_type_errors = true });
    try std.testing.expect(try test_env.lambdaBodyStatement("run", 0) == .s_runtime_error);
}

test "a top-level literal pattern whose conversion fails retires the definition" {
    const source =
        \\pair : (U64, U64)
        \\pair = (1, 2)
        \\
        \\("bad", rest) = pair
        \\
        \\ok : U64
        \\ok = 5
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try std.testing.expect(try test_env.typeProblemCount() != 0);
    try test_env.assertDefTypeOptions("ok", "U64", .{ .allow_type_errors = true });
    const env = test_env.module_env;
    var retired_defs: usize = 0;
    for (env.store.sliceDefs(env.all_defs)) |def_idx| {
        const def = env.store.getDef(def_idx);
        if (env.store.getPattern(def.pattern) != .tuple) continue;
        try std.testing.expect(env.store.getExpr(def.expr) == .e_runtime_error);
        retired_defs += 1;
    }
    try std.testing.expectEqual(@as(usize, 1), retired_defs);
}

/// The single element of the list a `var` statement initializes.
fn varListElement(test_env: *TestEnv, def_name: []const u8, stmt_index: usize) TestEnv.TestEnvError!CIR.Expr {
    const store = &test_env.module_env.store;
    const stmt = try test_env.lambdaBodyStatement(def_name, stmt_index);
    try std.testing.expect(stmt == .s_var);
    const list = store.getExpr(stmt.s_var.expr);
    try std.testing.expect(list == .e_list);
    const elems = store.sliceExpr(list.e_list.elems);
    try std.testing.expectEqual(@as(usize, 1), elems.len);
    return store.getExpr(elems[0]);
}

test "a literal whose type a copied requirement's resolution grounds is the runtime error itself (issue 12727)" {
    // Resolving the call's copy of `append` makes the list's item `Bool`. The
    // literal's conversion belongs to the literal, not to the call whose
    // requirement grounded it: the `1` is retired and the call stays a call.
    const source =
        \\bad = |xs| xs.append(Bool.True)
        \\
        \\run = |_| {
        \\    var $xs = [1]
        \\    $xs = bad($xs)
        \\    $xs
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Type Mismatch");
    try std.testing.expect(try varListElement(&test_env, "run", 0) == .e_runtime_error);
    const reassign = try test_env.lambdaBodyStatement("run", 1);
    try std.testing.expect(reassign == .s_reassign);
    try std.testing.expect(test_env.module_env.store.getExpr(reassign.s_reassign.expr) == .e_call);
}

test "a literal a copied requirement grounds to a builtin non-number type is the runtime error itself (issue 12727)" {
    // The appended value is a `Str` itself, not a quote literal: a quote's
    // own conversion would be generalized with `bad`, leaving the item a
    // variable that converts from both literals rather than a `Str`.
    const source =
        \\bad = |xs| xs.append(Str.concat("a", "b"))
        \\
        \\run = |_| {
        \\    var $xs = [1]
        \\    $xs = bad($xs)
        \\    $xs
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Type Mismatch");
    try std.testing.expect(try varListElement(&test_env, "run", 0) == .e_runtime_error);
    const reassign = try test_env.lambdaBodyStatement("run", 1);
    try std.testing.expect(reassign == .s_reassign);
    try std.testing.expect(test_env.module_env.store.getExpr(reassign.s_reassign.expr) == .e_call);
}

test "a copied literal conversion still fails at the use that copied it (issue 12727)" {
    // `wrap`'s `1` is generalized with `wrap`; the call's copy of its
    // conversion fails at the call, and `wrap`'s own body stays valid.
    const source =
        \\wrap = |xs| xs.append(1)
        \\
        \\run = |_| wrap([Bool.True])
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try std.testing.expect(try test_env.typeProblemCount() != 0);
    const store = &test_env.module_env.store;
    const run = store.getExpr(try test_env.defExpr("run"));
    try std.testing.expect(run == .e_lambda);
    try std.testing.expect(store.getExpr(run.e_lambda.body) == .e_runtime_error);
    const wrap = store.getExpr(try test_env.defExpr("wrap"));
    try std.testing.expect(wrap == .e_lambda);
    try std.testing.expect(store.getExpr(wrap.e_lambda.body) != .e_runtime_error);
}
