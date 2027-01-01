//! Converts Roc source code into an Abstract Syntax Tree (AST) through tokenization and parsing.
//!
//! This module provides the entry point for the parsing phase of compilation, transforming
//! raw source text into a structured AST representation that subsequent compiler phases can process.

const std = @import("std");
const base = @import("base");
const tracy = @import("tracy");

pub const tokenize = @import("tokenize.zig");

/// Single source of truth for the string/char escape alphabet.
pub const escape = @import("escape.zig");

const Allocator = std.mem.Allocator;
const CommonEnv = base.CommonEnv;
const Diagnostic = AST.Diagnostic;

/// **AST.Parser**
pub const Parser = @import("Parser.zig");

/// **AST.Node**
pub const Node = @import("Node.zig");

/// **AST.NodeStore**
pub const NodeStore = @import("NodeStore.zig");

/// Parser-owned declaration inventory.
pub const DeclIndex = @import("DeclIndex.zig");

/// Parser-owned numeric literal facts.
pub const NumericLiteral = @import("NumericLiteral.zig");

/// Represents the intermediate representation or Abstract Syntax Tree (AST) of a parsed Roc file.
pub const AST = @import("AST.zig");

/// A name for a REPL-synthesized definition that the session's source never mentions.
pub const ReplRootName = @import("ReplRootName.zig");

/// Internal parsing implementation.
fn runTokenDispatch(gpa: Allocator, env: *CommonEnv, parserCall: *const fn (*Parser) Allocator.Error!u32) Allocator.Error!*AST {
    const trace = tracy.trace(@src());
    defer trace.end();

    var messages: [128]tokenize.Diagnostic = undefined;
    const msg_slice = messages[0..];
    var tokenizer = try tokenize.Tokenizer.init(env, gpa, env.source, msg_slice);
    try tokenizer.tokenize(gpa);
    var result = tokenizer.finishAndDeinit();

    var parser = try Parser.init(result.tokens, gpa);
    defer parser.deinit();

    errdefer result.tokens.deinit(gpa);
    errdefer parser.store.deinit();
    errdefer parser.decl_index.deinit();
    errdefer parser.diagnostics.deinit(gpa);

    const idx = try parserCall(&parser);

    const tokenize_diagnostics_slice = try gpa.dupe(tokenize.Diagnostic, result.messages);
    var tokenize_diagnostics = std.ArrayList(tokenize.Diagnostic).fromOwnedSlice(tokenize_diagnostics_slice);
    errdefer tokenize_diagnostics.deinit(gpa);
    if (result.extra_messages_dropped != 0) {
        try tokenize_diagnostics.append(gpa, .{ .tag = .TooManyTokenizationErrors, .region = result.first_dropped_region });
    }

    // Heap-allocate AST for unified ownership model
    const ast = try gpa.create(AST);
    errdefer gpa.destroy(ast);
    ast.* = .{
        .gpa = gpa,
        .env = env,
        .tokens = result.tokens,
        .store = parser.store,
        .decl_index = parser.decl_index,
        .root_node_idx = idx,
        .tokenize_diagnostics = tokenize_diagnostics,
        .tokenize_had_errors = result.has_errors,
        .tokenize_has_non_carriage_return_errors = result.has_non_carriage_return_errors,
        .source_rejected = result.source_rejected,
        .parse_diagnostics = parser.diagnostics,
    };

    ast.redundant_returns = try ast.store.collectRedundantReturns(&ast.tokens);
    return ast;
}

/// Parses a single Roc file.
///
/// The caller must call `ast.deinit()` when done, which frees all internal
/// allocations AND the AST struct itself.
pub fn file(gpa: Allocator, env: *CommonEnv) Allocator.Error!*AST {
    return try runTokenDispatch(gpa, env, fileRootNode);
}

fn fileRootNode(parser: *Parser) Allocator.Error!u32 {
    try parser.runFile();
    return 0;
}

fn exprRootNode(parser: *Parser) Allocator.Error!u32 {
    const id = try parser.runExpr();
    return @backingInt(id);
}

/// Parses a Roc expression - for use in REPL and snapshots.
///
/// The caller must call `ast.deinit()` when done, which frees all internal
/// allocations AND the AST struct itself.
pub fn expr(gpa: Allocator, env: *CommonEnv) Allocator.Error!*AST {
    return try runTokenDispatch(gpa, env, exprRootNode);
}

fn headerRootNode(parser: *Parser) Allocator.Error!u32 {
    const id = try parser.runHeader();
    return @backingInt(id);
}

/// Parses a Roc header - for use in snapshots.
///
/// The caller must call `ast.deinit()` when done, which frees all internal
/// allocations AND the AST struct itself.
pub fn header(gpa: Allocator, env: *CommonEnv) Allocator.Error!*AST {
    return try runTokenDispatch(gpa, env, headerRootNode);
}

/// Whether the header of a file parsed by `file` has no syntax errors, so its
/// kind and dependencies can be read from `ast` even when the rest of the file
/// has syntax errors.
///
/// A file rejected by source policy (see `AST.source_rejected`) has no usable
/// header wherever the offending text is: nothing it declares, such as a
/// dependency to download, is acted on.
pub fn fileHeaderIsUsable(gpa: Allocator, ast: *const AST) Allocator.Error!bool {
    if (ast.source_rejected) return false;
    const file_header = ast.store.getHeader(ast.store.getFile().header);
    if (file_header == .malformed) return false;
    if (ast.headerHasTokenizeErrors(file_header)) return false;
    if (ast.parse_diagnostics.items.len == 0) return true;

    // A file's header is parsed before anything after it, so parsing the
    // header alone yields exactly the diagnostics the header contributed.
    var header_env = try CommonEnv.init(gpa, ast.env.source);
    defer header_env.deinit(gpa);
    const header_ast = try header(gpa, &header_env);
    defer header_ast.deinit();
    return header_ast.parse_diagnostics.items.len == 0;
}

fn statementRootNode(parser: *Parser) Allocator.Error!u32 {
    const idx = try parser.runStatement();
    return @backingInt(idx);
}

fn topLevelStatementRootNode(parser: *Parser) Allocator.Error!u32 {
    const idx = try parser.runTopLevelStatement();
    return @backingInt(idx);
}

/// Parses a single Roc statement - for use in REPL and snapshots.
///
/// The caller must call `ast.deinit()` when done, which frees all internal
/// allocations AND the AST struct itself.
pub fn statement(gpa: Allocator, env: *CommonEnv) Allocator.Error!*AST {
    return try runTokenDispatch(gpa, env, statementRootNode);
}

/// Parses a single top-level Roc statement - for use in the REPL, which
/// synthesizes a module and so accepts top-level-only statements like `import`.
///
/// The caller must call `ast.deinit()` when done, which frees all internal
/// allocations AND the AST struct itself.
pub fn statementTopLevel(gpa: Allocator, env: *CommonEnv) Allocator.Error!*AST {
    return try runTokenDispatch(gpa, env, topLevelStatementRootNode);
}

test "parser tests" {
    std.testing.refAllDecls(@import("AST.zig"));
    std.testing.refAllDecls(@import("Node.zig"));
    std.testing.refAllDecls(@import("NodeStore.zig"));
    std.testing.refAllDecls(@import("DeclIndex.zig"));
    std.testing.refAllDecls(@import("NumericLiteral.zig"));
    std.testing.refAllDecls(@import("Parser.zig"));
    std.testing.refAllDecls(@import("tokenize.zig"));
    std.testing.refAllDecls(@import("escape.zig"));
    std.testing.refAllDecls(@import("test/ast_node_store_test.zig"));
}

test {
    // Import test files to run their tests
    _ = @import("HTML.zig");
    _ = @import("test/ast_node_store_test.zig");
    _ = @import("test/fuzz_dict_test.zig");
}

test "package S-expression emits each dependency once" {
    const gpa = std.testing.allocator;
    const source = "package [Wrapper] { util: \"../util/main.roc\", pf: platform \"../platform/main.roc\" }";
    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);
    var ast = try file(gpa, &env);
    defer ast.deinit();
    try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    var output: std.Io.Writer.Allocating = .init(gpa);
    defer output.deinit();
    try ast.toSExprStr(gpa, &env, &output.writer);
    try std.testing.expectEqual(@as(usize, 1), std.mem.count(u8, output.written(), "../platform/main.roc"));
    try std.testing.expectEqual(@as(usize, 1), std.mem.count(u8, output.written(), "../util/main.roc"));
}

test "deeply nested parentheses parse stack-safely" {
    const gpa = std.testing.allocator;

    const open_parens = @as([512]u8, @splat('('));
    const close_parens = @as([512]u8, @splat(')'));
    const source = open_parens ++ "1" ++ close_parens;

    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);

    const ast = try expr(gpa, &env);
    defer ast.deinit();

    try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
    try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);
}

test "pipe question suffix precedence distinguishes empty call" {
    // Repro for https://github.com/roc-lang/roc/issues/10510
    const gpa = std.testing.allocator;
    const source = "(a |> f()?, a |> f?, a |> f(x)?)";

    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);

    const ast = try expr(gpa, &env);
    defer ast.deinit();

    try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
    try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    const root = ast.store.getExpr(@fromBackingInt(@intCast(ast.root_node_idx)));
    try std.testing.expectEqual(.tuple, std.meta.activeTag(root));
    const items = ast.store.exprSlice(root.tuple.items);
    try std.testing.expectEqual(@as(usize, 3), items.len);

    // `a |> f()?` is `(a |> f)?`: the question suffix owns the pipe.
    const called_target = ast.store.getExpr(items[0]);
    try std.testing.expectEqual(.suffix_single_question, std.meta.activeTag(called_target));
    const called_target_pipe = ast.store.getExpr(called_target.suffix_single_question.expr);
    try std.testing.expectEqual(.arrow_call, std.meta.activeTag(called_target_pipe));

    // `a |> f?` is `a |> (f?)`: the pipe owns the question-suffixed target.
    const suffixed_target = ast.store.getExpr(items[1]);
    try std.testing.expectEqual(.arrow_call, std.meta.activeTag(suffixed_target));
    const target = ast.store.getExpr(suffixed_target.arrow_call.right);
    try std.testing.expectEqual(.suffix_single_question, std.meta.activeTag(target));

    // Explicit target arguments are also inside the pipe result being unwrapped.
    const target_with_arg = ast.store.getExpr(items[2]);
    try std.testing.expectEqual(.suffix_single_question, std.meta.activeTag(target_with_arg));
    const target_with_arg_pipe = ast.store.getExpr(target_with_arg.suffix_single_question.expr);
    try std.testing.expectEqual(.arrow_call, std.meta.activeTag(target_with_arg_pipe));
}

test "whitespace-separated postfix after pipe applies to pipe result" {
    // Repro for https://github.com/roc-lang/roc/issues/10517
    const gpa = std.testing.allocator;
    const source = "(a |> f().inside(), a |> f() .spaced(), a |> f()\t.tabbed(), a |> f()\n.line_broken(), a |> f() .field, a |> f()\t.0, a |> f() .?optional)";

    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);

    const ast = try expr(gpa, &env);
    defer ast.deinit();

    try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
    try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    const root = ast.store.getExpr(@fromBackingInt(@intCast(ast.root_node_idx)));
    try std.testing.expectEqual(.tuple, std.meta.activeTag(root));
    const items = ast.store.exprSlice(root.tuple.items);
    try std.testing.expectEqual(@as(usize, 7), items.len);

    const adjacent = ast.store.getExpr(items[0]);
    try std.testing.expectEqual(.arrow_call, std.meta.activeTag(adjacent));
    try std.testing.expectEqual(.method_call, std.meta.activeTag(ast.store.getExpr(adjacent.arrow_call.right)));

    for (items[1..4]) |item| {
        const whitespace_separated = ast.store.getExpr(item);
        try std.testing.expectEqual(.method_call, std.meta.activeTag(whitespace_separated));
        try std.testing.expectEqual(.arrow_call, std.meta.activeTag(ast.store.getExpr(whitespace_separated.method_call.receiver)));
    }

    const field_access = ast.store.getExpr(items[4]);
    try std.testing.expectEqual(.field_access, std.meta.activeTag(field_access));
    try std.testing.expectEqual(.arrow_call, std.meta.activeTag(ast.store.getExpr(field_access.field_access.receiver)));

    const tuple_access = ast.store.getExpr(items[5]);
    try std.testing.expectEqual(.tuple_access, std.meta.activeTag(tuple_access));
    try std.testing.expectEqual(.arrow_call, std.meta.activeTag(ast.store.getExpr(tuple_access.tuple_access.expr)));

    const optional_field_access = ast.store.getExpr(items[6]);
    try std.testing.expectEqual(.field_access, std.meta.activeTag(optional_field_access));
    try std.testing.expectEqual(.arrow_call, std.meta.activeTag(ast.store.getExpr(optional_field_access.field_access.receiver)));
    try std.testing.expectEqual(
        AST.FieldAccessMode.optional,
        ast.store.fieldAccessSegmentSlice(optional_field_access.field_access.segments)[0].mode,
    );
}

test "uppercase qualified value lookup ignores trivia before dot" {
    const gpa = std.testing.allocator;
    const source =
        "(Blub.go(), Blub\n .go(), Blub\n .Inner\n .go(), " ++
        "Blub\n .go()\n .next(), (Blub).go())";

    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);

    const ast = try expr(gpa, &env);
    defer ast.deinit();

    try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
    try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    const root = ast.store.getExpr(@fromBackingInt(@intCast(ast.root_node_idx)));
    try std.testing.expectEqual(.tuple, std.meta.activeTag(root));
    const items = ast.store.exprSlice(root.tuple.items);
    try std.testing.expectEqual(@as(usize, 5), items.len);

    const qualifier_counts = [_]usize{ 1, 1, 2 };
    for (items[0..3], qualifier_counts) |item, expected_qualifier_count| {
        const call = ast.store.getExpr(item);
        try std.testing.expectEqual(.apply, std.meta.activeTag(call));

        const lookup = ast.store.getExpr(call.apply.@"fn");
        try std.testing.expectEqual(.ident, std.meta.activeTag(lookup));
        const qualifiers = ast.store.tokenSlice(lookup.ident.qualifiers);
        try std.testing.expectEqual(expected_qualifier_count, qualifiers.len);
        try std.testing.expectEqualStrings(
            "Blub",
            env.getIdent(ast.tokens.resolveIdentifier(@intCast(qualifiers[0])).?),
        );
        if (qualifiers.len == 2) {
            try std.testing.expectEqualStrings(
                "Inner",
                env.getIdent(ast.tokens.resolveIdentifier(@intCast(qualifiers[1])).?),
            );
        }
        try std.testing.expectEqualStrings(
            "go",
            env.getIdent(ast.tokens.resolveIdentifier(lookup.ident.token).?),
        );
    }

    const chained_call = ast.store.getExpr(items[3]);
    try std.testing.expectEqual(.method_call, std.meta.activeTag(chained_call));
    try std.testing.expectEqualStrings(
        "next",
        env.getIdent(ast.tokens.resolveIdentifier(chained_call.method_call.method_token).?),
    );
    const chained_receiver = ast.store.getExpr(chained_call.method_call.receiver);
    try std.testing.expectEqual(.apply, std.meta.activeTag(chained_receiver));
    try std.testing.expectEqual(
        .ident,
        std.meta.activeTag(ast.store.getExpr(chained_receiver.apply.@"fn")),
    );

    const grouped_tag_call = ast.store.getExpr(items[4]);
    try std.testing.expectEqual(.method_call, std.meta.activeTag(grouped_tag_call));
    try std.testing.expectEqualStrings(
        "go",
        env.getIdent(ast.tokens.resolveIdentifier(grouped_tag_call.method_call.method_token).?),
    );
}

test "pipe target may be a method call on a literal receiver" {
    const gpa = std.testing.allocator;

    const cases = [_]struct {
        source: []const u8,
        method_name: []const u8,
        receiver_tag: std.meta.Tag(AST.Expr),
    }{
        .{ .source = "[1, 2, 3] |> [1].concat()", .method_name = "concat", .receiver_tag = .list },
        .{ .source = "1 |> 1.plus()", .method_name = "plus", .receiver_tag = .int },
        .{ .source = "\"roc \" |> \"and roll\".with_prefix()", .method_name = "with_prefix", .receiver_tag = .string },
    };

    for (cases) |case| {
        var env = try CommonEnv.init(gpa, case.source);
        defer env.deinit(gpa);

        const ast = try expr(gpa, &env);
        defer ast.deinit();

        try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
        try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

        const root = ast.store.getExpr(@fromBackingInt(@intCast(ast.root_node_idx)));
        try std.testing.expectEqual(.arrow_call, std.meta.activeTag(root));
        try std.testing.expectEqual(AST.PipeTargetKind.method_call, root.arrow_call.target_kind);

        const method = ast.store.getExpr(root.arrow_call.right);
        try std.testing.expectEqual(.method_call, std.meta.activeTag(method));
        try std.testing.expectEqualStrings(
            case.method_name,
            env.getIdent(ast.tokens.resolveIdentifier(method.method_call.method_token).?),
        );
        try std.testing.expectEqual(case.receiver_tag, std.meta.activeTag(ast.store.getExpr(method.method_call.receiver)));
    }
}

test "grouping a complete pipe target method call preserves result-call semantics" {
    const gpa = std.testing.allocator;
    const source = "(a |> make().method(), a |> (make().method()))";

    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);

    const ast = try expr(gpa, &env);
    defer ast.deinit();

    try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
    try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    const tuple = ast.store.getExpr(@fromBackingInt(@intCast(ast.root_node_idx))).tuple;
    const items = ast.store.exprSlice(tuple.items);
    try std.testing.expectEqual(AST.PipeTargetKind.method_call, ast.store.getExpr(items[0]).arrow_call.target_kind);
    try std.testing.expectEqual(AST.PipeTargetKind.ordinary, ast.store.getExpr(items[1]).arrow_call.target_kind);
}

test "lowercase pipe receiver method is not parsed as a qualified value" {
    const gpa = std.testing.allocator;
    const source = "(value |> receiver.method(), value |> pkg.Mod.fn())";

    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);

    const ast = try expr(gpa, &env);
    defer ast.deinit();

    try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
    try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    const tuple = ast.store.getExpr(@fromBackingInt(@intCast(ast.root_node_idx))).tuple;
    const items = ast.store.exprSlice(tuple.items);

    const method_pipe = ast.store.getExpr(items[0]).arrow_call;
    try std.testing.expectEqual(AST.PipeTargetKind.method_call, method_pipe.target_kind);
    try std.testing.expectEqual(.method_call, std.meta.activeTag(ast.store.getExpr(method_pipe.right)));

    const qualified_pipe = ast.store.getExpr(items[1]).arrow_call;
    try std.testing.expectEqual(AST.PipeTargetKind.ordinary, qualified_pipe.target_kind);
    try std.testing.expectEqual(.apply, std.meta.activeTag(ast.store.getExpr(qualified_pipe.right)));
}

test "grouped pipe target ending in a field access starts a new suffix path" {
    const gpa = std.testing.allocator;

    const cases = [_]struct {
        source: []const u8,
        outer_mode: AST.FieldAccessMode,
    }{
        .{ .source = "a |> (b.c).d", .outer_mode = .required },
        .{ .source = "a |> (b.c).?d", .outer_mode = .optional },
    };

    for (cases) |case| {
        var env = try CommonEnv.init(gpa, case.source);
        defer env.deinit(gpa);

        const ast = try expr(gpa, &env);
        defer ast.deinit();

        try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
        try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

        const root = ast.store.getExpr(@fromBackingInt(@intCast(ast.root_node_idx)));
        try std.testing.expectEqual(.arrow_call, std.meta.activeTag(root));

        const outer = ast.store.getExpr(root.arrow_call.right).field_access;
        const outer_segments = ast.store.fieldAccessSegmentSlice(outer.segments);
        try std.testing.expectEqual(@as(usize, 1), outer_segments.len);
        try std.testing.expectEqual(case.outer_mode, outer_segments[0].mode);

        const inner = ast.store.getExpr(outer.receiver).field_access;
        const inner_segments = ast.store.fieldAccessSegmentSlice(inner.segments);
        try std.testing.expectEqual(@as(usize, 1), inner_segments.len);
        const inner_ident = ast.tokens.resolveIdentifier(inner_segments[0].field_token).?;
        try std.testing.expectEqualStrings("c", env.getIdent(inner_ident));
    }
}

test "optional record type fields preserve their source marker" {
    const gpa = std.testing.allocator;
    const source = "value : { x : U32, y ? : U32, z?: U32 }";

    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);

    const ast = try statement(gpa, &env);
    defer ast.deinit();

    try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
    try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    const stmt_idx: AST.Statement.Idx = @fromBackingInt(@intCast(ast.root_node_idx));
    const stmt = ast.store.getStatement(stmt_idx);
    try std.testing.expectEqual(.type_anno, std.meta.activeTag(stmt));

    const anno = ast.store.getTypeAnno(stmt.type_anno.anno);
    try std.testing.expectEqual(.record, std.meta.activeTag(anno));
    const fields = ast.store.annoRecordFieldSlice(anno.record.fields);
    try std.testing.expectEqual(@as(usize, 3), fields.len);

    const x = try ast.store.getAnnoRecordField(fields[0]);
    const y = try ast.store.getAnnoRecordField(fields[1]);
    const z = try ast.store.getAnnoRecordField(fields[2]);
    try std.testing.expectEqualStrings("x", ast.resolve(x.name));
    try std.testing.expectEqualStrings("y", ast.resolve(y.name));
    try std.testing.expectEqualStrings("z", ast.resolve(z.name));
    try std.testing.expectEqual(@as(?AST.Token.Idx, null), x.optional_mark);
    try std.testing.expectEqual(AST.Token.Tag.OpQuestion, ast.tokens.tokenTag(y.optional_mark.?));
    try std.testing.expectEqual(AST.Token.Tag.NoSpaceOpQuestion, ast.tokens.tokenTag(z.optional_mark.?));
}

test "unnamed record type fields cannot be optional" {
    const gpa = std.testing.allocator;

    for ([_][]const u8{
        "value : { _ ?: U32 }",
        "value : { _padding ?: U32 }",
    }) |source| {
        var env = try CommonEnv.init(gpa, source);
        defer env.deinit(gpa);

        const ast = try statement(gpa, &env);
        defer ast.deinit();

        try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
        try std.testing.expectEqual(@as(usize, 1), ast.parse_diagnostics.items.len);
        try std.testing.expectEqual(
            AST.Diagnostic.Tag.optional_unnamed_record_field,
            ast.parse_diagnostics.items[0].tag,
        );
    }
}

test "optional field access parses as a one-segment field path" {
    const gpa = std.testing.allocator;
    const source = "record.?field";

    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);

    const ast = try expr(gpa, &env);
    defer ast.deinit();

    try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
    try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    const expr_idx: AST.Expr.Idx = @fromBackingInt(@intCast(ast.root_node_idx));
    const access = ast.store.getExpr(expr_idx).field_access;
    const segments = ast.store.fieldAccessSegmentSlice(access.segments);
    try std.testing.expectEqual(@as(usize, 1), segments.len);
    try std.testing.expectEqual(AST.FieldAccessMode.optional, segments[0].mode);
    try std.testing.expectEqual(
        AST.Token.Tag.NoSpaceDotQuestionLowerIdent,
        ast.tokens.tokenTag(segments[0].field_token),
    );
    const field_ident = ast.tokens.resolveIdentifier(segments[0].field_token).?;
    try std.testing.expectEqualStrings("field", env.getIdent(field_ident));

    const receiver = ast.store.getExpr(access.receiver);
    try std.testing.expectEqual(.ident, std.meta.activeTag(receiver));
    try std.testing.expectEqualStrings("record", ast.resolve(receiver.ident.token));
}

test "optional field access binds before try propagation and defaulting" {
    const gpa = std.testing.allocator;

    {
        var env = try CommonEnv.init(gpa, "record.?outer.?inner?");
        defer env.deinit(gpa);

        const ast = try expr(gpa, &env);
        defer ast.deinit();

        try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);
        const root_idx: AST.Expr.Idx = @fromBackingInt(@intCast(ast.root_node_idx));
        const root = ast.store.getExpr(root_idx);
        try std.testing.expectEqual(.suffix_single_question, std.meta.activeTag(root));

        const path = ast.store.getExpr(root.suffix_single_question.expr).field_access;
        const segments = ast.store.fieldAccessSegmentSlice(path.segments);
        try std.testing.expectEqual(@as(usize, 2), segments.len);
        try std.testing.expectEqual(AST.FieldAccessMode.optional, segments[0].mode);
        try std.testing.expectEqual(AST.FieldAccessMode.optional, segments[1].mode);
    }

    {
        var env = try CommonEnv.init(gpa, "record.?field ?? fallback");
        defer env.deinit(gpa);

        const ast = try expr(gpa, &env);
        defer ast.deinit();

        try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);
        const root_idx: AST.Expr.Idx = @fromBackingInt(@intCast(ast.root_node_idx));
        const root = ast.store.getExpr(root_idx);
        try std.testing.expectEqual(.bin_op, std.meta.activeTag(root));
        try std.testing.expectEqual(AST.Token.Tag.OpDoubleQuestion, ast.tokens.tokenTag(root.bin_op.operator));
        const path = ast.store.getExpr(root.bin_op.left).field_access;
        try std.testing.expectEqual(AST.FieldAccessMode.optional, ast.store.fieldAccessSegmentSlice(path.segments)[0].mode);
    }
}

test "mixed required and optional field path is one source-ordered AST node" {
    const gpa = std.testing.allocator;
    var env = try CommonEnv.init(gpa, "a.b.?c.d.?e.f");
    defer env.deinit(gpa);

    const ast = try expr(gpa, &env);
    defer ast.deinit();

    try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
    try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    const root: AST.Expr.Idx = @fromBackingInt(@intCast(ast.root_node_idx));
    const path = ast.store.getExpr(root).field_access;
    const segments = ast.store.fieldAccessSegmentSlice(path.segments);
    try std.testing.expectEqual(@as(usize, 5), segments.len);
    const expected_modes = [_]AST.FieldAccessMode{ .required, .optional, .required, .optional, .required };
    const expected_names = [_][]const u8{ "b", "c", "d", "e", "f" };
    for (segments, expected_modes, expected_names) |segment, expected_mode, expected_name| {
        try std.testing.expectEqual(expected_mode, segment.mode);
        const field_ident = ast.tokens.resolveIdentifier(segment.field_token).?;
        try std.testing.expectEqualStrings(expected_name, env.getIdent(field_ident));
    }
    try std.testing.expectEqualStrings("a", ast.resolve(ast.store.getExpr(path.receiver).ident.token));
    // Reserved root, receiver, and the one path node. No synthetic field-name
    // identifier expressions are allocated.
    try std.testing.expectEqual(@as(usize, 3), ast.store.nodeCount());

    var tree = base.SExprTree.init(gpa);
    defer tree.deinit();
    try ast.store.getExpr(root).pushToSExprTree(gpa, &env, ast, &tree);

    var output: std.Io.Writer.Allocating = .init(gpa);
    defer output.deinit();
    try tree.toStringPretty(&output.writer, .skip_linecol);
    try std.testing.expect(std.mem.find(u8, output.written(), "(mode \"required\")") != null);
    try std.testing.expect(std.mem.find(u8, output.written(), "(mode \"optional\")") != null);
}

test "parentheses and non-field suffixes form field path boundaries" {
    const gpa = std.testing.allocator;

    {
        var env = try CommonEnv.init(gpa, "(a.?b).c");
        defer env.deinit(gpa);

        const ast = try expr(gpa, &env);
        defer ast.deinit();

        try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);
        const root: AST.Expr.Idx = @fromBackingInt(@intCast(ast.root_node_idx));
        const c = ast.store.getExpr(root).field_access;
        const c_segments = ast.store.fieldAccessSegmentSlice(c.segments);
        try std.testing.expectEqual(@as(usize, 1), c_segments.len);
        try std.testing.expectEqual(AST.FieldAccessMode.required, c_segments[0].mode);

        const grouped = ast.store.getExpr(c.receiver).tuple;
        try std.testing.expectEqual(@as(u32, 1), grouped.items.span.len);
        const grouped_expr = ast.store.exprSlice(grouped.items)[0];
        const grouped_path = ast.store.getExpr(grouped_expr).field_access;
        try std.testing.expectEqual(AST.FieldAccessMode.optional, ast.store.fieldAccessSegmentSlice(grouped_path.segments)[0].mode);
    }

    {
        var env = try CommonEnv.init(gpa, "a.?b.0.c");
        defer env.deinit(gpa);

        const ast = try expr(gpa, &env);
        defer ast.deinit();

        try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);
        const root: AST.Expr.Idx = @fromBackingInt(@intCast(ast.root_node_idx));
        const c = ast.store.getExpr(root).field_access;
        const c_segments = ast.store.fieldAccessSegmentSlice(c.segments);
        try std.testing.expectEqual(@as(usize, 1), c_segments.len);
        try std.testing.expectEqual(AST.FieldAccessMode.required, c_segments[0].mode);
        const tuple_access = ast.store.getExpr(c.receiver).tuple_access;
        const inner_path = ast.store.getExpr(tuple_access.expr).field_access;
        try std.testing.expectEqual(AST.FieldAccessMode.optional, ast.store.fieldAccessSegmentSlice(inner_path.segments)[0].mode);
    }
}

test "malformed optional field access reports the accessor diagnostic" {
    const gpa = std.testing.allocator;

    for ([_][]const u8{
        "record.?",
        "record.? field",
        "record.?Field",
    }) |source| {
        var env = try CommonEnv.init(gpa, source);
        defer env.deinit(gpa);

        const ast = try expr(gpa, &env);
        defer ast.deinit();

        try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
        try std.testing.expectEqual(@as(usize, 1), ast.parse_diagnostics.items.len);
        try std.testing.expectEqual(
            AST.Diagnostic.Tag.expr_dot_suffix_not_allowed,
            ast.parse_diagnostics.items[0].tag,
        );
    }
}

test "optional function fields must be propagated before application" {
    const gpa = std.testing.allocator;

    {
        var env = try CommonEnv.init(gpa, "record.?callback(arg)");
        defer env.deinit(gpa);

        const ast = try expr(gpa, &env);
        defer ast.deinit();

        try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
        try std.testing.expectEqual(@as(usize, 1), ast.parse_diagnostics.items.len);
        try std.testing.expectEqual(
            AST.Diagnostic.Tag.optional_field_access_cannot_be_called_directly,
            ast.parse_diagnostics.items[0].tag,
        );
    }

    {
        var env = try CommonEnv.init(gpa, "record.?callback?(arg)");
        defer env.deinit(gpa);

        const ast = try expr(gpa, &env);
        defer ast.deinit();

        try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
        try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

        const root_idx: AST.Expr.Idx = @fromBackingInt(@intCast(ast.root_node_idx));
        const root = ast.store.getExpr(root_idx);
        try std.testing.expectEqual(.apply, std.meta.activeTag(root));
        const propagated = ast.store.getExpr(root.apply.@"fn");
        try std.testing.expectEqual(.suffix_single_question, std.meta.activeTag(propagated));
        const path = ast.store.getExpr(propagated.suffix_single_question.expr).field_access;
        try std.testing.expectEqual(AST.FieldAccessMode.optional, ast.store.fieldAccessSegmentSlice(path.segments)[0].mode);
    }

    {
        var env = try CommonEnv.init(gpa, "record.?container.callback(arg).field");
        defer env.deinit(gpa);

        const ast = try expr(gpa, &env);
        defer ast.deinit();

        try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
        try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

        const field = ast.store.getExpr(@fromBackingInt(@intCast(ast.root_node_idx))).field_access;
        try std.testing.expectEqual(AST.FieldAccessMode.required, ast.store.fieldAccessSegmentSlice(field.segments)[0].mode);
        const method = ast.store.getExpr(field.receiver).method_call;
        const receiver_path = ast.store.getExpr(method.receiver).field_access;
        try std.testing.expectEqual(AST.FieldAccessMode.optional, ast.store.fieldAccessSegmentSlice(receiver_path.segments)[0].mode);
    }

    {
        var env = try CommonEnv.init(gpa, "record.?callback?(arg).field");
        defer env.deinit(gpa);

        const ast = try expr(gpa, &env);
        defer ast.deinit();

        try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
        try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

        const field = ast.store.getExpr(@fromBackingInt(@intCast(ast.root_node_idx))).field_access;
        try std.testing.expectEqual(AST.FieldAccessMode.required, ast.store.fieldAccessSegmentSlice(field.segments)[0].mode);
        const apply = ast.store.getExpr(field.receiver).apply;
        const propagated = ast.store.getExpr(apply.@"fn");
        try std.testing.expectEqual(.suffix_single_question, std.meta.activeTag(propagated));
        const path = ast.store.getExpr(propagated.suffix_single_question.expr).field_access;
        try std.testing.expectEqual(AST.FieldAccessMode.optional, ast.store.fieldAccessSegmentSlice(path.segments)[0].mode);
    }
}

test "deep optional field access chains parse stack-safely" {
    const gpa = std.testing.allocator;
    const depth = 4096;

    var source = std.ArrayList(u8).empty;
    defer source.deinit(gpa);
    try source.appendSlice(gpa, "record");
    for (0..depth) |_| try source.appendSlice(gpa, ".?field");

    var env = try CommonEnv.init(gpa, source.items);
    defer env.deinit(gpa);

    const ast = try expr(gpa, &env);
    defer ast.deinit();

    try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
    try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    const path = ast.store.getExpr(@fromBackingInt(@intCast(ast.root_node_idx))).field_access;
    const segments = ast.store.fieldAccessSegmentSlice(path.segments);
    try std.testing.expectEqual(@as(usize, depth), segments.len);
    for (segments) |segment| {
        try std.testing.expectEqual(AST.FieldAccessMode.optional, segment.mode);
        const field_ident = ast.tokens.resolveIdentifier(segment.field_token).?;
        try std.testing.expectEqualStrings("field", env.getIdent(field_ident));
    }
    try std.testing.expectEqual(.ident, std.meta.activeTag(ast.store.getExpr(path.receiver)));
    try std.testing.expectEqual(@as(usize, 3), ast.store.nodeCount());
}

test "deep mixed field access chains stay flat and source-ordered" {
    const gpa = std.testing.allocator;
    const depth = 4096;

    var source = std.ArrayList(u8).empty;
    defer source.deinit(gpa);
    try source.ensureTotalCapacity(gpa, "record".len + depth * ".?field".len);
    try source.appendSlice(gpa, "record");
    for (0..depth) |i| {
        try source.appendSlice(gpa, if (i % 2 == 0) ".?field" else ".field");
    }

    var env = try CommonEnv.init(gpa, source.items);
    defer env.deinit(gpa);

    const ast = try expr(gpa, &env);
    defer ast.deinit();

    try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
    try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    const path = ast.store.getExpr(@fromBackingInt(@intCast(ast.root_node_idx))).field_access;
    const segments = ast.store.fieldAccessSegmentSlice(path.segments);
    try std.testing.expectEqual(@as(usize, depth), segments.len);
    for (segments, 0..) |segment, i| {
        const expected: AST.FieldAccessMode = if (i % 2 == 0) .optional else .required;
        try std.testing.expectEqual(expected, segment.mode);
    }
    try std.testing.expectEqual(.ident, std.meta.activeTag(ast.store.getExpr(path.receiver)));
    try std.testing.expectEqual(@as(usize, 3), ast.store.nodeCount());
}
test "dollar-prefixed package and dot names are rejected with a single diagnostic" {
    const gpa = std.testing.allocator;

    const Case = struct {
        source: []const u8,
        parse: *const fn (Allocator, *CommonEnv) Allocator.Error!*AST,
        tag: AST.Diagnostic.Tag = .package_name_cannot_be_var,
    };

    for ([_]Case{
        .{ .source = "app [main!] { $pf: platform \"./platform/main.roc\" }", .parse = header },
        .{ .source = "package [Foo] { $dep: \"../dep/main.roc\" }", .parse = header },
        .{ .source = "package [Foo] { _$dep: \"../dep/main.roc\" }", .parse = header },
        .{ .source = "platform \"pf\" requires {} exposes [] packages { $dep: \"../dep/main.roc\" } provides {} targets: {}", .parse = header },
        .{ .source = "record.$method()", .parse = expr, .tag = .dot_name_cannot_be_var },
        .{ .source = "record._$method(1)", .parse = expr, .tag = .dot_name_cannot_be_var },
        .{ .source = "Foo.$value", .parse = expr, .tag = .dot_name_cannot_be_var },
        .{ .source = "f : a -> a where [a.$method : a -> a]", .parse = statement, .tag = .dot_name_cannot_be_var },
    }) |case| {
        var env = try CommonEnv.init(gpa, case.source);
        defer env.deinit(gpa);

        const ast = try case.parse(gpa, &env);
        defer ast.deinit();

        try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
        try std.testing.expectEqual(@as(usize, 1), ast.parse_diagnostics.items.len);
        try std.testing.expectEqual(case.tag, ast.parse_diagnostics.items[0].tag);
    }
}

test "dollar-prefixed record field names parse without diagnostics" {
    const gpa = std.testing.allocator;

    const Case = struct {
        source: []const u8,
        parse: *const fn (Allocator, *CommonEnv) Allocator.Error!*AST,
    };

    for ([_]Case{
        .{ .source = "{ $field : \"value\" }", .parse = expr },
        .{ .source = "{ _$field : \"value\" }", .parse = expr },
        .{ .source = "{ $field, other }", .parse = expr },
        .{ .source = "{ ..base, $field: 1 }", .parse = expr },
        .{ .source = "{ ..base, $field: _ }", .parse = expr },
        .{ .source = "value : { $field : Str }", .parse = statement },
        .{ .source = "value : { _$field : Str }", .parse = statement },
        .{ .source = "value : { $field ?: Str }", .parse = statement },
        .{ .source = "match value { { $field } => \"matched\" }", .parse = expr },
        .{ .source = "match value { { _$field: x } => x }", .parse = expr },
        .{ .source = "{ var $foo, var $bar } = { $foo: 1, $bar: 2 }", .parse = statement },
        .{ .source = "|{ var $foo, bar: var $bar }| $foo", .parse = expr },
        .{ .source = "record.$field", .parse = expr },
        .{ .source = "record._$field", .parse = expr },
        .{ .source = "record.?$field", .parse = expr },
    }) |case| {
        var env = try CommonEnv.init(gpa, case.source);
        defer env.deinit(gpa);

        const ast = try case.parse(gpa, &env);
        defer ast.deinit();

        try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
        try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);
    }
}

test "var record pattern field shorthand shares its label token with its binder" {
    const gpa = std.testing.allocator;
    const source = "|{ var $foo, $bar: var $baz }| $foo";

    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);

    const ast = try expr(gpa, &env);
    defer ast.deinit();

    try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);
    const lambda = ast.store.getExpr(@fromBackingInt(@intCast(ast.root_node_idx))).lambda;
    const params = ast.store.patternSlice(lambda.args);
    try std.testing.expectEqual(@as(usize, 1), params.len);
    const fields = ast.store.patternRecordFieldSlice(ast.store.getPattern(params[0]).record.fields);
    try std.testing.expectEqual(@as(usize, 2), fields.len);

    const shorthand = ast.store.getPatternRecordField(fields[0]);
    try std.testing.expectEqualStrings("$foo", ast.resolve(shorthand.name.?));
    const shorthand_binder = ast.store.getPattern(shorthand.value.?).var_ident;
    try std.testing.expectEqual(shorthand.name.?, shorthand_binder.ident_tok);

    const explicit = ast.store.getPatternRecordField(fields[1]);
    try std.testing.expectEqualStrings("$bar", ast.resolve(explicit.name.?));
    const explicit_binder = ast.store.getPattern(explicit.value.?).var_ident;
    try std.testing.expectEqualStrings("$baz", ast.resolve(explicit_binder.ident_tok));
}

test "var record pattern field shorthand followed by a pattern is a single diagnostic" {
    const gpa = std.testing.allocator;
    const source = "|{ var $foo: x }| x";

    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);

    const ast = try expr(gpa, &env);
    defer ast.deinit();

    try std.testing.expectEqual(@as(usize, 1), ast.parse_diagnostics.items.len);
    try std.testing.expectEqual(AST.Diagnostic.Tag.pattern_var_field_shorthand_has_value, ast.parse_diagnostics.items[0].tag);
}

test "abandoned inner record leaves no phantom fields on the outer record" {
    // Regression: the bad-field-name recovery branch of record parsing used
    // to abandon the inner record WITHOUT clearing its scratch record
    // fields, so the OUTER record's recordFieldSpanFrom swept them up and
    // canonicalization saw a phantom `b: 1` field not present as an outer
    // field in the source.
    const gpa = std.testing.allocator;
    const source = "{ a: { b: 1, 2 }, c: 3 }";

    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);

    const ast = try expr(gpa, &env);
    defer ast.deinit();

    try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
    try std.testing.expectEqual(@as(usize, 1), ast.parse_diagnostics.items.len);
    try std.testing.expectEqual(
        AST.Diagnostic.Tag.expected_expr_record_field_name,
        ast.parse_diagnostics.items[0].tag,
    );

    const root = ast.store.getExpr(@fromBackingInt(@intCast(ast.root_node_idx)));
    try std.testing.expectEqual(.record, std.meta.activeTag(root));
    const fields = ast.store.recordFieldSlice(root.record.fields);
    try std.testing.expectEqual(@as(usize, 2), fields.len);

    const a = ast.store.getRecordField(fields[0]);
    try std.testing.expectEqualStrings("a", ast.resolve(a.name));
    // The abandoned inner record degrades to a malformed value for `a`.
    try std.testing.expectEqual(.supplied, std.meta.activeTag(a.value));
    try std.testing.expectEqual(
        .malformed,
        std.meta.activeTag(ast.store.getExpr(a.value.supplied)),
    );

    const c = ast.store.getRecordField(fields[1]);
    try std.testing.expectEqualStrings("c", ast.resolve(c.name));
    try std.testing.expectEqual(.supplied, std.meta.activeTag(c.value));
}

fn vmExprAllocationFailureImpl(allocator: Allocator, tokens: tokenize.TokenizedBuffer) Allocator.Error!void {
    var parser = try Parser.init(tokens, allocator);
    defer parser.store.deinit();
    defer parser.decl_index.deinit();
    defer parser.diagnostics.deinit(allocator);
    defer parser.deinit();

    _ = try parser.runExpr();
}

test "parse error triggers errdefer cleanup" {
    const gpa = std.testing.allocator;
    const source = "((1";

    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);

    const messages = try gpa.alloc(tokenize.Diagnostic, 128);
    defer gpa.free(messages);

    var tokenizer = try tokenize.Tokenizer.init(&env, gpa, env.source, messages);
    var tokenizer_finished = false;
    defer if (!tokenizer_finished) tokenizer.deinit(gpa);

    try tokenizer.tokenize(gpa);

    var output = tokenizer.finishAndDeinit();
    tokenizer_finished = true;
    defer output.tokens.deinit(gpa);

    try std.testing.checkAllAllocationFailures(gpa, vmExprAllocationFailureImpl, .{output.tokens});
}

fn vmInitAllocationFailureImpl(allocator: Allocator, tokens: tokenize.TokenizedBuffer) Allocator.Error!void {
    var parser = try Parser.init(tokens, allocator);
    defer parser.store.deinit();
    defer parser.decl_index.deinit();
    defer parser.diagnostics.deinit(allocator);
    defer parser.deinit();
}

test "Parser.init cleans up partial allocations on OOM" {
    const gpa = std.testing.allocator;
    const source = "Test := []";

    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);

    const messages = try gpa.alloc(tokenize.Diagnostic, 128);
    defer gpa.free(messages);

    var tokenizer = try tokenize.Tokenizer.init(&env, gpa, env.source, messages);
    var tokenizer_finished = false;
    defer if (!tokenizer_finished) tokenizer.deinit(gpa);

    try tokenizer.tokenize(gpa);

    var output = tokenizer.finishAndDeinit();
    tokenizer_finished = true;
    defer output.tokens.deinit(gpa);

    try std.testing.checkAllAllocationFailures(gpa, vmInitAllocationFailureImpl, .{output.tokens});
}

test "parse diagnostic report handles malformed dollar-prefixed identifier" {
    const gpa = std.testing.allocator;
    const source =
        \\{
        \\    test_fn = |l| {
        \\        var $total = 0
        \\        for e in l {
        \\            var $_temp = [e]
        \\            $total = $total + e
        \\        }
        \\        $total
        \\    }
        \\    test_fn([1, 2])
        \\}
    ;

    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);

    const ast = try expr(gpa, &env);
    defer ast.deinit();

    try std.testing.expect(ast.parse_diagnostics.items.len > 0);

    for (ast.parse_diagnostics.items) |diag| {
        var report = try ast.parseDiagnosticToReport(&env, diag, gpa, "test");
        defer report.deinit();
    }
}

test "dollar-prefixed type annotation does not imply mutability" {
    const gpa = std.testing.allocator;
    const source =
        \\$count : U64
    ;

    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);

    const ast = try file(gpa, &env);
    defer ast.deinit();

    try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
    try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);
}

test "regression B212: parameterized type arguments accept bare function types" {
    const gpa = std.testing.allocator;
    const source =
        \\BoxedFn : Box(Str -> Str)
        \\BoxedParenFn : Box((Str -> Str))
        \\ResultFn : Result(Str -> Str, Str -> Str)
        \\
        \\main : {}
        \\main = {}
    ;

    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);

    const ast = try file(gpa, &env);
    defer ast.deinit();

    try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
    try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);
}

test "parser records top-level type declaration dependencies" {
    const gpa = std.testing.allocator;
    const source =
        \\A : (B, Mod.C) -> D
        \\B : {}
        \\D : {}
    ;

    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);

    const ast = try file(gpa, &env);
    defer ast.deinit();

    try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
    try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    const parsed_file = ast.store.getFile();
    const decls = ast.decl_index.scopeDecls(parsed_file.scope);
    for (decls) |decl_idx| {
        const decl = ast.decl_index.decls.items[@backingInt(decl_idx)];
        if (decl.kind != .type_alias) continue;
        const name_ident = decl.nameIdent() orelse continue;
        if (!std.mem.eql(u8, env.getIdent(name_ident), "A")) continue;

        const deps = ast.decl_index.typeDependencies(decl.type_dependencies);
        try std.testing.expectEqual(@as(usize, 3), deps.len);

        const first = ast.decl_index.typeDependencySegments(deps[0]);
        try std.testing.expectEqual(@as(usize, 1), first.len);
        try std.testing.expectEqualStrings("B", env.getIdent(first[0]));

        const second = ast.decl_index.typeDependencySegments(deps[1]);
        try std.testing.expectEqual(@as(usize, 2), second.len);
        try std.testing.expectEqualStrings("Mod", env.getIdent(second[0]));
        try std.testing.expectEqualStrings("C", env.getIdent(second[1]));

        const third = ast.decl_index.typeDependencySegments(deps[2]);
        try std.testing.expectEqual(@as(usize, 1), third.len);
        try std.testing.expectEqualStrings("D", env.getIdent(third[0]));
        return;
    }

    return error.ExpectedTypeDecl;
}

test "parser records nested associated owner paths" {
    const gpa = std.testing.allocator;
    const source =
        \\Parent := [P].{
        \\    Nested := [N].{
        \\        val = 1
        \\    }
        \\}
    ;

    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);

    const ast = try file(gpa, &env);
    defer ast.deinit();

    try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
    try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    var found_value = false;
    for (ast.decl_index.decls.items) |decl| {
        if (decl.kind != .value) continue;
        const name_ident = decl.nameIdent() orelse continue;
        if (!std.mem.eql(u8, env.getIdent(name_ident), "val")) continue;

        const owner_path = decl.owner_type_path.get() orelse return error.MissingOwnerPath;
        const owner = ast.decl_index.type_paths.items[@backingInt(owner_path)];
        try std.testing.expectEqualStrings("Nested", env.getIdent(owner.name));
        const parent_path = owner.parent.get() orelse return error.MissingParentPath;
        const parent = ast.decl_index.type_paths.items[@backingInt(parent_path)];
        try std.testing.expectEqualStrings("Parent", env.getIdent(parent.name));

        const assoc_decls = ast.decl_index.assocValueDecls(owner_path, name_ident);
        try std.testing.expectEqual(@as(usize, 1), assoc_decls.count());
        found_value = true;
    }

    try std.testing.expect(found_value);
}

test "parser keeps block-local type paths lexically distinct" {
    const gpa = std.testing.allocator;
    const source =
        \\first = {
        \\    T := [First].{
        \\        Inner := [FirstInner]
        \\    }
        \\    1
        \\}
        \\
        \\second = {
        \\    T := [Second].{
        \\        Inner := [SecondInner]
        \\    }
        \\    2
        \\}
    ;

    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);

    const ast = try file(gpa, &env);
    defer ast.deinit();

    try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
    try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    var first_t_path: ?DeclIndex.TypePathIdx = null;
    var second_t_path: ?DeclIndex.TypePathIdx = null;
    var first_inner_path: ?DeclIndex.TypePathIdx = null;
    var second_inner_path: ?DeclIndex.TypePathIdx = null;

    for (ast.decl_index.decls.items) |decl| {
        const name_ident = decl.nameIdent() orelse continue;
        const name = env.getIdent(name_ident);
        if (std.mem.eql(u8, name, "T")) {
            if (first_t_path == null) {
                first_t_path = decl.type_path.get() orelse return error.MissingFirstTPath;
            } else if (second_t_path == null) {
                second_t_path = decl.type_path.get() orelse return error.MissingSecondTPath;
            }
        } else if (std.mem.eql(u8, name, "Inner")) {
            if (first_inner_path == null) {
                first_inner_path = decl.type_path.get() orelse return error.MissingFirstInnerPath;
            } else if (second_inner_path == null) {
                second_inner_path = decl.type_path.get() orelse return error.MissingSecondInnerPath;
            }
        }
    }

    try std.testing.expect(first_t_path != null);
    try std.testing.expect(second_t_path != null);
    try std.testing.expect(first_inner_path != null);
    try std.testing.expect(second_inner_path != null);

    try std.testing.expect(@backingInt(first_t_path.?) != @backingInt(second_t_path.?));
    try std.testing.expect(@backingInt(first_inner_path.?) != @backingInt(second_inner_path.?));
}

test "parser does not create a type path for malformed associated type headers" {
    const gpa = std.testing.allocator;
    const source =
        \\Outer := [Outer].{
        \\    Broken(a := [Broken]
        \\    ok = 1
        \\}
    ;

    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);

    const ast = try file(gpa, &env);
    defer ast.deinit();

    try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
    try std.testing.expect(ast.parse_diagnostics.items.len > 0);

    const outer_ident = env.findIdent("Outer") orelse return error.MissingOuterIdent;
    const broken_ident = env.findIdent("Broken") orelse return error.MissingBrokenIdent;
    try std.testing.expectEqual(null, ast.decl_index.findTypePathBySegments(&.{ outer_ident, broken_ident }));

    for (ast.decl_index.decls.items) |decl| {
        const name_ident = decl.nameIdent() orelse continue;
        if (!std.mem.eql(u8, env.getIdent(name_ident), "Broken")) continue;

        if (decl.kind == .type_alias or decl.kind == .nominal or decl.kind == .@"opaque") {
            return error.MalformedHeaderRecordedTypeDecl;
        }
    }
}

test "issue 11109: list rest aliases accept ordinary and named-underscore identifiers" {
    const gpa = std.testing.allocator;
    const sources = [_][]const u8{
        \\b = |lst| {
        \\    match lst {
        \\        [h, .. as tail] if h < 4 => "a"
        \\        _ => ""
        \\    }
        \\}
        \\
        \\expect [3] |> b |> Str.is_eq("a")
        \\expect [] |> b |> Str.is_eq("")
        ,
        \\b = |lst| {
        \\    match lst {
        \\        [h, .. as _tail] if h < 4 => "a"
        \\        _ => ""
        \\    }
        \\}
        \\
        \\expect [3] |> b |> Str.is_eq("a")
        \\expect [] |> b |> Str.is_eq("")
        ,
    };

    for (sources) |source| {
        var env = try CommonEnv.init(gpa, source);
        defer env.deinit(gpa);

        const ast = try file(gpa, &env);
        defer ast.deinit();

        try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
        try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);
    }
}

test "issue 10887: a parenthesized non-type argument after a dotted upper name is a parse error" {
    // Repro for https://github.com/roc-lang/roc/issues/10887: `a.E(())` looks like
    // a where alias header, but `()` is not a valid type argument, so the parser
    // must report a parse error for the statement instead of committing to the
    // where alias shape.
    const gpa = std.testing.allocator;
    const source =
        \\a.E(()):
    ;

    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);

    const ast = try file(gpa, &env);
    defer ast.deinit();

    try std.testing.expect(ast.parse_diagnostics.items.len > 0);

    for (ast.parse_diagnostics.items) |diagnostic| {
        var report = try ast.parseDiagnosticToReport(&env, diagnostic, gpa, "test");
        defer report.deinit();
    }
}

test "a dotted upper where alias candidate without a colon is a parse error" {
    const gpa = std.testing.allocator;
    const source =
        \\a.E()
    ;

    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);

    const ast = try file(gpa, &env);
    defer ast.deinit();

    try std.testing.expectEqual(@as(usize, 1), ast.parse_diagnostics.items.len);
    try std.testing.expectEqual(AST.Diagnostic.Tag.where_alias_expected_colon, ast.parse_diagnostics.items[0].tag);

    const e_ident = env.findIdent("E") orelse return error.MissingEIdent;
    try std.testing.expectEqual(null, ast.decl_index.findTypePathBySegments(&.{e_ident}));

    var report = try ast.parseDiagnosticToReport(&env, ast.parse_diagnostics.items[0], gpa, "test");
    defer report.deinit();
}

test "bidi source rejection and omitted diagnostics survive the parser boundary" {
    const gpa = std.testing.allocator;
    const source = "# " ++ repeated: {
        const pattern = "\u{202e}";
        var result: [pattern.len * (140)]@TypeOf(pattern[0]) = undefined;
        for (0..(140)) |i| @memcpy(result[i * pattern.len ..][0..pattern.len], pattern);
        break :repeated &result;
    };
    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);
    const ast = try file(gpa, &env);
    defer ast.deinit();
    try std.testing.expect(ast.source_rejected);
    try std.testing.expect(ast.hasErrors());
    try std.testing.expectEqual(@as(usize, 129), ast.tokenize_diagnostics.items.len);
    try std.testing.expectEqual(tokenize.Diagnostic.Tag.BidiControlInSource, ast.tokenize_diagnostics.items[0].tag);
    try std.testing.expectEqual(tokenize.Diagnostic.Tag.TooManyTokenizationErrors, ast.tokenize_diagnostics.items[128].tag);
    // The omission marker points at the first diagnostic it stands for.
    const first_omitted_offset: u32 = "# ".len + 128 * "\u{202e}".len;
    try std.testing.expectEqual(first_omitted_offset, ast.tokenize_diagnostics.items[128].region.start.offset);
    try std.testing.expectEqual(first_omitted_offset + "\u{202e}".len, ast.tokenize_diagnostics.items[128].region.end.offset);
    var report = try ast.tokenizeDiagnosticToReport(ast.tokenize_diagnostics.items[0], gpa, "Probe.roc");
    defer report.deinit();
}

test "issue 4140: assignment recovery belongs only to record syntax" {
    const gpa = std.testing.allocator;
    const cases = [_]struct { source: []const u8, mistakes: usize, is_record: bool }{
        .{ .source = "r = { x = 1, y: 2 }", .mistakes = 1, .is_record = true },
        .{ .source = "r = { ..old, x = 1 }", .mistakes = 1, .is_record = true },
        .{ .source = "r = { x: 1, y = 2 }", .mistakes = 1, .is_record = true },
        .{ .source = "r = { x = 1, y = 2 }", .mistakes = 2, .is_record = true },
        .{ .source = "r = { x = call(1, 2) }", .mistakes = 0, .is_record = false },
        .{ .source = "r = { x = |a, b| a + b }", .mistakes = 0, .is_record = false },
        .{ .source = "r = { x = 1\nx }", .mistakes = 0, .is_record = false },
    };
    for (cases) |case| {
        var env = try CommonEnv.init(gpa, case.source);
        defer env.deinit(gpa);
        const ast = try file(gpa, &env);
        defer ast.deinit();
        try std.testing.expectEqual(case.mistakes, ast.parse_diagnostics.items.len);
        for (ast.parse_diagnostics.items) |diagnostic| {
            try std.testing.expectEqual(AST.Diagnostic.Tag.record_field_assignment, diagnostic.tag);
            const region = ast.tokenizedRegionToRegion(diagnostic.region);
            try std.testing.expectEqualStrings("=", case.source[region.start.offset..region.end.offset]);
        }
        const stmt = ast.store.getStatement(ast.store.statementSlice(ast.store.getFile().statements)[0]);
        const body = ast.store.getExpr(stmt.decl.body);
        try std.testing.expectEqual(case.is_record, body == .record);
    }
}

test "fileHeaderIsUsable ignores syntax errors after the header" {
    const gpa = std.testing.allocator;
    const cases = [_]struct { source: []const u8, usable: bool }{
        // Headerless file, broken body.
        .{ .source = "main! = |_args| {\n    echo!(\"hello world\n    Ok({})\n}\n", .usable = true },
        // Header, broken body: a parse error and a tokenizer error.
        .{ .source = "app [main!] { pf: platform \"pf.roc\" }\n\nmain! = |_args| {\n    echo!(\"hello world\n    Ok({}\n}\n", .usable = true },
        // Parse error in the header.
        .{ .source = "app [main!] { pf: platform \"pf.roc\"\n\nmain! = |_args| Ok({})\n", .usable = false },
        // Tokenizer error in the header.
        .{ .source = "app [main!] { pf: platform \"pf.roc }\n\nmain! = |_args| Ok({})\n", .usable = false },
        // A bidirectional control after the header rejects the whole source.
        .{ .source = "app [main!] { pf: platform \"pf.roc\" }\n\nmain! = |_args| Ok({}) # \u{202E}\n", .usable = false },
        .{ .source = "main! = |_args| Ok({}) # \u{202E}\n", .usable = false },
        // A malformed header.
        .{ .source = "app main! { pf: platform \"pf.roc\" }\n\nmain! = |_args| Ok({})\n", .usable = false },
    };
    for (cases) |case| {
        var env = try CommonEnv.init(gpa, case.source);
        defer env.deinit(gpa);
        const ast = try file(gpa, &env);
        defer ast.deinit();

        try std.testing.expect(ast.tokenize_diagnostics.items.len + ast.parse_diagnostics.items.len > 0);
        try std.testing.expectEqual(case.usable, try fileHeaderIsUsable(gpa, ast));
    }
}

/// A header whose source is `before ++ stopped_at ++ after`, where
/// `stopped_at` is the token the parser cannot accept.
const HeaderDiagnosticCase = struct {
    before: []const u8,
    stopped_at: []const u8,
    after: []const u8,
    tag: AST.Diagnostic.Tag,
};

/// Parse each case as a header and check that its only diagnostic has the
/// expected tag and covers exactly the token the parser stopped at.
fn expectHeaderDiagnosticsAtStoppingToken(
    cases: []const HeaderDiagnosticCase,
) (Allocator.Error || error{TestExpectedEqual})!void {
    const gpa = std.testing.allocator;
    for (cases) |case| {
        const source = try std.mem.concat(gpa, u8, &.{ case.before, case.stopped_at, case.after });
        defer gpa.free(source);
        errdefer std.debug.print("\nheader source:\n{s}\n", .{source});

        var env = try CommonEnv.init(gpa, source);
        defer env.deinit(gpa);
        const ast = try header(gpa, &env);
        defer ast.deinit();

        try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
        try std.testing.expectEqual(@as(usize, 1), ast.parse_diagnostics.items.len);
        const diagnostic = ast.parse_diagnostics.items[0];
        try std.testing.expectEqual(case.tag, diagnostic.tag);

        const region = ast.tokenizedRegionToRegion(diagnostic.region);
        try std.testing.expectEqualStrings(case.stopped_at, source[region.start.offset..region.end.offset]);
        try std.testing.expectEqual(case.before.len, @as(usize, region.start.offset));
    }
}

test "issue 13335: a platform `requires` parse error is reported at the token where parsing stopped" {
    const rest = " exposes [] packages {} provides { \"roc_main\": main_for_host }";
    try expectHeaderDiagnosticsAtStoppingToken(&.{
        // The reproduction from the issue: `for` left out of the entry.
        .{
            .before = "platform \"\"\n\trequires {\n\t\t[Model : model] ",
            .stopped_at = "main",
            .after = " : model\n\t}\n\texposes []\n\tpackages {}\n\tprovides { \"roc_main\": main_for_host }\n",
            .tag = .expected_for_keyword,
        },
        .{
            .before = "platform \"\" requires ",
            .stopped_at = "[",
            .after = "Model : model] for main : model" ++ rest,
            .tag = .expected_requires_rigids_open_curly,
        },
        .{
            .before = "platform \"\" requires { [",
            .stopped_at = "alias",
            .after = " : model] for main : model }" ++ rest,
            .tag = .expected_for_clause_alias_name,
        },
        .{
            .before = "platform \"\" requires { [Model ",
            .stopped_at = "model",
            .after = "] for main : model }" ++ rest,
            .tag = .expected_for_clause_colon,
        },
        .{
            .before = "platform \"\" requires { [Model : ",
            .stopped_at = "Rigid",
            .after = "] for main : I64 }" ++ rest,
            .tag = .expected_for_clause_rigid_name,
        },
        .{
            .before = "platform \"\" requires { [Model : model ",
            .stopped_at = "for",
            .after = " main : model }" ++ rest,
            .tag = .expected_for_clause_close_square,
        },
        .{
            .before = "platform \"\" requires { [Model : model] for ",
            .stopped_at = "Main",
            .after = " : model }" ++ rest,
            .tag = .expected_for_clause_entrypoint_name,
        },
        .{
            .before = "platform \"\" requires { main ",
            .stopped_at = "I64",
            .after = " }" ++ rest,
            .tag = .expected_for_clause_type_colon,
        },
        .{
            .before = "platform \"\" requires { main : I64 ",
            .stopped_at = "exposes",
            .after = " [] packages {} provides { \"roc_main\": main_for_host }",
            .tag = .expected_requires_signatures_close_curly,
        },
    });
}

test "issue 13335: an app dependency record parse error is reported at the token where parsing stopped" {
    try expectHeaderDiagnosticsAtStoppingToken(&.{
        // The reproduction from the issue: no `:` after `pf`.
        .{
            .before = "app [Model, main] {\n\tpf ",
            .stopped_at = "platform",
            .after = " \"platform/main.roc\",\n}\n",
            .tag = .expected_package_or_platform_colon,
        },
        .{
            .before = "app [main] ",
            .stopped_at = "pf",
            .after = ": platform \"pf.roc\"",
            .tag = .expected_app_open_curly,
        },
        .{
            .before = "app [main] { ",
            .stopped_at = "Pf",
            .after = ": platform \"pf.roc\" }",
            .tag = .expected_package_or_platform_name,
        },
        .{
            .before = "app [main] { pf: platform ",
            .stopped_at = "42",
            .after = " }",
            .tag = .expected_platform_string,
        },
        .{
            .before = "app [main] { pf: platform \"pf.roc\", json: ",
            .stopped_at = "42",
            .after = " }",
            .tag = .expected_package_or_platform_string,
        },
        .{
            .before = "app [main] { pf: platform \"pf.roc\" ",
            .stopped_at = "json",
            .after = ": \"json.roc\" }",
            .tag = .expected_package_platform_close_curly,
        },
    });
}

test "issue 13335: a package dependency record parse error is reported at the token where parsing stopped" {
    try expectHeaderDiagnosticsAtStoppingToken(&.{
        .{
            .before = "package [Foo] { ",
            .stopped_at = "Json",
            .after = ": \"json.roc\" }",
            .tag = .expected_package_or_platform_name,
        },
        .{
            .before = "package [Foo] { json: \"json.roc\" ",
            .stopped_at = "other",
            .after = ": \"other.roc\" }",
            .tag = .expected_package_platform_close_curly,
        },
    });
}

test "a platform `targets` section parse error is reported at the token where parsing stopped" {
    const platform = "platform \"\" requires {} exposes [] packages {} provides { \"roc_main\": main_for_host } targets: { inputs_dir: \"targets/\", ";
    try expectHeaderDiagnosticsAtStoppingToken(&.{
        .{
            .before = platform,
            .stopped_at = "Wasm32",
            .after = ": { inputs: [app] } }",
            .tag = .expected_targets_field_name,
        },
        .{
            .before = platform ++ "wasm32 ",
            .stopped_at = "{",
            .after = " inputs: [app] } }",
            .tag = .expected_targets_field_colon,
        },
        // Only `inputs_dir` takes a string, so the field name is the error.
        .{
            .before = platform,
            .stopped_at = "inputs",
            .after = ": \"other/\" }",
            .tag = .expected_targets_field_name,
        },
        .{
            .before = platform ++ "wasm32: ",
            .stopped_at = "42",
            .after = " }",
            .tag = .expected_targets_field_name,
        },
    });
}

test "a host symbol map entry parse error is reported at the token where parsing stopped" {
    const platform = "platform \"\" requires {} exposes [] packages {} ";
    try expectHeaderDiagnosticsAtStoppingToken(&.{
        .{
            .before = platform ++ "provides { \"roc_main\" ",
            .stopped_at = "main_for_host",
            .after = " }",
            .tag = .expected_symbol_map_colon,
        },
        .{
            .before = platform ++ "provides { \"roc_main\": ",
            .stopped_at = "42",
            .after = " }",
            .tag = .expected_symbol_map_function,
        },
        .{
            .before = platform ++ "provides { \"roc_main\": main_for_host } hosted { \"roc_line\": Stdout.Line ",
            .stopped_at = "42",
            .after = " }",
            .tag = .expected_symbol_map_function,
        },
    });
}

test "a second platform entry in a dependency record is reported at its `platform` keyword" {
    try expectHeaderDiagnosticsAtStoppingToken(&.{.{
        .before = "app [main] { pf: \"pf.roc\", a: platform \"a.roc\", b: ",
        .stopped_at = "platform",
        .after = " \"b.roc\" }",
        .tag = .multiple_platforms,
    }});
}

test "a header's exposed list parse error is reported at the token that cannot continue the list" {
    try expectHeaderDiagnosticsAtStoppingToken(&.{
        .{
            .before = "module ",
            .stopped_at = "foo",
            .after = " [bar]",
            .tag = .header_expected_open_square,
        },
        // The list is skipped to its `]`, and the error stays on the item.
        .{
            .before = "module [foo ",
            .stopped_at = "bar",
            .after = " baz]",
            .tag = .import_exposing_no_close,
        },
        // The list is skipped to the end of the file, and the error stays on the item.
        .{
            .before = "module [foo ",
            .stopped_at = "bar",
            .after = "",
            .tag = .header_expected_close_square,
        },
        .{
            .before = "platform \"\" requires {} exposes [foo ",
            .stopped_at = "bar",
            .after = "",
            .tag = .expected_exposes_close_square,
        },
    });
}

test "a malformed header node spans from the header keyword through the token where parsing stopped" {
    const gpa = std.testing.allocator;
    const cases = [_]struct { source: []const u8, tokens_through_error: u32 }{
        // app [ main ] { pf platform
        .{ .source = "app [main] { pf platform \"pf.roc\" }", .tokens_through_error = 7 },
        // platform " (empty string part) " requires { [ Model : model ] main
        .{ .source = "platform \"\" requires { [Model : model] main : model }", .tokens_through_error = 12 },
        // module [ foo bar ]
        .{ .source = "module [foo bar]\n\nfoo = 1\n", .tokens_through_error = 6 },
    };
    for (cases) |case| {
        errdefer std.debug.print("\nheader source:\n{s}\n", .{case.source});

        var env = try CommonEnv.init(gpa, case.source);
        defer env.deinit(gpa);
        const ast = try header(gpa, &env);
        defer ast.deinit();

        const malformed = ast.store.getHeader(@fromBackingInt(@intCast(ast.root_node_idx))).malformed;
        try std.testing.expectEqual(@as(u32, 0), malformed.region.start);
        try std.testing.expectEqual(case.tokens_through_error, malformed.region.end);
    }
}

test "a header that fails at end of file spans its tokens, so tokenizer errors inside it are header errors" {
    const gpa = std.testing.allocator;
    // Each header runs into the end of the file after a tokenizer problem
    // inside it: an ASCII control character, or an invalid string escape.
    const sources = [_][]const u8{
        "module [foo,\x07 bar",
        "app [main!] { pf: platform \"pf\\q.roc\"",
        "platform \"\" requires {\x07} exposes [foo",
    };
    for (sources) |source| {
        errdefer std.debug.print("\nheader source:\n{s}\n", .{source});

        var env = try CommonEnv.init(gpa, source);
        defer env.deinit(gpa);
        const ast = try header(gpa, &env);
        defer ast.deinit();

        try std.testing.expectEqual(@as(usize, 1), ast.tokenize_diagnostics.items.len);
        try std.testing.expectEqual(@as(usize, 1), ast.parse_diagnostics.items.len);
        const parse_region = ast.tokenizedRegionToRegion(ast.parse_diagnostics.items[0].region);
        try std.testing.expectEqual(source.len, @as(usize, parse_region.start.offset));

        const file_header = ast.store.getHeader(@fromBackingInt(@intCast(ast.root_node_idx)));
        try std.testing.expect(file_header == .malformed);
        try std.testing.expect(ast.tokenize_diagnostics.items[0].region.start.offset < ast.headerEndOffset(file_header));
        try std.testing.expect(ast.headerHasTokenizeErrors(file_header));
    }
}

test "a return whose removal would join its value to a multiline string is not redundant" {
    const gpa = std.testing.allocator;
    // Whether each return is redundant, in the source order of the keywords.
    const cases = [_]struct { source: []const u8, redundant: []const bool }{
        .{ .source = "f = || {\n\ty = \\\\a\n\treturn \\\\b\n}", .redundant = &.{false} },
        .{ .source = "f = || {\n\ty = \\\\a\n\t# c\n\treturn \\\\b + 1\n}", .redundant = &.{false} },
        .{ .source = "f = || {\n\ty = \\\\a\n\treturn return \\\\b\n}", .redundant = &.{ true, false } },
        .{ .source = "f = || {\n\tdbg 1\n\treturn return \\\\b\n}", .redundant = &.{ true, true } },
        .{ .source = "f = || {\n\texpect \\\\a\n\treturn 5\n}", .redundant = &.{true} },
        .{ .source = "f = || {\n\ty = 1\n\treturn \\\\b\n}", .redundant = &.{true} },
        .{ .source = "f = || {\n\ty = \"a\"\n\treturn \\\\b\n}", .redundant = &.{true} },
    };
    for (cases) |case| {
        var env = try CommonEnv.init(gpa, case.source);
        defer env.deinit(gpa);
        const ast = try file(gpa, &env);
        defer ast.deinit();
        try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

        var found: usize = 0;
        for (ast.tokens.tokens.items(.tag), 0..) |token_tag, token| {
            if (token_tag != .KwReturn) continue;
            const tags = ast.store.nodes.field(.tag);
            const node = for (tags, ast.store.nodes.field(.region), 0..) |tag, region, i| {
                if ((tag == .@"return" or tag == .return_expr) and region.start == token) break i;
            } else return error.TestUnexpectedResult;
            try std.testing.expectEqual(case.redundant[found], ast.redundant_returns.isSet(node));
            found += 1;
        }
        try std.testing.expectEqual(case.redundant.len, found);
    }
}

test "issue 13604: call argument end diagnostic spaces its example and omits the found-token sentence" {
    // Repro for https://github.com/roc-lang/roc/issues/13604: the "expected call
    // argument end" diagnostic puts a blank line between "For example:" and its
    // code example, and does not end with an "I found ... here." sentence.
    const reporting = @import("reporting");
    const gpa = std.testing.allocator;
    const source =
        \\x = Sparkline.bars(prices 100.0, 28.0, color)
    ;

    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);

    const ast = try file(gpa, &env);
    defer ast.deinit();

    try std.testing.expectEqual(@as(usize, 1), ast.parse_diagnostics.items.len);
    try std.testing.expectEqual(AST.Diagnostic.Tag.expected_expr_apply_close_round, ast.parse_diagnostics.items[0].tag);

    var report = try ast.parseDiagnosticToReport(&env, ast.parse_diagnostics.items[0], gpa, "main.roc");
    defer report.deinit();

    var writer = std.Io.Writer.Allocating.init(gpa);
    defer writer.deinit();
    try reporting.renderReportToPlain(&report, &writer.writer, .{
        .color_preference = .never,
        .is_tty = false,
        .render_target = .color_terminal,
        .max_line_width = 80,
    });
    const rendered = writer.written();

    try std.testing.expect(std.mem.find(u8, rendered, "For example:\n\n    add(1, 2)") != null);
    try std.testing.expect(std.mem.find(u8, rendered, "I found") == null);
}

test "issue 13892: header-only keywords are plain identifiers outside the module header" {
    // Words that are keywords only in a module header (`targets`, `platform`, `app`,
    // `package`, `module`, ...) parse as ordinary identifiers in defs, lambda
    // arguments, pattern bindings, record fields and field accessors.
    const gpa = std.testing.allocator;
    const sources = [_][]const u8{
        \\main = {
        \\    targets = [1, 2, 3]
        \\    platform = "windows"
        \\    rec = { app: 1, package: 2 }
        \\    rec.package
        \\}
        ,
        \\app [main] { pf: platform "../basic-cli/main.roc" }
        \\
        \\module = |exposes, requires| exposes + requires
        \\
        \\main = match { provides: 1, packages: 2 } {
        \\    { provides, packages } => module(provides, packages)
        \\}
        ,
    };
    for (sources) |source| {
        var env = try CommonEnv.init(gpa, source);
        defer env.deinit(gpa);
        const ast = try file(gpa, &env);
        defer ast.deinit();
        try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
        try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);
    }
}

test "issue 13892: only header occurrences of header words get keyword tokens" {
    const gpa = std.testing.allocator;
    const source =
        \\platform ""
        \\    requires { main : I64 }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_main": main_for_host }
        \\    hosted {}
        \\    targets: { inputs_dir: "targets/", x64glibc: { inputs: [app] } }
        \\
        \\main_for_host = { platform: requires, exposes: packages, provides: hosted, targets: app }
    ;
    var env = try CommonEnv.init(gpa, source);
    defer env.deinit(gpa);
    const ast = try file(gpa, &env);
    defer ast.deinit();
    try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
    try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

    const body_start = std.mem.find(u8, source, "main_for_host =").?;
    var header_keywords: usize = 0;
    for (ast.tokens.tokens.items(.tag), 0..) |tag, index| {
        const region = ast.tokens.resolve(@intCast(index));
        const text = source[region.start.offset..region.end.offset];
        const header_keyword = tokenize.Token.header_keywords.get(text) orelse continue;
        if (region.start.offset < body_start and !std.mem.eql(u8, text, "app")) {
            try std.testing.expectEqual(header_keyword, tag);
            header_keywords += 1;
        } else {
            try std.testing.expectEqual(tokenize.Token.Tag.LowerIdent, tag);
        }
    }
    // platform, requires, exposes, packages, provides, hosted, targets
    try std.testing.expectEqual(@as(usize, 7), header_keywords);
}

test "issue 13892: a headerless file may start with a definition named after a header keyword" {
    const gpa = std.testing.allocator;
    const sources = [_][]const u8{
        "platform = \"windows\"\n",
        "module : Str\nmodule = \"English Lesson\"\n",
        "app = 1\n",
    };
    for (sources) |source| {
        var env = try CommonEnv.init(gpa, source);
        defer env.deinit(gpa);
        const ast = try file(gpa, &env);
        defer ast.deinit();
        try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);
        const file_header = ast.store.getHeader(ast.store.getFile().header);
        try std.testing.expect(file_header == .type_module);
    }
}

test "issue 14065: toSExprStr handles 10,000 nested unary operators without stack overflow" {
    const gpa = std.testing.allocator;
    const depth = 10_000;

    // 10,000 nested unary minus expressions: x = -(-(...-(y)...))
    {
        var source: std.ArrayList(u8) = .empty;
        defer source.deinit(gpa);
        try source.appendSlice(gpa, "x = ");
        for (0..depth) |_| try source.appendSlice(gpa, "-(");
        try source.append(gpa, 'y');
        for (0..depth) |_| try source.append(gpa, ')');

        var env = try CommonEnv.init(gpa, source.items);
        defer env.deinit(gpa);

        var ast = try file(gpa, &env);
        defer ast.deinit();

        try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
        try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

        var output: std.Io.Writer.Allocating = .init(gpa);
        defer output.deinit();
        try ast.toSExprStr(gpa, &env, &output.writer);
        try std.testing.expectEqual(depth, std.mem.count(u8, output.written(), "(unary \"-\""));
    }

    // 10,000 consecutive unary ! expressions: x = !!!!...True
    {
        const prefix = "x = ";
        const suffix = "True";
        const source = try gpa.alloc(u8, prefix.len + depth + suffix.len);
        defer gpa.free(source);
        @memcpy(source[0..prefix.len], prefix);
        @memset(source[prefix.len .. prefix.len + depth], '!');
        @memcpy(source[prefix.len + depth ..], suffix);

        var env = try CommonEnv.init(gpa, source);
        defer env.deinit(gpa);

        var ast = try file(gpa, &env);
        defer ast.deinit();

        try std.testing.expectEqual(@as(usize, 0), ast.tokenize_diagnostics.items.len);
        try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

        var output: std.Io.Writer.Allocating = .init(gpa);
        defer output.deinit();
        try ast.toSExprStr(gpa, &env, &output.writer);
        try std.testing.expectEqual(depth, std.mem.count(u8, output.written(), "(unary \"!\""));
    }

    // Raw #14065 reproducer (`----...1` tokenizes as binary minuses + recovery nodes):
    // ensure toSExprStr still completes without stack overflow.
    {
        const prefix = "x = ";
        const source = try gpa.alloc(u8, prefix.len + depth + 1);
        defer gpa.free(source);
        @memcpy(source[0..prefix.len], prefix);
        @memset(source[prefix.len .. prefix.len + depth], '-');
        source[prefix.len + depth] = '1';

        var env = try CommonEnv.init(gpa, source);
        defer env.deinit(gpa);

        var ast = try file(gpa, &env);
        defer ast.deinit();

        var output: std.Io.Writer.Allocating = .init(gpa);
        defer output.deinit();
        try ast.toSExprStr(gpa, &env, &output.writer);
        try std.testing.expect(output.written().len > 0);
    }
}

test "issue 14065: toSExprStr handles deeply nested apply, patterns, and types without stack overflow" {
    const gpa = std.testing.allocator;
    const depth = 4_000;

    // Deeply nested apply expressions: x = f(f(...(1)...))
    {
        var buf: std.ArrayList(u8) = .empty;
        defer buf.deinit(gpa);
        try buf.appendSlice(gpa, "x = ");
        for (0..depth) |_| try buf.appendSlice(gpa, "f(");
        try buf.append(gpa, '1');
        for (0..depth) |_| try buf.append(gpa, ')');

        var env = try CommonEnv.init(gpa, buf.items);
        defer env.deinit(gpa);
        var ast = try file(gpa, &env);
        defer ast.deinit();
        try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

        var output: std.Io.Writer.Allocating = .init(gpa);
        defer output.deinit();
        try ast.toSExprStr(gpa, &env, &output.writer);
        try std.testing.expectEqual(depth, std.mem.count(u8, output.written(), "(e-apply"));
    }

    // Deeply nested list patterns: x = |[[[...y...]]]| 1
    {
        var buf: std.ArrayList(u8) = .empty;
        defer buf.deinit(gpa);
        try buf.appendSlice(gpa, "x = |");
        for (0..depth) |_| try buf.append(gpa, '[');
        try buf.append(gpa, 'y');
        for (0..depth) |_| try buf.append(gpa, ']');
        try buf.appendSlice(gpa, "| 1");

        var env = try CommonEnv.init(gpa, buf.items);
        defer env.deinit(gpa);
        var ast = try file(gpa, &env);
        defer ast.deinit();
        try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

        var output: std.Io.Writer.Allocating = .init(gpa);
        defer output.deinit();
        try ast.toSExprStr(gpa, &env, &output.writer);
        try std.testing.expectEqual(depth, std.mem.count(u8, output.written(), "(p-list"));
    }

    // Deeply nested type annotations: x : F(F(...(A)...))
    {
        var buf: std.ArrayList(u8) = .empty;
        defer buf.deinit(gpa);
        try buf.appendSlice(gpa, "x : ");
        for (0..depth) |_| try buf.appendSlice(gpa, "F(");
        try buf.append(gpa, 'A');
        for (0..depth) |_| try buf.append(gpa, ')');

        var env = try CommonEnv.init(gpa, buf.items);
        defer env.deinit(gpa);
        var ast = try file(gpa, &env);
        defer ast.deinit();
        try std.testing.expectEqual(@as(usize, 0), ast.parse_diagnostics.items.len);

        var output: std.Io.Writer.Allocating = .init(gpa);
        defer output.deinit();
        try ast.toSExprStr(gpa, &env, &output.writer);
        try std.testing.expectEqual(depth, std.mem.count(u8, output.written(), "(ty-apply"));
    }
}

test "issue 14063: list rest pattern '.. as' without identifier emits pattern_unexpected_token" {
    const gpa = std.testing.allocator;

    const invalid_cases = [_][]const u8{
        "x = |[.. as]| 1",
        "x = |[a, .. as]| 1",
        "x = |[.. as, b]| 1",
        "x = |[.. as 1]| 1",
        "x = |[.. as 1, b]| 1",
    };
    for (invalid_cases) |source| {
        errdefer std.debug.print("\nsource: {s}\n", .{source});
        var env = try CommonEnv.init(gpa, source);
        defer env.deinit(gpa);
        const ast = try file(gpa, &env);
        defer ast.deinit();

        try std.testing.expect(ast.hasErrors());
        try std.testing.expectEqual(@as(usize, 1), ast.parse_diagnostics.items.len);
        try std.testing.expectEqual(AST.Diagnostic.Tag.pattern_unexpected_token, ast.parse_diagnostics.items[0].tag);
    }

    // Verify recovery preserves subsequent elements and closing bracket in `[.. as, b]`.
    {
        const source = "x = |[.. as, b]| 1";
        var env = try CommonEnv.init(gpa, source);
        defer env.deinit(gpa);
        const ast = try file(gpa, &env);
        defer ast.deinit();

        const stmts = ast.store.statementSlice(ast.store.getFile().statements);
        try std.testing.expectEqual(@as(usize, 1), stmts.len);
        const decl = ast.store.getStatement(stmts[0]).decl;
        const lambda = ast.store.getExpr(decl.body).lambda;
        const args = ast.store.patternSlice(lambda.args);
        try std.testing.expectEqual(@as(usize, 1), args.len);
        const list_pat = ast.store.getPattern(args[0]).list;
        const items = ast.store.patternSlice(list_pat.patterns);
        try std.testing.expectEqual(@as(usize, 2), items.len);
        try std.testing.expectEqual(.malformed, std.meta.activeTag(ast.store.getPattern(items[0])));
        try std.testing.expectEqual(.ident, std.meta.activeTag(ast.store.getPattern(items[1])));
    }

    const valid_cases = [_][]const u8{
        "x = |[.. as rest]| 1",
        "x = |[.. as _rest]| 1",
        "x = |[..]| 1",
        "x = |[.., a]| 1",
    };
    for (valid_cases) |source| {
        errdefer std.debug.print("\nsource: {s}\n", .{source});
        var env = try CommonEnv.init(gpa, source);
        defer env.deinit(gpa);
        const ast = try file(gpa, &env);
        defer ast.deinit();

        try std.testing.expect(!ast.hasErrors());
    }
}

test "issue 13771: regionIsMultiline checks CR only after comment opener in inter-token trivia gaps" {
    const gpa = std.testing.allocator;

    const cases = [_]struct {
        source: []const u8,
        expected: bool,
    }{
        .{ .source = "(x\r.y())", .expected = false },
        .{ .source = "x\r.y()", .expected = false },
        .{ .source = "(\"#\"\r.len())", .expected = false },
        .{ .source = "(x # c\r)", .expected = true },
        .{ .source = "(x\n.y())", .expected = true },
    };

    for (cases) |case| {
        errdefer std.debug.print("\nsource: {s}\n", .{case.source});
        var env = try CommonEnv.init(gpa, case.source);
        defer env.deinit(gpa);
        const ast = try expr(gpa, &env);
        defer ast.deinit();

        const root = ast.store.getExpr(@fromBackingInt(@intCast(ast.root_node_idx)));
        try std.testing.expectEqual(case.expected, ast.regionIsMultiline(root.to_tokenized_region()));
    }
}
