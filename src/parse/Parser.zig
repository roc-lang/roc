//! Parser for converting tokenized Roc source code into an Abstract Syntax Tree.
//!
//! This module provides the Parser struct which takes a buffer of tokens and
//! transforms them into an AST representation. The parser handles syntax errors
//! gracefully by inserting malformed placeholders and continuing compilation,
//! following the "Inform Don't Block" philosophy.

const std = @import("std");
const Allocator = std.mem.Allocator;
const base = @import("base");
const tracy = @import("tracy");

const AST = @import("AST.zig");
const Node = @import("Node.zig");
const NodeStore = @import("NodeStore.zig");
const DeclIndex = @import("DeclIndex.zig");
const collections = @import("collections");
/// A scope's pending annotation, absent when none awaits its definition.
const OptionalDecl = collections.OptionalId(DeclIndex.DeclIdx);
const NumericLiteral = @import("NumericLiteral.zig");
const TokenizedBuffer = tokenize.TokenizedBuffer;
const Token = tokenize.Token;
const TokenIdx = Token.Idx;
const tokenize = @import("tokenize.zig");

const MAX_PARSE_DIAGNOSTICS: usize = 1_000;

/// A parser which tokenizes and parses source code into an abstract syntax tree.
pub const Parser = @This();

gpa: std.mem.Allocator,
pos: TokenIdx,
tok_buf: TokenizedBuffer,
store: NodeStore,
decl_index: DeclIndex,
scope_pending_annos: std.ArrayList(OptionalDecl),
type_path_stack: std.ArrayList(DeclIndex.TypePathIdx),
type_path_stack_visible_start: usize,
collect_type_dependencies: bool,
scratch_idents: base.Scratch(base.Ident.Idx),
scratch_nodes: std.ArrayList(Node.Idx),
/// Worklist of `recordDestructuredValueNames`, kept with its capacity.
destructured_patterns: std.ArrayList(AST.Pattern.Idx),
/// Field labels of the record pattern `recordDestructuredValueNames` is
/// visiting, kept with its capacity.
destructured_field_labels: collections.DenseMap(base.Ident.Idx, void),
/// Worklist of `recordTypeDependenciesFromAnnoWorklist`, kept with its capacity.
type_dependency_pending: std.ArrayList(TypeDependencyWalkItem),
/// Text of the import path being interned, kept with its capacity.
import_path: std.ArrayList(u8),
diagnostics: std.ArrayList(AST.Diagnostic),
cached_malformed_node: ?Node.Idx,
expr_kernel_scratch: ParserKernelScratch,
bracket_matches: BracketMatches,

/// A closing token always follows its opener, so its index is never zero
/// and zero marks an opener without a match.
const no_bracket_match: u32 = 0;

/// For each opening bracket token, the token that closes it, found in one pass
/// over the tokens. Lookaheads that skip a bracketed group jump to its close
/// instead of walking it, so nested groups cost linear time in total. Each
/// table follows the depth counting of the lookaheads that read it.
const BracketMatches = struct {
    /// Every bracket kind counts toward one depth.
    any: []u32,
    /// Only brackets of the opener's own kind count: curly braces for a curly
    /// opener, round parentheses for a round one. A token opens at most one
    /// kind, so the two kinds share this column.
    same_kind: []u32,

    fn init(gpa: std.mem.Allocator, tags: []const Token.Tag) std.mem.Allocator.Error!BracketMatches {
        const any = try gpa.alloc(u32, tags.len);
        errdefer gpa.free(any);
        const same_kind = try gpa.alloc(u32, tags.len);
        errdefer gpa.free(same_kind);
        // Only openers get a match, and every lookahead reads an opener's
        // row, so both tables start cleared to `no_bracket_match` (zero).
        @memset(any, no_bracket_match);
        @memset(same_kind, no_bracket_match);
        var any_open: std.ArrayList(u32) = .empty;
        defer any_open.deinit(gpa);
        var curly_open: std.ArrayList(u32) = .empty;
        defer curly_open.deinit(gpa);
        var round_open: std.ArrayList(u32) = .empty;
        defer round_open.deinit(gpa);
        for (tags, 0..) |tag, raw_index| {
            const index: u32 = @intCast(raw_index);
            switch (tag) {
                .OpenRound, .NoSpaceOpenRound => {
                    try any_open.append(gpa, index);
                    try round_open.append(gpa, index);
                },
                .OpenSquare => try any_open.append(gpa, index),
                .OpenCurly => {
                    try any_open.append(gpa, index);
                    try curly_open.append(gpa, index);
                },
                .CloseRound => {
                    if (any_open.pop()) |open| any[open] = matched(open, index);
                    if (round_open.pop()) |open| same_kind[open] = matched(open, index);
                },
                .CloseSquare => {
                    if (any_open.pop()) |open| any[open] = matched(open, index);
                },
                .CloseCurly => {
                    if (any_open.pop()) |open| any[open] = matched(open, index);
                    if (curly_open.pop()) |open| same_kind[open] = matched(open, index);
                },
                .EndOfFile, .Float, .StringStart, .StringEnd, .MultilineStringStart, .StringPart, .MalformedStringPart, .SingleQuote, .MalformedSingleQuote, .Int, .MalformedNumberBadSuffix, .MalformedNumberUnicodeSuffix, .MalformedNumberNoDigits, .MalformedNumberNoExponentDigits, .MalformedNumberMisplacedSeparator, .MalformedInvalidUnicodeEscapeSequence, .MalformedInvalidEscapeSequence, .UpperIdent, .LowerIdent, .MalformedUnicodeIdent, .Underscore, .DotInt, .NoSpaceDotInt, .DotLowerIdent, .NoSpaceDotLowerIdent, .DotQuestionLowerIdent, .NoSpaceDotQuestionLowerIdent, .DotUpperIdent, .NoSpaceDotUpperIdent, .MalformedDotUnicodeIdent, .MalformedNoSpaceDotUnicodeIdent, .MalformedDotQuestionUnicodeIdent, .MalformedNoSpaceDotQuestionUnicodeIdent, .NamedUnderscore, .MalformedNamedUnderscoreUnicode, .OpaqueName, .MalformedOpaqueNameUnicode, .MalformedOpaqueNameWithoutName, .OpenStringInterpolation, .CloseStringInterpolation, .OpPlus, .OpStar, .OpPizza, .OpAssign, .OpBinaryMinus, .OpUnaryMinus, .OpNotEquals, .OpBang, .OpAnd, .OpAmpersand, .OpQuestion, .OpDoubleQuestion, .OpOr, .OpBar, .OpDoubleSlash, .OpSlash, .OpPercent, .OpCaret, .OpGreaterThanOrEq, .OpGreaterThan, .OpLessThanOrEq, .OpBackArrow, .OpLessThan, .OpDoubleDotLessThan, .OpDoubleDotEquals, .OpEquals, .OpColonEqual, .OpDoubleColon, .NoSpaceOpQuestion, .Comma, .Dot, .DoubleDot, .TripleDot, .DotStar, .OpColon, .OpArrow, .OpFatArrow, .OpBackslash, .KwApp, .KwAs, .KwCrash, .KwDbg, .KwElse, .KwExpect, .KwExpectBang, .KwExposes, .KwExposing, .KwFor, .KwForBang, .KwHosted, .KwIf, .KwImport, .KwIn, .KwMatch, .KwModule, .KwPackage, .KwPackages, .KwPlatform, .KwProvides, .KwRequires, .KwReturn, .KwTargets, .KwVar, .KwWhere, .KwWhile, .KwBreak, .KwContinue, .MalformedUnknownToken => {},
            }
        }
        return .{ .any = any, .same_kind = same_kind };
    }

    fn matched(open: u32, close: u32) u32 {
        std.debug.assert(open < close);
        return close;
    }

    fn deinit(self: *BracketMatches, gpa: std.mem.Allocator) void {
        gpa.free(self.any);
        gpa.free(self.same_kind);
    }
};

/// init the parser from a buffer of tokens
pub fn init(tokens: TokenizedBuffer, gpa: std.mem.Allocator) std.mem.Allocator.Error!Parser {
    const estimated_node_count = tokens.tokens.len;
    var store = try NodeStore.initCapacity(gpa, estimated_node_count);
    errdefer store.deinit();
    var numeric_literal_count: usize = 0;
    // Each field-access segment is one `.field` or `.?field` token.
    var field_segment_count: usize = 0;
    for (tokens.tokens.items(.tag)) |tag| {
        numeric_literal_count += @intFromBool(tag == .Int or tag == .Float);
        const tag_int = @backingInt(tag);
        field_segment_count += @intFromBool((tag_int >= @backingInt(Token.Tag.DotLowerIdent) and tag_int <= @backingInt(Token.Tag.NoSpaceDotLowerIdent)) or
            (tag_int >= @backingInt(Token.Tag.DotQuestionLowerIdent) and tag_int <= @backingInt(Token.Tag.NoSpaceDotQuestionLowerIdent)));
    }
    try store.numeric_literals.ensureTotalCapacity(gpa, numeric_literal_count);
    try store.numeric_literal_bytes.ensureTotalCapacity(gpa, numeric_literal_count);
    try store.field_access_segments.ensureTotalCapacity(gpa, field_segment_count);

    var scratch_idents = try base.Scratch(base.Ident.Idx).init(gpa);
    errdefer scratch_idents.deinit();

    var bracket_matches = try BracketMatches.init(gpa, tokens.tokens.items(.tag));
    errdefer bracket_matches.deinit(gpa);

    return Parser{
        .gpa = gpa,
        .pos = 0,
        .tok_buf = tokens,
        .store = store,
        .decl_index = DeclIndex.init(gpa),
        .scope_pending_annos = .empty,
        .type_path_stack = .empty,
        .type_path_stack_visible_start = 0,
        .collect_type_dependencies = false,
        .scratch_idents = scratch_idents,
        .scratch_nodes = .empty,
        .destructured_patterns = .empty,
        .destructured_field_labels = .init(gpa),
        .type_dependency_pending = .empty,
        .import_path = .empty,
        .diagnostics = .empty,
        .cached_malformed_node = null,
        .expr_kernel_scratch = .{},
        .bracket_matches = bracket_matches,
    };
}

/// Deinit the parser.  The buffer of tokens and the store are still owned by the caller.
pub fn deinit(parser: *Parser) void {
    parser.scratch_idents.deinit();
    parser.scratch_nodes.deinit(parser.gpa);
    parser.destructured_patterns.deinit(parser.gpa);
    parser.destructured_field_labels.deinit();
    parser.type_dependency_pending.deinit(parser.gpa);
    parser.import_path.deinit(parser.gpa);
    parser.scope_pending_annos.deinit(parser.gpa);
    parser.type_path_stack.deinit(parser.gpa);
    parser.expr_kernel_scratch.deinit(parser.gpa);
    parser.bracket_matches.deinit(parser.gpa);

    // diagnostics will be kept and passed to the following compiler stage
    // to be deinitialized by the caller when no longer required
}

/// helper to advance the parser by one token
pub fn advance(self: *Parser) void {
    self.pos += 1;
    // We have an EndOfFile token that we never expect to advance past
    std.debug.assert(self.pos < self.tok_buf.tokens.len);
}

/// look ahead at the next token and return an error if it does not have the expected tag
pub fn expect(self: *Parser, expected: Token.Tag) error{ExpectedNotFound}!void {
    if (self.peek() != expected) {
        return error.ExpectedNotFound;
    }
    self.advance();
}

/// Whether the current token is the header keyword `keyword`: a `LowerIdent`
/// spelled like it. Header keywords are ordinary names outside the header, so
/// the tokenizer never gives them keyword tags; see `Token.header_keywords`.
fn peekHeaderKeyword(self: *Parser, comptime keyword: Token.Tag) bool {
    const text = comptime Token.keywordText(keyword) orelse @compileError(@tagName(keyword) ++ " is not a keyword token");
    comptime std.debug.assert(Token.header_keywords.get(text) == keyword);
    return self.peek() == .LowerIdent and std.mem.eql(u8, self.tokenText(self.pos), text);
}

/// Accept the current token as the header keyword `keyword`: retag it with
/// the keyword's tag, so every later reader of the token buffer (the
/// formatter, highlighting, diagnostics) sees it as that keyword, and advance.
fn takeHeaderKeyword(self: *Parser, comptime keyword: Token.Tag) void {
    std.debug.assert(self.peekHeaderKeyword(keyword));
    self.tok_buf.tokens.items(.tag)[self.pos] = keyword;
    self.advance();
}

/// Accept the header keyword `keyword` if it is the current token.
fn expectHeaderKeyword(self: *Parser, comptime keyword: Token.Tag) error{ExpectedNotFound}!void {
    if (!self.peekHeaderKeyword(keyword)) return error.ExpectedNotFound;
    self.takeHeaderKeyword(keyword);
}

inline fn consumeComma(self: *Parser) bool {
    if (self.peek() != .Comma) return false;
    self.advance();
    return true;
}

inline fn directCollectionLayout(self: *const Parser) AST.CollectionLayout {
    return if (self.pos > 0 and self.tok_buf.tokens.items(.tag)[self.pos - 1] == .Comma)
        .expanded
    else
        .compact;
}

/// Peek at the token at the current position
///
/// **note** caller is responsible to ensure this isn't the last token
pub fn peek(self: *Parser) Token.Tag {
    std.debug.assert(self.pos < self.tok_buf.tokens.len);
    return self.tok_buf.tokens.items(.tag)[self.pos];
}

/// Whether the next token continues the expression before it with postfix
/// syntax: an access, a call, a `?`, or a var update call.
fn peekIsPostfixSuffix(self: *Parser) bool {
    const tok = self.peek();
    const tok_int = @backingInt(tok);
    if (tok_int >= @backingInt(Token.Tag.DotInt) and
        tok_int <= @backingInt(Token.Tag.MalformedNoSpaceDotQuestionUnicodeIdent)) return true;
    return tok == .NoSpaceOpenRound or tok == .NoSpaceOpQuestion or tok == .Dot or
        tok == .DotStar or tok == .OpArrow;
}

/// Steps past a chain of postfix syntax (`.name`, `.0`, argument lists,
/// `?`, `-> name`), stopping at the first token that cannot continue it.
fn skipPostfixChain(self: *Parser) void {
    while (self.peekIsPostfixSuffix()) {
        const tok = self.peek();
        if (tok == .NoSpaceOpenRound) {
            self.skipBalancedRound();
        } else if (tok == .OpArrow) {
            self.advance();
            if (self.peek() == .LowerIdent) self.advance();
        } else {
            self.advance();
        }
    }
}

/// Steps past a parenthesized group, starting at its `(`, through its
/// matching `)`. An unclosed group ends before the first closing bracket that
/// closes something opened before the group, or at the end of the file, so
/// recovery never reaches past the construct that encloses the group.
fn skipBalancedRound(self: *Parser) void {
    var depth: usize = 0;
    while (true) {
        const tok = self.peek();
        if (tok == .EndOfFile) return;
        const opens = tok == .OpenRound or tok == .NoSpaceOpenRound or tok == .OpenSquare or
            tok == .OpenCurly or tok == .OpenStringInterpolation;
        const closes = tok == .CloseRound or tok == .CloseSquare or tok == .CloseCurly or
            tok == .CloseStringInterpolation;
        if (opens) depth += 1;
        if (closes) {
            if (depth == 1 and tok != .CloseRound) return;
            depth -= 1;
        }
        self.advance();
        if (depth == 0) return;
    }
}

/// Peek at the next token
pub fn peekNext(self: *Parser) Token.Tag {
    const next = self.pos + 1;
    if (next >= self.tok_buf.tokens.len) {
        return .EndOfFile;
    }
    return self.tok_buf.tokens.items(.tag)[next];
}

/// Peek at an absolute token position
pub fn peekAt(self: *Parser, pos: Token.Idx) Token.Tag {
    if (pos >= self.tok_buf.tokens.len) {
        return .EndOfFile;
    }
    return self.tok_buf.tokens.items(.tag)[pos];
}

/// Peek at `n` tokens forward
pub fn peekN(self: *Parser, n: u32) Token.Tag {
    if (n == 0) {
        return self.peek();
    }
    const next = self.pos + n;
    if (next >= self.tok_buf.tokens.len) {
        return .EndOfFile;
    }
    return self.tok_buf.tokens.items(.tag)[next];
}

/// Check if the current position looks like a type declaration with a valid type following.
/// This peeks ahead without consuming tokens to determine if we have:
/// - `Name :` followed by a valid type start token
/// - `Name :=` followed by a valid type start token
/// - `Name ::` followed by a valid type start token
/// - `Name(a, b) :` etc. (with parenthesized type params)
///
/// The key insight is that after the `:` (or `:=` or `::`), we must see a token that
/// can start a type annotation. If we see a string literal or other expression token,
/// this is NOT a type declaration - it's likely a malformed expression.
fn looksLikeTypeDecl(self: *Parser) bool {
    std.debug.assert(self.peek() == .UpperIdent);

    var lookahead: u32 = 1;
    const next_tok = self.peekN(lookahead);

    // Check for parenthesized type params: Name(a, b) :
    if (next_tok == .OpenRound or next_tok == .NoSpaceOpenRound) {
        // Skip to the matching close paren.
        const close = self.bracket_matches.same_kind[self.pos + lookahead];
        if (close == no_bracket_match) return false;
        lookahead = close - self.pos + 1;
    }
    // Note: We do NOT support the old `Name a b :` syntax with space-separated type params.
    // Only `Name(a, b) :` with parenthesized type params is supported.

    // Now check for : or := or ::
    const op_tok = self.peekN(lookahead);
    if (op_tok != .OpColon and op_tok != .OpColonEqual and op_tok != .OpDoubleColon) {
        return false;
    }
    lookahead += 1;

    // Check if what follows is a valid type annotation start
    const after_colon = self.peekN(lookahead);
    return after_colon == .UpperIdent or // Type name: Str, List, etc.
        after_colon == .LowerIdent or // Type variable: a, b, etc.
        after_colon == .OpenRound or // Tuple or grouping: (a, b)
        after_colon == .NoSpaceOpenRound or // Tuple or grouping without space
        after_colon == .OpenSquare or // Tag union: [Ok(a), Err(e)]
        after_colon == .OpenCurly or // Record type: { name: Str }
        after_colon == .Underscore or // Wildcard type: _
        after_colon == .NamedUnderscore; // Named wildcard: _foo
}

fn looksLikeTagOrNominalDestructure(self: *Parser) bool {
    std.debug.assert(self.peek() == .UpperIdent);

    var lookahead: u32 = 1;
    while (self.peekN(lookahead) == .NoSpaceDotUpperIdent) {
        lookahead += 1;
    }

    // After the (optional) qualifier chain, accept the applied-tag form
    // `Tag(args) =`, the general nominal-value destructure `Type.(pattern) =`,
    // or the nominal-record shorthand `Type.{ fields } =`.
    var expected_close = Token.Tag.CloseRound;
    if (self.peekN(lookahead) == .NoSpaceOpenRound) {
        lookahead += 1;
    } else if (self.peekN(lookahead) == .Dot and self.peekN(lookahead + 1) == .NoSpaceOpenRound) {
        lookahead += 2;
    } else if (self.peekN(lookahead) == .Dot and self.peekN(lookahead + 1) == .OpenCurly) {
        lookahead += 2;
        expected_close = .CloseCurly;
    } else {
        return false;
    }

    const close = self.bracket_matches.any[self.pos + lookahead - 1];
    if (close == no_bracket_match) return false;
    const closing_tok = self.tok_buf.tokens.items(.tag)[close];
    lookahead = close - self.pos + 1;

    if (closing_tok != expected_close) {
        return false;
    }

    return self.peekN(lookahead) == .OpAssign;
}

const ExprParentKind = enum(u16) {
    statement_expr_body = 0x012d,
    statement_decl_body = 0x7b91,
    statement_var_body = 0x3e07,
    statement_expect_body = 0xc5a3,
    statement_for_expr = 0x56f9,
    statement_for_body = 0x9a4b,
    statement_while_cond = 0x21d6,
    statement_while_body = 0xef35,
    statement_crash_body = 0x6c82,
    statement_dbg_body = 0xb04d,
    statement_return_body = 0x18f7,
    expr_unary = 0xd291,
    expr_binary_rhs = 0x4b3c,
    expr_collection_item = 0x8375,
    expr_pipe_rhs = 0x6c71,
    expr_pipe_rhs_requires_method = 0xa4c8,
    expr_pipe_rhs_method_call = 0x31ef,
    expr_pipe_inner = 0x9a24,
    expr_record_ext = 0xf61a,
    expr_record_field = 0x705e,
    expr_string = 0xad09,
    expr_if = 0x39c4,
    expr_if_then = 0xc817,
    expr_if_else = 0x5a2e,
    expr_match = 0x96d3,
    expr_match_guard = 0x0f6b,
    expr_match_body = 0xe148,
    expr_dbg = 0x68b5,
    expr_crash = 0x23a1,
    expr_return = 0xf86e,
    expr_for_list = 0xb739,
    expr_for_body = 0x247c,
    expr_lambda_body = 0xdca0,
    type_record_field_default = 0x61f2,
};

const PatternParentKind = enum(u16) {
    statement_for_pattern = 0x19a4,
    statement_destructure_pattern = 0xe03b,
    expr_for_pattern = 0x4771,
    expr_lambda_args = 0x8c26,
    expr_match_pattern = 0x2fb8,
    pattern_root = 0xb55d,
    pattern_tag_args = 0x60e2,
    pattern_list = 0xd914,
    pattern_tuple = 0x0a7f,
    pattern_record_field = 0x93c8,
};

const TypeParentKind = enum(u16) {
    statement_type_after_anno = 0x34c9,
    statement_type_decl_anno = 0xae12,
    where_clause_type = 0x057d,
    where_clause_alias = 0x9c31,
    type_apply = 0xc6e0,
    type_paren_item = 0x718b,
    type_paren_fn_ret = 0x2d44,
    type_zero_arg_fn_ret = 0xf93a,
    type_record_ext = 0x8b07,
    type_record_field = 0x105e,
    type_tag_union_ext = 0xdb95,
    type_tag_union_item = 0x4fa1,
    type_fn_arg = 0x670c,
    type_fn_ret = 0xb2f6,
};

const WhereParentKind = enum(u16) {
    where_statement_type_anno = 0x3b6d,
    where_statement_type_decl = 0xc028,
    where_statement_where_alias = 0x6ef4,
};

const StatementParentKind = enum(u16) {
    statement_type_associated_statement = 0x72a9,
};

const AssociatedParentKind = enum(u16) {
    statement_type_decl_associated = 0x4d31,
};

fn enterDeclScope(
    self: *Parser,
    kind: DeclIndex.ScopeKind,
    owner: DeclIndex.ScopeOwner,
    region: AST.TokenizedRegion,
) std.mem.Allocator.Error!DeclIndex.ScopeIdx {
    const scope_idx = try self.decl_index.enterScope(kind, owner, .{
        .start = region.start,
        .end = region.end,
    });
    if (kind == .associated) self.decl_index.setScopeOwnerTypePath(scope_idx, self.currentTypePath());
    while (self.scope_pending_annos.items.len <= @backingInt(scope_idx)) {
        try self.scope_pending_annos.append(self.gpa, .none);
    }
    return scope_idx;
}

fn exitDeclScope(
    self: *Parser,
    scope_idx: DeclIndex.ScopeIdx,
    region: AST.TokenizedRegion,
) std.mem.Allocator.Error!void {
    self.scope_pending_annos.items[@backingInt(scope_idx)] = .none;
    try self.decl_index.exitScope(scope_idx, .{
        .start = region.start,
        .end = region.end,
    });
}

fn currentPendingAnno(self: *Parser) ?*OptionalDecl {
    const scope_idx = self.decl_index.currentScope() orelse return null;
    return &self.scope_pending_annos.items[@backingInt(scope_idx)];
}

fn currentTypePath(self: *const Parser) ?DeclIndex.TypePathIdx {
    if (self.type_path_stack.items.len <= self.type_path_stack_visible_start) return null;
    return self.type_path_stack.items[self.type_path_stack.items.len - 1];
}

fn currentAssociatedOwnerPath(self: *const Parser) ?DeclIndex.TypePathIdx {
    const scope_idx = self.decl_index.currentScope() orelse return null;
    const scope = self.decl_index.scopes.items[@backingInt(scope_idx)];
    if (scope.kind != .associated) return null;
    return scope.owner_type_path.get();
}

fn tokenIdentsEqual(self: *Parser, a: ?Token.Idx, b: ?Token.Idx) bool {
    const a_tok = a orelse return false;
    const b_tok = b orelse return false;
    const a_ident = self.tok_buf.resolveIdentifier(a_tok) orelse return false;
    const b_ident = self.tok_buf.resolveIdentifier(b_tok) orelse return false;
    return a_ident.eql(b_ident);
}

fn recordStatementDecl(
    self: *Parser,
    statement_idx: AST.Statement.Idx,
    statement: AST.Statement,
    type_dependencies: DeclIndex.Span,
    type_path: ?DeclIndex.TypePathIdx,
) std.mem.Allocator.Error!void {
    const scope_idx = self.decl_index.currentScope() orelse return;
    const owner_type_path = self.currentAssociatedOwnerPath();

    var record = switch (statement) {
        .decl => |decl| blk: {
            const name_tok = self.store.patternIdentToken(decl.pattern);
            const value_form: DeclIndex.ValueDeclForm, const value_arity: u32 = if (self.store.exprLambdaArity(decl.body)) |arity|
                .{ .lambda, arity }
            else
                .{ .none, 0 };
            break :blk DeclIndex.Decl{
                .scope = scope_idx,
                .statement = @backingInt(statement_idx),
                .kind = .value,
                .value_form = value_form,
                .value_arity = value_arity,
                .name_tok = .of(name_tok),
                .owner_type_path = .of(owner_type_path),
                .pattern = .some(@backingInt(decl.pattern)),
                .anno = .none,
                .region = .{ .start = decl.region.start, .end = decl.region.end },
            };
        },
        .@"var" => |v| DeclIndex.Decl{
            .scope = scope_idx,
            .statement = @backingInt(statement_idx),
            .kind = .var_decl,
            .name_tok = .some(v.name),
            .owner_type_path = .of(owner_type_path),
            .pattern = .none,
            .anno = .none,
            .region = .{ .start = v.region.start, .end = v.region.end },
        },
        .import => |i| blk: {
            const module_name = try self.importModulePathIdent(i.target);
            const binding_tok = i.alias_tok orelse i.target.lastToken();
            try self.decl_index.addImport(.{
                .module_name = module_name,
                .file_binding = if (self.decl_index.scopes.items[@backingInt(scope_idx)].kind == .module) self.tok_buf.resolveIdentifier(binding_tok) else null,
                .qualifier = if (i.target.qualifier_tok) |qualifier_tok| self.tok_buf.resolveIdentifier(qualifier_tok) else null,
                .origin = @fromBackingInt(@intCast(@backingInt(i.target.origin))),
                .base = @fromBackingInt(@intCast(@backingInt(i.target.base))),
                .parent_count = i.target.parent_count,
                .nested_type_path = try self.nestedImportPathIdent(i.target),
                .region = .{ .start = i.region.start, .end = i.region.end },
            });
            break :blk DeclIndex.Decl{
                .scope = scope_idx,
                .statement = @backingInt(statement_idx),
                .kind = .import,
                .name_tok = .some(binding_tok),
                .pattern = .none,
                .anno = .none,
                .region = .{ .start = i.region.start, .end = i.region.end },
            };
        },
        .file_import => |fi| DeclIndex.Decl{
            .scope = scope_idx,
            .statement = @backingInt(statement_idx),
            .kind = .file_import,
            .name_tok = .some(fi.name_tok),
            .pattern = .none,
            .anno = .none,
            .region = .{ .start = fi.region.start, .end = fi.region.end },
        },
        .type_decl => |td| blk: {
            const header = self.store.getTypeHeader(td.header) catch break :blk null;
            const kind: DeclIndex.DeclKind = switch (td.kind) {
                .alias => .type_alias,
                .nominal => .nominal,
                .@"opaque" => .@"opaque",
                .where_alias => .where_alias,
            };
            break :blk DeclIndex.Decl{
                .scope = scope_idx,
                .statement = @backingInt(statement_idx),
                .kind = kind,
                .name_tok = .some(header.name),
                .owner_type_path = .of(owner_type_path),
                .type_path = .of(type_path),
                .pattern = .none,
                .anno = .some(@backingInt(td.anno)),
                .associated_scope = .of(if (td.associated) |assoc| assoc.scope else null),
                .type_dependencies = type_dependencies,
                .region = .{ .start = td.region.start, .end = td.region.end },
            };
        },
        .type_anno => |ta| DeclIndex.Decl{
            .scope = scope_idx,
            .statement = @backingInt(statement_idx),
            .kind = if (ta.is_var) .var_anno else .value_anno,
            .name_tok = .some(ta.name),
            .owner_type_path = .of(owner_type_path),
            .pattern = .none,
            .anno = .some(@backingInt(ta.anno)),
            .region = .{ .start = ta.region.start, .end = ta.region.end },
        },
        .expr,
        .crash,
        .dbg,
        .expect,
        .@"for",
        .@"while",
        .@"return",
        .@"break",
        .@"continue",
        .malformed,
        => null,
    } orelse {
        if (self.currentPendingAnno()) |pending| pending.* = .none;
        return;
    };

    if (record.name_tok.get()) |name_tok| {
        record.name_ident = self.tok_buf.resolveIdentifier(name_tok) orelse .NONE;
    }

    const decl_idx = try self.decl_index.addDecl(record);
    if (std.meta.activeTag(statement) == .import) {
        const import_stmt = statement.import;
        if (!import_stmt.target.hasNestedTypes()) {
            if (record.nameIdent()) |alias_ident| {
                try self.decl_index.addImportAliasDecl(scope_idx, alias_ident, decl_idx);
            }
        }
    }
    if (record.kind == .value_anno or record.kind == .var_anno) {
        if (self.currentPendingAnno()) |pending| pending.* = .some(decl_idx);
        return;
    }

    if (record.kind == .value or record.kind == .var_decl) {
        if (self.currentPendingAnno()) |pending| {
            if (pending.get()) |anno_idx| {
                const anno = self.decl_index.decls.items[@backingInt(anno_idx)];
                const kinds_match = (record.kind == .value and anno.kind == .value_anno) or
                    (record.kind == .var_decl and anno.kind == .var_anno);
                if (kinds_match and self.tokenIdentsEqual(anno.name_tok.get(), record.name_tok.get())) {
                    self.decl_index.pairAnnotation(anno_idx, decl_idx);
                }
            }
            pending.* = .none;
        }
        return;
    }

    if (self.currentPendingAnno()) |pending| pending.* = .none;
}

fn addStatement(self: *Parser, statement: AST.Statement) std.mem.Allocator.Error!AST.Statement.Idx {
    return try self.addStatementWithTypeDependencies(statement, DeclIndex.Span.empty());
}

inline fn addDeclStatement(
    self: *Parser,
    pattern: AST.Pattern.Idx,
    body: AST.Expr.Idx,
    region: AST.TokenizedRegion,
) std.mem.Allocator.Error!AST.Statement.Idx {
    const idx = try self.store.addStatement(.{ .decl = .{
        .pattern = pattern,
        .body = body,
        .region = region,
    } });
    try self.recordValueDecl(idx, pattern, body, region);
    return idx;
}

fn recordValueDecl(
    self: *Parser,
    statement_idx: AST.Statement.Idx,
    pattern_idx: AST.Pattern.Idx,
    body_idx: AST.Expr.Idx,
    region: AST.TokenizedRegion,
) std.mem.Allocator.Error!void {
    const scope_idx = self.decl_index.currentScope() orelse return;
    const owner_type_path = self.currentAssociatedOwnerPath();

    const name_tok = self.store.patternIdentToken(pattern_idx);
    const value_form: DeclIndex.ValueDeclForm, const value_arity: u32 = if (self.store.exprLambdaArity(body_idx)) |arity|
        .{ .lambda, arity }
    else
        .{ .none, 0 };

    var record = DeclIndex.Decl{
        .scope = scope_idx,
        .statement = @backingInt(statement_idx),
        .kind = .value,
        .value_form = value_form,
        .value_arity = value_arity,
        .name_tok = .of(name_tok),
        .owner_type_path = .of(owner_type_path),
        .pattern = .some(@backingInt(pattern_idx)),
        .anno = .none,
        .region = .{ .start = region.start, .end = region.end },
    };

    if (record.name_tok.get()) |tok| {
        record.name_ident = self.tok_buf.resolveIdentifier(tok) orelse .NONE;
    }

    const decl_idx = try self.decl_index.addDecl(record);
    // Only a module-scope declaration is referenced ahead of itself: a block
    // resolves names in order, and an associated block rejects destructuring
    // declarations.
    if (name_tok == null and self.decl_index.scopes.items[@backingInt(scope_idx)].kind == .module) {
        try self.recordDestructuredValueNames(scope_idx, decl_idx, pattern_idx);
    }
    if (self.currentPendingAnno()) |pending| {
        if (pending.get()) |anno_idx| {
            const anno = self.decl_index.decls.items[@backingInt(anno_idx)];
            if (anno.kind == .value_anno and self.tokenIdentsEqual(anno.name_tok.get(), record.name_tok.get())) {
                self.decl_index.pairAnnotation(anno_idx, decl_idx);
            }
        }
        pending.* = .none;
    }
}

/// Register every name a destructuring declaration pattern binds as a value
/// the declaration declares, so that each resolves like a plainly named
/// declaration when referenced ahead of it.
///
/// Only names canonicalization binds are registered, because a reference to a
/// registered name waits for its binder. Canonicalization reports and drops
/// each of these, so none of them binds a name:
/// - a record pattern field whose label an earlier field of the same pattern
///   already has, with every name its sub-pattern contains
/// - a list rest after the first rest of its list, and a rest outside a list
/// - an `as` whose inner pattern is malformed, in parentheses or not
/// - a string pattern capture directly after another capture
///
/// The walk is an explicit worklist (zero-recursion policy).
fn recordDestructuredValueNames(
    self: *Parser,
    scope_idx: DeclIndex.ScopeIdx,
    decl_idx: DeclIndex.DeclIdx,
    root: AST.Pattern.Idx,
) std.mem.Allocator.Error!void {
    const pending = &self.destructured_patterns;
    pending.clearRetainingCapacity();
    try pending.append(self.gpa, root);
    while (pending.pop()) |pattern_idx| {
        switch (self.store.getPattern(pattern_idx)) {
            .ident => |p| try self.addDeclValueName(scope_idx, decl_idx, p.ident_tok),
            .as => |p| {
                if (self.patternIsMalformed(p.pattern)) continue;
                try self.addDeclValueName(scope_idx, decl_idx, p.name);
                try pending.append(self.gpa, p.pattern);
            },
            .record => |p| {
                const labels = &self.destructured_field_labels;
                labels.clearRetainingCapacity();
                for (self.store.patternRecordFieldSlice(p.fields)) |field_idx| {
                    const field = self.store.getPatternRecordField(field_idx);
                    if (field.name) |name| {
                        if (self.tok_buf.resolveIdentifier(name)) |label| {
                            if ((try labels.getOrPut(label)).found_existing) continue;
                        }
                    }
                    if (field.value) |value| {
                        try pending.append(self.gpa, value);
                    } else if (field.name) |name| {
                        // A punned label (not a `..rest` binder) spelled like a
                        // `var` never declares a new name: it either assigns a
                        // `var` already in scope or is rejected.
                        if (field.rest or !self.isVarSpelledName(name)) {
                            try self.addDeclValueName(scope_idx, decl_idx, name);
                        }
                    }
                }
            },
            .list => |p| {
                var has_rest = false;
                for (self.store.patternSlice(p.patterns)) |item| {
                    const item_pattern = self.store.getPattern(item);
                    if (item_pattern != .list_rest) {
                        try pending.append(self.gpa, item);
                        continue;
                    }
                    if (has_rest) continue;
                    has_rest = true;
                    if (item_pattern.list_rest.name) |name| try self.addDeclValueName(scope_idx, decl_idx, name);
                }
            },
            .tag => |p| {
                for (self.store.patternSlice(p.args)) |arg| try pending.append(self.gpa, arg);
            },
            .tuple => |p| {
                for (self.store.patternSlice(p.patterns)) |item| try pending.append(self.gpa, item);
            },
            .string => |p| {
                for (self.store.patternStringPartSlice(p.parts)) |part_idx| {
                    switch (self.store.getPatternStringPart(part_idx)) {
                        .text => {},
                        .capture => |capture| {
                            if (capture.unreachable_after_capture) continue;
                            if (capture.name) |name| try self.addDeclValueName(scope_idx, decl_idx, name);
                        },
                    }
                }
            },
            // A `var` binder is rejected outside a block, where names are not
            // referenced ahead of their declaration, and alternatives are
            // rejected in a declaration pattern, so neither binds a name here.
            // A rest reaches this switch only outside a list, where it is rejected.
            .list_rest,
            .var_ident,
            .alternatives,
            .int,
            .frac,
            .typed_int,
            .typed_frac,
            .single_quote,
            .underscore,
            .malformed,
            => {},
        }
    }
}

/// Whether a pattern is malformed. Canonicalization reads a single pattern in
/// parentheses, which parses as a tuple of one item, as that pattern.
fn patternIsMalformed(self: *const Parser, root: AST.Pattern.Idx) bool {
    var pattern = self.store.getPattern(root);
    while (pattern == .tuple) {
        const items = self.store.patternSlice(pattern.tuple.patterns);
        if (items.len != 1) return false;
        pattern = self.store.getPattern(items[0]);
    }
    return pattern == .malformed;
}

fn addDeclValueName(
    self: *Parser,
    scope_idx: DeclIndex.ScopeIdx,
    decl_idx: DeclIndex.DeclIdx,
    name_tok: Token.Idx,
) std.mem.Allocator.Error!void {
    const ident = self.tok_buf.resolveIdentifier(name_tok) orelse return;
    try self.decl_index.addValueName(scope_idx, ident, decl_idx);
}

fn addStatementWithTypeDependencies(
    self: *Parser,
    statement: AST.Statement,
    type_dependencies: DeclIndex.Span,
) std.mem.Allocator.Error!AST.Statement.Idx {
    const idx = try self.store.addStatement(statement);
    try self.recordStatementDecl(idx, statement, type_dependencies, null);
    return idx;
}

fn addTypeDeclStatement(
    self: *Parser,
    statement: AST.Statement,
    type_dependencies: DeclIndex.Span,
    type_path: ?DeclIndex.TypePathIdx,
) std.mem.Allocator.Error!AST.Statement.Idx {
    const idx = try self.store.addStatement(statement);
    try self.recordStatementDecl(idx, statement, type_dependencies, type_path);
    return idx;
}

fn tokenText(self: *const Parser, token: Token.Idx) []const u8 {
    const region = self.tok_buf.resolve(token);
    return self.tok_buf.env.source[region.start.offset..region.end.offset];
}

/// Reports a package shorthand whose name is spelled like a `var` (`$name`,
/// or `_$name` for an unused one). This is a naming rule only: the parse
/// continues as if the name were spelled normally.
fn reportVarSpelledPackageName(self: *Parser, token: Token.Idx) std.mem.Allocator.Error!void {
    try self.reportVarSpelledName(token, .package_name_cannot_be_var);
}

/// Reports a method or module member name after `.` that is spelled like a
/// `var`. The parse continues as if the name were spelled normally.
fn reportVarSpelledDotName(self: *Parser, token: Token.Idx) std.mem.Allocator.Error!void {
    try self.reportVarSpelledName(token, .dot_name_cannot_be_var);
}

fn reportVarSpelledName(self: *Parser, token: Token.Idx, tag: AST.Diagnostic.Tag) std.mem.Allocator.Error!void {
    if (self.isVarSpelledName(token)) {
        try self.pushDiagnostic(tag, .{ .start = token, .end = token + 1 });
    }
}

/// Whether an identifier token is spelled like a `var`: `$name`, or `_$name`
/// for an unused one.
fn isVarSpelledName(self: *const Parser, token: Token.Idx) bool {
    const ident = self.tok_buf.resolveIdentifier(token) orelse return false;
    const text = self.tok_buf.env.getIdent(ident);
    return std.mem.startsWith(u8, text, "$") or std.mem.startsWith(u8, text, "_$");
}

/// Intern the source module target selected by import parsing, excluding nested
/// types. Package targets retain their qualifier; local targets retain their
/// explicit base spelling. Building from tokens keeps layout whitespace out of
/// the stored path.
fn importModulePathIdent(self: *Parser, target: AST.ImportTarget) std.mem.Allocator.Error!base.Ident.Idx {
    const path = &self.import_path;
    path.clearRetainingCapacity();

    if (target.origin == .package) {
        try path.appendSlice(self.gpa, self.tokenText(target.qualifier_tok.?));
        try path.append(self.gpa, '.');
        const raw = self.tokenText(target.module_name_tok);
        try path.appendSlice(self.gpa, if (raw.len > 0 and raw[0] == '.') raw[1..] else raw);
    } else {
        switch (target.base) {
            .importer => if (target.start_tok != target.path_start_tok) try path.appendSlice(self.gpa, "./"),
            .package_root => try path.append(self.gpa, '/'),
            .parent => for (0..target.parent_count) |_| try path.appendSlice(self.gpa, "../"),
        }

        const tags = self.tok_buf.tokens.items(.tag);
        var tok = target.path_start_tok;
        var need_separator = false;
        while (tok <= target.module_name_tok) : (tok += 1) {
            const tag = tags[tok];
            if (tag == .UpperIdent or tag == .LowerIdent or tag == .NoSpaceDotUpperIdent or tag == .DotUpperIdent) {
                if (need_separator) try path.append(self.gpa, '/');
                const raw = self.tokenText(tok);
                try path.appendSlice(self.gpa, if (raw.len > 0 and raw[0] == '.') raw[1..] else raw);
                need_separator = true;
            }
        }
    }

    return try self.tok_buf.env.insertIdent(self.gpa, base.Ident.for_text(path.items));
}

fn nestedImportPathIdent(self: *Parser, target: AST.ImportTarget) std.mem.Allocator.Error!?base.Ident.Idx {
    const start = target.nested_start_tok orelse return null;
    const path = &self.import_path;
    path.clearRetainingCapacity();
    for (0..target.nested_len) |offset| {
        if (offset != 0) try path.append(self.gpa, '.');
        const raw = self.tokenText(start + @as(Token.Idx, @intCast(offset)));
        try path.appendSlice(self.gpa, if (raw.len > 0 and raw[0] == '.') raw[1..] else raw);
    }
    return try self.tok_buf.env.insertIdent(self.gpa, base.Ident.for_text(path.items));
}

fn recordPackageHeaderModules(self: *Parser, exposes: AST.ExposedItem.Span) std.mem.Allocator.Error!void {
    for (self.store.exposedItemSlice(exposes)) |exposed_idx| {
        const exposed = self.store.getExposedItem(exposed_idx);
        const name_token: Token.Idx, const region: AST.TokenizedRegion = switch (exposed) {
            .upper_ident => |ui| .{ firstQualifierOrFinal(&self.store, ui.qualifiers, ui.ident), ui.region },
            .upper_ident_star => |ui| .{ firstQualifierOrFinal(&self.store, ui.qualifiers, ui.ident), ui.region },
            .lower_ident, .malformed => continue,
        };
        const module_name = self.tok_buf.resolveIdentifier(name_token) orelse continue;
        try self.decl_index.addPackageHeaderModule(module_name, .{
            .start = region.start,
            .end = region.end,
        });
    }
}

fn firstQualifierOrFinal(store: *const NodeStore, qualifiers: AST.Token.Span, final_token: Token.Idx) Token.Idx {
    const qualifier_tokens = store.tokenSlice(qualifiers);
    return if (qualifier_tokens.len > 0) @intCast(qualifier_tokens[0]) else final_token;
}

fn typeSuffixFromDeprecatedSuffix(self: *Parser, suffix: NumericLiteral.DeprecatedSuffix) std.mem.Allocator.Error!?AST.LiteralTypeSuffix {
    const type_name = suffix.newTypeName() orelse return null;
    return .{ .deprecated_builtin = try self.tok_buf.env.insertIdent(self.gpa, base.Ident.for_text(type_name)) };
}

/// Parses the type suffix following a literal: its first `.Upper` segment,
/// which the caller has already checked for, and every adjacent `.Upper`
/// segment after it, as in `0x05080a.Gui.Color`.
fn parseLiteralTypeSuffix(self: *Parser) std.mem.Allocator.Error!AST.LiteralTypeSuffix {
    const scratch_top = self.store.scratchTop(Token);
    var final_token = self.pos;
    self.advance();

    while (self.peek() == .NoSpaceDotUpperIdent) {
        try self.store.addScratch(Token, final_token);
        final_token = self.pos;
        self.advance();
    }

    return .{ .path = .{
        .qualifiers = try self.store.spanFrom(Token, scratch_top),
        .final_token = final_token,
    } };
}

fn parseOptionalLiteralTypeSuffix(self: *Parser) std.mem.Allocator.Error!?AST.LiteralTypeSuffix {
    if (self.peek() != .NoSpaceDotUpperIdent) return null;
    return try self.parseLiteralTypeSuffix();
}

/// A number token's stored literal and the deprecated suffix it was spelled with.
const NumberLiteral = struct {
    literal: NumericLiteral.Idx,
    deprecated_suffix: NumericLiteral.DeprecatedSuffix,
};

/// Record the numeric literal of the `Int` or `Float` token at `token`. The
/// tokenizer's record supplies the facts when it is exact; otherwise they
/// are derived from the token's text.
fn addNumberLiteral(self: *Parser, token: Token.Idx, kind: NumericLiteral.Kind) std.mem.Allocator.Error!NumberLiteral {
    const scanned = self.tok_buf.scannedNumber(token);
    if (scanned.flags.exact) {
        return .{
            .literal = try self.store.addScannedNumericLiteral(scanned, kind),
            .deprecated_suffix = scanned.suffix,
        };
    }
    const split = NumericLiteral.splitSource(self.tokenText(token), kind);
    return .{
        .literal = try self.store.addNumericLiteral(split, kind),
        .deprecated_suffix = split.deprecated_suffix,
    };
}

fn pushDeprecatedNumberSuffixDiagnostic(self: *Parser, suffix: NumericLiteral.DeprecatedSuffix, region: AST.TokenizedRegion) std.mem.Allocator.Error!void {
    if (suffix != .none) {
        try self.pushDiagnostic(.deprecated_number_suffix, region);
    }
}

/// add a diagnostic error
pub fn pushDiagnostic(self: *Parser, tag: AST.Diagnostic.Tag, region: AST.TokenizedRegion) std.mem.Allocator.Error!void {
    if (self.diagnostics.items.len < MAX_PARSE_DIAGNOSTICS) {
        try self.diagnostics.append(self.gpa, .{ .tag = tag, .region = region });
    }
}
/// add a malformed token
pub fn pushMalformed(self: *Parser, comptime T: type, tag: AST.Diagnostic.Tag, start: TokenIdx) std.mem.Allocator.Error!T {
    const pos = self.pos;

    if (self.peek() != .EndOfFile) {
        self.advance(); // TODO: find a better point to advance to
    }

    // Create a diagnostic region that points to the problematic token
    // If the parser has moved too far from the start, use the start token for better error location
    const diagnostic_start = if (self.pos > start and (self.pos - start) > 2) start else @min(pos, self.pos);
    const diagnostic_end = if (self.pos > start and (self.pos - start) > 2) start + 1 else @max(pos, self.pos);
    // If start equals end, make it a single-token region
    const diagnostic_region = AST.TokenizedRegion{
        .start = diagnostic_start,
        .end = if (diagnostic_start == diagnostic_end) diagnostic_start + 1 else diagnostic_end,
    };

    // AST node should span the entire malformed expression
    return try self.addMalformedNode(T, tag, diagnostic_region, .{ .start = start, .end = self.pos });
}

/// Report a malformed construct at an explicit token.
///
/// The diagnostic covers exactly the token at `error_pos`, and the malformed
/// node spans from `node_start`, the construct's first token, to wherever the
/// parser ends up after stepping past the token it is on.
fn pushMalformedAt(
    self: *Parser,
    comptime T: type,
    tag: AST.Diagnostic.Tag,
    node_start: TokenIdx,
    error_pos: TokenIdx,
) std.mem.Allocator.Error!T {
    if (self.peek() != .EndOfFile) {
        self.advance();
    }

    return try self.addMalformedNode(
        T,
        tag,
        .{ .start = error_pos, .end = error_pos + 1 },
        .{ .start = node_start, .end = self.pos },
    );
}

/// Record a diagnostic and return a malformed node for it. Past the
/// diagnostic limit, nothing is recorded and every call returns one shared
/// malformed node.
fn addMalformedNode(
    self: *Parser,
    comptime T: type,
    tag: AST.Diagnostic.Tag,
    diagnostic_region: AST.TokenizedRegion,
    node_region: AST.TokenizedRegion,
) std.mem.Allocator.Error!T {
    if (self.diagnostics.items.len < MAX_PARSE_DIAGNOSTICS) {
        try self.diagnostics.append(self.gpa, .{
            .tag = tag,
            .region = diagnostic_region,
        });

        return try self.store.addMalformed(T, tag, node_region);
    } else {
        // Return a cached malformed node to avoid creating excessive nodes after the diagnostic limit.
        if (self.cached_malformed_node == null) {
            const nid = try self.store.nodes.append(self.gpa, .{
                .tag = .malformed,
                .main_token = 0,
                .data = .{ .lhs = @backingInt(AST.Diagnostic.Tag.expr_unexpected_token), .rhs = 0 },
                .region = node_region,
            });
            self.cached_malformed_node = nid;
        }
        // Cast the cached node to the requested type
        return @fromBackingInt(@intCast(@backingInt(self.cached_malformed_node.?)));
    }
}

fn recoverMalformedTypeDeclLine(self: *Parser, start: TokenIdx) void {
    const source = self.tok_buf.env.source;
    const start_region = self.tok_buf.resolve(start);
    const statement_start_end: usize = @intCast(start_region.end.offset);

    while (self.peek() != .EndOfFile and self.peek() != .CloseCurly) {
        const current_region = self.tok_buf.resolve(self.pos);
        const current_start: usize = @intCast(current_region.start.offset);
        if (current_start > statement_start_end and
            std.mem.findScalar(u8, source[statement_start_end..current_start], '\n') != null)
        {
            return;
        }
        self.advance();
    }
}

noinline fn malformedWhereAliasMissingColon(self: *Parser, start: TokenIdx) std.mem.Allocator.Error!AST.Statement.Idx {
    const diagnostic_pos = self.pos - 1;
    try self.pushDiagnostic(.where_alias_expected_colon, .{ .start = diagnostic_pos, .end = self.pos });
    self.recoverMalformedTypeDeclLine(start);
    return try self.store.addMalformed(AST.Statement.Idx, .where_alias_expected_colon, .{ .start = start, .end = self.pos });
}

/// parse a `.roc` module
///
/// the tokens are provided at Parser initialisation
pub fn runFile(self: *Parser) std.mem.Allocator.Error!void {
    const trace = tracy.trace(@src());
    defer trace.end();

    self.store.emptyScratch();

    const module_scope = try self.enterDeclScope(.module, .file, AST.TokenizedRegion.empty());
    try self.store.addFile(.{
        .header = undefined,
        .statements = AST.Statement.Span{ .span = base.DataSpan.empty() },
        .scope = module_scope,
        .region = AST.TokenizedRegion.empty(),
    });

    const header = try self.parseHeaderTokens();
    const scratch_top = self.store.scratchTop(AST.Statement);

    while (self.peek() != .EndOfFile) {
        const statement = try self.runTopLevelStatement();
        try self.store.addScratch(AST.Statement, statement);
    }

    const file_region = AST.TokenizedRegion{ .start = 0, .end = @intCast(self.tok_buf.tokens.len - 1) };
    try self.exitDeclScope(module_scope, file_region);
    try self.store.addFile(.{
        .header = header,
        .statements = try self.store.spanFrom(AST.Statement, scratch_top),
        .scope = module_scope,
        .region = file_region,
    });
}

/// Parse a Roc file header.
pub fn runHeader(self: *Parser) std.mem.Allocator.Error!AST.Header.Idx {
    const trace = tracy.trace(@src());
    defer trace.end();

    return try self.parseHeaderTokens();
}

fn parseExposedItemTokens(self: *Parser) std.mem.Allocator.Error!AST.ExposedItem.Idx {
    const start = self.pos;
    if (self.peek() == .LowerIdent) {
        var as: ?TokenIdx = null;
        if (self.peekNext() == .KwAs) {
            self.advance();
            self.advance();
            as = self.pos;
            self.expect(.LowerIdent) catch {
                return try self.pushMalformed(AST.ExposedItem.Idx, .expected_lower_name_after_exposed_item_as, start);
            };
        } else {
            self.advance();
        }
        return try self.store.addExposedItem(.{ .lower_ident = .{
            .region = .{ .start = start, .end = self.pos },
            .ident = start,
            .qualifiers = .{ .span = base.DataSpan.empty() },
            .as = as,
        } });
    }
    if (self.peek() == .UpperIdent) {
        var as: ?TokenIdx = null;
        const qual_result = try self.readQualificationChain(.all_segments);
        self.pos = qual_result.final_token + 1;
        const ident = qual_result.final_token;
        const is_lower = self.tok_buf.tokens.items(.tag)[ident] == .LowerIdent;
        if (self.peek() == .KwAs) {
            self.advance();
            as = self.pos;
            if (is_lower) {
                if (self.peek() == .LowerIdent or self.peek() == .UpperIdent) {
                    self.advance();
                } else {
                    return try self.pushMalformed(AST.ExposedItem.Idx, .expected_lower_name_after_exposed_item_as, start);
                }
            } else {
                self.expect(.UpperIdent) catch {
                    return try self.pushMalformed(AST.ExposedItem.Idx, .expected_upper_name_after_exposed_item_as, start);
                };
            }
        } else if (self.peek() == .DotStar) {
            self.advance();
            return try self.store.addExposedItem(.{ .upper_ident_star = .{
                .region = .{ .start = start, .end = self.pos },
                .ident = ident,
                .qualifiers = qual_result.qualifiers,
            } });
        }
        if (is_lower) {
            return try self.store.addExposedItem(.{ .lower_ident = .{
                .region = .{ .start = start, .end = self.pos },
                .ident = ident,
                .qualifiers = qual_result.qualifiers,
                .as = as,
            } });
        } else {
            return try self.store.addExposedItem(.{ .upper_ident = .{
                .region = .{ .start = start, .end = self.pos },
                .ident = ident,
                .qualifiers = qual_result.qualifiers,
                .as = as,
            } });
        }
    }
    return try self.pushMalformed(AST.ExposedItem.Idx, .exposed_item_unexpected_token, start);
}

fn parseStringExprTokens(self: *Parser) std.mem.Allocator.Error!AST.Expr.Idx {
    std.debug.assert(self.peek() == .StringStart);
    return try self.runExprRoot(0);
}

fn parseRecordFieldTokens(self: *Parser) std.mem.Allocator.Error!AST.RecordField.Idx {
    const start = self.pos;
    self.expect(.LowerIdent) catch {
        return try self.pushMalformed(AST.RecordField.Idx, .expected_expr_record_field_name, start);
    };
    try self.reportVarSpelledPackageName(start);
    const name = start;
    var value: AST.RecordField.Value = .punned;
    if (self.peek() == .OpColon) {
        self.advance();
        value = .{ .supplied = try self.runExprRoot(0) };
    }
    return try self.store.addRecordField(.{
        .name = name,
        .value = value,
        .region = .{ .start = start, .end = self.pos },
    });
}

fn parseTypeIdentToken(self: *Parser) std.mem.Allocator.Error!AST.TypeAnno.Idx {
    const tag = self.peek();
    std.debug.assert(tag == .LowerIdent or tag == .NamedUnderscore or tag == .Underscore);
    const tok = self.pos;
    self.advance();
    const region = AST.TokenizedRegion{ .start = tok, .end = self.pos };
    return try self.store.addTypeAnno(if (tag == .LowerIdent)
        .{ .ty_var = .{ .region = region, .tok = tok } }
    else if (tag == .NamedUnderscore)
        .{ .underscore_type_var = .{ .region = region, .tok = tok } }
    else
        .{ .underscore = .{ .region = region } });
}

/// Which token tag opens the header's name. Where alias headers are named by a
/// dotted upper ident (`a.Sortable`), every other type header by a bare one.
const TypeHeaderNameTag = enum { upper_ident, dotted_upper_ident };

fn parseTypeHeaderTokens(self: *Parser, name_tag: TypeHeaderNameTag) std.mem.Allocator.Error!AST.TypeHeader.Idx {
    const start = self.pos;
    switch (name_tag) {
        .upper_ident => std.debug.assert(self.peek() == .UpperIdent),
        .dotted_upper_ident => std.debug.assert(self.peek() == .NoSpaceDotUpperIdent or self.peek() == .DotUpperIdent),
    }
    self.advance();
    const open_tok = self.peek();
    if (open_tok != .NoSpaceOpenRound and open_tok != .OpenRound) {
        return try self.store.addTypeHeader(.{
            .name = start,
            .args = .{ .span = .{ .start = 0, .len = 0 } },
            .region = .{ .start = start, .end = self.pos },
        });
    }
    self.advance();
    const scratch_top = self.store.scratchTop(AST.TypeAnno);
    while (self.peek() != .CloseRound and self.peek() != .EndOfFile) {
        const arg_tag = self.peek();
        if (arg_tag != .LowerIdent and arg_tag != .NamedUnderscore and arg_tag != .Underscore) {
            @branchHint(.unlikely);
            const invalid_pos = self.pos;
            try self.pushDiagnostic(.invalid_type_arg, .{ .start = invalid_pos, .end = invalid_pos + 1 });
            self.store.clearScratchFrom(AST.TypeAnno, scratch_top);
            return try self.store.addMalformed(AST.TypeHeader.Idx, .invalid_type_arg, .{ .start = start, .end = self.pos });
        }
        try self.store.addScratch(AST.TypeAnno, try self.parseTypeIdentToken());
        if (!self.consumeComma()) {
            break;
        }
    }
    if (self.peek() != .CloseRound) {
        self.store.clearScratchFrom(AST.TypeAnno, scratch_top);
        return try self.pushMalformed(AST.TypeHeader.Idx, .expected_ty_anno_close_round_or_comma, start);
    }
    const layout = self.directCollectionLayout();
    self.advance();
    const args = try self.store.spanFrom(AST.TypeAnno, scratch_top);
    const header = try self.store.addTypeHeader(.{
        .name = start,
        .args = args,
        .region = .{ .start = start, .end = self.pos },
    });
    self.store.setCollectionLayout(header, layout);
    return header;
}

fn parseImportStatementTokens(self: *Parser) std.mem.Allocator.Error!AST.Statement.Idx {
    const start = self.pos;
    std.debug.assert(self.peek() == .KwImport);
    self.advance();

    if (self.peek() == .StringStart) {
        self.advance();
        const path_tok = self.pos;
        self.expect(.StringPart) catch {
            return try self.pushMalformed(AST.Statement.Idx, .incomplete_import, start);
        };
        self.expect(.StringEnd) catch {
            return try self.pushMalformed(AST.Statement.Idx, .incomplete_import, start);
        };
        self.expect(.KwAs) catch {
            return try self.pushMalformed(AST.Statement.Idx, .file_import_expected_as, start);
        };
        const name_tok = self.pos;
        self.expect(.LowerIdent) catch {
            return try self.pushMalformed(AST.Statement.Idx, .file_import_expected_name, start);
        };
        self.expect(.OpColon) catch {
            return try self.pushMalformed(AST.Statement.Idx, .file_import_expected_type, start);
        };
        const type_tok = self.pos;
        self.expect(.UpperIdent) catch {
            return try self.pushMalformed(AST.Statement.Idx, .file_import_expected_type, start);
        };

        const type_text = blk: {
            const range = self.tok_buf.resolve(type_tok);
            break :blk self.tok_buf.env.source[@intCast(range.start.offset)..@intCast(range.end.offset)];
        };
        var is_bytes = false;
        if (std.mem.eql(u8, type_text, "Str")) {} else if (std.mem.eql(u8, type_text, "List")) {
            is_bytes = true;
            self.expect(.NoSpaceOpenRound) catch {
                self.expect(.OpenRound) catch {
                    return try self.pushMalformed(AST.Statement.Idx, .file_import_invalid_type, start);
                };
            };
            if (self.peek() != .UpperIdent) {
                return try self.pushMalformed(AST.Statement.Idx, .file_import_invalid_type, start);
            }
            const inner_type = blk: {
                const range = self.tok_buf.resolve(self.pos);
                break :blk self.tok_buf.env.source[@intCast(range.start.offset)..@intCast(range.end.offset)];
            };
            if (!std.mem.eql(u8, inner_type, "U8")) {
                return try self.pushMalformed(AST.Statement.Idx, .file_import_invalid_type, start);
            }
            self.advance();
            self.expect(.CloseRound) catch {
                return try self.pushMalformed(AST.Statement.Idx, .file_import_invalid_type, start);
            };
        } else {
            return try self.pushMalformed(AST.Statement.Idx, .file_import_invalid_type, start);
        }

        return try self.addStatement(.{ .file_import = .{
            .path_tok = path_tok,
            .name_tok = name_tok,
            .type_tok = type_tok,
            .is_bytes = is_bytes,
            .region = .{ .start = start, .end = self.pos },
        } });
    }

    const target_start = self.pos;
    var origin: AST.ImportOrigin = .local;
    var local_base: AST.LocalImportBase = .importer;
    var parent_count: u16 = 0;
    var qualifier: ?TokenIdx = null;
    var alias_tok: ?TokenIdx = null;

    if (self.peek() == .OpSlash) {
        local_base = .package_root;
        self.advance();
    } else if (self.peek() == .Dot and self.peekN(1) == .OpSlash) {
        self.advance();
        self.advance();
    } else {
        while (self.peek() == .DoubleDot and self.peekN(1) == .OpSlash) {
            local_base = .parent;
            parent_count = std.math.add(u16, parent_count, 1) catch {
                return try self.pushMalformed(AST.Statement.Idx, .incomplete_import, start);
            };
            self.advance();
            self.advance();
        }
    }

    const path_start = self.pos;
    if (local_base == .importer and parent_count == 0 and self.peek() == .LowerIdent and
        self.peekN(1) != .OpSlash)
    {
        origin = .package;
        qualifier = self.pos;
        self.advance();
    }

    var exposes = AST.ExposedItem.Span{ .span = base.DataSpan.empty() };
    var exposes_layout: AST.CollectionLayout = .compact;
    var module_name_tok: TokenIdx = self.pos;
    var nested_start_tok: ?TokenIdx = null;
    var nested_len: u16 = 0;

    if (origin == .package) {
        if (self.peek() != .NoSpaceDotUpperIdent and self.peek() != .DotUpperIdent) {
            return try self.pushMalformed(AST.Statement.Idx, .incomplete_import, start);
        }
        module_name_tok = self.pos;
        self.advance();
    } else {
        if (self.peek() != .UpperIdent and self.peek() != .LowerIdent) {
            return try self.pushMalformed(AST.Statement.Idx, .incomplete_import, start);
        }

        module_name_tok = self.pos;
        self.advance();
        while (self.peek() == .OpSlash) {
            self.advance();
            if (self.peek() != .UpperIdent and self.peek() != .LowerIdent) {
                return try self.pushMalformed(AST.Statement.Idx, .incomplete_import, start);
            }
            module_name_tok = self.pos;
            self.advance();
        }

        if (self.tok_buf.tokens.items(.tag)[module_name_tok] != .UpperIdent) {
            return try self.pushMalformed(AST.Statement.Idx, .incomplete_import, start);
        }
    }

    if (self.peek() == .NoSpaceDotUpperIdent or self.peek() == .DotUpperIdent) {
        nested_start_tok = self.pos;
        while (self.peek() == .NoSpaceDotUpperIdent or self.peek() == .DotUpperIdent) {
            nested_len = std.math.add(u16, nested_len, 1) catch {
                return try self.pushMalformed(AST.Statement.Idx, .incomplete_import, start);
            };
            self.advance();
        }
    }

    if (self.peek() == .KwAs) {
        self.advance();
        alias_tok = self.pos;
        self.expect(.UpperIdent) catch {
            return try self.pushMalformed(AST.Statement.Idx, .expected_upper_name_after_import_as, start);
        };
    }

    if (self.peek() == .KwExposing) {
        self.advance();
        self.expect(.OpenSquare) catch {
            return try self.pushMalformed(AST.Statement.Idx, .import_exposing_no_open, start);
        };
        const scratch_top = self.store.scratchTop(AST.ExposedItem);
        while (self.peek() != .CloseSquare and self.peek() != .EndOfFile) {
            try self.store.addScratch(AST.ExposedItem, try self.parseExposedItemTokens());
            if (!self.consumeComma()) {
                break;
            }
        }
        if (self.peek() != .CloseSquare) {
            while (self.peek() != .CloseSquare and self.peek() != .EndOfFile) {
                self.advance();
            }
            self.expect(.CloseSquare) catch {};
            self.store.clearScratchFrom(AST.ExposedItem, scratch_top);
            return try self.pushMalformed(AST.Statement.Idx, .import_exposing_no_close, start);
        }
        exposes_layout = self.directCollectionLayout();
        self.advance();
        exposes = try self.store.spanFrom(AST.ExposedItem, scratch_top);
    }

    const statement_idx = try self.addStatement(.{ .import = .{
        .target = .{
            .origin = origin,
            .base = local_base,
            .parent_count = parent_count,
            .start_tok = target_start,
            .path_start_tok = if (origin == .package) qualifier.? else path_start,
            .module_name_tok = module_name_tok,
            .qualifier_tok = qualifier,
            .nested_start_tok = nested_start_tok,
            .nested_len = nested_len,
        },
        .alias_tok = alias_tok,
        .exposes = exposes,
        .region = .{ .start = start, .end = self.pos },
    } });
    self.store.setCollectionLayout(statement_idx, exposes_layout);
    if (origin == .local and nested_len == 0) {
        const introduced_name_tok = alias_tok orelse module_name_tok;
        const raw_name = self.tokenText(introduced_name_tok);
        const introduced_name = if (raw_name.len > 0 and raw_name[0] == '.') raw_name[1..] else raw_name;
        const introduced_ident = try self.tok_buf.env.insertIdent(self.gpa, base.Ident.for_text(introduced_name));
        try self.decl_index.addExplicitUnqualifiedImport(introduced_ident);
    }
    return statement_idx;
}

fn parseHeaderTokens(self: *Parser) std.mem.Allocator.Error!AST.Header.Idx {
    // A header word that starts a definition or an annotation (`platform = "x"`,
    // `module : Str`) names a value in a headerless file instead.
    const next = self.peekNext();
    if (next != .OpAssign and next != .OpColon) {
        if (self.peekHeaderKeyword(.KwApp)) return self.parseAppHeaderTokens();
        if (self.peekHeaderKeyword(.KwModule)) return self.parseModuleHeaderTokens();
        if (self.peekHeaderKeyword(.KwHosted)) return self.parseHostedHeaderTokens();
        if (self.peekHeaderKeyword(.KwPackage)) return self.parsePackageHeaderTokens();
        if (self.peekHeaderKeyword(.KwPlatform)) return self.parsePlatformHeaderTokens();
    }
    return try self.store.addHeader(.{ .type_module = .{
        .region = .{ .start = 0, .end = 0 },
    } });
}

const ExposedCollectionResult = union(enum) {
    ok: struct { collection: AST.Collection.Idx, span: AST.ExposedItem.Span },
    malformed: struct { tag: AST.Diagnostic.Tag, pos: Token.Idx },
};

fn parseExposedCollectionTokens(
    self: *Parser,
    open_error: AST.Diagnostic.Tag,
    close_error: AST.Diagnostic.Tag,
    malformed_close_error: AST.Diagnostic.Tag,
) std.mem.Allocator.Error!ExposedCollectionResult {
    const exposes_start = self.pos;
    if (self.peek() != .OpenSquare) {
        return .{ .malformed = .{ .tag = open_error, .pos = self.pos } };
    }
    const scratch_top = self.store.scratchTop(AST.ExposedItem);
    self.advance();

    while (true) {
        if (self.peek() == .CloseSquare) {
            const layout = self.directCollectionLayout();
            self.advance();
            const span = try self.store.spanFrom(AST.ExposedItem, scratch_top);
            return .{ .ok = .{
                .collection = try self.store.addCollection(.collection_exposed, .{
                    .span = span.span,
                    .region = .{ .start = exposes_start, .end = self.pos },
                    .layout = layout,
                }),
                .span = span,
            } };
        }
        if (self.peek() == .EndOfFile) {
            self.store.clearScratchFrom(AST.ExposedItem, scratch_top);
            return .{ .malformed = .{ .tag = close_error, .pos = self.pos } };
        }
        try self.store.addScratch(AST.ExposedItem, try self.parseExposedItemTokens());

        if (self.consumeComma()) {
            continue;
        }
        if (self.peek() == .CloseSquare) {
            continue;
        }

        const error_pos = self.pos;
        while (self.peek() != .CloseSquare and self.peek() != .EndOfFile) {
            self.advance();
        }
        if (self.peek() == .CloseSquare) {
            self.advance();
            self.store.clearScratchFrom(AST.ExposedItem, scratch_top);
            return .{ .malformed = .{ .tag = malformed_close_error, .pos = error_pos } };
        }
        self.store.clearScratchFrom(AST.ExposedItem, scratch_top);
        return .{ .malformed = .{ .tag = close_error, .pos = error_pos } };
    }
}

fn parseRecordFieldCollectionTokens(
    self: *Parser,
    start: Token.Idx,
    collection_tag: Node.Tag,
    open_error: AST.Diagnostic.Tag,
    close_error: AST.Diagnostic.Tag,
) std.mem.Allocator.Error!AST.Collection.Idx {
    if (self.peek() != .OpenCurly) {
        return try self.pushMalformed(AST.Collection.Idx, open_error, start);
    }
    return self.parseOpenedRecordFieldCollectionTokens(start, collection_tag, close_error);
}

fn parseOpenedRecordFieldCollectionTokens(
    self: *Parser,
    start: Token.Idx,
    collection_tag: Node.Tag,
    close_error: AST.Diagnostic.Tag,
) std.mem.Allocator.Error!AST.Collection.Idx {
    const fields_start = self.pos;
    std.debug.assert(self.peek() == .OpenCurly);
    self.advance();
    const scratch_top = self.store.scratchTop(AST.RecordField);
    while (self.peek() != .CloseCurly and self.peek() != .EndOfFile) {
        try self.store.addScratch(AST.RecordField, try self.parseRecordFieldTokens());
        if (!self.consumeComma()) {
            break;
        }
    }
    if (self.peek() != .CloseCurly) {
        self.store.clearScratchFrom(AST.RecordField, scratch_top);
        return try self.pushMalformed(AST.Collection.Idx, close_error, start);
    }
    const layout = self.directCollectionLayout();
    self.advance();
    const span = try self.store.spanFrom(AST.RecordField, scratch_top);
    return try self.store.addCollection(collection_tag, .{
        .span = span.span,
        .region = .{ .start = fields_start, .end = self.pos },
        .layout = layout,
    });
}

fn parseModuleHeaderTokens(self: *Parser) std.mem.Allocator.Error!AST.Header.Idx {
    const start = self.pos;
    self.takeHeaderKeyword(.KwModule);
    const exposed = switch (try self.parseExposedCollectionTokens(.header_expected_open_square, .header_expected_close_square, .import_exposing_no_close)) {
        .ok => |ok| ok,
        .malformed => |bad| return try self.pushMalformedAt(AST.Header.Idx, bad.tag, start, bad.pos),
    };
    return try self.store.addHeader(.{ .module = .{
        .region = .{ .start = start, .end = self.pos },
        .exposes = exposed.collection,
    } });
}

fn parseHostedHeaderTokens(self: *Parser) std.mem.Allocator.Error!AST.Header.Idx {
    const start = self.pos;
    self.takeHeaderKeyword(.KwHosted);
    const exposed = switch (try self.parseExposedCollectionTokens(.header_expected_open_square, .header_expected_close_square, .import_exposing_no_close)) {
        .ok => |ok| ok,
        .malformed => |bad| return try self.pushMalformedAt(AST.Header.Idx, bad.tag, start, bad.pos),
    };
    return try self.store.addHeader(.{ .hosted = .{
        .region = .{ .start = start, .end = self.pos },
        .exposes = exposed.collection,
    } });
}

fn parsePackageHeaderTokens(self: *Parser) std.mem.Allocator.Error!AST.Header.Idx {
    const start = self.pos;
    self.takeHeaderKeyword(.KwPackage);

    const exposed = switch (try self.parseExposedCollectionTokens(.expected_provides_open_square, .header_expected_close_square, .import_exposing_no_close)) {
        .ok => |ok| ok,
        .malformed => |bad| return try self.pushMalformedAt(AST.Header.Idx, bad.tag, start, bad.pos),
    };
    try self.recordPackageHeaderModules(exposed.span);
    const deps = if (self.peek() == .OpenCurly) switch (try self.parseOpenedDependencyRecordTokens(start, false)) {
        .ok => |ok| ok,
        .malformed => |malformed| return malformed,
    } else DependencyRecord{
        .packages = try self.store.addCollection(.collection_packages, .{
            .span = base.DataSpan.empty(),
            .region = .{ .start = self.pos, .end = self.pos },
            .layout = .compact,
        }),
        .platform = null,
    };

    try self.checkDependencyRecord(deps.packages, deps.platform);
    return try self.store.addHeader(.{ .package = .{
        .exposes = exposed.collection,
        .platform_idx = deps.platform,
        .packages = deps.packages,
        .roc_version = try self.takeRocVersionField(deps.packages, deps.platform),
        .region = .{ .start = start, .end = self.pos },
    } });
}

const DependencyRecord = struct {
    packages: AST.Collection.Idx,
    platform: ?AST.RecordField.Idx,
};

const DependencyRecordResult = union(enum) {
    ok: DependencyRecord,
    malformed: AST.Header.Idx,
};

/// Parse an already-opened app/package dependency record while preserving the
/// platform entry in the ordinary collection for lossless formatting.
fn parseOpenedDependencyRecordTokens(
    self: *Parser,
    header_start: Token.Idx,
    strict_package_paths: bool,
) std.mem.Allocator.Error!DependencyRecordResult {
    var platform: ?AST.RecordField.Idx = null;
    const packages_start = self.pos;
    std.debug.assert(self.peek() == .OpenCurly);
    self.advance();

    const fields_scratch_top = self.store.scratchTop(AST.RecordField);
    while (self.peek() != .CloseCurly and self.peek() != .EndOfFile) {
        const entry_start = self.pos;
        if (self.peek() != .LowerIdent) {
            self.store.clearScratchFrom(AST.RecordField, fields_scratch_top);
            return .{ .malformed = try self.pushMalformedAt(AST.Header.Idx, .expected_package_or_platform_name, header_start, self.pos) };
        }
        const name_tok = self.pos;
        try self.reportVarSpelledPackageName(name_tok);
        self.advance();
        var is_platform = false;
        const field_value: AST.RecordField.Value = if (self.peek() != .OpColon) blk: {
            if (strict_package_paths) {
                self.store.clearScratchFrom(AST.RecordField, fields_scratch_top);
                return .{ .malformed = try self.pushMalformedAt(AST.Header.Idx, .expected_package_or_platform_colon, header_start, self.pos) };
            }
            break :blk .punned;
        } else blk: {
            self.advance();
            is_platform = self.peekHeaderKeyword(.KwPlatform);
            const value = if (is_platform) platform_value: {
                if (platform != null) {
                    self.store.clearScratchFrom(AST.RecordField, fields_scratch_top);
                    return .{ .malformed = try self.pushMalformedAt(AST.Header.Idx, .multiple_platforms, header_start, self.pos) };
                }
                self.takeHeaderKeyword(.KwPlatform);
                if (self.peek() == .StringStart) break :platform_value try self.parseStringExprTokens();
                if (self.peek() == .LowerIdent and std.mem.eql(u8, self.tokenText(self.pos), "glue")) {
                    const ident_tok = self.pos;
                    self.advance();
                    const empty_qualifiers = try self.store.spanFrom(Token, self.store.scratchTop(Token));
                    break :platform_value try self.store.addExpr(.{ .ident = .{
                        .token = ident_tok,
                        .qualifiers = empty_qualifiers,
                        .region = .{ .start = ident_tok, .end = self.pos },
                    } });
                }
                self.store.clearScratchFrom(AST.RecordField, fields_scratch_top);
                return .{ .malformed = try self.pushMalformedAt(AST.Header.Idx, .expected_platform_string, header_start, self.pos) };
            } else ordinary_value: {
                if (strict_package_paths and self.peek() != .StringStart) {
                    self.store.clearScratchFrom(AST.RecordField, fields_scratch_top);
                    return .{ .malformed = try self.pushMalformedAt(AST.Header.Idx, .expected_package_or_platform_string, header_start, self.pos) };
                }
                break :ordinary_value try self.runExprRoot(0);
            };
            break :blk .{ .supplied = value };
        };

        const field = try self.store.addRecordField(.{
            .name = name_tok,
            .value = field_value,
            .region = .{ .start = entry_start, .end = self.pos },
        });
        try self.store.addScratch(AST.RecordField, field);
        if (is_platform) platform = field;

        if (!self.consumeComma()) break;
    }
    if (self.peek() != .CloseCurly) {
        self.store.clearScratchFrom(AST.RecordField, fields_scratch_top);
        return .{ .malformed = try self.pushMalformedAt(AST.Header.Idx, .expected_package_platform_close_curly, header_start, self.pos) };
    }
    const packages_layout = self.directCollectionLayout();
    self.advance();
    const packages_span = try self.store.spanFrom(AST.RecordField, fields_scratch_top);
    return .{ .ok = .{
        .packages = try self.store.addCollection(.collection_packages, .{
            .span = packages_span.span,
            .region = .{ .start = packages_start, .end = self.pos },
            .layout = packages_layout,
        }),
        .platform = platform,
    } };
}

/// Check the rules every entry of a header's dependency record must follow
/// beyond its syntax, so later stages can read the record without checking:
///
/// - A shorthand names exactly one package or platform, so a repeated one is
///   a mistake no matter what each entry points at.
/// - Every value is a string literal written out in full. Dependency sources
///   are read exactly as written, so a punned entry, a non-string value,
///   interpolation, or an escape sequence would leave the source unknown.
///   The one exception is a platform entry naming a compiler-owned platform,
///   which the dependency-record parser has already checked.
///
/// Entries named `roc` are left to `takeRocVersionField`, which reports a
/// repeated version pin or a dependency using the reserved name on its own.
fn checkDependencyRecord(
    self: *Parser,
    packages: AST.Collection.Idx,
    platform_idx: ?AST.RecordField.Idx,
) std.mem.Allocator.Error!void {
    const collection = self.store.getCollection(packages);
    const fields = self.store.recordFieldSlice(.{ .span = collection.span });

    var seen: std.StringHashMapUnmanaged(void) = .{};
    defer seen.deinit(self.gpa);
    try seen.ensureTotalCapacity(self.gpa, @intCast(fields.len));

    for (fields) |field_idx| {
        const field = self.store.getRecordField(field_idx);
        const name = self.tokenText(field.name);
        if (std.mem.eql(u8, name, roc_version_key)) continue;
        if (seen.getOrPutAssumeCapacity(name).found_existing) {
            try self.pushDiagnostic(.duplicate_package_shorthand, field.region);
        }

        const value = field.value.asSupplied() orelse {
            try self.pushDiagnostic(.expected_package_or_platform_colon, .{ .start = field.name + 1, .end = field.name + 2 });
            continue;
        };
        const expr = self.store.getExpr(value);
        if (expr == .ident and platform_idx != null and field_idx == platform_idx.?) continue;
        if (expr != .string) {
            try self.pushDiagnostic(.expected_package_or_platform_string, expr.to_tokenized_region());
            continue;
        }
        for (self.store.exprSlice(expr.string.parts)) |part_idx| {
            const part = self.store.getExpr(part_idx);
            const plain = part == .string_part and
                std.mem.findScalar(u8, self.tokenText(part.string_part.token), '\\') == null;
            if (!plain) {
                try self.pushDiagnostic(.dependency_source_not_plain, expr.to_tokenized_region());
                break;
            }
        }
    }
}

/// The dependency-record key reserved for pinning the compiler version.
const roc_version_key = "roc";

/// Find the optional `roc: "<version>"` entry in a header's dependency record.
///
/// The entry stays in the record alongside the real dependencies—the same way
/// an app's platform entry does—so that comment attachment and formatting of
/// the record need no special cases. What this returns is which of those fields
/// pins the compiler version, so that later phases can tell it apart from a
/// dependency without re-deriving the rule from field names.
///
/// A pin whose value is not a version the compiler recognizes is still reported
/// as the version field: a malformed pin is a bad pin, not a package named
/// `roc`, and reporting it as both would be two errors for one mistake.
fn takeRocVersionField(
    self: *Parser,
    packages: AST.Collection.Idx,
    platform_idx: ?AST.RecordField.Idx,
) std.mem.Allocator.Error!?AST.RecordField.Idx {
    const collection = self.store.getCollection(packages);
    var found: ?AST.RecordField.Idx = null;

    for (self.store.recordFieldSlice(.{ .span = collection.span })) |field_idx| {
        const field = self.store.getRecordField(field_idx);
        if (!std.mem.eql(u8, self.tokenText(field.name), roc_version_key)) continue;

        if (platform_idx) |platform| {
            if (field_idx == platform) {
                try self.pushDiagnostic(.roc_version_key_is_reserved, field.region);
                continue;
            }
        }
        if (found != null) {
            try self.pushDiagnostic(.duplicate_roc_version, field.region);
            continue;
        }
        found = field_idx;

        const version_is_valid = blk: {
            const value = field.value.asSupplied() orelse break :blk false;
            const token = self.store.singleStringPartToken(value) orelse break :blk false;
            break :blk base.roc_version.parse(self.tokenText(token)) != null;
        };
        if (!version_is_valid) {
            try self.pushDiagnostic(.invalid_roc_version, field.region);
        }
    }

    return found;
}

fn parseAppHeaderTokens(self: *Parser) std.mem.Allocator.Error!AST.Header.Idx {
    const start = self.pos;
    self.takeHeaderKeyword(.KwApp);

    const provided = switch (try self.parseExposedCollectionTokens(.expected_provides_open_square, .header_expected_close_square, .import_exposing_no_close)) {
        .ok => |ok| ok,
        .malformed => |bad| return try self.pushMalformedAt(AST.Header.Idx, bad.tag, start, bad.pos),
    };

    if (self.peek() != .OpenCurly) {
        return try self.pushMalformedAt(AST.Header.Idx, .expected_app_open_curly, start, self.pos);
    }
    const deps = switch (try self.parseOpenedDependencyRecordTokens(start, true)) {
        .ok => |ok| ok,
        .malformed => |malformed| return malformed,
    };

    try self.checkDependencyRecord(deps.packages, deps.platform);

    // An app that names no platform gets the built-in Echo platform, the same
    // one a headerless app gets; its packages are its own.
    return try self.store.addHeader(.{ .app = .{
        .platform_idx = deps.platform,
        .provides = provided.collection,
        .packages = deps.packages,
        .roc_version = try self.takeRocVersionField(deps.packages, deps.platform),
        .region = .{ .start = start, .end = self.pos },
    } });
}

const RequiresEntriesResult = union(enum) {
    span: AST.RequiresEntry.Span,
    malformed: AST.Diagnostic.Tag,
};

fn parseRequiresEntriesTokens(self: *Parser) std.mem.Allocator.Error!RequiresEntriesResult {
    const start = self.pos;
    self.expect(.OpenCurly) catch {
        return .{ .malformed = .expected_requires_rigids_open_curly };
    };

    const requires_entries_top = self.store.scratchTop(AST.RequiresEntry);
    var already_consumed_close_curly = false;
    if (self.peek() == .CloseCurly) {
        self.advance();
        if (self.peek() == .OpenCurly) {
            self.advance();
        } else {
            already_consumed_close_curly = true;
        }
    }

    while (!already_consumed_close_curly and self.peek() != .CloseCurly and self.peek() != .EndOfFile) {
        const entry_start = self.pos;
        const type_aliases_top = self.store.scratchTop(AST.ForClauseTypeAlias);

        if (self.peek() == .OpenSquare) {
            self.advance();
            while (self.peek() != .CloseSquare and self.peek() != .EndOfFile) {
                const alias_start = self.pos;
                if (self.peek() != .UpperIdent) {
                    self.store.clearScratchFrom(AST.ForClauseTypeAlias, type_aliases_top);
                    self.store.clearScratchFrom(AST.RequiresEntry, requires_entries_top);
                    return .{ .malformed = .expected_for_clause_alias_name };
                }
                const alias_name = self.pos;
                self.advance();
                self.expect(.OpColon) catch {
                    self.store.clearScratchFrom(AST.ForClauseTypeAlias, type_aliases_top);
                    self.store.clearScratchFrom(AST.RequiresEntry, requires_entries_top);
                    return .{ .malformed = .expected_for_clause_colon };
                };
                if (self.peek() != .LowerIdent) {
                    self.store.clearScratchFrom(AST.ForClauseTypeAlias, type_aliases_top);
                    self.store.clearScratchFrom(AST.RequiresEntry, requires_entries_top);
                    return .{ .malformed = .expected_for_clause_rigid_name };
                }
                const rigid_name = self.pos;
                self.advance();
                try self.store.addScratch(AST.ForClauseTypeAlias, try self.store.addForClauseTypeAlias(.{
                    .alias_name = alias_name,
                    .rigid_name = rigid_name,
                    .region = .{ .start = alias_start, .end = self.pos },
                }));
                if (self.peek() == .Comma) {
                    self.advance();
                } else {
                    break;
                }
            }

            self.expect(.CloseSquare) catch {
                self.store.clearScratchFrom(AST.ForClauseTypeAlias, type_aliases_top);
                self.store.clearScratchFrom(AST.RequiresEntry, requires_entries_top);
                return .{ .malformed = .expected_for_clause_close_square };
            };
            self.expect(.KwFor) catch {
                self.store.clearScratchFrom(AST.ForClauseTypeAlias, type_aliases_top);
                self.store.clearScratchFrom(AST.RequiresEntry, requires_entries_top);
                return .{ .malformed = .expected_for_keyword };
            };
        }

        const type_aliases_span = try self.store.spanFrom(AST.ForClauseTypeAlias, type_aliases_top);
        if (self.peek() != .LowerIdent) {
            self.store.clearScratchFrom(AST.RequiresEntry, requires_entries_top);
            return .{ .malformed = .expected_for_clause_entrypoint_name };
        }
        const entrypoint_name = self.pos;
        self.advance();
        self.expect(.OpColon) catch {
            self.store.clearScratchFrom(AST.RequiresEntry, requires_entries_top);
            return .{ .malformed = .expected_for_clause_type_colon };
        };

        const type_anno = try self.runTypeAnno(.not_looking_for_args);
        try self.store.addScratch(AST.RequiresEntry, try self.store.addRequiresEntry(.{
            .type_aliases = type_aliases_span,
            .entrypoint_name = entrypoint_name,
            .type_anno = type_anno,
            .region = .{ .start = entry_start, .end = self.pos },
        }));

        if (self.peek() == .Comma) {
            self.advance();
        } else {
            break;
        }
    }

    if (!already_consumed_close_curly) {
        self.expect(.CloseCurly) catch {
            self.store.clearScratchFrom(AST.RequiresEntry, requires_entries_top);
            return .{ .malformed = .expected_requires_signatures_close_curly };
        };
    }
    var entries = try self.store.spanFrom(AST.RequiresEntry, requires_entries_top);
    entries.region = .{ .start = start, .end = self.pos };
    return .{ .span = entries };
}

fn parsePatternString(self: *Parser) std.mem.Allocator.Error!AST.Pattern.Idx {
    const start = self.pos;
    std.debug.assert(self.peek() == .StringStart);
    self.advance();

    const scratch_top = self.store.scratchTop(AST.PatternStringPart);
    errdefer self.store.clearScratchFrom(AST.PatternStringPart, scratch_top);

    // Whether a capture has been parsed with no text after it yet.
    var after_capture = false;
    while (true) {
        const tag = self.peek();
        if (tag == .StringPart) {
            const part_start = self.pos;
            self.advance();
            if (self.tokenText(part_start).len != 0) after_capture = false;
            const part = try self.store.addPatternStringPart(.{ .text = .{
                .token = part_start,
                .region = .{ .start = part_start, .end = self.pos },
            } });
            try self.store.addScratch(AST.PatternStringPart, part);
        } else if (tag == .MalformedStringPart or tag == .MalformedInvalidUnicodeEscapeSequence or tag == .MalformedInvalidEscapeSequence) {
            self.advance();
        } else if (tag == .OpenStringInterpolation) {
            const hole_start = self.pos;
            self.advance();
            const name: ?Token.Idx = if (self.peek() == .LowerIdent or self.peek() == .NamedUnderscore) blk: {
                const token = self.pos;
                self.advance();
                break :blk token;
            } else if (self.peek() == .Underscore) blk: {
                self.advance();
                break :blk null;
            } else {
                while (self.peek() != .CloseStringInterpolation and self.peek() != .StringEnd and self.peek() != .EndOfFile) {
                    self.advance();
                }
                if (self.peek() == .CloseStringInterpolation) self.advance();
                while (self.peek() != .StringEnd and self.peek() != .EndOfFile) {
                    self.advance();
                }
                if (self.peek() == .StringEnd) self.advance();
                self.store.clearScratchFrom(AST.PatternStringPart, scratch_top);
                return try self.pushMalformed(AST.Pattern.Idx, .pattern_unexpected_token, hole_start);
            };

            if (self.peek() != .CloseStringInterpolation) {
                while (self.peek() != .StringEnd and self.peek() != .EndOfFile) {
                    self.advance();
                }
                if (self.peek() == .StringEnd) self.advance();
                self.store.clearScratchFrom(AST.PatternStringPart, scratch_top);
                return try self.pushMalformed(AST.Pattern.Idx, .pattern_unexpected_token, hole_start);
            }
            self.advance();
            const part = try self.store.addPatternStringPart(.{ .capture = .{
                .name = name,
                .region = .{ .start = hole_start, .end = self.pos },
                .unreachable_after_capture = after_capture,
            } });
            after_capture = true;
            try self.store.addScratch(AST.PatternStringPart, part);
        } else if (tag == .StringEnd) {
            self.advance();
            const parts = try self.store.spanFrom(AST.PatternStringPart, scratch_top);
            return try self.store.addPattern(.{ .string = .{
                .string_tok = start,
                .region = .{ .start = start, .end = self.pos },
                .parts = parts,
            } });
        } else if (tag == .EndOfFile) {
            self.store.clearScratchFrom(AST.PatternStringPart, scratch_top);
            return try self.pushMalformed(AST.Pattern.Idx, .pattern_unexpected_eof, start);
        } else {
            const bad = self.pos;
            while (self.peek() != .StringEnd and self.peek() != .EndOfFile) {
                self.advance();
            }
            if (self.peek() == .StringEnd) self.advance();
            self.store.clearScratchFrom(AST.PatternStringPart, scratch_top);
            return try self.pushMalformed(AST.Pattern.Idx, .string_unexpected_token, bad);
        }
    }
}

fn parseTargetFileTokens(self: *Parser) std.mem.Allocator.Error!AST.TargetFile.Idx {
    const start = self.pos;
    if (self.peek() == .StringStart) {
        self.advance();
        var content_tok: ?Token.Idx = null;
        const content_tag = self.peek();
        if (content_tag == .StringPart or content_tag == .MalformedStringPart or content_tag == .MalformedInvalidUnicodeEscapeSequence or content_tag == .MalformedInvalidEscapeSequence) {
            content_tok = self.pos;
            self.advance();
        }
        while (self.peek() != .StringEnd and self.peek() != .EndOfFile) {
            self.advance();
        }
        if (self.peek() == .EndOfFile) {
            return try self.pushMalformed(AST.TargetFile.Idx, .expected_target_file_string_end, start);
        }
        self.advance();
        return try self.store.addTargetFile(.{ .string_literal = content_tok }, .{ .start = start, .end = self.pos });
    } else if (self.peek() == .LowerIdent) {
        self.advance();
        return try self.store.addTargetFile(.{ .special_ident = start }, .{ .start = start, .end = self.pos });
    } else {
        return try self.pushMalformed(AST.TargetFile.Idx, .expected_target_file, start);
    }
}

fn parseTargetFileList(self: *Parser) (std.mem.Allocator.Error || error{ExpectedNotFound})!AST.TargetFile.Span {
    self.expect(.OpenSquare) catch {
        return error.ExpectedNotFound;
    };

    const files_top = self.store.scratchTop(AST.TargetFile);
    while (self.peek() != .CloseSquare and self.peek() != .EndOfFile) {
        try self.store.addScratch(AST.TargetFile, try self.parseTargetFileTokens());
        if (!self.consumeComma()) {
            break;
        }
    }
    if (self.peek() != .CloseSquare) {
        self.store.clearScratchFrom(AST.TargetFile, files_top);
        return error.ExpectedNotFound;
    }
    self.advance();
    return try self.store.spanFrom(AST.TargetFile, files_top);
}

/// A list value whose elements are still being parsed.
const OpenTargetConfigList = struct {
    start: Token.Idx,
    values_top: u32,
};

fn parseTargetConfigValueTokens(self: *Parser) std.mem.Allocator.Error!AST.TargetConfigValue.Idx {
    // Nested lists keep their open brackets on an explicit stack; each
    // finished value becomes the next element of the innermost open list.
    var open: std.ArrayList(OpenTargetConfigList) = .empty;
    defer open.deinit(self.gpa);
    while (true) {
        var value = try self.parseTargetConfigLeafOrOpen(&open) orelse continue;
        while (open.items.len > 0) {
            try self.store.addScratch(AST.TargetConfigValue, value);
            if (self.consumeComma() and self.peek() != .CloseSquare and self.peek() != .EndOfFile) break;
            value = try self.closeTargetConfigList(open.pop().?);
        } else return value;
    }
}

/// Parses a value that is not a list, or opens a list: an empty list closes
/// at once, and a nonempty list is pushed so its elements parse next (null).
fn parseTargetConfigLeafOrOpen(self: *Parser, open: *std.ArrayList(OpenTargetConfigList)) std.mem.Allocator.Error!?AST.TargetConfigValue.Idx {
    const start = self.pos;
    const tag = self.peek();
    if (tag == .Int) {
        self.advance();
        return try self.store.addTargetConfigValue(.{ .int_literal = start }, .{ .start = start, .end = self.pos });
    } else if (tag == .StringStart) {
        self.advance();
        var content_tok: ?Token.Idx = null;
        const content_tag = self.peek();
        if (content_tag == .StringPart or content_tag == .MalformedStringPart or content_tag == .MalformedInvalidUnicodeEscapeSequence or content_tag == .MalformedInvalidEscapeSequence) {
            content_tok = self.pos;
            self.advance();
        }
        while (self.peek() != .StringEnd and self.peek() != .EndOfFile) {
            self.advance();
        }
        if (self.peek() == .EndOfFile) {
            return try self.store.addTargetConfigValue(.{ .malformed = .{
                .reason = .expected_target_file_string_end,
                .region = .{ .start = start, .end = self.pos },
            } }, .{ .start = start, .end = self.pos });
        }
        self.advance();
        return try self.store.addTargetConfigValue(.{ .string_literal = content_tok }, .{ .start = start, .end = self.pos });
    } else if (tag == .UpperIdent) {
        self.advance();
        return try self.store.addTargetConfigValue(.{ .tag_literal = start }, .{ .start = start, .end = self.pos });
    } else if (tag == .LowerIdent) {
        self.advance();
        return try self.store.addTargetConfigValue(.{ .ident = start }, .{ .start = start, .end = self.pos });
    } else if (tag == .OpenSquare) {
        self.advance();
        const list: OpenTargetConfigList = .{ .start = start, .values_top = self.store.scratchTop(AST.TargetConfigValue) };
        if (self.peek() == .CloseSquare or self.peek() == .EndOfFile) return try self.closeTargetConfigList(list);
        try open.append(self.gpa, list);
        return null;
    } else {
        return try self.store.addTargetConfigValue(.{ .malformed = .{
            .reason = .expected_target_file,
            .region = .{ .start = start, .end = self.pos },
        } }, .{ .start = start, .end = self.pos });
    }
}

fn closeTargetConfigList(self: *Parser, list: OpenTargetConfigList) std.mem.Allocator.Error!AST.TargetConfigValue.Idx {
    if (self.peek() != .CloseSquare) {
        self.store.clearScratchFrom(AST.TargetConfigValue, list.values_top);
        return try self.store.addTargetConfigValue(.{ .malformed = .{
            .reason = .expected_target_files_close_square,
            .region = .{ .start = list.start, .end = self.pos },
        } }, .{ .start = list.start, .end = self.pos });
    }
    self.advance();
    const values_span = try self.store.spanFrom(AST.TargetConfigValue, list.values_top);
    return try self.store.addTargetConfigValue(.{ .list = values_span }, .{ .start = list.start, .end = self.pos });
}

fn parseTargetConfigEntryTokens(self: *Parser) std.mem.Allocator.Error!AST.TargetConfigEntry.Idx {
    const start = self.pos;
    if (self.peek() != .LowerIdent) {
        return try self.pushMalformed(AST.TargetConfigEntry.Idx, .expected_targets_field_name, start);
    }
    const name = self.pos;
    self.advance();

    const value = if (self.peek() == .Comma or self.peek() == .CloseCurly) blk: {
        break :blk try self.store.addTargetConfigValue(.{ .ident = name }, .{ .start = name, .end = name + 1 });
    } else blk: {
        self.expect(.OpColon) catch {
            return try self.pushMalformed(AST.TargetConfigEntry.Idx, .expected_targets_field_colon, start);
        };

        if (std.mem.eql(u8, self.tokenText(name), "inputs") or std.mem.eql(u8, self.tokenText(name), "isolated_inputs")) {
            const files_start = self.pos;
            const files_span = self.parseTargetFileList() catch |err| switch (err) {
                error.ExpectedNotFound => {
                    return try self.pushMalformed(AST.TargetConfigEntry.Idx, .expected_target_files_open_square, start);
                },
                error.OutOfMemory => return error.OutOfMemory,
            };
            break :blk try self.store.addTargetConfigValue(.{ .files = files_span }, .{ .start = files_start, .end = self.pos });
        } else {
            break :blk try self.parseTargetConfigValueTokens();
        }
    };

    return try self.store.addTargetConfigEntry(.{
        .name = name,
        .value = value,
        .region = .{ .start = start, .end = self.pos },
    });
}

fn parseTargetConfigTokens(self: *Parser) std.mem.Allocator.Error!AST.TargetConfig.Idx {
    const start = self.pos;
    self.expect(.OpenCurly) catch {
        return try self.pushMalformed(AST.TargetConfig.Idx, .expected_targets_open_curly, start);
    };

    const entries_top = self.store.scratchTop(AST.TargetConfigEntry);
    while (self.peek() != .CloseCurly and self.peek() != .EndOfFile) {
        try self.store.addScratch(AST.TargetConfigEntry, try self.parseTargetConfigEntryTokens());
        if (!self.consumeComma()) {
            break;
        }
    }
    if (self.peek() != .CloseCurly) {
        self.store.clearScratchFrom(AST.TargetConfigEntry, entries_top);
        return try self.pushMalformed(AST.TargetConfig.Idx, .expected_targets_close_curly, start);
    }
    self.advance();
    const entries_span = try self.store.spanFrom(AST.TargetConfigEntry, entries_top);

    return try self.store.addTargetConfig(.{
        .entries = entries_span,
        .region = .{ .start = start, .end = self.pos },
    });
}

/// Parses one `"libhost.a": "libhost_isolated.a"` entry of a targets
/// section's `isolated` record. Its name is the key's string content token.
fn parseTargetSubstitutionEntryTokens(self: *Parser) std.mem.Allocator.Error!AST.TargetConfigEntry.Idx {
    const start = self.pos;
    if (self.peek() != .StringStart or self.peekAt(start + 1) != .StringPart or self.peekAt(start + 2) != .StringEnd) {
        return try self.pushMalformed(AST.TargetConfigEntry.Idx, .expected_targets_field_name, start);
    }
    const name = start + 1;
    self.pos = start + 3;
    self.expect(.OpColon) catch {
        return try self.pushMalformed(AST.TargetConfigEntry.Idx, .expected_targets_field_colon, start);
    };
    const value = try self.parseTargetConfigValueTokens();
    return try self.store.addTargetConfigEntry(.{
        .name = name,
        .value = value,
        .region = .{ .start = start, .end = self.pos },
    });
}

/// Parses a targets section's `isolated` record: the input files an
/// isolated-effects link replaces, each mapped to its replacement.
fn parseTargetSubstitutionsTokens(self: *Parser) std.mem.Allocator.Error!AST.TargetConfig.Idx {
    const start = self.pos;
    self.expect(.OpenCurly) catch {
        return try self.pushMalformed(AST.TargetConfig.Idx, .expected_targets_open_curly, start);
    };

    const entries_top = self.store.scratchTop(AST.TargetConfigEntry);
    while (self.peek() != .CloseCurly and self.peek() != .EndOfFile) {
        try self.store.addScratch(AST.TargetConfigEntry, try self.parseTargetSubstitutionEntryTokens());
        if (!self.consumeComma()) {
            break;
        }
    }
    if (self.peek() != .CloseCurly) {
        self.store.clearScratchFrom(AST.TargetConfigEntry, entries_top);
        return try self.pushMalformed(AST.TargetConfig.Idx, .expected_targets_close_curly, start);
    }
    self.advance();
    const entries_span = try self.store.spanFrom(AST.TargetConfigEntry, entries_top);

    return try self.store.addTargetConfig(.{
        .entries = entries_span,
        .region = .{ .start = start, .end = self.pos },
    });
}

fn parseTargetsSectionTokens(self: *Parser) std.mem.Allocator.Error!AST.TargetsSection.Idx {
    const start = self.pos;
    self.expect(.OpColon) catch {
        return try self.pushMalformedAt(AST.TargetsSection.Idx, .expected_targets_colon, start, self.pos);
    };
    self.expect(.OpenCurly) catch {
        return try self.pushMalformedAt(AST.TargetsSection.Idx, .expected_targets_open_curly, start, self.pos);
    };

    var inputs_dir: ?TokenIdx = null;
    const entries_top = self.store.scratchTop(AST.TargetEntry);

    while (self.peek() != .CloseCurly and self.peek() != .EndOfFile) {
        if (self.peek() != .LowerIdent) {
            self.store.clearScratchFrom(AST.TargetEntry, entries_top);
            return try self.pushMalformedAt(AST.TargetsSection.Idx, .expected_targets_field_name, start, self.pos);
        }
        const field_name_tok = self.pos;
        self.advance();
        self.expect(.OpColon) catch {
            self.store.clearScratchFrom(AST.TargetEntry, entries_top);
            return try self.pushMalformedAt(AST.TargetsSection.Idx, .expected_targets_field_colon, start, self.pos);
        };

        if (self.peek() == .StringStart) {
            if (!std.mem.eql(u8, self.tokenText(field_name_tok), "inputs_dir")) {
                self.store.clearScratchFrom(AST.TargetEntry, entries_top);
                return try self.pushMalformedAt(AST.TargetsSection.Idx, .expected_targets_field_name, start, field_name_tok);
            }
            // inputs_dir: "targets/" directory directive
            self.advance();
            if (self.peek() == .StringPart) {
                inputs_dir = self.pos;
                self.advance();
            }
            while (self.peek() != .StringEnd and self.peek() != .EndOfFile) {
                self.advance();
            }
            if (self.peek() == .StringEnd) {
                self.advance();
            }
        } else if (self.peek() == .OpenCurly) {
            // <target>: { inputs: [...], output: Exe }, or the section's
            // isolated: { "libhost.a": "libhost_isolated.a" }
            const config = if (std.mem.eql(u8, self.tokenText(field_name_tok), AST.TargetsSection.isolated_entry_name))
                try self.parseTargetSubstitutionsTokens()
            else
                try self.parseTargetConfigTokens();
            try self.store.addScratch(AST.TargetEntry, try self.store.addTargetEntry(.{
                .target = field_name_tok,
                .config = config,
                .region = .{ .start = field_name_tok, .end = self.pos },
            }));
        } else {
            self.store.clearScratchFrom(AST.TargetEntry, entries_top);
            return try self.pushMalformedAt(AST.TargetsSection.Idx, .expected_targets_field_name, start, self.pos);
        }

        _ = self.consumeComma();
    }

    self.expect(.CloseCurly) catch {
        self.store.clearScratchFrom(AST.TargetEntry, entries_top);
        return try self.pushMalformedAt(AST.TargetsSection.Idx, .expected_targets_close_curly, start, self.pos);
    };
    return try self.store.addTargetsSection(.{
        .inputs_dir = inputs_dir,
        .entries = try self.store.spanFrom(AST.TargetEntry, entries_top),
        .region = .{ .start = start, .end = self.pos },
    });
}

fn parseSymbolMapEntryTokens(self: *Parser) std.mem.Allocator.Error!AST.SymbolMapEntry.Idx {
    const start = self.pos;
    self.expect(.StringStart) catch {
        return try self.pushMalformedAt(AST.SymbolMapEntry.Idx, .expected_symbol_string, start, self.pos);
    };
    if (self.peek() != .StringPart) {
        return try self.pushMalformedAt(AST.SymbolMapEntry.Idx, .expected_symbol_string, start, self.pos);
    }
    const symbol = self.pos;
    self.advance();
    self.expect(.StringEnd) catch {
        return try self.pushMalformedAt(AST.SymbolMapEntry.Idx, .expected_symbol_string, start, self.pos);
    };
    self.expect(.OpColon) catch {
        return try self.pushMalformedAt(AST.SymbolMapEntry.Idx, .expected_symbol_map_colon, start, self.pos);
    };

    var module: ?TokenIdx = null;
    var func: TokenIdx = undefined;
    if (self.peek() == .UpperIdent) {
        module = self.pos;
        self.advance();
        // Hosted functions on nested type modules have extra uppercase
        // segments between the module and the function: Foo.Idx.get!
        while (self.peek() == .NoSpaceDotUpperIdent) {
            self.advance();
        }
        if (self.peek() != .NoSpaceDotLowerIdent) {
            return try self.pushMalformedAt(AST.SymbolMapEntry.Idx, .expected_symbol_map_function, start, self.pos);
        }
        func = self.pos;
        try self.reportVarSpelledDotName(func);
        self.advance();
    } else if (self.peek() == .LowerIdent) {
        func = self.pos;
        self.advance();
    } else {
        return try self.pushMalformedAt(AST.SymbolMapEntry.Idx, .expected_symbol_map_function, start, self.pos);
    }

    return try self.store.addSymbolMapEntry(.{
        .symbol = symbol,
        .module = module,
        .func = func,
        .region = .{ .start = start, .end = self.pos },
    });
}

fn parseSymbolMapCollectionTokens(
    self: *Parser,
    open_tag: AST.Diagnostic.Tag,
    close_tag: AST.Diagnostic.Tag,
) std.mem.Allocator.Error!AST.SymbolMapEntry.Span {
    const start = self.pos;
    self.expect(.OpenCurly) catch {
        _ = try self.pushMalformed(AST.SymbolMapEntry.Idx, open_tag, self.pos);
        return .{ .span = .{ .start = 0, .len = 0 }, .region = .{ .start = start, .end = self.pos } };
    };
    const top = self.store.scratchTop(AST.SymbolMapEntry);
    while (self.peek() != .CloseCurly and self.peek() != .EndOfFile) {
        try self.store.addScratch(AST.SymbolMapEntry, try self.parseSymbolMapEntryTokens());
        if (!self.consumeComma()) {
            break;
        }
    }
    const layout: AST.CollectionLayout = if (self.peek() == .CloseCurly) self.directCollectionLayout() else .compact;
    self.expect(.CloseCurly) catch {
        self.store.clearScratchFrom(AST.SymbolMapEntry, top);
        _ = try self.pushMalformed(AST.SymbolMapEntry.Idx, close_tag, self.pos);
        return .{ .span = .{ .start = 0, .len = 0 }, .region = .{ .start = start, .end = self.pos } };
    };
    return try self.store.symbolMapEntrySpanFrom(top, .{ .start = start, .end = self.pos }, layout);
}

fn parsePlatformHeaderTokens(self: *Parser) std.mem.Allocator.Error!AST.Header.Idx {
    const start = self.pos;
    self.takeHeaderKeyword(.KwPlatform);

    self.expect(.StringStart) catch {
        return try self.pushMalformedAt(AST.Header.Idx, .expected_platform_name_start, start, self.pos);
    };
    const name = self.pos;
    self.expect(.StringPart) catch {
        return try self.pushMalformedAt(AST.Header.Idx, .expected_platform_name_string, start, self.pos);
    };
    self.expect(.StringEnd) catch {
        return try self.pushMalformedAt(AST.Header.Idx, .expected_platform_name_end, start, self.pos);
    };

    self.expectHeaderKeyword(.KwRequires) catch {
        return try self.pushMalformedAt(AST.Header.Idx, .expected_requires, start, self.pos);
    };
    const requires_entries = switch (try self.parseRequiresEntriesTokens()) {
        .span => |span| span,
        .malformed => |tag| return try self.pushMalformedAt(AST.Header.Idx, tag, start, self.pos),
    };

    self.expectHeaderKeyword(.KwExposes) catch {
        return try self.pushMalformedAt(AST.Header.Idx, .expected_exposes, start, self.pos);
    };
    const exposes = switch (try self.parseExposedCollectionTokens(.expected_exposes_open_square, .expected_exposes_close_square, .expected_exposes_close_square)) {
        .ok => |ok| ok.collection,
        .malformed => |bad| return try self.pushMalformedAt(AST.Header.Idx, bad.tag, start, bad.pos),
    };

    self.expectHeaderKeyword(.KwPackages) catch {
        return try self.pushMalformedAt(AST.Header.Idx, .expected_packages, start, self.pos);
    };
    const packages = try self.parseRecordFieldCollectionTokens(
        self.pos,
        .collection_packages,
        .expected_packages_open_curly,
        .expected_packages_close_curly,
    );

    self.expectHeaderKeyword(.KwProvides) catch {
        return try self.pushMalformedAt(AST.Header.Idx, .expected_provides, start, self.pos);
    };
    const provides = try self.parseSymbolMapCollectionTokens(
        .expected_provides_open_curly,
        .expected_provides_close_curly,
    );

    var hosted: AST.SymbolMapEntry.Span = .{ .span = .{ .start = 0, .len = 0 } };
    if (self.peekHeaderKeyword(.KwHosted)) {
        self.takeHeaderKeyword(.KwHosted);
        hosted = try self.parseSymbolMapCollectionTokens(
            .expected_hosted_open_curly,
            .expected_hosted_close_curly,
        );
    }

    var targets: ?AST.TargetsSection.Idx = null;
    if (self.peekHeaderKeyword(.KwTargets)) {
        self.takeHeaderKeyword(.KwTargets);
        targets = try self.parseTargetsSectionTokens();
    }

    try self.checkDependencyRecord(packages, null);
    return try self.store.addHeader(.{ .platform = .{
        .name = name,
        .requires_entries = requires_entries,
        .exposes = exposes,
        .packages = packages,
        .roc_version = try self.takeRocVersionField(packages, null),
        .provides = provides,
        .hosted = hosted,
        .targets = targets,
        .region = .{ .start = start, .end = self.pos },
    } });
}

const StatementType = enum { top_level, in_body, in_associated_block };

/// Parse a top level roc statement
///
/// e.g. `import Foo`
pub fn runTopLevelStatement(self: *Parser) std.mem.Allocator.Error!AST.Statement.Idx {
    const trace = tracy.trace(@src());
    defer trace.end();

    return try self.runStatementByType(.top_level);
}

/// parse a in-body roc statement
///
/// e.g. `foo = 2 + x`
pub fn runStatement(self: *Parser) std.mem.Allocator.Error!AST.Statement.Idx {
    const trace = tracy.trace(@src());
    defer trace.end();

    return try self.runStatementByType(.in_body);
}

/// parse a roc statement
///
/// e.g. `import Foo`, or `foo = 2 + x`
fn runStatementByType(self: *Parser, statementType: StatementType) std.mem.Allocator.Error!AST.Statement.Idx {
    const trace = tracy.trace(@src());
    defer trace.end();

    return try self.runStatementRoot(statementType);
}

fn addTopLevelUnexpectedStatement(self: *Parser) std.mem.Allocator.Error!AST.Statement.Idx {
    if (self.peek() == .OpArrow or self.peek() == .OpFatArrow) {
        return try self.pushMalformed(AST.Statement.Idx, .multi_arrow_needs_parens, self.pos);
    }
    return try self.pushMalformed(AST.Statement.Idx, .statement_unexpected_token, self.pos);
}

/// Whether Pattern Alternatives are allowed in the current context
const Alternatives = enum {
    alternatives_allowed,
    alternatives_forbidden,
};

fn finishAsPattern(self: *Parser, pattern: AST.Pattern.Idx) std.mem.Allocator.Error!AST.Pattern.Idx {
    const trace = tracy.trace(@src());
    defer trace.end();

    if (self.peek() != .KwAs) {
        return pattern;
    }
    self.advance(); // Advance past KwAs
    if (self.peek() != .LowerIdent) {
        // The name of a pattern can only be a lower ident
        return try self.pushMalformed(AST.Pattern.Idx, .bad_as_pattern_name, self.pos);
    }
    const parent_region = self.store.getPattern(pattern).to_tokenized_region();
    const p = try self.store.addPattern(.{ .as = .{
        .name = self.pos,
        .pattern = pattern,
        .region = .{ .start = parent_region.start, .end = self.pos + 1 },
    } });
    self.advance(); // Advance past LowerIdent;
    return p;
}

const QualificationResult = struct {
    qualifiers: Token.Span,
    final_token: Token.Idx,
    is_upper: bool,
};

const QualificationMode = enum {
    all_segments,
    expression_primary,
    expression_value_boundary,
};

fn CurrentStack(comptime State: type) type {
    return struct {
        current: ?State = null,
        stack: std.ArrayList(State) = .empty,

        const Self = @This();

        fn deinit(self: *Self, allocator: std.mem.Allocator) void {
            self.stack.deinit(allocator);
        }

        inline fn enter(self: *Self, allocator: std.mem.Allocator, state: State) std.mem.Allocator.Error!void {
            if (self.current) |current| {
                try self.stack.append(allocator, current);
            }
            self.current = state;
        }

        inline fn active(self: *Self) *State {
            return &self.current.?;
        }

        inline fn leave(self: *Self) State {
            const state = self.current orelse base.invariant("parser invariant violated: left a parse-state stack with no active state", .{});
            self.current = self.stack.pop();
            return state;
        }

        fn clearRetainingCapacity(self: *Self) void {
            self.current = null;
            self.stack.clearRetainingCapacity();
        }

        fn isEmpty(self: *const Self) bool {
            return self.current == null and self.stack.items.len == 0;
        }

        inline fn depth(self: *const Self) usize {
            return self.stack.items.len + @intFromBool(self.current != null);
        }
    };
}

const ExprBlockStack = CurrentStack(ExprBlockState);
const ExprBinaryRhsStack = CurrentStack(ExprAfterBinaryRhsState);
const ExprLambdaBodyStack = CurrentStack(ExprLambdaAfterBodyState);
const PatternRootStack = CurrentStack(PatternRootState);
const ExprCollectionStack = CurrentStack(ExprCollectionState);
const StatementAssociatedBlockStack = CurrentStack(StatementAssociatedBlockState);

const PatternRootState = struct {
    outer_start: Token.Idx,
    scratch_top: u32,
    alternatives: Alternatives,
};

const PatternTagArgsState = struct {
    start: Token.Idx,
    final_token: Token.Idx,
    qualifiers: Token.Span,
    scratch_top: u32,
    /// True when parsing `Type.(pattern)` nominal-value destructuring args,
    /// false for ordinary `Tag(args)` application args.
    backing_value: bool = false,
    /// True for the single-record-pattern shorthand `Type.{ fields }`.
    record_shorthand: bool = false,
};

const PatternListState = struct {
    start: Token.Idx,
    scratch_top: u32,
};

const PatternRecordState = struct {
    start: Token.Idx,
    scratch_top: u32,
    alternatives: Alternatives,
};

const PatternRecordFieldState = struct {
    record_start: Token.Idx,
    scratch_top: u32,
    alternatives: Alternatives,
    field_start: Token.Idx,
    name: Token.Idx,
};

const PatternTupleState = struct {
    start: Token.Idx,
    scratch_top: u32,
};

const StatementForPatternState = struct {
    start: Token.Idx,
    kind: AST.ForKind,
};

const StatementForExprState = struct {
    start: Token.Idx,
    kind: AST.ForKind,
    patt: AST.Pattern.Idx,
};

const StatementForBodyState = struct {
    start: Token.Idx,
    kind: AST.ForKind,
    patt: AST.Pattern.Idx,
    expr: AST.Expr.Idx,
};

const StatementWhileBodyState = struct {
    start: Token.Idx,
    cond: AST.Expr.Idx,
};

const StatementVarBodyState = struct {
    start: Token.Idx,
    name: Token.Idx,
};

const StatementDeclBodyState = struct {
    start: Token.Idx,
    pattern: AST.Pattern.Idx,
};

const StatementTypeAnnoState = struct {
    start: Token.Idx,
    name: Token.Idx,
    is_var: bool,
};

const StatementTypeDeclAnnoState = struct {
    start: Token.Idx,
    header: AST.TypeHeader.Idx,
    kind: AST.TypeDeclKind,
    type_dependencies_start: DeclIndex.TypeDependencyMark,
    was_collecting_type_dependencies: bool,
    type_path: ?DeclIndex.TypePathIdx,
};

const StatementTypeAnnoAfterWhereState = struct {
    start: Token.Idx,
    name: Token.Idx,
    is_var: bool,
    anno: AST.TypeAnno.Idx,
};

const StatementTypeDeclAfterWhereState = struct {
    start: Token.Idx,
    header: AST.TypeHeader.Idx,
    anno: AST.TypeAnno.Idx,
    kind: AST.TypeDeclKind,
    type_dependencies: DeclIndex.Span,
    type_path: ?DeclIndex.TypePathIdx,
};

const StatementTypeDeclReadyState = struct {
    start: Token.Idx,
    header: AST.TypeHeader.Idx,
    anno: AST.TypeAnno.Idx,
    kind: AST.TypeDeclKind,
    where_clause: ?AST.Collection.Idx,
    type_dependencies: DeclIndex.Span,
    type_path: ?DeclIndex.TypePathIdx,
};

const StatementWhereAliasAfterWhereState = struct {
    start: Token.Idx,
    header: AST.TypeHeader.Idx,
    receiver: AST.TypeAnno.Idx,
    type_dependencies_start: DeclIndex.TypeDependencyMark,
    was_collecting_type_dependencies: bool,
    type_path: ?DeclIndex.TypePathIdx,
};

const WhereState = struct {
    start: Token.Idx,
    scratch_top: u32,
};

const WhereClauseTypeState = struct {
    start: Token.Idx,
    var_tok: Token.Idx,
    name_tok: Token.Idx,
};

const WhereClauseAliasState = struct {
    start: Token.Idx,
    var_tok: Token.Idx,
};

const TypeDeclAssociatedState = struct {
    start: Token.Idx,
    header: AST.TypeHeader.Idx,
    anno: AST.TypeAnno.Idx,
    kind: AST.TypeDeclKind,
    where_clause: ?AST.Collection.Idx,
    type_dependencies: DeclIndex.Span,
    type_path: ?DeclIndex.TypePathIdx,
    dot_pos: Token.Idx,
};

const StatementAssociatedBlockState = struct {
    start: Token.Idx,
    scope: DeclIndex.ScopeIdx,
    scratch_top: u32,
    pushed_type_path: bool,
};

const StatementAssociatedStatementState = struct {
    statement_pos: Token.Idx,
    expr_block_depth: usize,
};

const ExprState = struct {
    start: Token.Idx = 0,
    min_bp: u8 = 0,
};

const ExprFinishState = struct {
    start: Token.Idx,
    min_bp: u8,
    expr: AST.Expr.Idx,
};

const ExprAfterUnaryState = struct {
    start: Token.Idx,
    min_bp: u8,
    operator: Token.Idx,
};

const ExprCollectionResult = union(enum) {
    list,
    tuple,
    apply: ExprAfterApplyArgsState,
    method_apply: ExprAfterMethodArgsState,
    nominal_apply: ExprAfterNominalApplyArgsState,
    var_update_apply: ExprAfterVarUpdateArgsState,
};

const ExprCollectionState = struct {
    start: Token.Idx,
    min_bp: ?u8,
    scratch_top: u32,
    end_token: Token.Tag,
    result: ExprCollectionResult,
    close_error: AST.Diagnostic.Tag,
};

const ExprAfterApplyArgsState = struct {
    start: Token.Idx,
    min_bp: u8,
    function: AST.Expr.Idx,
};

const ExprAfterMethodArgsState = struct {
    start: Token.Idx,
    min_bp: u8,
    receiver: AST.Expr.Idx,
    method_token: Token.Idx,
};

const ExprAfterNominalApplyArgsState = struct {
    start: Token.Idx,
    min_bp: u8,
    mapper: AST.Expr.Idx,
};

const ExprAfterBinaryRhsState = struct {
    start: Token.Idx,
    min_bp: u8,
    left: AST.Expr.Idx,
    operator: Token.Idx,
};

const ExprPipeAfterRhsState = struct {
    start: Token.Idx,
    min_bp: u8,
    left: AST.Expr.Idx,
    operator: Token.Idx,
};

const ExprPipeInnerState = struct {
    start: Token.Idx,
};

const ExprAfterVarUpdateArgsState = struct {
    start: Token.Idx,
    min_bp: u8,
    target: AST.Expr.Idx,
    method_token: Token.Idx,
};

const ExprStringState = struct {
    start: Token.Idx,
    min_bp: ?u8,
    scratch_top: u32,
    multiline: bool,
};

const ExprRecordExtState = struct {
    start: Token.Idx,
    record_start: Token.Idx,
    min_bp: u8,
    nominal_mapper: ?AST.Expr.Idx,
};

const ExprRecordState = struct {
    start: Token.Idx,
    record_start: Token.Idx,
    min_bp: u8,
    scratch_top: u32,
    ext: ?AST.Expr.Idx,
    nominal_mapper: ?AST.Expr.Idx,
};

const ExprRecordFieldState = struct {
    start: Token.Idx,
    record_start: Token.Idx,
    min_bp: u8,
    scratch_top: u32,
    ext: ?AST.Expr.Idx,
    nominal_mapper: ?AST.Expr.Idx,
    field_start: Token.Idx,
    name: Token.Idx,
};

const ExprLambdaAfterBodyState = struct {
    start: Token.Idx,
    min_bp: u8,
    args: AST.Pattern.Span,
    args_layout: AST.CollectionLayout,
};

const ExprLambdaArgsState = struct {
    start: Token.Idx,
    min_bp: u8,
    scratch_top: u32,
};

const ExprAfterExprState = struct {
    start: Token.Idx,
    min_bp: u8,
};

const ExprIfAfterThenState = struct {
    start: Token.Idx,
    min_bp: u8,
    condition: AST.Expr.Idx,
};

const ExprIfAfterElseState = struct {
    start: Token.Idx,
    min_bp: u8,
    condition: AST.Expr.Idx,
    then: AST.Expr.Idx,
};

const ExprMatchBranchState = struct {
    start: Token.Idx,
    min_bp: u8,
    matched: AST.Expr.Idx,
    scratch_top: u32,
};

const ExprMatchBranchAfterPatternState = struct {
    match_start: Token.Idx,
    min_bp: u8,
    matched: AST.Expr.Idx,
    scratch_top: u32,
    branch_start: Token.Idx,
};

const ExprMatchBranchAfterGuardState = struct {
    match_start: Token.Idx,
    min_bp: u8,
    matched: AST.Expr.Idx,
    scratch_top: u32,
    branch_start: Token.Idx,
    pattern: AST.Pattern.Idx,
    guard: ?AST.Expr.Idx,
};

const ExprMatchBranchAfterBodyState = struct {
    match_start: Token.Idx,
    min_bp: u8,
    matched: AST.Expr.Idx,
    scratch_top: u32,
    branch_start: Token.Idx,
    pattern: AST.Pattern.Idx,
    guard: ?AST.Expr.Idx,
};

const ExprForPatternState = struct {
    start: Token.Idx,
    min_bp: u8,
    kind: AST.ForKind,
};

const ExprForAfterListState = struct {
    start: Token.Idx,
    min_bp: u8,
    kind: AST.ForKind,
    pattern: AST.Pattern.Idx,
};

const ExprForAfterBodyState = struct {
    start: Token.Idx,
    min_bp: u8,
    kind: AST.ForKind,
    pattern: AST.Pattern.Idx,
    list_expr: AST.Expr.Idx,
};

const ExprBlockState = struct {
    start: Token.Idx,
    min_bp: u8,
    scope: DeclIndex.ScopeIdx,
    scratch_top: u32,
    previous_type_path_visible_start: usize,
};

const OpenSyntaxStack = struct {
    expr_kinds: std.ArrayList(ExprParentKind) = .empty,
    pattern_kinds: std.ArrayList(PatternParentKind) = .empty,
    type_kinds: std.ArrayList(TypeParentKind) = .empty,
    where_kinds: std.ArrayList(WhereParentKind) = .empty,
    statement_kinds: std.ArrayList(StatementParentKind) = .empty,
    associated_kinds: std.ArrayList(AssociatedParentKind) = .empty,
    expr_after_unary: std.ArrayList(ExprAfterUnaryState) = .empty,
    expr_pipe_after_rhs: std.ArrayList(ExprPipeAfterRhsState) = .empty,
    expr_pipe_inner: std.ArrayList(ExprPipeInnerState) = .empty,
    expr_string: std.ArrayList(ExprStringState) = .empty,
    expr_record_ext: std.ArrayList(ExprRecordExtState) = .empty,
    expr_record_field: std.ArrayList(ExprRecordFieldState) = .empty,
    expr_after_expr: std.ArrayList(ExprAfterExprState) = .empty,
    expr_if_after_then: std.ArrayList(ExprIfAfterThenState) = .empty,
    expr_if_after_else: std.ArrayList(ExprIfAfterElseState) = .empty,
    expr_match_after_pattern: std.ArrayList(ExprMatchBranchAfterPatternState) = .empty,
    expr_match_after_guard: std.ArrayList(ExprMatchBranchAfterGuardState) = .empty,
    expr_match_after_body: std.ArrayList(ExprMatchBranchAfterBodyState) = .empty,
    expr_for_pattern: std.ArrayList(ExprForPatternState) = .empty,
    expr_for_after_list: std.ArrayList(ExprForAfterListState) = .empty,
    expr_for_after_body: std.ArrayList(ExprForAfterBodyState) = .empty,
    expr_lambda_args: std.ArrayList(ExprLambdaArgsState) = .empty,
    statement_token: std.ArrayList(Token.Idx) = .empty,
    statement_decl_body: std.ArrayList(StatementDeclBodyState) = .empty,
    statement_var_body: std.ArrayList(StatementVarBodyState) = .empty,
    statement_for_pattern: std.ArrayList(StatementForPatternState) = .empty,
    statement_for_expr: std.ArrayList(StatementForExprState) = .empty,
    statement_for_body: std.ArrayList(StatementForBodyState) = .empty,
    statement_while_body: std.ArrayList(StatementWhileBodyState) = .empty,
    statement_type_anno: std.ArrayList(StatementTypeAnnoState) = .empty,
    statement_type_decl_anno: std.ArrayList(StatementTypeDeclAnnoState) = .empty,
    statement_type_decl_associated: std.ArrayList(TypeDeclAssociatedState) = .empty,
    statement_type_associated_statement: std.ArrayList(StatementAssociatedStatementState) = .empty,
    where_statement_type_anno: std.ArrayList(StatementTypeAnnoAfterWhereState) = .empty,
    where_statement_type_decl: std.ArrayList(StatementTypeDeclAfterWhereState) = .empty,
    where_statement_where_alias: std.ArrayList(StatementWhereAliasAfterWhereState) = .empty,
    where_clause_type: std.ArrayList(WhereClauseTypeState) = .empty,
    where_clause_alias: std.ArrayList(WhereClauseAliasState) = .empty,
    pattern_tag_args: std.ArrayList(PatternTagArgsState) = .empty,
    pattern_list: std.ArrayList(PatternListState) = .empty,
    pattern_tuple: std.ArrayList(PatternTupleState) = .empty,
    pattern_record_field: std.ArrayList(PatternRecordFieldState) = .empty,
    type_apply: std.ArrayList(TypeApplyState) = .empty,
    type_paren_item: std.ArrayList(TypeParenAfterItemState) = .empty,
    type_paren_fn_ret: std.ArrayList(TypeParenFnRetState) = .empty,
    type_zero_arg_fn_ret: std.ArrayList(TypeZeroArgFnRetState) = .empty,
    type_record_ext: std.ArrayList(TypeRecordExtState) = .empty,
    type_record_field: std.ArrayList(TypeRecordFieldState) = .empty,
    type_record_field_default: std.ArrayList(TypeRecordFieldDefaultState) = .empty,
    type_tag_union_ext: std.ArrayList(TypeTagUnionExtState) = .empty,
    type_tag_union_item: std.ArrayList(TypeTagUnionItemState) = .empty,
    type_fn_arg: std.ArrayList(TypeFnArgsState) = .empty,
    type_fn_ret: std.ArrayList(TypeFnAfterRetState) = .empty,

    fn deinit(self: *OpenSyntaxStack, allocator: std.mem.Allocator) void {
        inline for (@typeInfo(OpenSyntaxStack).@"struct".field_names) |field_name| {
            @field(self, field_name).deinit(allocator);
        }
    }

    inline fn payloadStack(self: *OpenSyntaxStack, comptime Payload: type) *std.ArrayList(Payload) {
        @setEvalBranchQuota(10_000);
        const Stack = std.ArrayList(Payload);
        comptime var matches = 0;
        comptime var stack_field_name: []const u8 = "";
        inline for (@typeInfo(OpenSyntaxStack).@"struct".field_names) |field_name| {
            if (@FieldType(OpenSyntaxStack, field_name) == Stack) {
                matches += 1;
                stack_field_name = field_name;
            }
        }
        if (matches == 0) {
            @compileError("unsupported expression open syntax payload: " ++ @typeName(Payload));
        }
        if (matches > 1) {
            @compileError("ambiguous expression open syntax payload: " ++ @typeName(Payload));
        }
        return &@field(self, stack_field_name);
    }

    inline fn peekPayload(self: *OpenSyntaxStack, comptime Payload: type) Payload {
        const stack = self.payloadStack(Payload);
        return stack.items[stack.items.len - 1];
    }

    inline fn pushWithKind(self: *OpenSyntaxStack, allocator: std.mem.Allocator, kind_stack: anytype, kind: anytype, comptime Payload: type, payload: Payload) std.mem.Allocator.Error!void {
        const stack = self.payloadStack(Payload);
        try stack.append(allocator, payload);
        errdefer _ = stack.pop();
        try kind_stack.append(allocator, kind);
    }

    inline fn pushExpr(self: *OpenSyntaxStack, allocator: std.mem.Allocator, kind: ExprParentKind, comptime Payload: type, payload: Payload) std.mem.Allocator.Error!void {
        try self.pushWithKind(allocator, &self.expr_kinds, kind, Payload, payload);
    }

    inline fn pushPattern(self: *OpenSyntaxStack, allocator: std.mem.Allocator, kind: PatternParentKind, comptime Payload: type, payload: Payload) std.mem.Allocator.Error!void {
        try self.pushWithKind(allocator, &self.pattern_kinds, kind, Payload, payload);
    }

    inline fn pushType(self: *OpenSyntaxStack, allocator: std.mem.Allocator, kind: TypeParentKind, comptime Payload: type, payload: Payload) std.mem.Allocator.Error!void {
        try self.pushWithKind(allocator, &self.type_kinds, kind, Payload, payload);
    }

    inline fn pushWhere(self: *OpenSyntaxStack, allocator: std.mem.Allocator, kind: WhereParentKind, comptime Payload: type, payload: Payload) std.mem.Allocator.Error!void {
        try self.pushWithKind(allocator, &self.where_kinds, kind, Payload, payload);
    }

    inline fn pushStatement(self: *OpenSyntaxStack, allocator: std.mem.Allocator, kind: StatementParentKind, comptime Payload: type, payload: Payload) std.mem.Allocator.Error!void {
        try self.pushWithKind(allocator, &self.statement_kinds, kind, Payload, payload);
    }

    inline fn pushAssociated(self: *OpenSyntaxStack, allocator: std.mem.Allocator, kind: AssociatedParentKind, comptime Payload: type, payload: Payload) std.mem.Allocator.Error!void {
        try self.pushWithKind(allocator, &self.associated_kinds, kind, Payload, payload);
    }

    inline fn pushExprMarker(self: *OpenSyntaxStack, allocator: std.mem.Allocator, kind: ExprParentKind) std.mem.Allocator.Error!void {
        try self.expr_kinds.append(allocator, kind);
    }

    inline fn pushPatternMarker(self: *OpenSyntaxStack, allocator: std.mem.Allocator, kind: PatternParentKind) std.mem.Allocator.Error!void {
        try self.pattern_kinds.append(allocator, kind);
    }

    inline fn peekKind(comptime Kind: type, kind_stack: *const std.ArrayList(Kind)) ?Kind {
        if (kind_stack.items.len == 0) return null;
        return kind_stack.items[kind_stack.items.len - 1];
    }

    inline fn peekExpr(self: *const OpenSyntaxStack) ?ExprParentKind {
        return peekKind(ExprParentKind, &self.expr_kinds);
    }

    inline fn peekExprIsPipeRhs(self: *const OpenSyntaxStack) bool {
        const kind = self.peekExpr() orelse return false;
        return kind == .expr_pipe_rhs or
            kind == .expr_pipe_rhs_requires_method or
            kind == .expr_pipe_rhs_method_call;
    }

    inline fn notePipeMethodCall(self: *OpenSyntaxStack) void {
        if (!self.peekExprIsPipeRhs()) return;
        self.expr_kinds.items[self.expr_kinds.items.len - 1] = .expr_pipe_rhs_method_call;
    }

    inline fn notePipeNonMethodPostfix(self: *OpenSyntaxStack) void {
        if (self.peekExpr() == .expr_pipe_rhs_method_call) {
            self.expr_kinds.items[self.expr_kinds.items.len - 1] = .expr_pipe_rhs;
        }
    }

    inline fn peekPattern(self: *const OpenSyntaxStack) ?PatternParentKind {
        return peekKind(PatternParentKind, &self.pattern_kinds);
    }

    inline fn peekType(self: *const OpenSyntaxStack) ?TypeParentKind {
        return peekKind(TypeParentKind, &self.type_kinds);
    }

    inline fn peekWhere(self: *const OpenSyntaxStack) ?WhereParentKind {
        return peekKind(WhereParentKind, &self.where_kinds);
    }

    inline fn peekStatement(self: *const OpenSyntaxStack) ?StatementParentKind {
        return peekKind(StatementParentKind, &self.statement_kinds);
    }

    inline fn peekAssociated(self: *const OpenSyntaxStack) ?AssociatedParentKind {
        return peekKind(AssociatedParentKind, &self.associated_kinds);
    }

    inline fn popPayloadWithKind(self: *OpenSyntaxStack, comptime Kind: type, kind_stack: *std.ArrayList(Kind), expected: Kind, comptime Payload: type) Payload {
        const kind = kind_stack.pop() orelse base.invariant("parser invariant violated: popped an empty {s} stack", .{@typeName(Kind)});
        std.debug.assert(kind == expected);
        return self.payloadStack(Payload).pop() orelse base.invariant("parser invariant violated: popped an empty {s} payload stack", .{@typeName(Payload)});
    }

    inline fn popExprPayload(self: *OpenSyntaxStack, expected: ExprParentKind, comptime Payload: type) Payload {
        return self.popPayloadWithKind(ExprParentKind, &self.expr_kinds, expected, Payload);
    }

    inline fn popPatternPayload(self: *OpenSyntaxStack, expected: PatternParentKind, comptime Payload: type) Payload {
        return self.popPayloadWithKind(PatternParentKind, &self.pattern_kinds, expected, Payload);
    }

    inline fn popTypePayload(self: *OpenSyntaxStack, expected: TypeParentKind, comptime Payload: type) Payload {
        return self.popPayloadWithKind(TypeParentKind, &self.type_kinds, expected, Payload);
    }

    inline fn popWherePayload(self: *OpenSyntaxStack, expected: WhereParentKind, comptime Payload: type) Payload {
        return self.popPayloadWithKind(WhereParentKind, &self.where_kinds, expected, Payload);
    }

    inline fn popStatementPayload(self: *OpenSyntaxStack, expected: StatementParentKind, comptime Payload: type) Payload {
        return self.popPayloadWithKind(StatementParentKind, &self.statement_kinds, expected, Payload);
    }

    inline fn popAssociatedPayload(self: *OpenSyntaxStack, expected: AssociatedParentKind, comptime Payload: type) Payload {
        return self.popPayloadWithKind(AssociatedParentKind, &self.associated_kinds, expected, Payload);
    }

    inline fn popMarkerWithKind(comptime Kind: type, kind_stack: *std.ArrayList(Kind), expected: Kind) void {
        const kind = kind_stack.pop() orelse base.invariant("parser invariant violated: popped an empty {s} stack", .{@typeName(Kind)});
        std.debug.assert(kind == expected);
    }

    inline fn popExprMarker(self: *OpenSyntaxStack, expected: ExprParentKind) void {
        popMarkerWithKind(ExprParentKind, &self.expr_kinds, expected);
    }

    inline fn popPatternMarker(self: *OpenSyntaxStack, expected: PatternParentKind) void {
        popMarkerWithKind(PatternParentKind, &self.pattern_kinds, expected);
    }

    fn clearRetainingCapacity(self: *OpenSyntaxStack) void {
        inline for (@typeInfo(OpenSyntaxStack).@"struct".field_names) |field_name| {
            @field(self, field_name).clearRetainingCapacity();
        }
    }

    fn isEmpty(self: *const OpenSyntaxStack) bool {
        inline for (@typeInfo(OpenSyntaxStack).@"struct".field_names) |field_name| {
            if (@field(self, field_name).items.len != 0) return false;
        }
        return true;
    }
};

const ParserKernelScratch = struct {
    open_syntax: OpenSyntaxStack = .{},
    collections: ExprCollectionStack = .{},
    binary_rhs: ExprBinaryRhsStack = .{},
    lambda_body: ExprLambdaBodyStack = .{},
    blocks: ExprBlockStack = .{},
    pattern_roots: PatternRootStack = .{},
    associated_blocks: StatementAssociatedBlockStack = .{},

    fn deinit(self: *ParserKernelScratch, allocator: std.mem.Allocator) void {
        inline for (@typeInfo(ParserKernelScratch).@"struct".field_names) |field_name| {
            @field(self, field_name).deinit(allocator);
        }
    }

    fn clearRetainingCapacity(self: *ParserKernelScratch) void {
        inline for (@typeInfo(ParserKernelScratch).@"struct".field_names) |field_name| {
            @field(self, field_name).clearRetainingCapacity();
        }
    }

    fn isEmpty(self: *const ParserKernelScratch) bool {
        inline for (@typeInfo(ParserKernelScratch).@"struct".field_names) |field_name| {
            if (!@field(self, field_name).isEmpty()) return false;
        }
        return true;
    }
};

const TypeAfterPrimaryState = struct {
    start: Token.Idx,
    looking_for_args: TyFnArgs,
};

const TypeApplyState = struct {
    start: Token.Idx,
    scratch_top: u32,
    looking_for_args: TyFnArgs,
};

const TypeParenState = struct {
    start: Token.Idx,
    after_round: Token.Idx,
    scratch_top: u32,
    saw_comma: bool,
    expect_close: bool,
    looking_for_args: TyFnArgs,
};

const TypeParenAfterItemState = struct {
    start: Token.Idx,
    after_round: Token.Idx,
    scratch_top: u32,
    saw_comma: bool,
    looking_for_args: TyFnArgs,
};

const TypeParenFnRetState = struct {
    start: Token.Idx,
    after_round: Token.Idx,
    scratch_top: u32,
    args: AST.TypeAnno.Span,
    effectful: bool,
    looking_for_args: TyFnArgs,
};

const TypeZeroArgFnRetState = struct {
    start: Token.Idx,
    effectful: bool,
    args: AST.TypeAnno.Span,
    looking_for_args: TyFnArgs,
};

const TypeRecordState = struct {
    start: Token.Idx,
    scratch_top: u32,
    ext: AST.TypeAnno.Ext,
    looking_for_args: TyFnArgs,
};

const TypeRecordExtState = struct {
    start: Token.Idx,
    scratch_top: u32,
    double_dot: Token.Idx,
    looking_for_args: TyFnArgs,
};

const TypeRecordFieldState = struct {
    record_start: Token.Idx,
    scratch_top: u32,
    field_start: Token.Idx,
    name: Token.Idx,
    optional_mark: ?Token.Idx,
    ext: AST.TypeAnno.Ext,
    looking_for_args: TyFnArgs,
};

const TypeRecordFieldDefaultState = struct {
    record_start: Token.Idx,
    scratch_top: u32,
    field_start: Token.Idx,
    name: Token.Idx,
    optional_mark: ?Token.Idx,
    ext: AST.TypeAnno.Ext,
    looking_for_args: TyFnArgs,
    ty: AST.TypeAnno.Idx,
};

const TypeTagUnionState = struct {
    start: Token.Idx,
    scratch_top: u32,
    ext: AST.TypeAnno.Ext,
    looking_for_args: TyFnArgs,
};

const TypeTagUnionExtState = struct {
    start: Token.Idx,
    scratch_top: u32,
    double_dot: Token.Idx,
    looking_for_args: TyFnArgs,
};

const TypeTagUnionItemState = struct {
    start: Token.Idx,
    scratch_top: u32,
    ext: AST.TypeAnno.Ext,
    was_collecting: bool,
    looking_for_args: TyFnArgs,
};

const TypeFnArgsState = struct {
    start: Token.Idx,
    scratch_top: u32,
};

const TypeFnAfterRetState = struct {
    start: Token.Idx,
    args: AST.TypeAnno.Span,
    effectful: bool,
};

/// Parses a qualification chain (e.g., "json.Core.Utf8" -> ["json", "Core"])
/// Returns the qualifiers and the final token
fn readQualificationChain(self: *Parser, mode: QualificationMode) std.mem.Allocator.Error!QualificationResult {
    std.debug.assert(self.peek() == .UpperIdent or self.peek() == .LowerIdent);

    const scratch_top = self.store.scratchTop(Token);
    var final_token = self.pos; // Capture position of the identifier
    var is_upper = true;
    const accepts_trivia_separated_segments =
        mode == .expression_primary and self.peek() == .UpperIdent;
    const stops_at_value_boundary = mode != .all_segments;

    const saved_pos = self.pos;
    self.advance();

    var saw_qualifier = false;
    var saw_lower_segment = false;
    while (true) {
        if (stops_at_value_boundary and saw_lower_segment) break;

        const next = self.peek();
        if (next == .NoSpaceDotUpperIdent or
            (accepts_trivia_separated_segments and next == .DotUpperIdent))
        {
            saw_qualifier = true;
            try self.store.addScratch(Token, final_token);
            final_token = self.pos;
            is_upper = true;
            self.advance();
        } else if (next == .NoSpaceDotLowerIdent or
            (accepts_trivia_separated_segments and next == .DotLowerIdent))
        {
            saw_qualifier = true;
            try self.store.addScratch(Token, final_token);
            final_token = self.pos;
            is_upper = false;
            saw_lower_segment = true;
            try self.reportVarSpelledDotName(final_token);
            self.advance();
        } else {
            break;
        }
    }
    if (!saw_qualifier) {
        self.pos = saved_pos;
    }

    const qualifiers = try self.store.spanFrom(Token, scratch_top);

    return QualificationResult{
        .qualifiers = qualifiers,
        .final_token = final_token,
        .is_upper = is_upper,
    };
}

/// Parses the name of a where alias reference (e.g. the `.Json.Decodable` of
/// `where [a.Json.Decodable]`). Unlike `readQualificationChain` this starts at
/// the dot segment following the receiving type variable, so the receiver never
/// becomes a module qualifier.
fn readWhereAliasQualificationChain(self: *Parser) std.mem.Allocator.Error!QualificationResult {
    std.debug.assert(self.peek() == .NoSpaceDotUpperIdent or self.peek() == .DotUpperIdent);

    const scratch_top = self.store.scratchTop(Token);
    var final_token = self.pos;
    self.advance();

    while (self.peek() == .NoSpaceDotUpperIdent or self.peek() == .DotUpperIdent) {
        try self.store.addScratch(Token, final_token);
        final_token = self.pos;
        self.advance();
    }

    return QualificationResult{
        .qualifiers = try self.store.spanFrom(Token, scratch_top),
        .final_token = final_token,
        .is_upper = true,
    };
}

/// Whether `expr` is a literal that could take a type suffix, wrapped in one
/// or more pairs of parentheses, as in `(1)`. A type suffix after it, as in
/// `(1).U64`, belongs directly on the literal.
fn isParenthesizedLiteral(self: *Parser, expr: AST.Expr.Idx) bool {
    var current = self.store.getExpr(expr);
    var parenthesized = false;
    while (current == .tuple) {
        const items = self.store.exprSlice(current.tuple.items);
        if (items.len != 1) return false;
        current = self.store.getExpr(items[0]);
        parenthesized = true;
    }
    return parenthesized and switch (current) {
        .int, .frac, .string, .multiline_string => true,
        .single_quote => |single_quote| single_quote.type_suffix == null,
        .apply,
        .arrow_call,
        .var_update_call,
        .bin_op,
        .block,
        .@"break",
        .@"continue",
        .crash,
        .dbg,
        .ellipsis,
        .field_access,
        .for_expr,
        .ident,
        .if_then_else,
        .if_without_else,
        .lambda,
        .list,
        .malformed,
        .match,
        .method_call,
        .nominal_apply,
        .nominal_record,
        .record,
        .record_builder,
        .record_updater,
        .@"return",
        .string_part,
        .suffix_single_question,
        .tag,
        .tuple,
        .tuple_access,
        .incomplete_access,
        .typed_frac,
        .typed_int,
        .typed_multiline_string,
        .typed_string,
        .unary_op,
        => false,
    };
}

/// Parse a Roc expression with the lowest binding power.
pub fn runExpr(self: *Parser) std.mem.Allocator.Error!AST.Expr.Idx {
    const trace = tracy.trace(@src());
    defer trace.end();

    return try self.runExprBp(0);
}

/// Parse a Roc expression with a caller-provided minimum binding power.
pub fn runExprBp(self: *Parser, min_bp: u8) std.mem.Allocator.Error!AST.Expr.Idx {
    const trace = tracy.trace(@src());
    defer trace.end();

    return try self.runExprRoot(min_bp);
}

const TyFnArgs = enum {
    not_looking_for_args,
    looking_for_args,
    looking_for_type_arg,
};

const ExprKernelRoot = enum {
    expr,
    statement,
    associated_block,
    pattern,
    type_anno,
};

fn ExprKernelReturn(comptime root: ExprKernelRoot) type {
    return switch (root) {
        .expr => AST.Expr.Idx,
        .statement => AST.Statement.Idx,
        .associated_block => AST.Associated,
        .pattern => AST.Pattern.Idx,
        .type_anno => AST.TypeAnno.Idx,
    };
}

fn runExprRoot(self: *Parser, min_bp: u8) std.mem.Allocator.Error!AST.Expr.Idx {
    return try self.runExprStatementKernel(.expr, min_bp, undefined, undefined, null, .alternatives_forbidden, undefined);
}

fn runStatementRoot(self: *Parser, statement_type: StatementType) std.mem.Allocator.Error!AST.Statement.Idx {
    return try self.runExprStatementKernel(.statement, 0, statement_type, undefined, null, .alternatives_forbidden, undefined);
}

fn runTypeAnnoRoot(self: *Parser, looking_for_args: TyFnArgs) std.mem.Allocator.Error!AST.TypeAnno.Idx {
    return try self.runExprStatementKernel(.type_anno, 0, undefined, undefined, null, .alternatives_forbidden, looking_for_args);
}

/// A top-level comma distinguishes a mistaken record separator from a block
/// assignment. Delimited expressions and lambda parameters own their commas,
/// and so does a function type's argument list, which an arrow at this level
/// follows: a record field's value has none.
fn braceHasFieldComma(self: *const Parser) bool {
    var token = self.pos + 2;
    var depth: u32 = 0;
    var lambda_params = false;
    var record_comma = false;
    const tags = self.tok_buf.tokens.items(.tag);
    while (token < tags.len) : (token += 1) {
        const tag = tags[token];
        if (depth == 0 and (tag == .OpenRound or tag == .NoSpaceOpenRound or tag == .OpenSquare or tag == .OpenCurly)) {
            // Nothing inside a nested group decides the answer, so a matched
            // group is skipped whole.
            const close = self.bracket_matches.any[token];
            if (close != no_bracket_match) {
                token = close;
                continue;
            }
        }
        if (tag == .OpenRound or tag == .NoSpaceOpenRound or tag == .OpenSquare or
            tag == .OpenCurly or tag == .OpenStringInterpolation or tag == .StringStart)
        {
            depth += 1;
        } else if (tag == .CloseRound or tag == .CloseSquare or tag == .CloseCurly or
            tag == .CloseStringInterpolation or tag == .StringEnd)
        {
            if (depth == 0) return record_comma;
            depth -= 1;
        } else if (depth == 0 and tag == .OpBar) {
            lambda_params = !lambda_params;
        } else if (depth == 0 and !lambda_params and tag == .Comma) {
            record_comma = true;
        } else if (depth == 0 and (tag == .OpArrow or tag == .OpFatArrow)) {
            record_comma = false;
        } else if (depth == 0 and record_comma and tag == .LowerIdent and
            token + 1 < tags.len and tags[token + 1] == .OpAssign)
        {
            return true;
        } else if (tag == .EndOfFile) {
            return record_comma;
        }
    }
    return record_comma;
}

fn runExprStatementKernel(
    self: *Parser,
    comptime root: ExprKernelRoot,
    min_bp: u8,
    root_statement_type: StatementType,
    associated_start: Token.Idx,
    owner_type_path: ?DeclIndex.TypePathIdx,
    root_pattern_alternatives: Alternatives,
    root_type_args: TyFnArgs,
) std.mem.Allocator.Error!ExprKernelReturn(root) {
    const open_allocator = self.gpa;
    const expr_scratch = &self.expr_kernel_scratch;
    std.debug.assert(expr_scratch.isEmpty());
    defer expr_scratch.clearRetainingCapacity();
    const open_syntax = &expr_scratch.open_syntax;

    const ExprLabel = enum {
        prefix,
        suffix,
        complete,
        collection_next,
        string_next,
        record_fields_next,
        record_finish,
        match_branch_next,
        block_next,
        block_finish,
        pattern_root_next,
        pattern_prefix,
        pattern_complete,
        pattern_tag_args_next,
        pattern_list_next,
        pattern_list_finish,
        pattern_record_next,
        pattern_record_finish,
        pattern_tuple_next,
        pattern_tuple_finish,
        type_prefix,
        type_after_primary,
        type_complete,
        type_apply_next,
        type_paren_next,
        type_record_next,
        type_record_finish,
        type_tag_union_next,
        type_tag_union_finish,
        type_fn_args_next,
        where_start,
        where_clause_next,
        where_after_clause,
        where_finish,
        where_complete,
        statement_type_decl_finish,
        statement_start,
        statement_complete,
        associated_next,
        associated_finish,
    };

    var expr_state = ExprState{ .start = self.pos, .min_bp = if (root == .expr) min_bp else 0 };
    var expr_finish_state: ExprFinishState = undefined;
    const expr_collections = &expr_scratch.collections;
    const expr_binary_rhs_stack = &expr_scratch.binary_rhs;
    var expr_string_state: ExprStringState = undefined;
    var expr_record_state: ExprRecordState = undefined;
    const expr_lambda_body_stack = &expr_scratch.lambda_body;
    var expr_match_branch_state: ExprMatchBranchState = undefined;
    const expr_blocks = &expr_scratch.blocks;
    var last_expr: ?AST.Expr.Idx = null;
    var pattern_root_state = PatternRootState{
        .outer_start = self.pos,
        .scratch_top = self.store.scratchTop(AST.Pattern),
        .alternatives = if (root == .pattern) root_pattern_alternatives else .alternatives_forbidden,
    };
    const pattern_roots = &expr_scratch.pattern_roots;
    var pattern_tag_args_state: PatternTagArgsState = undefined;
    var pattern_list_state: PatternListState = undefined;
    var pattern_record_state: PatternRecordState = undefined;
    var pattern_tuple_state: PatternTupleState = undefined;
    var pattern_alternatives = if (root == .pattern) root_pattern_alternatives else Alternatives.alternatives_forbidden;
    var last_pattern: ?AST.Pattern.Idx = null;
    var statement_type = switch (root) {
        .statement, .associated_block => root_statement_type,
        .expr, .pattern, .type_anno => StatementType.in_body,
    };
    var last_statement: ?AST.Statement.Idx = null;
    const associated_blocks = &expr_scratch.associated_blocks;
    const type_path_stack_top = self.type_path_stack.items.len;
    const type_path_stack_visible_start = self.type_path_stack_visible_start;
    const collect_type_dependencies_start = self.collect_type_dependencies;
    errdefer self.type_path_stack.shrinkRetainingCapacity(type_path_stack_top);
    errdefer self.type_path_stack_visible_start = type_path_stack_visible_start;
    errdefer self.collect_type_dependencies = collect_type_dependencies_start;
    var type_args = if (root == .type_anno) root_type_args else TyFnArgs.not_looking_for_args;
    var type_after_primary_state: TypeAfterPrimaryState = undefined;
    var type_apply_state: TypeApplyState = undefined;
    var type_paren_state: TypeParenState = undefined;
    var type_record_state: TypeRecordState = undefined;
    var type_tag_union_state: TypeTagUnionState = undefined;
    var type_fn_args_state: TypeFnArgsState = undefined;
    var last_type_anno: ?AST.TypeAnno.Idx = null;
    var where_state: WhereState = undefined;
    var last_where: ?AST.Collection.Idx = null;
    var statement_type_decl_ready_state: StatementTypeDeclReadyState = undefined;
    var expr_match_guard_depth: u32 = 0;

    if (root == .associated_block) {
        if (self.peek() == .OpenCurly) {
            self.advance();
        }

        var pushed_type_path = false;
        if (owner_type_path) |path| {
            try self.type_path_stack.append(self.gpa, path);
            pushed_type_path = true;
        }

        const assoc_scope = try self.enterDeclScope(.associated, .none, .{ .start = associated_start, .end = associated_start });
        try associated_blocks.enter(open_allocator, .{
            .start = associated_start,
            .scope = assoc_scope,
            .scratch_top = self.store.scratchTop(AST.Statement),
            .pushed_type_path = pushed_type_path,
        });
    }

    expr_kernel: switch (switch (root) {
        .expr => ExprLabel.prefix,
        .statement => ExprLabel.statement_start,
        .associated_block => ExprLabel.associated_next,
        .pattern => ExprLabel.pattern_root_next,
        .type_anno => ExprLabel.type_prefix,
    }) {
        .prefix => {
            const tok = self.peek();
            const tok_int = @backingInt(tok);

            if (tok_int < @backingInt(Token.Tag.UpperIdent)) {
                if (tok == .EndOfFile) {
                    const start = self.pos;
                    const expr = try self.pushMalformed(AST.Expr.Idx, .expr_unexpected_token, start);
                    expr_finish_state = .{ .start = start, .min_bp = expr_state.min_bp, .expr = expr };
                    continue :expr_kernel .suffix;
                }
                if (tok == .Int) {
                    const start = self.pos;
                    self.advance();
                    const deprecated = try self.addNumberLiteral(start, .int);
                    const literal = deprecated.literal;
                    const deprecated_region = AST.TokenizedRegion{ .start = start, .end = self.pos };
                    try self.pushDeprecatedNumberSuffixDiagnostic(deprecated.deprecated_suffix, deprecated_region);

                    if (self.peek() == .NoSpaceDotInt) {
                        last_expr = try self.pushMalformed(AST.Expr.Idx, .expr_dot_suffix_not_allowed, self.pos);
                        expr_finish_state = .{ .start = start, .min_bp = expr_state.min_bp, .expr = last_expr.? };
                        continue :expr_kernel .suffix;
                    }

                    const expr = if (try self.typeSuffixFromDeprecatedSuffix(deprecated.deprecated_suffix)) |type_suffix|
                        try self.store.addExpr(.{ .typed_int = .{
                            .token = start,
                            .type_suffix = type_suffix,
                            .literal = literal,
                            .region = deprecated_region,
                        } })
                    else if (try self.parseOptionalLiteralTypeSuffix()) |type_suffix|
                        try self.store.addExpr(.{ .typed_int = .{
                            .token = start,
                            .type_suffix = type_suffix,
                            .literal = literal,
                            .region = .{ .start = start, .end = self.pos },
                        } })
                    else
                        try self.store.addExpr(.{ .int = .{
                            .token = start,
                            .literal = literal,
                            .region = deprecated_region,
                        } });
                    expr_finish_state = .{ .start = start, .min_bp = expr_state.min_bp, .expr = expr };
                    continue :expr_kernel .suffix;
                }
                if (tok == .Float) {
                    const start = self.pos;
                    self.advance();
                    const deprecated = try self.addNumberLiteral(start, .frac);
                    const literal = deprecated.literal;
                    const deprecated_region = AST.TokenizedRegion{ .start = start, .end = self.pos };
                    try self.pushDeprecatedNumberSuffixDiagnostic(deprecated.deprecated_suffix, deprecated_region);

                    const expr = if (try self.typeSuffixFromDeprecatedSuffix(deprecated.deprecated_suffix)) |type_suffix|
                        try self.store.addExpr(.{ .typed_frac = .{
                            .token = start,
                            .type_suffix = type_suffix,
                            .literal = literal,
                            .region = deprecated_region,
                        } })
                    else if (try self.parseOptionalLiteralTypeSuffix()) |type_suffix|
                        try self.store.addExpr(.{ .typed_frac = .{
                            .token = start,
                            .type_suffix = type_suffix,
                            .literal = literal,
                            .region = .{ .start = start, .end = self.pos },
                        } })
                    else
                        try self.store.addExpr(.{ .frac = .{
                            .token = start,
                            .literal = literal,
                            .region = deprecated_region,
                        } });
                    expr_finish_state = .{ .start = start, .min_bp = expr_state.min_bp, .expr = expr };
                    continue :expr_kernel .suffix;
                }
                if (tok == .StringStart or tok == .MultilineStringStart) {
                    const start = self.pos;
                    const multiline = self.peek() == .MultilineStringStart;
                    self.advance();
                    expr_string_state = .{
                        .start = start,
                        .min_bp = expr_state.min_bp,
                        .scratch_top = self.store.scratchTop(AST.Expr),
                        .multiline = multiline,
                    };
                    continue :expr_kernel .string_next;
                }
                if (tok == .SingleQuote) {
                    const start = self.pos;
                    self.advance();
                    const type_suffix = try self.parseOptionalLiteralTypeSuffix();
                    const expr = try self.store.addExpr(.{ .single_quote = .{
                        .token = start,
                        .type_suffix = type_suffix,
                        .region = .{ .start = start, .end = self.pos },
                    } });
                    expr_finish_state = .{ .start = start, .min_bp = expr_state.min_bp, .expr = expr };
                    continue :expr_kernel .suffix;
                }
            } else if (tok_int < @backingInt(Token.Tag.OpPlus)) {
                if (tok == .LowerIdent or tok == .NamedUnderscore) {
                    const start = self.pos;
                    self.advance();
                    const empty_qualifiers = try self.store.spanFrom(Token, self.store.scratchTop(Token));
                    const expr = try self.store.addExpr(.{ .ident = .{
                        .token = start,
                        .qualifiers = empty_qualifiers,
                        .region = .{ .start = start, .end = self.pos },
                    } });
                    expr_finish_state = .{ .start = start, .min_bp = expr_state.min_bp, .expr = expr };
                    continue :expr_kernel .suffix;
                }
                if (tok == .UpperIdent) {
                    const start = self.pos;
                    const qual_result = try self.readQualificationChain(.expression_primary);
                    self.pos = qual_result.final_token + 1;
                    const expr = if (qual_result.is_upper)
                        try self.store.addExpr(.{ .tag = .{
                            .token = qual_result.final_token,
                            .qualifiers = qual_result.qualifiers,
                            .region = .{ .start = start, .end = self.pos },
                        } })
                    else
                        try self.store.addExpr(.{ .ident = .{
                            .token = qual_result.final_token,
                            .qualifiers = qual_result.qualifiers,
                            .region = .{ .start = start, .end = self.pos },
                        } });
                    expr_finish_state = .{ .start = start, .min_bp = expr_state.min_bp, .expr = expr };
                    continue :expr_kernel .suffix;
                }
                if (tok == .OpenSquare) {
                    const start = self.pos;
                    self.advance();
                    try expr_collections.enter(open_allocator, .{
                        .start = start,
                        .min_bp = expr_state.min_bp,
                        .scratch_top = self.store.scratchTop(AST.Expr),
                        .end_token = .CloseSquare,
                        .result = .list,
                        .close_error = .expected_expr_close_square_or_comma,
                    });
                    continue :expr_kernel .collection_next;
                }
                if (tok == .NoSpaceOpenRound or tok == .OpenRound) {
                    const start = self.pos;
                    self.advance();
                    try expr_collections.enter(open_allocator, .{
                        .start = start,
                        .min_bp = expr_state.min_bp,
                        .scratch_top = self.store.scratchTop(AST.Expr),
                        .end_token = .CloseRound,
                        .result = .tuple,
                        .close_error = .expected_expr_close_round_or_comma,
                    });
                    continue :expr_kernel .collection_next;
                }
                if (tok == .OpenCurly) {
                    const start = self.pos;
                    self.advance();

                    if (self.peek() == .CloseCurly) {
                        expr_record_state = .{
                            .start = start,
                            .record_start = start,
                            .min_bp = expr_state.min_bp,
                            .scratch_top = self.store.scratchTop(AST.RecordField),
                            .ext = null,
                            .nominal_mapper = null,
                        };
                        continue :expr_kernel .record_finish;
                    } else if (self.peek() == .DoubleDot) {
                        self.advance();
                        try open_syntax.pushExpr(open_allocator, .expr_record_ext, ExprRecordExtState, .{
                            .start = start,
                            .record_start = start,
                            .min_bp = expr_state.min_bp,
                            .nominal_mapper = null,
                        });
                        expr_state = .{ .start = self.pos, .min_bp = 0 };
                        continue :expr_kernel .prefix;
                    } else if (self.peek() == .LowerIdent and
                        (self.peekNext() == .Comma or
                            self.peekNext() == .OpColon or
                            (self.peekNext() == .OpAssign and self.braceHasFieldComma()) or
                            (self.peekNext() == .CloseCurly and open_syntax.peekExpr() == .expr_record_field)))
                    {
                        // A punned single-field record is otherwise ambiguous
                        // with a do-nothing block. When it is directly nested as
                        // a record field value, the surrounding record provides
                        // the same unambiguous nesting as `{ { field } }`.
                        var is_block = false;
                        if (self.peekNext() == .OpColon) {
                            // Scan this brace's own level, jumping over each
                            // nested group, for a `name =` statement.
                            var lookahead_pos = self.pos + 2;
                            const tags = self.tok_buf.tokens.items(.tag);
                            // A comma separates record fields unless an arrow
                            // follows it at this level: a record field's value
                            // has none, but a function type's argument list
                            // does, so that comma belongs to a type annotation.
                            var record_comma = false;
                            while (lookahead_pos < tags.len) {
                                const lookahead_tag = tags[lookahead_pos];
                                if (lookahead_tag == .OpenRound or lookahead_tag == .NoSpaceOpenRound or lookahead_tag == .OpenSquare or lookahead_tag == .OpenCurly) {
                                    const close = self.bracket_matches.any[lookahead_pos];
                                    if (close == no_bracket_match) break;
                                    lookahead_pos = close + 1;
                                    continue;
                                } else if (lookahead_tag == .CloseRound or lookahead_tag == .CloseSquare or lookahead_tag == .CloseCurly) {
                                    break;
                                } else if (lookahead_tag == .Comma) {
                                    record_comma = true;
                                } else if (lookahead_tag == .OpArrow or lookahead_tag == .OpFatArrow) {
                                    record_comma = false;
                                } else if (lookahead_tag == .LowerIdent) {
                                    if (lookahead_pos + 1 < tags.len and tags[lookahead_pos + 1] == .OpAssign) {
                                        is_block = !record_comma;
                                        break;
                                    }
                                } else if (lookahead_tag == .EndOfFile) {
                                    break;
                                }
                                lookahead_pos += 1;
                            }
                        }
                        if (is_block) {
                            const previous_type_path_visible_start = self.type_path_stack_visible_start;
                            self.type_path_stack_visible_start = self.type_path_stack.items.len;
                            const block_scope = try self.enterDeclScope(.block, .none, .{ .start = start, .end = start });
                            try expr_blocks.enter(open_allocator, .{
                                .start = start,
                                .min_bp = expr_state.min_bp,
                                .scope = block_scope,
                                .scratch_top = self.store.scratchTop(AST.Statement),
                                .previous_type_path_visible_start = previous_type_path_visible_start,
                            });
                            continue :expr_kernel .block_next;
                        }
                        expr_record_state = .{
                            .start = start,
                            .record_start = start,
                            .min_bp = expr_state.min_bp,
                            .scratch_top = self.store.scratchTop(AST.RecordField),
                            .ext = null,
                            .nominal_mapper = null,
                        };
                        continue :expr_kernel .record_fields_next;
                    } else {
                        const previous_type_path_visible_start = self.type_path_stack_visible_start;
                        self.type_path_stack_visible_start = self.type_path_stack.items.len;
                        const block_scope = try self.enterDeclScope(.block, .none, .{ .start = start, .end = start });
                        try expr_blocks.enter(open_allocator, .{
                            .start = start,
                            .min_bp = expr_state.min_bp,
                            .scope = block_scope,
                            .scratch_top = self.store.scratchTop(AST.Statement),
                            .previous_type_path_visible_start = previous_type_path_visible_start,
                        });
                        continue :expr_kernel .block_next;
                    }
                }
            } else if (tok_int < @backingInt(Token.Tag.KwApp)) {
                if (tok == .OpUnaryMinus or tok == .OpBang) {
                    const start = self.pos;
                    const operator_token = start;
                    self.advance();
                    try open_syntax.pushExpr(open_allocator, .expr_unary, ExprAfterUnaryState, .{ .start = start, .min_bp = expr_state.min_bp, .operator = operator_token });
                    expr_state = .{ .start = self.pos, .min_bp = 100 };
                    continue :expr_kernel .prefix;
                }
                if (tok == .OpBar) {
                    const start = self.pos;
                    self.advance();
                    const lambda_args_state = ExprLambdaArgsState{
                        .start = start,
                        .min_bp = expr_state.min_bp,
                        .scratch_top = self.store.scratchTop(AST.Pattern),
                    };
                    if (self.peek() == .OpBar) {
                        self.advance();
                        const args = try self.store.spanFrom(AST.Pattern, lambda_args_state.scratch_top);
                        try expr_lambda_body_stack.enter(open_allocator, .{
                            .start = lambda_args_state.start,
                            .min_bp = lambda_args_state.min_bp,
                            .args = args,
                            .args_layout = .compact,
                        });
                        try open_syntax.pushExprMarker(open_allocator, .expr_lambda_body);
                        expr_state = .{ .start = self.pos, .min_bp = 0 };
                        continue :expr_kernel .prefix;
                    }
                    try open_syntax.pushPattern(open_allocator, .expr_lambda_args, ExprLambdaArgsState, lambda_args_state);
                    pattern_root_state = .{
                        .outer_start = self.pos,
                        .scratch_top = self.store.scratchTop(AST.Pattern),
                        .alternatives = .alternatives_forbidden,
                    };
                    continue :expr_kernel .pattern_root_next;
                }
                if (tok == .TripleDot) {
                    const start = self.pos;
                    self.advance();
                    const expr = try self.store.addExpr(.{ .ellipsis = .{
                        .region = .{ .start = start, .end = self.pos },
                    } });
                    expr_finish_state = .{ .start = start, .min_bp = expr_state.min_bp, .expr = expr };
                    continue :expr_kernel .suffix;
                }
            } else {
                if (tok == .KwIf) {
                    const start = self.pos;
                    self.advance();
                    try open_syntax.pushExpr(open_allocator, .expr_if, ExprAfterExprState, .{ .start = start, .min_bp = expr_state.min_bp });
                    expr_state = .{ .start = self.pos, .min_bp = 0 };
                    continue :expr_kernel .prefix;
                }
                if (tok == .KwMatch) {
                    const start = self.pos;
                    self.advance();
                    try open_syntax.pushExpr(open_allocator, .expr_match, ExprAfterExprState, .{ .start = start, .min_bp = expr_state.min_bp });
                    expr_state = .{ .start = self.pos, .min_bp = 0 };
                    continue :expr_kernel .prefix;
                }
                if (tok == .KwDbg) {
                    const start = self.pos;
                    self.advance();
                    try open_syntax.pushExpr(open_allocator, .expr_dbg, ExprAfterExprState, .{ .start = start, .min_bp = expr_state.min_bp });
                    expr_state = .{ .start = self.pos, .min_bp = 0 };
                    continue :expr_kernel .prefix;
                }
                if (tok == .KwCrash) {
                    const start = self.pos;
                    self.advance();
                    try open_syntax.pushExpr(open_allocator, .expr_crash, ExprAfterExprState, .{ .start = start, .min_bp = expr_state.min_bp });
                    expr_state = .{ .start = self.pos, .min_bp = 0 };
                    continue :expr_kernel .prefix;
                }
                if (tok == .KwFor or tok == .KwForBang) {
                    const start = self.pos;
                    self.advance();
                    try open_syntax.pushPattern(open_allocator, .expr_for_pattern, ExprForPatternState, .{
                        .start = start,
                        .min_bp = expr_state.min_bp,
                        .kind = if (tok == .KwForBang) .stream else .iter,
                    });
                    pattern_root_state = .{
                        .outer_start = self.pos,
                        .scratch_top = self.store.scratchTop(AST.Pattern),
                        .alternatives = .alternatives_forbidden,
                    };
                    continue :expr_kernel .pattern_root_next;
                }
                if (tok == .KwReturn) {
                    const start = self.pos;
                    self.advance();
                    try open_syntax.pushExpr(open_allocator, .expr_return, ExprAfterExprState, .{ .start = start, .min_bp = expr_state.min_bp });
                    expr_state = .{ .start = self.pos, .min_bp = 0 };
                    continue :expr_kernel .prefix;
                }
                if (tok == .KwBreak) {
                    const start = self.pos;
                    self.advance();
                    const expr = try self.store.addExpr(.{ .@"break" = .{
                        .region = .{ .start = start, .end = self.pos },
                    } });
                    expr_finish_state = .{ .start = start, .min_bp = expr_state.min_bp, .expr = expr };
                    continue :expr_kernel .suffix;
                }
                if (tok == .KwContinue) {
                    const start = self.pos;
                    self.advance();
                    const expr = try self.store.addExpr(.{ .@"continue" = .{
                        .region = .{ .start = start, .end = self.pos },
                    } });
                    expr_finish_state = .{ .start = start, .min_bp = expr_state.min_bp, .expr = expr };
                    continue :expr_kernel .suffix;
                }
            }

            const unexpected = self.peek();
            const expr = try self.pushMalformed(AST.Expr.Idx, .expr_unexpected_token, self.pos);
            expr_finish_state = .{ .start = expr_state.start, .min_bp = expr_state.min_bp, .expr = expr };
            if (unexpected == .NoSpaceDotLowerIdent or unexpected == .NoSpaceDotUpperIdent) {
                var previous_pos = if (self.pos > 0) self.pos - 1 else self.pos;
                while (previous_pos > 0) {
                    const previous_part = self.tok_buf.tokens.items(.tag)[previous_pos];
                    if (previous_part != .NoSpaceDotLowerIdent and previous_part != .NoSpaceDotUpperIdent and previous_part != .DotLowerIdent and previous_part != .DotUpperIdent) break;
                    previous_pos -= 1;
                }
                const previous_tag = self.tok_buf.tokens.items(.tag)[previous_pos];
                const recovery_expr = if (previous_tag == .LowerIdent or previous_tag == .NamedUnderscore or previous_tag == .NoSpaceDotLowerIdent or previous_tag == .DotLowerIdent) blk: {
                    const empty_qualifiers = try self.store.spanFrom(Token, self.store.scratchTop(Token));
                    break :blk try self.store.addExpr(.{ .ident = .{
                        .token = previous_pos,
                        .qualifiers = empty_qualifiers,
                        .region = .{ .start = previous_pos, .end = previous_pos + 1 },
                    } });
                } else if (previous_tag == .UpperIdent or previous_tag == .NoSpaceDotUpperIdent or previous_tag == .DotUpperIdent) blk: {
                    const empty_qualifiers = try self.store.spanFrom(Token, self.store.scratchTop(Token));
                    break :blk try self.store.addExpr(.{ .tag = .{
                        .token = previous_pos,
                        .qualifiers = empty_qualifiers,
                        .region = .{ .start = previous_pos, .end = previous_pos + 1 },
                    } });
                } else expr;
                while (self.peek() == .NoSpaceDotLowerIdent or self.peek() == .NoSpaceDotUpperIdent) {
                    self.advance();
                }
                expr_finish_state = .{ .start = previous_pos, .min_bp = expr_state.min_bp, .expr = recovery_expr };
            } else if ((unexpected == .OpAnd or unexpected == .OpOr or unexpected == .NoSpaceDotInt or unexpected == .MalformedNoSpaceDotUnicodeIdent) and self.peek() != .EndOfFile) {
                self.advance();
            }
            continue :expr_kernel .suffix;
        },
        .suffix => {
            const tok = self.peek();
            const tok_int = @backingInt(tok);

            // Trivia-separated postfixes apply to the completed pipe; adjacent
            // NoSpaceDot* postfixes remain part of the pipe target.
            if (open_syntax.peekExprIsPipeRhs() and
                (tok == .DotInt or tok == .DotLowerIdent or tok == .DotQuestionLowerIdent))
            {
                last_expr = expr_finish_state.expr;
                continue :expr_kernel .complete;
            }

            if (tok == .Dot and self.peekN(1) == .OpenCurly) {
                open_syntax.notePipeNonMethodPostfix();
                const record_start = self.pos + 1;
                self.advance();
                self.advance();
                expr_record_state = .{
                    .start = expr_finish_state.start,
                    .record_start = record_start,
                    .min_bp = expr_finish_state.min_bp,
                    .scratch_top = self.store.scratchTop(AST.RecordField),
                    .ext = null,
                    .nominal_mapper = expr_finish_state.expr,
                };

                if (self.peek() == .CloseCurly) {
                    continue :expr_kernel .record_finish;
                }
                if (self.peek() == .DoubleDot) {
                    self.advance();
                    try open_syntax.pushExpr(open_allocator, .expr_record_ext, ExprRecordExtState, .{
                        .start = expr_finish_state.start,
                        .record_start = record_start,
                        .min_bp = expr_finish_state.min_bp,
                        .nominal_mapper = expr_finish_state.expr,
                    });
                    expr_state = .{ .start = self.pos, .min_bp = 0 };
                    continue :expr_kernel .prefix;
                }

                continue :expr_kernel .record_fields_next;
            }

            // `Type.(args)` nominal value/tuple construction. Only treat `.(` as
            // construction when the mapper is a tag/type path (`Distance`,
            // `Module.Type`); for any other mapper (e.g. `0.(`) leave the tokens
            // unconsumed so it surfaces as a parse error instead of a construction
            // node canonicalization would only reject.
            if (tok == .Dot and self.peekN(1) == .NoSpaceOpenRound and self.store.getExpr(expr_finish_state.expr) == .tag) {
                open_syntax.notePipeNonMethodPostfix();
                self.advance();
                self.advance();
                try expr_collections.enter(open_allocator, .{
                    .start = expr_finish_state.start,
                    .min_bp = null,
                    .scratch_top = self.store.scratchTop(AST.Expr),
                    .end_token = .CloseRound,
                    .result = .{ .nominal_apply = .{
                        .start = expr_finish_state.start,
                        .min_bp = expr_finish_state.min_bp,
                        .mapper = expr_finish_state.expr,
                    } },
                    .close_error = .expected_expr_apply_close_round,
                });
                continue :expr_kernel .collection_next;
            }

            if (tok_int < @backingInt(Token.Tag.OpenRound)) {
                if (tok_int >= @backingInt(Token.Tag.DotInt) and tok_int <= @backingInt(Token.Tag.NoSpaceDotInt)) {
                    open_syntax.notePipeNonMethodPostfix();
                    const elem_token = self.pos;
                    self.advance();
                    expr_finish_state.expr = try self.store.addExpr(.{ .tuple_access = .{
                        .expr = expr_finish_state.expr,
                        .elem_token = elem_token,
                        .region = .{ .start = expr_finish_state.start, .end = self.pos },
                    } });
                    continue :expr_kernel .suffix;
                }
                if (tok_int >= @backingInt(Token.Tag.DotLowerIdent) and tok_int <= @backingInt(Token.Tag.NoSpaceDotLowerIdent)) {
                    const s = self.pos;
                    const receiver = expr_finish_state.expr;
                    self.advance();
                    if (self.peek() == .NoSpaceOpenRound) {
                        try self.reportVarSpelledDotName(s);
                        self.advance();
                        try expr_collections.enter(open_allocator, .{
                            .start = s,
                            .min_bp = null,
                            .scratch_top = self.store.scratchTop(AST.Expr),
                            .end_token = .CloseRound,
                            .result = .{ .method_apply = .{
                                .start = expr_finish_state.start,
                                .min_bp = expr_finish_state.min_bp,
                                .receiver = receiver,
                                .method_token = s,
                            } },
                            .close_error = .expected_expr_apply_close_round,
                        });
                        continue :expr_kernel .collection_next;
                    }
                    expr_finish_state.expr = try self.store.addOrExtendFieldAccess(
                        receiver,
                        .{ .field_token = s, .mode = .required },
                        .{ .start = expr_finish_state.start, .end = self.pos },
                    );
                    open_syntax.notePipeNonMethodPostfix();
                    continue :expr_kernel .suffix;
                }
                if (tok_int >= @backingInt(Token.Tag.DotQuestionLowerIdent) and tok_int <= @backingInt(Token.Tag.NoSpaceDotQuestionLowerIdent)) {
                    open_syntax.notePipeNonMethodPostfix();
                    const field_token = self.pos;
                    self.advance();
                    expr_finish_state.expr = try self.store.addOrExtendFieldAccess(
                        expr_finish_state.expr,
                        .{ .field_token = field_token, .mode = .optional },
                        .{ .start = expr_finish_state.start, .end = self.pos },
                    );
                    continue :expr_kernel .suffix;
                }
                if (tok_int >= @backingInt(Token.Tag.DotUpperIdent) and
                    tok_int <= @backingInt(Token.Tag.MalformedNoSpaceDotQuestionUnicodeIdent))
                {
                    const reason: AST.Diagnostic.Tag = if ((tok == .DotUpperIdent or tok == .NoSpaceDotUpperIdent) and
                        self.isParenthesizedLiteral(expr_finish_state.expr))
                        .expr_type_suffix_on_parenthesized_literal
                    else
                        .expr_dot_suffix_not_allowed;
                    const expr = try self.pushMalformed(AST.Expr.Idx, reason, self.pos);
                    expr_finish_state = .{ .start = expr_finish_state.start, .min_bp = expr_finish_state.min_bp, .expr = expr };
                    continue :expr_kernel .suffix;
                }
            } else if (tok_int < @backingInt(Token.Tag.OpPlus)) {
                if (tok == .NoSpaceOpenRound) {
                    if (self.store.fieldAccessContainsOptional(expr_finish_state.expr)) {
                        try self.pushDiagnostic(
                            .optional_field_access_cannot_be_called_directly,
                            .{ .start = self.pos, .end = self.pos + 1 },
                        );
                    }
                    self.advance();
                    try expr_collections.enter(open_allocator, .{
                        .start = expr_finish_state.start,
                        .min_bp = null,
                        .scratch_top = self.store.scratchTop(AST.Expr),
                        .end_token = .CloseRound,
                        .result = .{ .apply = .{
                            .start = expr_finish_state.start,
                            .min_bp = expr_finish_state.min_bp,
                            .function = expr_finish_state.expr,
                        } },
                        .close_error = .expected_expr_apply_close_round,
                    });
                    continue :expr_kernel .collection_next;
                }
            } else if (tok == .OpPizza) {
                // A pipe RHS owns its complete postfix chain. Stop before the
                // next pipe so pipe chains remain left-associative.
                if (open_syntax.peekExprIsPipeRhs()) {
                    last_expr = expr_finish_state.expr;
                    continue :expr_kernel .complete;
                }

                const op_pos = self.pos;
                self.advance();
                const first_token_tag = self.peek();
                const literal_receiver_start = first_token_tag == .Int or
                    first_token_tag == .Float or
                    first_token_tag == .StringStart or
                    first_token_tag == .MultilineStringStart or
                    first_token_tag == .SingleQuote or
                    first_token_tag == .OpenSquare or
                    first_token_tag == .OpenCurly;
                if (first_token_tag != .LowerIdent and first_token_tag != .UpperIdent and first_token_tag != .OpenRound and first_token_tag != .NoSpaceOpenRound and !literal_receiver_start) {
                    const expr = try self.pushMalformed(AST.Expr.Idx, .expr_pipe_expects_ident, self.pos);
                    expr_finish_state = .{ .start = expr_finish_state.start, .min_bp = expr_finish_state.min_bp, .expr = expr };
                    continue :expr_kernel .suffix;
                }

                try open_syntax.pushExpr(open_allocator, if (literal_receiver_start) .expr_pipe_rhs_requires_method else .expr_pipe_rhs, ExprPipeAfterRhsState, .{
                    .start = expr_finish_state.start,
                    .min_bp = expr_finish_state.min_bp,
                    .left = expr_finish_state.expr,
                    .operator = op_pos,
                });

                if (first_token_tag == .LowerIdent and self.peekN(1) != .NoSpaceDotUpperIdent) {
                    const ident_start = self.pos;
                    const empty_qualifiers = try self.store.spanFrom(Token, self.store.scratchTop(Token));
                    self.advance();
                    const rhs = try self.store.addExpr(.{ .ident = .{
                        .region = .{ .start = ident_start, .end = self.pos },
                        .token = ident_start,
                        .qualifiers = empty_qualifiers,
                    } });
                    expr_finish_state = .{ .start = ident_start, .min_bp = 100, .expr = rhs };
                    continue :expr_kernel .suffix;
                }

                if (first_token_tag == .LowerIdent or first_token_tag == .UpperIdent) {
                    const ident_start = self.pos;
                    const qual_result = try self.readQualificationChain(.expression_value_boundary);
                    self.pos = qual_result.final_token + 1;
                    const is_tag = if (qual_result.qualifiers.span.len == 0)
                        first_token_tag == .UpperIdent
                    else
                        qual_result.is_upper;
                    const rhs = if (is_tag)
                        try self.store.addExpr(.{ .tag = .{
                            .region = .{ .start = ident_start, .end = self.pos },
                            .token = qual_result.final_token,
                            .qualifiers = qual_result.qualifiers,
                        } })
                    else
                        try self.store.addExpr(.{ .ident = .{
                            .region = .{ .start = ident_start, .end = self.pos },
                            .token = qual_result.final_token,
                            .qualifiers = qual_result.qualifiers,
                        } });
                    expr_finish_state = .{ .start = ident_start, .min_bp = 100, .expr = rhs };
                    continue :expr_kernel .suffix;
                }

                if (literal_receiver_start) {
                    expr_state = .{ .start = self.pos, .min_bp = 100 };
                    continue :expr_kernel .prefix;
                }

                // Parentheses around a pipe target are grouping syntax rather
                // than a one-element tuple. Once the grouped target closes,
                // postfix calls and access still belong to the pipe RHS.
                const inner_start = self.pos;
                self.advance();
                try open_syntax.pushExpr(open_allocator, .expr_pipe_inner, ExprPipeInnerState, .{
                    .start = inner_start,
                });
                expr_state = .{ .start = self.pos, .min_bp = 0 };
                continue :expr_kernel .prefix;
            } else if (tok_int <= @backingInt(Token.Tag.OpEquals)) {
                const bp = getTokenBPInRange(tok);
                if (bp.left == 0) {
                    last_expr = expr_finish_state.expr;
                    continue :expr_kernel .complete;
                }
                if ((tok == .OpAnd or tok == .OpOr) and self.store.getExpr(expr_finish_state.expr) == .malformed) {
                    last_expr = expr_finish_state.expr;
                    continue :expr_kernel .complete;
                }
                if (bp.left >= expr_finish_state.min_bp) {
                    const op_pos = self.pos;
                    self.advance();
                    try expr_binary_rhs_stack.enter(open_allocator, .{
                        .start = expr_finish_state.start,
                        .min_bp = expr_finish_state.min_bp,
                        .left = expr_finish_state.expr,
                        .operator = op_pos,
                    });
                    try open_syntax.pushExprMarker(open_allocator, .expr_binary_rhs);
                    expr_state = .{ .start = self.pos, .min_bp = bp.right };
                    continue :expr_kernel .prefix;
                }
                last_expr = expr_finish_state.expr;
                continue :expr_kernel .complete;
            } else if (tok_int < @backingInt(Token.Tag.NoSpaceOpQuestion)) {
                // Not an expression suffix.
            } else if (tok == .NoSpaceOpQuestion) {
                open_syntax.notePipeNonMethodPostfix();
                self.advance();
                expr_finish_state.expr = try self.store.addExpr(.{ .suffix_single_question = .{
                    .expr = expr_finish_state.expr,
                    .operator = expr_finish_state.start,
                    .region = .{ .start = expr_finish_state.start, .end = self.pos },
                } });
                continue :expr_kernel .suffix;
            } else if (tok == .DoubleDot) {
                self.advance();
                const expr_idx = try self.pushMalformed(AST.Expr.Idx, .expr_double_dot_is_not_range, self.pos);
                expr_finish_state = .{ .start = expr_finish_state.start, .min_bp = expr_finish_state.min_bp, .expr = expr_idx };
                continue :expr_kernel .suffix;
            } else if (tok_int < @backingInt(Token.Tag.OpArrow)) {
                if (tok == .Dot) {
                    // The access names nothing yet. Its receiver is a
                    // complete expression, so the node keeps it.
                    open_syntax.notePipeNonMethodPostfix();
                    const dot = self.pos;
                    self.advance();
                    try self.pushDiagnostic(.expr_dot_suffix_not_allowed, .{ .start = dot, .end = self.pos });
                    expr_finish_state.expr = try self.store.addExpr(.{ .incomplete_access = .{
                        .expr = expr_finish_state.expr,
                        .region = .{ .start = expr_finish_state.start, .end = self.pos },
                    } });
                    continue :expr_kernel .suffix;
                }
                if (tok == .DotStar) {
                    const expr = try self.pushMalformed(AST.Expr.Idx, .expr_dot_suffix_not_allowed, self.pos);
                    expr_finish_state = .{ .start = expr_finish_state.start, .min_bp = expr_finish_state.min_bp, .expr = expr };
                    continue :expr_kernel .suffix;
                }
                // Not an expression suffix.
            } else if (tok == .OpArrow) {
                // A pipe RHS ends before `->`, so the arrow's left side is
                // the whole pipe.
                if (open_syntax.peekExprIsPipeRhs()) {
                    last_expr = expr_finish_state.expr;
                    continue :expr_kernel .complete;
                }
                // In a match guard, `->` is a misspelled branch arrow, which
                // the branch reports.
                if (expr_match_guard_depth != 0) {
                    last_expr = expr_finish_state.expr;
                    continue :expr_kernel .complete;
                }
                // `$x->method(args)`: the right side is exactly one method
                // name followed directly by its arguments.
                self.advance();
                if (self.peek() == .LowerIdent and self.peekNext() == .NoSpaceOpenRound) {
                    const method_token = self.pos;
                    self.advance();
                    self.advance();
                    try expr_collections.enter(open_allocator, .{
                        .start = expr_finish_state.start,
                        .min_bp = null,
                        .scratch_top = self.store.scratchTop(AST.Expr),
                        .end_token = .CloseRound,
                        .result = .{ .var_update_apply = .{
                            .start = expr_finish_state.start,
                            .min_bp = expr_finish_state.min_bp,
                            .target = expr_finish_state.expr,
                            .method_token = method_token,
                        } },
                        .close_error = .expected_expr_apply_close_round,
                    });
                    continue :expr_kernel .collection_next;
                }
                // Step past the whole right side, so one diagnostic covers
                // it rather than each of its pieces.
                const error_pos = self.pos;
                const right_tok = self.peek();
                if (right_tok == .OpenRound or right_tok == .NoSpaceOpenRound) {
                    self.skipBalancedRound();
                } else if (right_tok != .EndOfFile) {
                    self.advance();
                }
                self.skipPostfixChain();
                const expr = try self.addMalformedNode(
                    AST.Expr.Idx,
                    .expr_var_update_call_expects_method,
                    .{ .start = error_pos, .end = error_pos + 1 },
                    .{ .start = expr_finish_state.start, .end = self.pos },
                );
                expr_finish_state = .{ .start = expr_finish_state.start, .min_bp = expr_finish_state.min_bp, .expr = expr };
                continue :expr_kernel .suffix;
            }

            last_expr = expr_finish_state.expr;
            continue :expr_kernel .complete;
        },
        .complete => {
            const completed = last_expr orelse unreachable; // every transition into .complete sets last_expr first
            if (open_syntax.peekExpr()) |kind| {
                switch (kind) {
                    .expr_collection_item => {
                        open_syntax.popExprMarker(.expr_collection_item);
                        last_expr = null;
                        try self.store.addScratch(AST.Expr, completed);
                        const after_item = self.peek();
                        if (after_item == .Comma) {
                            self.advance();
                        } else if (after_item != .CloseRound and after_item != .CloseSquare and after_item != .EndOfFile) {
                            // Another item follows without a separating comma. Closing
                            // tokens and end of file are handled by `.collection_next`.
                            try self.pushDiagnostic(expr_collections.active().close_error, .{ .start = self.pos, .end = self.pos + 1 });
                        }
                        continue :expr_kernel .collection_next;
                    },
                    .expr_binary_rhs => {
                        open_syntax.popExprMarker(.expr_binary_rhs);
                        const state = expr_binary_rhs_stack.leave();
                        last_expr = null;
                        const expr = try self.store.addExpr(.{ .bin_op = .{
                            .left = state.left,
                            .right = completed,
                            .operator = state.operator,
                            .region = .{ .start = state.start, .end = self.pos },
                        } });
                        expr_finish_state = .{ .start = state.start, .min_bp = state.min_bp, .expr = expr };
                        continue :expr_kernel .suffix;
                    },
                    .expr_unary => {
                        const state = open_syntax.popExprPayload(.expr_unary, ExprAfterUnaryState);
                        last_expr = null;
                        const expr = try self.store.addExpr(.{ .unary_op = .{
                            .operator = state.operator,
                            .expr = completed,
                            .region = .{ .start = state.start, .end = self.pos },
                        } });
                        expr_finish_state = .{ .start = state.start, .min_bp = state.min_bp, .expr = expr };
                        continue :expr_kernel .suffix;
                    },
                    .expr_pipe_rhs => {
                        const state = open_syntax.popExprPayload(.expr_pipe_rhs, ExprPipeAfterRhsState);
                        last_expr = null;
                        const expr = try self.store.addExpr(.{ .arrow_call = .{
                            .region = .{ .start = state.start, .end = self.pos },
                            .operator = state.operator,
                            .left = state.left,
                            .right = completed,
                            .target_kind = .ordinary,
                        } });
                        expr_finish_state = .{ .start = state.start, .min_bp = state.min_bp, .expr = expr };
                        continue :expr_kernel .suffix;
                    },
                    .expr_pipe_rhs_method_call => {
                        const state = open_syntax.popExprPayload(.expr_pipe_rhs_method_call, ExprPipeAfterRhsState);
                        last_expr = null;
                        const expr = try self.store.addExpr(.{ .arrow_call = .{
                            .region = .{ .start = state.start, .end = self.pos },
                            .operator = state.operator,
                            .left = state.left,
                            .right = completed,
                            .target_kind = .method_call,
                        } });
                        expr_finish_state = .{ .start = state.start, .min_bp = state.min_bp, .expr = expr };
                        continue :expr_kernel .suffix;
                    },
                    .expr_pipe_rhs_requires_method => {
                        const state = open_syntax.popExprPayload(.expr_pipe_rhs_requires_method, ExprPipeAfterRhsState);
                        last_expr = null;
                        try self.pushDiagnostic(.expr_pipe_expects_ident, .{
                            .start = state.operator + 1,
                            .end = state.operator + 2,
                        });
                        const expr = try self.store.addMalformed(AST.Expr.Idx, .expr_pipe_expects_ident, .{
                            .start = state.start,
                            .end = self.pos,
                        });
                        expr_finish_state = .{ .start = state.start, .min_bp = state.min_bp, .expr = expr };
                        continue :expr_kernel .suffix;
                    },
                    .expr_pipe_inner => {
                        const state = open_syntax.popExprPayload(.expr_pipe_inner, ExprPipeInnerState);
                        last_expr = null;
                        if (self.peek() != .CloseRound) {
                            const expr = try self.pushMalformed(AST.Expr.Idx, .expected_expr_apply_close_round, self.pos);
                            expr_finish_state = .{ .start = state.start, .min_bp = 100, .expr = expr };
                            continue :expr_kernel .suffix;
                        }
                        self.advance();
                        expr_finish_state = .{ .start = state.start, .min_bp = 100, .expr = completed };
                        continue :expr_kernel .suffix;
                    },
                    .expr_record_ext => {
                        const state = open_syntax.popExprPayload(.expr_record_ext, ExprRecordExtState);
                        last_expr = null;
                        if (self.peek() != .Comma) {
                            const expr = try self.pushMalformed(AST.Expr.Idx, .expected_expr_comma, self.pos);
                            expr_finish_state = .{ .start = state.start, .min_bp = state.min_bp, .expr = expr };
                            continue :expr_kernel .suffix;
                        }
                        self.advance();
                        expr_record_state = .{
                            .start = state.start,
                            .record_start = state.record_start,
                            .min_bp = state.min_bp,
                            .scratch_top = self.store.scratchTop(AST.RecordField),
                            .ext = completed,
                            .nominal_mapper = state.nominal_mapper,
                        };
                        continue :expr_kernel .record_fields_next;
                    },
                    .type_record_field_default => {
                        const state = open_syntax.popExprPayload(.type_record_field_default, TypeRecordFieldDefaultState);
                        last_expr = null;
                        const field = try self.store.addAnnoRecordField(.{
                            .region = .{ .start = state.field_start, .end = self.pos },
                            .name = state.name,
                            .optional_mark = state.optional_mark,
                            .ty = state.ty,
                            .default_value = completed,
                        });
                        try self.store.addScratch(AST.AnnoRecordField, field);
                        type_record_state = .{
                            .start = state.record_start,
                            .scratch_top = state.scratch_top,
                            .ext = state.ext,
                            .looking_for_args = state.looking_for_args,
                        };
                        if (self.peek() == .Comma) {
                            self.advance();
                            continue :expr_kernel .type_record_next;
                        }
                        if (self.peek() == .CloseCurly) {
                            continue :expr_kernel .type_record_finish;
                        }
                        continue :expr_kernel .type_record_next;
                    },
                    .expr_record_field => {
                        const state = open_syntax.popExprPayload(.expr_record_field, ExprRecordFieldState);
                        last_expr = null;
                        const field = try self.store.addRecordField(.{
                            .name = state.name,
                            .value = .{ .supplied = completed },
                            .region = .{ .start = state.field_start, .end = self.pos },
                        });
                        try self.store.addScratch(AST.RecordField, field);
                        expr_record_state = .{
                            .start = state.start,
                            .record_start = state.record_start,
                            .min_bp = state.min_bp,
                            .scratch_top = state.scratch_top,
                            .ext = state.ext,
                            .nominal_mapper = state.nominal_mapper,
                        };
                        if (self.peek() == .Comma) {
                            self.advance();
                            continue :expr_kernel .record_fields_next;
                        }
                        if (self.peek() == .CloseCurly) {
                            continue :expr_kernel .record_finish;
                        }
                        continue :expr_kernel .record_fields_next;
                    },
                    .expr_string => {
                        expr_string_state = open_syntax.popExprPayload(.expr_string, ExprStringState);
                        last_expr = null;
                        try self.store.addScratch(AST.Expr, completed);
                        if (self.peek() != .CloseStringInterpolation) {
                            const expr = try self.pushMalformed(AST.Expr.Idx, .string_expected_close_interpolation, expr_string_state.start);
                            expr_finish_state = .{ .start = expr_string_state.start, .min_bp = expr_string_state.min_bp orelse 0, .expr = expr };
                            continue :expr_kernel .suffix;
                        }
                        self.advance();
                        continue :expr_kernel .string_next;
                    },
                    .expr_if => {
                        const state = open_syntax.popExprPayload(.expr_if, ExprAfterExprState);
                        last_expr = null;
                        try open_syntax.pushExpr(open_allocator, .expr_if_then, ExprIfAfterThenState, .{
                            .start = state.start,
                            .min_bp = state.min_bp,
                            .condition = completed,
                        });
                        expr_state = .{ .start = self.pos, .min_bp = 0 };
                        continue :expr_kernel .prefix;
                    },
                    .expr_if_then => {
                        const state = open_syntax.popExprPayload(.expr_if_then, ExprIfAfterThenState);
                        last_expr = null;
                        if (self.peek() == .KwElse) {
                            self.advance();
                            try open_syntax.pushExpr(open_allocator, .expr_if_else, ExprIfAfterElseState, .{
                                .start = state.start,
                                .min_bp = state.min_bp,
                                .condition = state.condition,
                                .then = completed,
                            });
                            expr_state = .{ .start = self.pos, .min_bp = 0 };
                            continue :expr_kernel .prefix;
                        }
                        const expr = try self.store.addExpr(.{ .if_without_else = .{
                            .region = .{ .start = state.start, .end = self.pos },
                            .condition = state.condition,
                            .then = completed,
                        } });
                        expr_finish_state = .{ .start = state.start, .min_bp = state.min_bp, .expr = expr };
                        continue :expr_kernel .suffix;
                    },
                    .expr_if_else => {
                        const state = open_syntax.popExprPayload(.expr_if_else, ExprIfAfterElseState);
                        last_expr = null;
                        const expr = try self.store.addExpr(.{ .if_then_else = .{
                            .region = .{ .start = state.start, .end = self.pos },
                            .condition = state.condition,
                            .then = state.then,
                            .@"else" = completed,
                        } });
                        expr_finish_state = .{ .start = state.start, .min_bp = state.min_bp, .expr = expr };
                        continue :expr_kernel .suffix;
                    },
                    .expr_match => {
                        const state = open_syntax.popExprPayload(.expr_match, ExprAfterExprState);
                        last_expr = null;
                        if (self.peek() == .OpenCurly) {
                            self.advance();
                            expr_match_branch_state = .{
                                .start = state.start,
                                .min_bp = state.min_bp,
                                .matched = completed,
                                .scratch_top = self.store.scratchTop(AST.MatchBranch),
                            };
                            continue :expr_kernel .match_branch_next;
                        }
                        const expr = try self.pushMalformed(AST.Expr.Idx, .expected_open_curly_after_match, self.pos);
                        expr_finish_state = .{ .start = state.start, .min_bp = state.min_bp, .expr = expr };
                        continue :expr_kernel .suffix;
                    },
                    .expr_match_guard => {
                        const state = open_syntax.popExprPayload(.expr_match_guard, ExprMatchBranchAfterGuardState);
                        expr_match_guard_depth -= 1;
                        last_expr = null;
                        if (self.peek() == .OpArrow) {
                            try self.pushDiagnostic(.match_branch_wrong_arrow, .{ .start = self.pos, .end = self.pos });
                        }
                        if (self.peek() == .OpFatArrow or self.peek() == .OpArrow) {
                            self.advance();
                        } else {
                            try self.pushDiagnostic(.match_branch_missing_arrow, .{ .start = self.pos, .end = self.pos });
                        }
                        try open_syntax.pushExpr(open_allocator, .expr_match_body, ExprMatchBranchAfterBodyState, .{
                            .match_start = state.match_start,
                            .min_bp = state.min_bp,
                            .matched = state.matched,
                            .scratch_top = state.scratch_top,
                            .branch_start = state.branch_start,
                            .pattern = state.pattern,
                            .guard = completed,
                        });
                        expr_state = .{ .start = self.pos, .min_bp = 0 };
                        continue :expr_kernel .prefix;
                    },
                    .expr_match_body => {
                        const state = open_syntax.popExprPayload(.expr_match_body, ExprMatchBranchAfterBodyState);
                        last_expr = null;
                        const branch = try self.store.addMatchBranch(.{
                            .region = .{ .start = state.branch_start, .end = self.pos },
                            .pattern = state.pattern,
                            .body = completed,
                            .guard = state.guard,
                        });
                        try self.store.addScratch(AST.MatchBranch, branch);
                        if (self.peek() == .Comma) {
                            self.advance();
                        }
                        expr_match_branch_state = .{
                            .start = state.match_start,
                            .min_bp = state.min_bp,
                            .matched = state.matched,
                            .scratch_top = state.scratch_top,
                        };
                        continue :expr_kernel .match_branch_next;
                    },
                    .expr_dbg => {
                        const state = open_syntax.popExprPayload(.expr_dbg, ExprAfterExprState);
                        last_expr = null;
                        const expr = try self.store.addExpr(.{ .dbg = .{
                            .region = .{ .start = state.start, .end = self.pos },
                            .expr = completed,
                        } });
                        expr_finish_state = .{ .start = state.start, .min_bp = state.min_bp, .expr = expr };
                        continue :expr_kernel .suffix;
                    },
                    .expr_crash => {
                        const state = open_syntax.popExprPayload(.expr_crash, ExprAfterExprState);
                        last_expr = null;
                        const expr = try self.store.addExpr(.{ .crash = .{
                            .region = .{ .start = state.start, .end = self.pos },
                            .expr = completed,
                        } });
                        expr_finish_state = .{ .start = state.start, .min_bp = state.min_bp, .expr = expr };
                        continue :expr_kernel .suffix;
                    },
                    .expr_return => {
                        const state = open_syntax.popExprPayload(.expr_return, ExprAfterExprState);
                        last_expr = null;
                        const expr = try self.store.addExpr(.{ .@"return" = .{
                            .region = .{ .start = state.start, .end = self.pos },
                            .expr = completed,
                        } });
                        expr_finish_state = .{ .start = state.start, .min_bp = state.min_bp, .expr = expr };
                        continue :expr_kernel .suffix;
                    },
                    .expr_for_list => {
                        const state = open_syntax.popExprPayload(.expr_for_list, ExprForAfterListState);
                        last_expr = null;
                        try open_syntax.pushExpr(open_allocator, .expr_for_body, ExprForAfterBodyState, .{
                            .start = state.start,
                            .min_bp = state.min_bp,
                            .kind = state.kind,
                            .pattern = state.pattern,
                            .list_expr = completed,
                        });
                        expr_state = .{ .start = self.pos, .min_bp = 0 };
                        continue :expr_kernel .prefix;
                    },
                    .expr_for_body => {
                        const state = open_syntax.popExprPayload(.expr_for_body, ExprForAfterBodyState);
                        last_expr = null;
                        const expr = try self.store.addExpr(.{ .for_expr = .{
                            .kind = state.kind,
                            .region = .{ .start = state.start, .end = self.pos },
                            .patt = state.pattern,
                            .expr = state.list_expr,
                            .body = completed,
                        } });
                        expr_finish_state = .{ .start = state.start, .min_bp = state.min_bp, .expr = expr };
                        continue :expr_kernel .suffix;
                    },
                    .expr_lambda_body => {
                        open_syntax.popExprMarker(.expr_lambda_body);
                        const state = expr_lambda_body_stack.leave();
                        last_expr = null;
                        const expr = try self.store.addExpr(.{ .lambda = .{
                            .body = completed,
                            .args = state.args,
                            .region = .{ .start = state.start, .end = self.pos },
                        } });
                        self.store.setCollectionLayout(expr, state.args_layout);
                        expr_finish_state = .{ .start = state.start, .min_bp = state.min_bp, .expr = expr };
                        continue :expr_kernel .suffix;
                    },
                    .statement_expr_body => {
                        const start = open_syntax.popExprPayload(.statement_expr_body, Token.Idx);
                        last_expr = null;
                        last_statement = try self.addStatement(.{ .expr = .{
                            .expr = completed,
                            .region = .{ .start = start, .end = self.pos },
                        } });
                        continue :expr_kernel .statement_complete;
                    },
                    .statement_decl_body => {
                        const state = open_syntax.popExprPayload(.statement_decl_body, StatementDeclBodyState);
                        last_expr = null;
                        last_statement = try self.addDeclStatement(state.pattern, completed, .{ .start = state.start, .end = self.pos });
                        continue :expr_kernel .statement_complete;
                    },
                    .statement_var_body => {
                        const state = open_syntax.popExprPayload(.statement_var_body, StatementVarBodyState);
                        last_expr = null;
                        last_statement = try self.addStatement(.{ .@"var" = .{
                            .name = state.name,
                            .body = completed,
                            .region = .{ .start = state.start, .end = self.pos },
                        } });
                        continue :expr_kernel .statement_complete;
                    },
                    .statement_expect_body => {
                        const start = open_syntax.popExprPayload(.statement_expect_body, Token.Idx);
                        last_expr = null;
                        last_statement = try self.addStatement(.{ .expect = .{
                            .kind = if (self.peekAt(start) == .KwExpectBang) .effectful else .pure,
                            .body = completed,
                            .region = .{ .start = start, .end = self.pos },
                        } });
                        continue :expr_kernel .statement_complete;
                    },
                    .statement_for_expr => {
                        const state = open_syntax.popExprPayload(.statement_for_expr, StatementForExprState);
                        last_expr = null;
                        try open_syntax.pushExpr(open_allocator, .statement_for_body, StatementForBodyState, .{
                            .start = state.start,
                            .kind = state.kind,
                            .patt = state.patt,
                            .expr = completed,
                        });
                        expr_state = .{ .start = self.pos, .min_bp = 0 };
                        continue :expr_kernel .prefix;
                    },
                    .statement_for_body => {
                        const state = open_syntax.popExprPayload(.statement_for_body, StatementForBodyState);
                        last_expr = null;
                        last_statement = try self.addStatement(.{ .@"for" = .{
                            .kind = state.kind,
                            .region = .{ .start = state.start, .end = self.pos },
                            .patt = state.patt,
                            .expr = state.expr,
                            .body = completed,
                        } });
                        continue :expr_kernel .statement_complete;
                    },
                    .statement_while_cond => {
                        const start = open_syntax.popExprPayload(.statement_while_cond, Token.Idx);
                        last_expr = null;
                        try open_syntax.pushExpr(open_allocator, .statement_while_body, StatementWhileBodyState, .{
                            .start = start,
                            .cond = completed,
                        });
                        expr_state = .{ .start = self.pos, .min_bp = 0 };
                        continue :expr_kernel .prefix;
                    },
                    .statement_while_body => {
                        const state = open_syntax.popExprPayload(.statement_while_body, StatementWhileBodyState);
                        last_expr = null;
                        last_statement = try self.addStatement(.{ .@"while" = .{
                            .region = .{ .start = state.start, .end = self.pos },
                            .cond = state.cond,
                            .body = completed,
                        } });
                        continue :expr_kernel .statement_complete;
                    },
                    .statement_crash_body => {
                        const start = open_syntax.popExprPayload(.statement_crash_body, Token.Idx);
                        last_expr = null;
                        last_statement = try self.addStatement(.{ .crash = .{
                            .expr = completed,
                            .region = .{ .start = start, .end = self.pos },
                        } });
                        continue :expr_kernel .statement_complete;
                    },
                    .statement_dbg_body => {
                        const start = open_syntax.popExprPayload(.statement_dbg_body, Token.Idx);
                        last_expr = null;
                        last_statement = try self.addStatement(.{ .dbg = .{
                            .expr = completed,
                            .region = .{ .start = start, .end = self.pos },
                        } });
                        continue :expr_kernel .statement_complete;
                    },
                    .statement_return_body => {
                        const start = open_syntax.popExprPayload(.statement_return_body, Token.Idx);
                        last_expr = null;
                        last_statement = try self.addStatement(.{ .@"return" = .{
                            .expr = completed,
                            .region = .{ .start = start, .end = self.pos },
                        } });
                        continue :expr_kernel .statement_complete;
                    },
                }
            }
            if (root == .expr) {
                return completed;
            }
            base.invariant("parser invariant violated: expression completed with no open parent under a {s} root", .{@tagName(root)});
        },
        .collection_next => {
            if (self.peek() == .CloseRound or self.peek() == .CloseSquare) {
                const active_collection = expr_collections.active();
                if (self.peek() == active_collection.end_token) {
                    const layout = self.directCollectionLayout();
                    self.advance();
                    const state = expr_collections.leave();
                    const span = try self.store.spanFrom(AST.Expr, state.scratch_top);
                    switch (state.result) {
                        .list => {
                            const expr = try self.store.addExpr(.{ .list = .{ .items = span, .region = .{ .start = state.start, .end = self.pos } } });
                            self.store.setCollectionLayout(expr, layout);
                            expr_finish_state = .{ .start = state.start, .min_bp = state.min_bp orelse 0, .expr = expr };
                            continue :expr_kernel .suffix;
                        },
                        .tuple => {
                            const expr = try self.store.addExpr(.{ .tuple = .{ .items = span, .region = .{ .start = state.start, .end = self.pos } } });
                            self.store.setCollectionLayout(expr, layout);
                            const tuple_min_bp = state.min_bp orelse unreachable; // prefix parsing enters tuple collections with expr_state.min_bp, which is never null
                            expr_finish_state = .{ .start = state.start, .min_bp = tuple_min_bp, .expr = expr };
                            continue :expr_kernel .suffix;
                        },
                        .apply => |apply_state| {
                            const expr = try self.store.addExpr(.{ .apply = .{
                                .args = span,
                                .@"fn" = apply_state.function,
                                .region = .{ .start = apply_state.start, .end = self.pos },
                            } });
                            self.store.setCollectionLayout(expr, layout);
                            open_syntax.notePipeNonMethodPostfix();
                            // A direct target call makes the following `?` apply
                            // to the completed pipe rather than to its RHS.
                            if (self.peek() == .NoSpaceOpQuestion and open_syntax.peekExprIsPipeRhs()) {
                                last_expr = expr;
                                continue :expr_kernel .complete;
                            }
                            expr_finish_state = .{ .start = apply_state.start, .min_bp = apply_state.min_bp, .expr = expr };
                            continue :expr_kernel .suffix;
                        },
                        .method_apply => |method_state| {
                            const expr = try self.store.addExpr(.{ .method_call = .{
                                .receiver = method_state.receiver,
                                .method_token = method_state.method_token,
                                .args = span,
                                .region = .{ .start = method_state.start, .end = self.pos },
                            } });
                            self.store.setCollectionLayout(expr, layout);
                            open_syntax.notePipeMethodCall();
                            expr_finish_state = .{ .start = method_state.start, .min_bp = method_state.min_bp, .expr = expr };
                            continue :expr_kernel .suffix;
                        },
                        .nominal_apply => |nominal_state| {
                            const expr = try self.store.addExpr(.{ .nominal_apply = .{
                                .mapper = nominal_state.mapper,
                                .args = span,
                                .region = .{ .start = nominal_state.start, .end = self.pos },
                            } });
                            self.store.setCollectionLayout(expr, layout);
                            open_syntax.notePipeNonMethodPostfix();
                            expr_finish_state = .{ .start = nominal_state.start, .min_bp = nominal_state.min_bp, .expr = expr };
                            continue :expr_kernel .suffix;
                        },
                        .var_update_apply => |update_state| {
                            var expr = try self.store.addExpr(.{ .var_update_call = .{
                                .target = update_state.target,
                                .method_token = update_state.method_token,
                                .args = span,
                                .region = .{ .start = update_state.start, .end = self.pos },
                            } });
                            self.store.setCollectionLayout(expr, layout);
                            if (self.peek() == .NoSpaceOpQuestion) {
                                self.advance();
                                expr = try self.store.addExpr(.{ .suffix_single_question = .{
                                    .expr = expr,
                                    .operator = update_state.start,
                                    .region = .{ .start = update_state.start, .end = self.pos },
                                } });
                            }
                            // The call covers one method call and an optional
                            // `?`; postfix syntax after that is rejected rather
                            // than applied to the call's result.
                            if (self.peekIsPostfixSuffix()) {
                                const suffix_start = self.pos;
                                self.skipPostfixChain();
                                expr = try self.addMalformedNode(
                                    AST.Expr.Idx,
                                    .expr_var_update_call_suffix,
                                    .{ .start = suffix_start, .end = self.pos },
                                    .{ .start = update_state.start, .end = self.pos },
                                );
                            }
                            expr_finish_state = .{ .start = update_state.start, .min_bp = update_state.min_bp, .expr = expr };
                            continue :expr_kernel .suffix;
                        },
                    }
                }
                const state = expr_collections.leave();
                const expr = try self.pushMalformed(AST.Expr.Idx, state.close_error, self.pos);
                expr_finish_state = .{ .start = state.start, .min_bp = state.min_bp orelse 0, .expr = expr };
                continue :expr_kernel .suffix;
            } else if (self.peek() == .EndOfFile) {
                const state = expr_collections.leave();
                self.store.clearScratchFrom(AST.Expr, state.scratch_top);
                const expr = try self.pushMalformed(AST.Expr.Idx, state.close_error, self.pos);
                expr_finish_state = .{ .start = state.start, .min_bp = state.min_bp orelse 0, .expr = expr };
                continue :expr_kernel .suffix;
            } else {
                try open_syntax.pushExprMarker(open_allocator, .expr_collection_item);
                expr_state = .{ .start = self.pos, .min_bp = 0 };
                continue :expr_kernel .prefix;
            }
        },
        .string_next => {
            const string_tag = self.peek();
            if (string_tag == .StringPart) {
                const part_start = self.pos;
                self.advance();
                const index = try self.store.addExpr(.{ .string_part = .{
                    .token = part_start,
                    .region = .{ .start = part_start, .end = self.pos },
                } });
                try self.store.addScratch(AST.Expr, index);
                continue :expr_kernel .string_next;
            } else if (string_tag == .MalformedStringPart or string_tag == .MalformedInvalidUnicodeEscapeSequence or string_tag == .MalformedInvalidEscapeSequence) {
                self.advance();
                continue :expr_kernel .string_next;
            } else if (string_tag == .StringEnd) {
                if (expr_string_state.multiline) {
                    const expr = try self.pushMalformed(AST.Expr.Idx, .string_unexpected_token, self.pos);
                    expr_finish_state = .{ .start = expr_string_state.start, .min_bp = expr_string_state.min_bp orelse 0, .expr = expr };
                    continue :expr_kernel .suffix;
                }
                self.advance();
                const parts = try self.store.spanFrom(AST.Expr, expr_string_state.scratch_top);
                const expr = if (try self.parseOptionalLiteralTypeSuffix()) |type_suffix|
                    try self.store.addExpr(.{ .typed_string = .{
                        .token = expr_string_state.start,
                        .type_suffix = type_suffix,
                        .parts = parts,
                        .region = .{ .start = expr_string_state.start, .end = self.pos },
                    } })
                else
                    try self.store.addExpr(.{ .string = .{
                        .token = expr_string_state.start,
                        .parts = parts,
                        .region = .{ .start = expr_string_state.start, .end = self.pos },
                    } });
                if (expr_string_state.min_bp) |bp| {
                    expr_finish_state = .{ .start = expr_string_state.start, .min_bp = bp, .expr = expr };
                    continue :expr_kernel .suffix;
                }
                last_expr = expr;
                continue :expr_kernel .complete;
            } else if (string_tag == .MultilineStringStart) {
                if (!expr_string_state.multiline) {
                    const expr = try self.pushMalformed(AST.Expr.Idx, .string_unexpected_token, self.pos);
                    expr_finish_state = .{ .start = expr_string_state.start, .min_bp = expr_string_state.min_bp orelse 0, .expr = expr };
                    continue :expr_kernel .suffix;
                }
                self.advance();
                continue :expr_kernel .string_next;
            } else if (string_tag == .OpenStringInterpolation) {
                self.advance();
                try open_syntax.pushExpr(open_allocator, .expr_string, ExprStringState, expr_string_state);
                expr_state = .{ .start = self.pos, .min_bp = 0 };
                continue :expr_kernel .prefix;
            } else if (string_tag == .EndOfFile) {
                if (!expr_string_state.multiline) {
                    try self.pushDiagnostic(.string_unclosed, .{ .start = self.pos, .end = self.pos });
                }
                const parts = try self.store.spanFrom(AST.Expr, expr_string_state.scratch_top);
                const expr = if (expr_string_state.multiline)
                    try self.store.addExpr(.{ .multiline_string = .{
                        .token = expr_string_state.start,
                        .parts = parts,
                        .region = .{ .start = expr_string_state.start, .end = self.pos },
                    } })
                else
                    try self.store.addExpr(.{ .string = .{
                        .token = expr_string_state.start,
                        .parts = parts,
                        .region = .{ .start = expr_string_state.start, .end = self.pos },
                    } });
                if (expr_string_state.min_bp) |bp| {
                    expr_finish_state = .{ .start = expr_string_state.start, .min_bp = bp, .expr = expr };
                    continue :expr_kernel .suffix;
                }
                last_expr = expr;
                continue :expr_kernel .complete;
            } else {
                if (!expr_string_state.multiline) {
                    const expr = try self.pushMalformed(AST.Expr.Idx, .string_unexpected_token, self.pos);
                    expr_finish_state = .{ .start = expr_string_state.start, .min_bp = expr_string_state.min_bp orelse 0, .expr = expr };
                    continue :expr_kernel .suffix;
                }
                const parts = try self.store.spanFrom(AST.Expr, expr_string_state.scratch_top);
                const expr = if (self.peek() == .DotUpperIdent or self.peek() == .NoSpaceDotUpperIdent) blk: {
                    const type_suffix = try self.parseLiteralTypeSuffix();
                    break :blk try self.store.addExpr(.{ .typed_multiline_string = .{
                        .token = expr_string_state.start,
                        .type_suffix = type_suffix,
                        .parts = parts,
                        .region = .{ .start = expr_string_state.start, .end = self.pos },
                    } });
                } else try self.store.addExpr(.{ .multiline_string = .{
                    .token = expr_string_state.start,
                    .parts = parts,
                    .region = .{ .start = expr_string_state.start, .end = self.pos },
                } });
                if (expr_string_state.min_bp) |bp| {
                    expr_finish_state = .{ .start = expr_string_state.start, .min_bp = bp, .expr = expr };
                    continue :expr_kernel .suffix;
                }
                last_expr = expr;
                continue :expr_kernel .complete;
            }
        },
        .record_fields_next => {
            if (self.peek() == .CloseCurly) {
                continue :expr_kernel .record_finish;
            } else if (self.peek() == .LowerIdent) {
                const field_start = self.pos;
                self.advance();
                const name = field_start;
                if (self.peek() == .OpColon or self.peek() == .OpAssign) {
                    if (self.peek() == .OpAssign) {
                        try self.pushDiagnostic(.record_field_assignment, .{ .start = self.pos, .end = self.pos + 1 });
                    }
                    self.advance();
                    // A bare `_` as the entire field value marks the field
                    // unset. Only `Underscore` directly followed by `,` or
                    // `}` counts—`_name` is a `NamedUnderscore` ident
                    // expression, and `_` anywhere else in expression
                    // position stays rejected by the expr kernel.
                    if (self.peek() == .Underscore and (self.peekNext() == .Comma or self.peekNext() == .CloseCurly)) {
                        self.advance();
                        const field = try self.store.addRecordField(.{
                            .name = name,
                            .value = .unset,
                            .region = .{ .start = field_start, .end = self.pos },
                        });
                        try self.store.addScratch(AST.RecordField, field);
                        if (self.peek() == .Comma) {
                            self.advance();
                            continue :expr_kernel .record_fields_next;
                        }
                        continue :expr_kernel .record_finish;
                    }
                    try open_syntax.pushExpr(open_allocator, .expr_record_field, ExprRecordFieldState, .{
                        .start = expr_record_state.start,
                        .record_start = expr_record_state.record_start,
                        .min_bp = expr_record_state.min_bp,
                        .scratch_top = expr_record_state.scratch_top,
                        .ext = expr_record_state.ext,
                        .nominal_mapper = expr_record_state.nominal_mapper,
                        .field_start = field_start,
                        .name = name,
                    });
                    expr_state = .{ .start = self.pos, .min_bp = 0 };
                    continue :expr_kernel .prefix;
                }
                const field = try self.store.addRecordField(.{
                    .name = name,
                    .value = .punned,
                    .region = .{ .start = field_start, .end = self.pos },
                });
                try self.store.addScratch(AST.RecordField, field);
                if (self.peek() == .Comma) {
                    self.advance();
                    continue :expr_kernel .record_fields_next;
                }
                continue :expr_kernel .record_finish;
            } else if (self.peek() == .EndOfFile) {
                self.store.clearScratchFrom(AST.RecordField, expr_record_state.scratch_top);
                const expr = try self.pushMalformed(AST.Expr.Idx, .expected_expr_close_curly_or_comma, self.pos);
                expr_finish_state = .{ .start = expr_record_state.start, .min_bp = expr_record_state.min_bp, .expr = expr };
                continue :expr_kernel .suffix;
            } else {
                const field_start = self.pos;
                try self.pushDiagnostic(.expected_expr_record_field_name, .{ .start = field_start, .end = field_start + 1 });
                while (self.peek() != .EndOfFile and self.peek() != .CloseCurly and self.peek() != .Comma) {
                    self.advance();
                }
                if (self.peek() == .CloseCurly) {
                    self.advance();
                }
                // Abandoning this record must also abandon its scratch fields;
                // leaving them behind would let an ENCLOSING record's
                // recordFieldSpanFrom sweep them up as phantom fields.
                self.store.clearScratchFrom(AST.RecordField, expr_record_state.scratch_top);
                const expr = try self.store.addMalformed(AST.Expr.Idx, .expected_expr_record_field_name, .{ .start = expr_record_state.start, .end = self.pos });
                expr_finish_state = .{ .start = expr_record_state.start, .min_bp = expr_record_state.min_bp, .expr = expr };
                continue :expr_kernel .suffix;
            }
        },
        .record_finish => {
            if (self.peek() == .CloseCurly) {
                const layout = self.directCollectionLayout();
                self.advance();
                const fields = try self.store.spanFrom(AST.RecordField, expr_record_state.scratch_top);
                const expr = try self.finishRecordExpr(expr_record_state.start, expr_record_state.record_start, fields, expr_record_state.ext, expr_record_state.nominal_mapper, layout);
                expr_finish_state = .{ .start = expr_record_state.start, .min_bp = expr_record_state.min_bp, .expr = expr };
                continue :expr_kernel .suffix;
            } else {
                self.store.clearScratchFrom(AST.RecordField, expr_record_state.scratch_top);
                const expr = try self.pushMalformed(AST.Expr.Idx, .expected_expr_close_curly_or_comma, self.pos);
                expr_finish_state = .{ .start = expr_record_state.start, .min_bp = expr_record_state.min_bp, .expr = expr };
                continue :expr_kernel .suffix;
            }
        },
        .match_branch_next => {
            if (self.peek() == .CloseCurly) {
                const branches = try self.store.spanFrom(AST.MatchBranch, expr_match_branch_state.scratch_top);
                if (branches.span.len == 0) {
                    const expr = try self.pushMalformed(AST.Expr.Idx, .match_has_no_branches, expr_match_branch_state.start);
                    expr_finish_state = .{ .start = expr_match_branch_state.start, .min_bp = expr_match_branch_state.min_bp, .expr = expr };
                    continue :expr_kernel .suffix;
                }
                self.advance();
                const expr = try self.store.addExpr(.{ .match = .{
                    .region = .{ .start = expr_match_branch_state.start, .end = self.pos },
                    .expr = expr_match_branch_state.matched,
                    .branches = branches,
                } });
                expr_finish_state = .{ .start = expr_match_branch_state.start, .min_bp = expr_match_branch_state.min_bp, .expr = expr };
                continue :expr_kernel .suffix;
            } else {
                if (self.peek() == .EndOfFile) {
                    const expr = try self.pushMalformed(AST.Expr.Idx, .expected_close_curly_at_end_of_match, self.pos);
                    expr_finish_state = .{ .start = expr_match_branch_state.start, .min_bp = expr_match_branch_state.min_bp, .expr = expr };
                    continue :expr_kernel .suffix;
                }
                try open_syntax.pushPattern(open_allocator, .expr_match_pattern, ExprMatchBranchAfterPatternState, .{
                    .match_start = expr_match_branch_state.start,
                    .min_bp = expr_match_branch_state.min_bp,
                    .matched = expr_match_branch_state.matched,
                    .scratch_top = expr_match_branch_state.scratch_top,
                    .branch_start = self.pos,
                });
                pattern_root_state = .{
                    .outer_start = self.pos,
                    .scratch_top = self.store.scratchTop(AST.Pattern),
                    .alternatives = .alternatives_allowed,
                };
                continue :expr_kernel .pattern_root_next;
            }
        },
        .block_next => {
            if (self.peek() == .CloseCurly or self.peek() == .EndOfFile) {
                continue :expr_kernel .block_finish;
            } else {
                statement_type = .in_body;
                continue :expr_kernel .statement_start;
            }
        },
        .block_finish => {
            std.debug.assert(self.peek() == .CloseCurly or self.peek() == .EndOfFile);
            if (self.peek() == .CloseCurly) {
                self.advance();
            } else {
                try self.pushDiagnostic(.expected_expr_close_curly, .{ .start = self.pos, .end = self.pos });
            }
            const state = expr_blocks.leave();
            const block_region = AST.TokenizedRegion{ .start = state.start, .end = self.pos };
            try self.exitDeclScope(state.scope, block_region);
            self.type_path_stack_visible_start = state.previous_type_path_visible_start;
            const statements = try self.store.spanFrom(AST.Statement, state.scratch_top);
            const expr_idx = try self.store.addExpr(.{ .block = .{
                .statements = statements,
                .scope = state.scope,
                .region = block_region,
            } });
            self.decl_index.setScopeOwner(state.scope, .{ .expr = @backingInt(expr_idx) });
            expr_finish_state = .{ .start = state.start, .min_bp = state.min_bp, .expr = expr_idx };
            continue :expr_kernel .suffix;
        },
        .type_prefix => {
            const tok = self.peek();
            const tok_int = @backingInt(tok);

            if (tok_int >= @backingInt(Token.Tag.UpperIdent) and tok_int < @backingInt(Token.Tag.OpPlus)) {
                if (tok == .UpperIdent or tok == .LowerIdent) {
                    const start = self.pos;
                    const first_token_tag = self.peek();
                    const qual_result = try self.readQualificationChain(.all_segments);
                    self.pos = qual_result.final_token + 1;

                    const base_anno = if (first_token_tag == .LowerIdent and qual_result.qualifiers.span.len == 0)
                        try self.store.addTypeAnno(.{ .ty_var = .{
                            .tok = qual_result.final_token,
                            .region = .{ .start = qual_result.final_token, .end = self.pos },
                        } })
                    else blk: {
                        const anno = try self.store.addTypeAnno(.{ .ty = .{
                            .region = .{ .start = start, .end = self.pos },
                            .token = qual_result.final_token,
                            .qualifiers = qual_result.qualifiers,
                        } });
                        if (self.collect_type_dependencies and qual_result.is_upper) {
                            try self.recordTypeDependencyFromQualifiedTokens(qual_result.qualifiers, qual_result.final_token);
                        }
                        break :blk anno;
                    };

                    const can_apply = !(first_token_tag == .LowerIdent and qual_result.qualifiers.span.len == 0);
                    if (can_apply and self.peek() == .NoSpaceOpenRound) {
                        self.advance();
                        const scratch_top = self.store.scratchTop(AST.TypeAnno);
                        try self.store.addScratch(AST.TypeAnno, base_anno);
                        type_apply_state = .{ .start = start, .scratch_top = scratch_top, .looking_for_args = type_args };
                        continue :expr_kernel .type_apply_next;
                    }
                    last_type_anno = base_anno;
                    type_after_primary_state = .{ .start = start, .looking_for_args = type_args };
                    continue :expr_kernel .type_after_primary;
                }
                if (tok == .NamedUnderscore) {
                    const start = self.pos;
                    last_type_anno = try self.store.addTypeAnno(.{ .underscore_type_var = .{
                        .tok = self.pos,
                        .region = .{ .start = start, .end = self.pos + 1 },
                    } });
                    self.advance();
                    type_after_primary_state = .{ .start = start, .looking_for_args = type_args };
                    continue :expr_kernel .type_after_primary;
                }
                if (tok == .OpenRound or tok == .NoSpaceOpenRound) {
                    const start = self.pos;
                    self.advance();
                    type_paren_state = .{
                        .start = start,
                        .after_round = self.pos,
                        .scratch_top = self.store.scratchTop(AST.TypeAnno),
                        .saw_comma = false,
                        .expect_close = false,
                        .looking_for_args = type_args,
                    };
                    continue :expr_kernel .type_paren_next;
                }
                if (tok == .OpenCurly) {
                    const start = self.pos;
                    self.advance();
                    type_record_state = .{
                        .start = start,
                        .scratch_top = self.store.scratchTop(AST.AnnoRecordField),
                        .ext = .closed,
                        .looking_for_args = type_args,
                    };
                    continue :expr_kernel .type_record_next;
                }
                if (tok == .OpenSquare) {
                    const start = self.pos;
                    self.advance();
                    type_tag_union_state = .{
                        .start = start,
                        .scratch_top = self.store.scratchTop(AST.TypeAnno),
                        .ext = .closed,
                        .looking_for_args = type_args,
                    };
                    continue :expr_kernel .type_tag_union_next;
                }
                if (tok == .Underscore) {
                    const start = self.pos;
                    last_type_anno = try self.store.addTypeAnno(.{ .underscore = .{
                        .region = .{ .start = start, .end = self.pos + 1 },
                    } });
                    self.advance();
                    type_after_primary_state = .{ .start = start, .looking_for_args = type_args };
                    continue :expr_kernel .type_after_primary;
                }
            }

            last_type_anno = try self.pushMalformed(AST.TypeAnno.Idx, .ty_anno_unexpected_token, self.pos);
            continue :expr_kernel .type_complete;
        },
        .type_after_primary => {
            const an = last_type_anno orelse {
                last_type_anno = try self.store.addMalformed(AST.TypeAnno.Idx, .ty_anno_unexpected_token, .{ .start = type_after_primary_state.start, .end = self.pos });
                continue :expr_kernel .type_complete;
            };

            const curr = self.peek();
            const next_tok = self.peekNext();
            const two_away_tok = self.peekN(2);
            const three_away_tok = self.peekN(3);
            const curr_is_arrow = curr == .OpArrow or curr == .OpFatArrow;
            // `_` and `_name` are valid record-field names (unnamed padding fields),
            // so `, _ :` / `, _name :` begins the next record field just like
            // `, name :` does, and must not be mistaken for a function-arg list.
            const next_is_not_field_name = next_tok != .LowerIdent and next_tok != .Underscore and next_tok != .NamedUnderscore;
            const followed_by_field_separator = two_away_tok == .OpColon or
                ((two_away_tok == .OpQuestion or two_away_tok == .NoSpaceOpQuestion) and
                    three_away_tok == .OpColon);
            const not_followed_by_colon = !followed_by_field_separator;
            const two_away_is_arrow = two_away_tok == .OpArrow or two_away_tok == .OpFatArrow;
            const next_starts_where_clause = next_tok == .LowerIdent and
                (two_away_tok == .NoSpaceDotLowerIdent or two_away_tok == .DotLowerIdent or
                    two_away_tok == .NoSpaceDotUpperIdent or two_away_tok == .DotUpperIdent) and
                three_away_tok == .OpColon;
            const can_parse_arrow = type_after_primary_state.looking_for_args != .looking_for_args and curr_is_arrow;
            const can_parse_comma_args = type_after_primary_state.looking_for_args == .not_looking_for_args and
                curr == .Comma and
                (next_is_not_field_name or not_followed_by_colon or two_away_is_arrow) and
                !next_starts_where_clause and
                next_tok != .CloseCurly and
                next_tok != .DoubleDot and
                next_tok != .CloseSquare;

            if (can_parse_arrow or can_parse_comma_args) {
                const scratch_top = self.store.scratchTop(AST.TypeAnno);
                try self.store.addScratch(AST.TypeAnno, an);
                last_type_anno = null;
                type_fn_args_state = .{ .start = type_after_primary_state.start, .scratch_top = scratch_top };
                continue :expr_kernel .type_fn_args_next;
            }

            last_type_anno = an;
            continue :expr_kernel .type_complete;
        },
        .type_complete => {
            const completed = last_type_anno orelse base.invariant("parser invariant violated: reached type_complete without a completed type annotation", .{});
            if (open_syntax.peekType()) |kind| {
                switch (kind) {
                    .type_apply => {
                        type_apply_state = open_syntax.popTypePayload(.type_apply, TypeApplyState);
                        last_type_anno = null;
                        try self.store.addScratch(AST.TypeAnno, completed);
                        if (self.peek() == .Comma) {
                            self.advance();
                            continue :expr_kernel .type_apply_next;
                        } else if (self.peek() == .CloseRound) {
                            continue :expr_kernel .type_apply_next;
                        }
                        self.store.clearScratchFrom(AST.TypeAnno, type_apply_state.scratch_top);
                        last_type_anno = try self.pushMalformed(AST.TypeAnno.Idx, .expected_ty_apply_close_round, type_apply_state.start);
                        continue :expr_kernel .type_complete;
                    },
                    .type_paren_item => {
                        const state = open_syntax.popTypePayload(.type_paren_item, TypeParenAfterItemState);
                        last_type_anno = null;
                        try self.store.addScratch(AST.TypeAnno, completed);
                        type_paren_state = .{
                            .start = state.start,
                            .after_round = state.after_round,
                            .scratch_top = state.scratch_top,
                            .saw_comma = state.saw_comma or self.peek() == .Comma,
                            .expect_close = self.peek() != .Comma,
                            .looking_for_args = state.looking_for_args,
                        };
                        if (self.peek() == .Comma) {
                            self.advance();
                            type_paren_state.expect_close = false;
                        }
                        continue :expr_kernel .type_paren_next;
                    },
                    .type_paren_fn_ret => {
                        const state = open_syntax.popTypePayload(.type_paren_fn_ret, TypeParenFnRetState);
                        last_type_anno = null;
                        if (self.peek() != .CloseRound) {
                            self.store.clearScratchFrom(AST.TypeAnno, state.scratch_top);
                            last_type_anno = try self.pushMalformed(AST.TypeAnno.Idx, .expected_ty_anno_close_round, state.start);
                            continue :expr_kernel .type_complete;
                        }
                        const function = try self.store.addTypeAnno(.{ .@"fn" = .{
                            .args = state.args,
                            .ret = completed,
                            .effectful = state.effectful,
                            .region = .{ .start = state.after_round, .end = self.pos },
                        } });
                        self.advance();
                        last_type_anno = try self.store.addTypeAnno(.{ .parens = .{
                            .anno = function,
                            .region = .{ .start = state.start, .end = self.pos },
                        } });
                        type_after_primary_state = .{ .start = state.start, .looking_for_args = state.looking_for_args };
                        continue :expr_kernel .type_after_primary;
                    },
                    .type_zero_arg_fn_ret => {
                        const state = open_syntax.popTypePayload(.type_zero_arg_fn_ret, TypeZeroArgFnRetState);
                        last_type_anno = try self.store.addTypeAnno(.{ .@"fn" = .{
                            .args = state.args,
                            .ret = completed,
                            .effectful = state.effectful,
                            .region = .{ .start = state.start, .end = self.pos },
                        } });
                        type_after_primary_state = .{ .start = state.start, .looking_for_args = state.looking_for_args };
                        continue :expr_kernel .type_after_primary;
                    },
                    .type_record_ext => {
                        const state = open_syntax.popTypePayload(.type_record_ext, TypeRecordExtState);
                        last_type_anno = null;
                        const anno_region = self.store.typeAnnoRegion(completed);
                        if (self.peek() == .Comma) {
                            self.advance();
                        } else if (self.peek() != .CloseCurly) {
                            self.expect(.Comma) catch {};
                        }
                        type_record_state = .{
                            .start = state.start,
                            .scratch_top = state.scratch_top,
                            .ext = .{ .named = .{ .anno = completed, .region = .{
                                .start = state.double_dot,
                                .end = anno_region.end,
                            } } },
                            .looking_for_args = state.looking_for_args,
                        };
                        continue :expr_kernel .type_record_finish;
                    },
                    .type_record_field => {
                        const state = open_syntax.popTypePayload(.type_record_field, TypeRecordFieldState);
                        last_type_anno = null;
                        // `a : T ?? default`—a defaulted field: parse the
                        // default value expression, then finish the field in
                        // the `.type_record_field_default` expr continuation.
                        if (self.peek() == .OpDoubleQuestion) {
                            self.advance();
                            try open_syntax.pushExpr(open_allocator, .type_record_field_default, TypeRecordFieldDefaultState, .{
                                .record_start = state.record_start,
                                .scratch_top = state.scratch_top,
                                .field_start = state.field_start,
                                .name = state.name,
                                .optional_mark = state.optional_mark,
                                .ext = state.ext,
                                .looking_for_args = state.looking_for_args,
                                .ty = completed,
                            });
                            expr_state = .{ .start = self.pos, .min_bp = 0 };
                            continue :expr_kernel .prefix;
                        }
                        const field = try self.store.addAnnoRecordField(.{
                            .region = .{ .start = state.field_start, .end = self.pos },
                            .name = state.name,
                            .optional_mark = state.optional_mark,
                            .ty = completed,
                        });
                        try self.store.addScratch(AST.AnnoRecordField, field);
                        type_record_state = .{
                            .start = state.record_start,
                            .scratch_top = state.scratch_top,
                            .ext = state.ext,
                            .looking_for_args = state.looking_for_args,
                        };
                        if (self.peek() == .Comma) {
                            self.advance();
                            continue :expr_kernel .type_record_next;
                        }
                        if (self.peek() == .CloseCurly) {
                            continue :expr_kernel .type_record_finish;
                        }
                        continue :expr_kernel .type_record_next;
                    },
                    .type_tag_union_ext => {
                        const state = open_syntax.popTypePayload(.type_tag_union_ext, TypeTagUnionExtState);
                        last_type_anno = null;
                        const anno_region = self.store.typeAnnoRegion(completed);
                        if (self.peek() == .Comma) {
                            self.advance();
                        } else if (self.peek() != .CloseSquare) {
                            self.expect(.Comma) catch {};
                        }
                        type_tag_union_state = .{
                            .start = state.start,
                            .scratch_top = state.scratch_top,
                            .ext = .{ .named = .{ .anno = completed, .region = .{
                                .start = state.double_dot,
                                .end = anno_region.end,
                            } } },
                            .looking_for_args = state.looking_for_args,
                        };
                        continue :expr_kernel .type_tag_union_finish;
                    },
                    .type_tag_union_item => {
                        const state = open_syntax.popTypePayload(.type_tag_union_item, TypeTagUnionItemState);
                        last_type_anno = null;
                        self.collect_type_dependencies = state.was_collecting;
                        if (state.was_collecting) {
                            try self.recordTypeDependenciesFromTagAnno(completed);
                        }
                        try self.store.addScratch(AST.TypeAnno, completed);
                        type_tag_union_state = .{
                            .start = state.start,
                            .scratch_top = state.scratch_top,
                            .ext = state.ext,
                            .looking_for_args = state.looking_for_args,
                        };
                        if (self.peek() == .Comma) {
                            self.advance();
                            continue :expr_kernel .type_tag_union_next;
                        }
                        if (self.peek() == .CloseSquare) {
                            continue :expr_kernel .type_tag_union_finish;
                        }
                        continue :expr_kernel .type_tag_union_next;
                    },
                    .type_fn_arg => {
                        type_fn_args_state = open_syntax.popTypePayload(.type_fn_arg, TypeFnArgsState);
                        last_type_anno = null;
                        try self.store.addScratch(AST.TypeAnno, completed);
                        continue :expr_kernel .type_fn_args_next;
                    },
                    .type_fn_ret => {
                        const state = open_syntax.popTypePayload(.type_fn_ret, TypeFnAfterRetState);
                        last_type_anno = try self.store.addTypeAnno(.{ .@"fn" = .{
                            .region = .{ .start = state.start, .end = self.pos },
                            .args = state.args,
                            .ret = completed,
                            .effectful = state.effectful,
                        } });
                        continue :expr_kernel .type_complete;
                    },
                    .where_clause_alias => {
                        const state = open_syntax.popTypePayload(.where_clause_alias, WhereClauseAliasState);
                        last_type_anno = null;
                        try self.store.addScratch(AST.WhereClause, try self.store.addWhereClause(.{ .mod_alias = .{
                            .region = .{ .start = state.start, .end = self.pos },
                            .alias = completed,
                            .var_tok = state.var_tok,
                        } }));
                        continue :expr_kernel .where_after_clause;
                    },
                    .where_clause_type => {
                        const state = open_syntax.popTypePayload(.where_clause_type, WhereClauseTypeState);
                        last_type_anno = null;
                        try self.store.addScratch(AST.WhereClause, try self.store.addWhereClause(.{ .mod_method = .{
                            .region = .{ .start = state.start, .end = self.pos },
                            .name_tok = state.name_tok,
                            .var_tok = state.var_tok,
                            .anno = completed,
                        } }));
                        continue :expr_kernel .where_after_clause;
                    },
                    .statement_type_after_anno => {
                        const state = open_syntax.popTypePayload(.statement_type_after_anno, StatementTypeAnnoState);
                        last_type_anno = null;
                        if (self.peek() == .KwWhere) {
                            const where_start = self.pos;
                            self.advance();
                            try open_syntax.pushWhere(open_allocator, .where_statement_type_anno, StatementTypeAnnoAfterWhereState, .{
                                .start = state.start,
                                .name = state.name,
                                .is_var = state.is_var,
                                .anno = completed,
                            });
                            where_state = .{ .start = where_start, .scratch_top = self.store.scratchTop(AST.WhereClause) };
                            continue :expr_kernel .where_start;
                        }
                        last_statement = try self.addStatement(.{ .type_anno = .{
                            .anno = completed,
                            .name = state.name,
                            .where = null,
                            .is_var = state.is_var,
                            .region = .{ .start = state.start, .end = self.pos },
                        } });
                        continue :expr_kernel .statement_complete;
                    },
                    .statement_type_decl_anno => {
                        const state = open_syntax.popTypePayload(.statement_type_decl_anno, StatementTypeDeclAnnoState);
                        last_type_anno = null;
                        const type_dependencies = blk: {
                            if (self.store.typeAnnoIsMalformed(completed)) {
                                self.decl_index.clearTypeDependenciesFrom(state.type_dependencies_start);
                                break :blk DeclIndex.Span.empty();
                            }
                            break :blk self.decl_index.typeDependencySpanFrom(state.type_dependencies_start);
                        };
                        self.collect_type_dependencies = state.was_collecting_type_dependencies;

                        if (self.peek() == .KwWhere) {
                            const where_start = self.pos;
                            self.advance();
                            try open_syntax.pushWhere(open_allocator, .where_statement_type_decl, StatementTypeDeclAfterWhereState, .{
                                .start = state.start,
                                .header = state.header,
                                .anno = completed,
                                .kind = state.kind,
                                .type_dependencies = type_dependencies,
                                .type_path = state.type_path,
                            });
                            where_state = .{ .start = where_start, .scratch_top = self.store.scratchTop(AST.WhereClause) };
                            continue :expr_kernel .where_start;
                        }

                        statement_type_decl_ready_state = .{
                            .start = state.start,
                            .header = state.header,
                            .anno = completed,
                            .kind = state.kind,
                            .where_clause = null,
                            .type_dependencies = type_dependencies,
                            .type_path = state.type_path,
                        };
                        continue :expr_kernel .statement_type_decl_finish;
                    },
                }
            }
            if (root == .type_anno) {
                return completed;
            }
            base.invariant("parser invariant violated: type annotation completed with no open parent under a {s} root", .{@tagName(root)});
        },
        .type_apply_next => {
            if (self.peek() == .CloseRound) {
                const layout = self.directCollectionLayout();
                self.advance();
                last_type_anno = try self.store.addTypeAnno(.{ .apply = .{
                    .region = .{ .start = type_apply_state.start, .end = self.pos },
                    .args = try self.store.spanFrom(AST.TypeAnno, type_apply_state.scratch_top),
                } });
                self.store.setCollectionLayout(last_type_anno.?, layout);
                type_after_primary_state = .{ .start = type_apply_state.start, .looking_for_args = type_apply_state.looking_for_args };
                continue :expr_kernel .type_after_primary;
            } else {
                if (self.peek() == .EndOfFile) {
                    self.store.clearScratchFrom(AST.TypeAnno, type_apply_state.scratch_top);
                    last_type_anno = try self.pushMalformed(AST.TypeAnno.Idx, .expected_ty_apply_close_round, type_apply_state.start);
                    continue :expr_kernel .type_complete;
                }
                try open_syntax.pushType(open_allocator, .type_apply, TypeApplyState, type_apply_state);
                type_args = .looking_for_type_arg;
                continue :expr_kernel .type_prefix;
            }
        },
        .type_paren_next => {
            if (self.peek() == .OpArrow or self.peek() == .OpFatArrow) {
                const args = try self.store.spanFrom(AST.TypeAnno, type_paren_state.scratch_top);
                const effectful = self.peek() == .OpFatArrow;
                self.advance();
                try open_syntax.pushType(open_allocator, .type_paren_fn_ret, TypeParenFnRetState, .{
                    .start = type_paren_state.start,
                    .after_round = type_paren_state.after_round,
                    .scratch_top = type_paren_state.scratch_top,
                    .args = args,
                    .effectful = effectful,
                    .looking_for_args = type_paren_state.looking_for_args,
                });
                type_args = .looking_for_args;
                continue :expr_kernel .type_prefix;
            } else if (self.peek() == .CloseRound) {
                const args = try self.store.spanFrom(AST.TypeAnno, type_paren_state.scratch_top);
                if ((self.peekNext() == .OpArrow or self.peekNext() == .OpFatArrow) and args.span.len == 0) {
                    self.advance();
                    const effectful = self.peek() == .OpFatArrow;
                    self.advance();
                    try open_syntax.pushType(open_allocator, .type_zero_arg_fn_ret, TypeZeroArgFnRetState, .{
                        .start = type_paren_state.start,
                        .effectful = effectful,
                        .args = args,
                        .looking_for_args = type_paren_state.looking_for_args,
                    });
                    type_args = .looking_for_args;
                    continue :expr_kernel .type_prefix;
                }
                const layout = self.directCollectionLayout();
                self.advance();
                const annos = args;
                if (annos.span.len == 1 and !type_paren_state.saw_comma) {
                    last_type_anno = try self.store.addTypeAnno(.{ .parens = .{
                        .anno = self.store.typeAnnoSlice(annos)[0],
                        .region = .{ .start = type_paren_state.start, .end = self.pos },
                    } });
                } else {
                    last_type_anno = try self.store.addTypeAnno(.{ .tuple = .{
                        .region = .{ .start = type_paren_state.start, .end = self.pos },
                        .annos = annos,
                    } });
                    self.store.setCollectionLayout(last_type_anno.?, layout);
                }
                type_after_primary_state = .{ .start = type_paren_state.start, .looking_for_args = type_paren_state.looking_for_args };
                continue :expr_kernel .type_after_primary;
            } else {
                if (self.peek() == .EndOfFile or type_paren_state.expect_close) {
                    self.store.clearScratchFrom(AST.TypeAnno, type_paren_state.scratch_top);
                    last_type_anno = try self.pushMalformed(AST.TypeAnno.Idx, .expected_ty_anno_close_round, type_paren_state.start);
                    continue :expr_kernel .type_complete;
                }
                try open_syntax.pushType(open_allocator, .type_paren_item, TypeParenAfterItemState, .{
                    .start = type_paren_state.start,
                    .after_round = type_paren_state.after_round,
                    .scratch_top = type_paren_state.scratch_top,
                    .saw_comma = type_paren_state.saw_comma,
                    .looking_for_args = type_paren_state.looking_for_args,
                });
                type_args = .looking_for_args;
                continue :expr_kernel .type_prefix;
            }
        },
        .type_record_next => {
            if (self.peek() == .CloseCurly) {
                continue :expr_kernel .type_record_finish;
            } else if (self.peek() == .DoubleDot) {
                const double_dot_start = self.pos;
                self.advance();
                const ext_tok = self.peek();
                if (ext_tok == .LowerIdent or ext_tok == .NamedUnderscore) {
                    try open_syntax.pushType(open_allocator, .type_record_ext, TypeRecordExtState, .{
                        .start = type_record_state.start,
                        .scratch_top = type_record_state.scratch_top,
                        .double_dot = double_dot_start,
                        .looking_for_args = type_record_state.looking_for_args,
                    });
                    type_args = .looking_for_args;
                    continue :expr_kernel .type_prefix;
                }
                self.expect(.Comma) catch {};
                type_record_state.ext = .{ .open = double_dot_start };
                continue :expr_kernel .type_record_finish;
            }
            // `_` and `_name` are unnamed (padding) fields, valid only in nominal
            // record declarations; canonicalization rejects them in structural
            // record types. They parse like any other field name.
            else if (self.peek() == .LowerIdent or self.peek() == .Underscore or self.peek() == .NamedUnderscore) {
                const field_start = self.pos;
                const name_tag = self.peek();
                const name = self.pos;
                self.advance();
                var optional_mark: ?Token.Idx = null;
                // `name ?: Type`—a `?` before the colon marks the field
                // optional (design.md "Field Kinds").
                if ((self.peek() == .OpQuestion or self.peek() == .NoSpaceOpQuestion) and
                    self.peekNext() == .OpColon)
                {
                    if (name_tag == .LowerIdent) {
                        optional_mark = self.pos;
                    } else {
                        try self.pushDiagnostic(.optional_unnamed_record_field, .{
                            .start = self.pos,
                            .end = self.pos + 1,
                        });
                    }
                    self.advance();
                }
                if (self.peek() != .OpColon) {
                    while (self.peek() != .CloseCurly and self.peek() != .Comma and self.peek() != .EndOfFile) {
                        self.advance();
                    }
                    last_type_anno = try self.pushMalformed(AST.TypeAnno.Idx, .expected_colon_after_type_field_name, field_start);
                    continue :expr_kernel .type_complete;
                }
                self.advance();
                // Legacy `:?` (question AFTER the colon): recover as an
                // optional field and point at the `?:` spelling.
                if (self.peek() == .OpQuestion or self.peek() == .NoSpaceOpQuestion) {
                    try self.pushDiagnostic(.optional_field_mark_after_colon, .{
                        .start = self.pos,
                        .end = self.pos + 1,
                    });
                    if (name_tag == .LowerIdent) {
                        if (optional_mark == null) optional_mark = self.pos;
                    } else {
                        try self.pushDiagnostic(.optional_unnamed_record_field, .{
                            .start = self.pos,
                            .end = self.pos + 1,
                        });
                    }
                    self.advance();
                }
                try open_syntax.pushType(open_allocator, .type_record_field, TypeRecordFieldState, .{
                    .record_start = type_record_state.start,
                    .scratch_top = type_record_state.scratch_top,
                    .field_start = field_start,
                    .name = name,
                    .optional_mark = optional_mark,
                    .ext = type_record_state.ext,
                    .looking_for_args = type_record_state.looking_for_args,
                });
                type_args = .not_looking_for_args;
                continue :expr_kernel .type_prefix;
            } else {
                if (self.peek() == .EndOfFile) {
                    self.store.clearScratchFrom(AST.AnnoRecordField, type_record_state.scratch_top);
                    last_type_anno = try self.pushMalformed(AST.TypeAnno.Idx, .expected_ty_close_curly_or_comma, self.pos);
                    continue :expr_kernel .type_complete;
                }
                const field_start = self.pos;
                while (self.peek() != .CloseCurly and self.peek() != .Comma and self.peek() != .EndOfFile) {
                    self.advance();
                }
                const malformed_field = try self.pushMalformed(AST.AnnoRecordField.Idx, .expected_type_field_name, field_start);
                try self.store.addScratch(AST.AnnoRecordField, malformed_field);
                self.store.clearScratchFrom(AST.AnnoRecordField, type_record_state.scratch_top);
                last_type_anno = try self.pushMalformed(AST.TypeAnno.Idx, .expected_ty_close_curly_or_comma, self.pos);
                continue :expr_kernel .type_complete;
            }
        },
        .type_record_finish => {
            if (self.peek() == .CloseCurly) {
                const layout = self.directCollectionLayout();
                self.advance();
                const fields = try self.store.spanFrom(AST.AnnoRecordField, type_record_state.scratch_top);
                last_type_anno = try self.store.addTypeAnno(.{ .record = .{
                    .region = .{ .start = type_record_state.start, .end = self.pos },
                    .fields = fields,
                    .ext = type_record_state.ext,
                } });
                self.store.setCollectionLayout(last_type_anno.?, layout);
                type_after_primary_state = .{ .start = type_record_state.start, .looking_for_args = type_record_state.looking_for_args };
                continue :expr_kernel .type_after_primary;
            } else {
                self.store.clearScratchFrom(AST.AnnoRecordField, type_record_state.scratch_top);
                last_type_anno = try self.pushMalformed(AST.TypeAnno.Idx, .expected_ty_close_curly_or_comma, self.pos);
                continue :expr_kernel .type_complete;
            }
        },
        .type_tag_union_next => {
            if (self.peek() == .CloseSquare) {
                continue :expr_kernel .type_tag_union_finish;
            } else if (self.peek() == .DoubleDot) {
                const double_dot_pos = self.pos;
                self.advance();
                const ext_tok = self.peek();
                if (ext_tok == .LowerIdent or ext_tok == .NamedUnderscore) {
                    try open_syntax.pushType(open_allocator, .type_tag_union_ext, TypeTagUnionExtState, .{
                        .start = type_tag_union_state.start,
                        .scratch_top = type_tag_union_state.scratch_top,
                        .double_dot = double_dot_pos,
                        .looking_for_args = type_tag_union_state.looking_for_args,
                    });
                    type_args = .looking_for_args;
                    continue :expr_kernel .type_prefix;
                }
                self.expect(.Comma) catch {};
                type_tag_union_state.ext = .{ .open = double_dot_pos };
                continue :expr_kernel .type_tag_union_finish;
            } else {
                if (self.peek() == .EndOfFile) {
                    self.store.clearScratchFrom(AST.TypeAnno, type_tag_union_state.scratch_top);
                    last_type_anno = try self.pushMalformed(AST.TypeAnno.Idx, .expected_ty_close_square_or_comma, self.pos);
                    continue :expr_kernel .type_complete;
                }
                const was_collecting = self.collect_type_dependencies;
                self.collect_type_dependencies = false;
                try open_syntax.pushType(open_allocator, .type_tag_union_item, TypeTagUnionItemState, .{
                    .start = type_tag_union_state.start,
                    .scratch_top = type_tag_union_state.scratch_top,
                    .ext = type_tag_union_state.ext,
                    .was_collecting = was_collecting,
                    .looking_for_args = type_tag_union_state.looking_for_args,
                });
                type_args = .looking_for_type_arg;
                continue :expr_kernel .type_prefix;
            }
        },
        .type_tag_union_finish => {
            if (self.peek() == .CloseSquare) {
                const layout = self.directCollectionLayout();
                self.advance();
                const tags = try self.store.spanFrom(AST.TypeAnno, type_tag_union_state.scratch_top);
                last_type_anno = try self.store.addTypeAnno(.{ .tag_union = .{
                    .region = .{ .start = type_tag_union_state.start, .end = self.pos },
                    .ext = type_tag_union_state.ext,
                    .tags = tags,
                } });
                self.store.setCollectionLayout(last_type_anno.?, layout);
                type_after_primary_state = .{ .start = type_tag_union_state.start, .looking_for_args = type_tag_union_state.looking_for_args };
                continue :expr_kernel .type_after_primary;
            } else {
                self.store.clearScratchFrom(AST.TypeAnno, type_tag_union_state.scratch_top);
                last_type_anno = try self.pushMalformed(AST.TypeAnno.Idx, .expected_ty_close_square_or_comma, self.pos);
                continue :expr_kernel .type_complete;
            }
        },
        .type_fn_args_next => {
            if (self.peek() == .Comma) {
                self.advance();
                try open_syntax.pushType(open_allocator, .type_fn_arg, TypeFnArgsState, type_fn_args_state);
                type_args = .looking_for_args;
                continue :expr_kernel .type_prefix;
            } else if (self.peek() == .OpArrow or self.peek() == .OpFatArrow) {
                const args = try self.store.spanFrom(AST.TypeAnno, type_fn_args_state.scratch_top);
                const effectful = self.peek() == .OpFatArrow;
                self.advance();
                try open_syntax.pushType(open_allocator, .type_fn_ret, TypeFnAfterRetState, .{
                    .start = type_fn_args_state.start,
                    .args = args,
                    .effectful = effectful,
                });
                type_args = .looking_for_args;
                continue :expr_kernel .type_prefix;
            } else {
                self.store.clearScratchFrom(AST.TypeAnno, type_fn_args_state.scratch_top);
                last_type_anno = try self.pushMalformed(AST.TypeAnno.Idx, .expected_arrow, type_fn_args_state.start);
                continue :expr_kernel .type_complete;
            }
        },
        .where_start => {
            if (self.peek() == .OpenSquare) {
                self.advance();
                continue :expr_kernel .where_clause_next;
            } else {
                const diagnostic_region = AST.TokenizedRegion{ .start = where_state.start, .end = self.pos };
                try self.diagnostics.append(self.gpa, .{
                    .tag = .where_expected_open_bracket,
                    .region = diagnostic_region,
                });
                const malformed_clause = try self.store.addMalformed(AST.WhereClause.Idx, .where_expected_open_bracket, diagnostic_region);
                try self.store.addScratch(AST.WhereClause, malformed_clause);
                const where_clauses = try self.store.spanFrom(AST.WhereClause, where_state.scratch_top);
                last_where = try self.store.addCollection(.collection_where_clause, .{
                    .region = .{ .start = where_state.start, .end = self.pos },
                    .span = where_clauses.span,
                });
                continue :expr_kernel .where_complete;
            }
        },
        .where_clause_next => {
            if (self.peek() == .CloseSquare or self.peek() == .EndOfFile) {
                continue :expr_kernel .where_finish;
            } else {
                const start = self.pos;
                const var_tok = self.pos;
                if (self.peek() != .LowerIdent) {
                    try self.store.addScratch(AST.WhereClause, try self.pushMalformed(AST.WhereClause.Idx, .where_expected_var, start));
                    continue :expr_kernel .where_after_clause;
                }
                self.advance();

                const name_tok = self.pos;
                if (self.peek() == .NoSpaceDotLowerIdent or self.peek() == .DotLowerIdent) {
                    try self.reportVarSpelledDotName(name_tok);
                    self.advance();
                } else if (self.peek() == .NoSpaceDotUpperIdent or self.peek() == .DotUpperIdent) {
                    // A where alias reference. Its name is read as an
                    // ordinary type name so that module qualification and
                    // arguments resolve the way they do everywhere else.
                    const qual_result = try self.readWhereAliasQualificationChain();
                    self.pos = qual_result.final_token + 1;
                    const alias_anno = try self.store.addTypeAnno(.{ .ty = .{
                        .region = .{ .start = name_tok, .end = self.pos },
                        .token = qual_result.final_token,
                        .qualifiers = qual_result.qualifiers,
                    } });
                    if (self.collect_type_dependencies) {
                        try self.recordTypeDependencyFromQualifiedTokens(qual_result.qualifiers, qual_result.final_token);
                    }

                    if (self.peek() == .NoSpaceOpenRound) {
                        self.advance();
                        const scratch_top = self.store.scratchTop(AST.TypeAnno);
                        try self.store.addScratch(AST.TypeAnno, alias_anno);
                        try open_syntax.pushType(open_allocator, .where_clause_alias, WhereClauseAliasState, .{
                            .start = start,
                            .var_tok = var_tok,
                        });
                        type_apply_state = .{ .start = name_tok, .scratch_top = scratch_top, .looking_for_args = .looking_for_args };
                        continue :expr_kernel .type_apply_next;
                    }

                    try self.store.addScratch(AST.WhereClause, try self.store.addWhereClause(.{ .mod_alias = .{
                        .region = .{ .start = start, .end = self.pos },
                        .alias = alias_anno,
                        .var_tok = var_tok,
                    } }));
                    continue :expr_kernel .where_after_clause;
                } else {
                    try self.store.addScratch(AST.WhereClause, try self.pushMalformed(AST.WhereClause.Idx, .where_expected_method_or_alias_name, start));
                    continue :expr_kernel .where_after_clause;
                }

                if (self.peek() != .OpColon) {
                    try self.store.addScratch(AST.WhereClause, try self.pushMalformed(AST.WhereClause.Idx, .where_expected_colon, start));
                    continue :expr_kernel .where_after_clause;
                }
                self.advance();

                try open_syntax.pushType(open_allocator, .where_clause_type, WhereClauseTypeState, .{
                    .start = start,
                    .var_tok = var_tok,
                    .name_tok = name_tok,
                });
                type_args = .not_looking_for_args;
                continue :expr_kernel .type_prefix;
            }
        },
        .where_after_clause => {
            if (self.peek() == .Comma) {
                self.advance();
                continue :expr_kernel .where_clause_next;
            } else {
                continue :expr_kernel .where_finish;
            }
        },
        .where_finish => {
            const where_clauses = try self.store.spanFrom(AST.WhereClause, where_state.scratch_top);
            if (where_clauses.span.len == 0) {
                const diagnostic_region = AST.TokenizedRegion{ .start = where_state.start, .end = self.pos };
                try self.diagnostics.append(self.gpa, .{
                    .tag = .where_expected_constraints,
                    .region = diagnostic_region,
                });
                const malformed_clause = try self.store.addMalformed(AST.WhereClause.Idx, .where_expected_constraints, diagnostic_region);
                try self.store.addScratch(AST.WhereClause, malformed_clause);
                const updated_where_clauses = try self.store.spanFrom(AST.WhereClause, where_state.scratch_top);
                last_where = try self.store.addCollection(.collection_where_clause, .{
                    .region = .{ .start = where_state.start, .end = self.pos },
                    .span = updated_where_clauses.span,
                });
                continue :expr_kernel .where_complete;
            }

            const layout: AST.CollectionLayout = if (self.peek() == .CloseSquare) self.directCollectionLayout() else .compact;
            if (self.peek() == .CloseSquare) {
                self.advance();
            } else {
                const diagnostic_region = AST.TokenizedRegion{ .start = where_state.start, .end = self.pos };
                try self.diagnostics.append(self.gpa, .{
                    .tag = .where_expected_close_bracket,
                    .region = diagnostic_region,
                });
            }

            last_where = try self.store.addCollection(.collection_where_clause, .{
                .region = .{ .start = where_state.start, .end = self.pos },
                .span = where_clauses.span,
                .layout = layout,
            });
            continue :expr_kernel .where_complete;
        },
        .where_complete => {
            const completed = last_where orelse base.invariant("parser invariant violated: reached where_complete without a completed where clause", .{});
            last_where = null;
            if (open_syntax.peekWhere()) |kind| {
                switch (kind) {
                    .where_statement_type_anno => {
                        const state = open_syntax.popWherePayload(.where_statement_type_anno, StatementTypeAnnoAfterWhereState);
                        last_statement = try self.addStatement(.{ .type_anno = .{
                            .anno = state.anno,
                            .name = state.name,
                            .where = completed,
                            .is_var = state.is_var,
                            .region = .{ .start = state.start, .end = self.pos },
                        } });
                        continue :expr_kernel .statement_complete;
                    },
                    .where_statement_type_decl => {
                        const state = open_syntax.popWherePayload(.where_statement_type_decl, StatementTypeDeclAfterWhereState);
                        statement_type_decl_ready_state = .{
                            .start = state.start,
                            .header = state.header,
                            .anno = state.anno,
                            .kind = state.kind,
                            .where_clause = completed,
                            .type_dependencies = state.type_dependencies,
                            .type_path = state.type_path,
                        };
                        continue :expr_kernel .statement_type_decl_finish;
                    },
                    .where_statement_where_alias => {
                        const state = open_syntax.popWherePayload(.where_statement_where_alias, StatementWhereAliasAfterWhereState);
                        const type_dependencies = self.decl_index.typeDependencySpanFrom(state.type_dependencies_start);
                        self.collect_type_dependencies = state.was_collecting_type_dependencies;
                        statement_type_decl_ready_state = .{
                            .start = state.start,
                            .header = state.header,
                            .anno = state.receiver,
                            .kind = .where_alias,
                            .where_clause = completed,
                            .type_dependencies = type_dependencies,
                            .type_path = state.type_path,
                        };
                        continue :expr_kernel .statement_type_decl_finish;
                    },
                }
            }
            base.invariant("parser invariant violated: where clause completed with no open parent", .{});
        },
        .statement_type_decl_finish => {
            const state = statement_type_decl_ready_state;
            if (self.peek() == .Dot and self.peekN(1) == .OpenCurly) {
                const dot_pos = self.pos;
                self.advance();
                self.advance();
                const nested_associated_start = self.pos - 1;

                try open_syntax.pushAssociated(open_allocator, .statement_type_decl_associated, TypeDeclAssociatedState, .{
                    .start = state.start,
                    .header = state.header,
                    .anno = state.anno,
                    .kind = state.kind,
                    .where_clause = state.where_clause,
                    .type_dependencies = state.type_dependencies,
                    .type_path = state.type_path,
                    .dot_pos = dot_pos,
                });

                var pushed_type_path = false;
                if (state.type_path) |path| {
                    try self.type_path_stack.append(self.gpa, path);
                    pushed_type_path = true;
                }
                const assoc_scope = try self.enterDeclScope(.associated, .none, .{ .start = nested_associated_start, .end = nested_associated_start });
                try associated_blocks.enter(open_allocator, .{
                    .start = nested_associated_start,
                    .scope = assoc_scope,
                    .scratch_top = self.store.scratchTop(AST.Statement),
                    .pushed_type_path = pushed_type_path,
                });
                continue :expr_kernel .associated_next;
            }

            last_statement = try self.addTypeDeclStatement(.{ .type_decl = .{
                .header = state.header,
                .anno = state.anno,
                .kind = state.kind,
                .where = state.where_clause,
                .associated = null,
                .region = .{ .start = state.start, .end = self.pos },
            } }, state.type_dependencies, state.type_path);
            continue :expr_kernel .statement_complete;
        },
        .statement_start => {
            const tok = self.peek();
            const tok_int = @backingInt(tok);

            if (tok == .EndOfFile) {
                last_statement = try self.addTopLevelUnexpectedStatement();
                continue :expr_kernel .statement_complete;
            }

            if (tok_int >= @backingInt(Token.Tag.UpperIdent) and tok_int < @backingInt(Token.Tag.OpenRound)) {
                if (tok == .LowerIdent or tok == .NamedUnderscore) {
                    const start = self.pos;
                    const next_tok = self.peekNext();
                    if (tok == .LowerIdent and
                        (next_tok == .NoSpaceDotUpperIdent or next_tok == .DotUpperIdent))
                    {
                        const var_tok = self.pos;
                        self.advance();
                        const header = try self.parseTypeHeaderTokens(.dotted_upper_ident);
                        const header_node = self.store.nodes.get(@fromBackingInt(@intCast(@backingInt(header))));
                        if (header_node.tag == .malformed) {
                            self.recoverMalformedTypeDeclLine(start);
                            const reason: AST.Diagnostic.Tag = @fromBackingInt(@intCast(header_node.data.lhs));
                            last_statement = try self.store.addMalformed(AST.Statement.Idx, reason, .{ .start = start, .end = self.pos });
                            continue :expr_kernel .statement_complete;
                        }

                        if (self.peek() != .OpColon) {
                            @branchHint(.unlikely);
                            last_statement = try self.malformedWhereAliasMissingColon(start);
                            continue :expr_kernel .statement_complete;
                        }

                        const type_path = blk_path: {
                            const header_data = self.store.getTypeHeader(header) catch break :blk_path null;
                            const name_ident = self.tok_buf.resolveIdentifier(header_data.name) orelse break :blk_path null;
                            const scope_idx = self.decl_index.currentScope() orelse break :blk_path null;
                            break :blk_path try self.decl_index.internTypePath(scope_idx, self.currentTypePath(), name_ident);
                        };

                        self.advance();
                        if (self.peek() != .KwWhere) {
                            last_statement = try self.pushMalformed(AST.Statement.Idx, .where_alias_expected_where, self.pos);
                            continue :expr_kernel .statement_complete;
                        }

                        // The receiver is the type the constraints are declared
                        // against, so it stands in as the declaration's type.
                        const receiver = try self.store.addTypeAnno(.{ .ty_var = .{
                            .tok = var_tok,
                            .region = .{ .start = var_tok, .end = var_tok + 1 },
                        } });

                        const type_dependencies_start = self.decl_index.typeDependencyTop();
                        const was_collecting_type_dependencies = self.collect_type_dependencies;
                        self.collect_type_dependencies = true;
                        const where_start = self.pos;
                        self.advance();
                        try open_syntax.pushWhere(open_allocator, .where_statement_where_alias, StatementWhereAliasAfterWhereState, .{
                            .start = start,
                            .header = header,
                            .receiver = receiver,
                            .type_dependencies_start = type_dependencies_start,
                            .was_collecting_type_dependencies = was_collecting_type_dependencies,
                            .type_path = type_path,
                        });
                        where_state = .{ .start = where_start, .scratch_top = self.store.scratchTop(AST.WhereClause) };
                        continue :expr_kernel .where_start;
                    }
                    if (next_tok == .OpAssign) {
                        self.advance();
                        const patt_idx = try self.store.addPattern(.{ .ident = .{
                            .ident_tok = start,
                            .region = .{ .start = start, .end = self.pos },
                        } });
                        self.advance();
                        try open_syntax.pushExpr(open_allocator, .statement_decl_body, StatementDeclBodyState, .{
                            .start = start,
                            .pattern = patt_idx,
                        });
                        expr_state = .{ .start = self.pos, .min_bp = 0 };
                        continue :expr_kernel .prefix;
                    } else if (next_tok == .OpColon) {
                        self.advance();
                        self.advance();
                        try open_syntax.pushType(open_allocator, .statement_type_after_anno, StatementTypeAnnoState, .{
                            .start = start,
                            .name = start,
                            .is_var = false,
                        });
                        type_args = .not_looking_for_args;
                        continue :expr_kernel .type_prefix;
                    } else if (statement_type == .top_level) {
                        last_statement = try self.addTopLevelUnexpectedStatement();
                        continue :expr_kernel .statement_complete;
                    } else {
                        try open_syntax.pushExpr(open_allocator, .statement_expr_body, Token.Idx, start);
                        expr_state = .{ .start = start, .min_bp = 0 };
                        continue :expr_kernel .prefix;
                    }
                }
                if (tok == .Underscore) {
                    const start = self.pos;
                    const next_tok = self.peekNext();
                    if (next_tok == .OpAssign) {
                        self.advance();
                        const patt_idx = try self.store.addPattern(.{ .underscore = .{
                            .region = .{ .start = start, .end = self.pos },
                        } });
                        self.advance();
                        try open_syntax.pushExpr(open_allocator, .statement_decl_body, StatementDeclBodyState, .{
                            .start = start,
                            .pattern = patt_idx,
                        });
                        expr_state = .{ .start = self.pos, .min_bp = 0 };
                        continue :expr_kernel .prefix;
                    } else if (statement_type == .top_level) {
                        last_statement = try self.addTopLevelUnexpectedStatement();
                        continue :expr_kernel .statement_complete;
                    } else {
                        try open_syntax.pushExpr(open_allocator, .statement_expr_body, Token.Idx, start);
                        expr_state = .{ .start = start, .min_bp = 0 };
                        continue :expr_kernel .prefix;
                    }
                }
                if (tok == .UpperIdent) {
                    const start = self.pos;
                    if (self.looksLikeTagOrNominalDestructure()) {
                        try open_syntax.pushPattern(open_allocator, .statement_destructure_pattern, Token.Idx, start);
                        pattern_root_state = .{
                            .outer_start = self.pos,
                            .scratch_top = self.store.scratchTop(AST.Pattern),
                            .alternatives = .alternatives_forbidden,
                        };
                        continue :expr_kernel .pattern_root_next;
                    }

                    const is_type_decl_context = statement_type == .top_level or
                        statement_type == .in_associated_block or
                        (statement_type == .in_body and self.looksLikeTypeDecl());
                    if (!is_type_decl_context) {
                        if (statement_type == .top_level) {
                            last_statement = try self.addTopLevelUnexpectedStatement();
                            continue :expr_kernel .statement_complete;
                        }
                        try open_syntax.pushExpr(open_allocator, .statement_expr_body, Token.Idx, start);
                        expr_state = .{ .start = start, .min_bp = 0 };
                        continue :expr_kernel .prefix;
                    }

                    const header = try self.parseTypeHeaderTokens(.upper_ident);
                    const header_node = self.store.nodes.get(@fromBackingInt(@intCast(@backingInt(header))));
                    if (header_node.tag == .malformed) {
                        self.recoverMalformedTypeDeclLine(start);
                        const reason: AST.Diagnostic.Tag = @fromBackingInt(@intCast(header_node.data.lhs));
                        last_statement = try self.store.addMalformed(AST.Statement.Idx, reason, .{ .start = start, .end = self.pos });
                        continue :expr_kernel .statement_complete;
                    }

                    const type_path = blk_path: {
                        const header_data = self.store.getTypeHeader(header) catch break :blk_path null;
                        const name_ident = self.tok_buf.resolveIdentifier(header_data.name) orelse break :blk_path null;
                        const scope_idx = self.decl_index.currentScope() orelse break :blk_path null;
                        break :blk_path try self.decl_index.internTypePath(scope_idx, self.currentTypePath(), name_ident);
                    };

                    if (self.peek() != .OpColon and self.peek() != .OpColonEqual and self.peek() != .OpDoubleColon) {
                        last_statement = try self.pushMalformed(AST.Statement.Idx, .expected_colon_after_type_annotation, self.pos);
                        continue :expr_kernel .statement_complete;
                    }
                    const kind: AST.TypeDeclKind = if (self.peek() == .OpColonEqual)
                        .nominal
                    else if (self.peek() == .OpDoubleColon)
                        .@"opaque"
                    else
                        .alias;
                    self.advance();

                    const type_dependencies_start = self.decl_index.typeDependencyTop();
                    const was_collecting_type_dependencies = self.collect_type_dependencies;
                    self.collect_type_dependencies = true;
                    try open_syntax.pushType(open_allocator, .statement_type_decl_anno, StatementTypeDeclAnnoState, .{
                        .start = start,
                        .header = header,
                        .kind = kind,
                        .type_dependencies_start = type_dependencies_start,
                        .was_collecting_type_dependencies = was_collecting_type_dependencies,
                        .type_path = type_path,
                    });
                    type_args = .not_looking_for_args;
                    continue :expr_kernel .type_prefix;
                }
            } else if (tok == .OpenCurly or tok == .OpenRound) {
                const isCurly = self.peek() == .OpenCurly;
                const start = self.pos;
                var is_destructure = false;
                const close = self.bracket_matches.same_kind[self.pos];
                if (close != no_bracket_match) {
                    is_destructure = self.tok_buf.tokens.items(.tag)[close + 1] == .OpAssign;
                }
                if (is_destructure) {
                    try open_syntax.pushPattern(open_allocator, .statement_destructure_pattern, Token.Idx, start);
                    pattern_root_state = .{
                        .outer_start = self.pos,
                        .scratch_top = self.store.scratchTop(AST.Pattern),
                        .alternatives = .alternatives_forbidden,
                    };
                    continue :expr_kernel .pattern_root_next;
                }
                if (statement_type == .top_level) {
                    last_statement = try self.addTopLevelUnexpectedStatement();
                    continue :expr_kernel .statement_complete;
                }
                // `{ x }` on its own is a block whose body is the expression `x`,
                // since a single-field record would otherwise be useless. As a
                // statement inside an enclosing block, however, `{ x }` is a punned
                // single-field record, so that `{ { x } }` yields a record nested in
                // a do-nothing block (and further braces add more do-nothing blocks).
                if (isCurly and self.peekNext() == .LowerIdent and self.peekN(2) == .CloseCurly) {
                    self.advance();
                    try open_syntax.pushExpr(open_allocator, .statement_expr_body, Token.Idx, start);
                    expr_record_state = .{
                        .start = start,
                        .record_start = start,
                        .min_bp = 0,
                        .scratch_top = self.store.scratchTop(AST.RecordField),
                        .ext = null,
                        .nominal_mapper = null,
                    };
                    continue :expr_kernel .record_fields_next;
                }
                try open_syntax.pushExpr(open_allocator, .statement_expr_body, Token.Idx, start);
                expr_state = .{ .start = start, .min_bp = 0 };
                continue :expr_kernel .prefix;
            } else if (tok_int >= @backingInt(Token.Tag.KwApp) and tok_int <= @backingInt(Token.Tag.KwContinue)) {
                if (tok == .KwVar) {
                    const start = self.pos;
                    if (statement_type != .in_body) {
                        last_statement = try self.pushMalformed(AST.Statement.Idx, .var_only_allowed_in_a_body, self.pos);
                        continue :expr_kernel .statement_complete;
                    }
                    self.advance();
                    // `var _name` parses so the compiler can suggest `_$name`.
                    if (self.peek() != .LowerIdent and self.peek() != .NamedUnderscore) {
                        last_statement = try self.pushMalformed(AST.Statement.Idx, .var_must_have_ident, self.pos);
                        continue :expr_kernel .statement_complete;
                    }
                    const name = self.pos;
                    self.advance();
                    if (self.peek() == .OpColon) {
                        self.advance();
                        try open_syntax.pushType(open_allocator, .statement_type_after_anno, StatementTypeAnnoState, .{
                            .start = start,
                            .name = name,
                            .is_var = true,
                        });
                        type_args = .not_looking_for_args;
                        continue :expr_kernel .type_prefix;
                    }
                    if (self.peek() != .OpAssign) {
                        last_statement = try self.addStatement(.{ .@"var" = .{
                            .name = name,
                            .body = null,
                            .region = .{ .start = start, .end = self.pos },
                        } });
                        continue :expr_kernel .statement_complete;
                    }
                    self.advance();
                    try open_syntax.pushExpr(open_allocator, .statement_var_body, StatementVarBodyState, .{
                        .start = start,
                        .name = name,
                    });
                    expr_state = .{ .start = self.pos, .min_bp = 0 };
                    continue :expr_kernel .prefix;
                }
                if (tok == .KwImport) {
                    if (statement_type == .top_level) {
                        last_statement = try self.parseImportStatementTokens();
                    } else {
                        last_statement = try self.pushMalformed(AST.Statement.Idx, .import_must_be_top_level, self.pos);
                    }
                    continue :expr_kernel .statement_complete;
                }
                if (tok == .KwExpect or tok == .KwExpectBang) {
                    const start = self.pos;
                    self.advance();
                    try open_syntax.pushExpr(open_allocator, .statement_expect_body, Token.Idx, start);
                    expr_state = .{ .start = self.pos, .min_bp = 0 };
                    continue :expr_kernel .prefix;
                }
                if (tok == .KwFor or tok == .KwForBang) {
                    const start = self.pos;
                    self.advance();
                    try open_syntax.pushPattern(open_allocator, .statement_for_pattern, StatementForPatternState, .{
                        .start = start,
                        .kind = if (tok == .KwForBang) .stream else .iter,
                    });
                    pattern_root_state = .{
                        .outer_start = self.pos,
                        .scratch_top = self.store.scratchTop(AST.Pattern),
                        .alternatives = .alternatives_forbidden,
                    };
                    continue :expr_kernel .pattern_root_next;
                }
                if (tok == .KwWhile) {
                    const start = self.pos;
                    self.advance();
                    try open_syntax.pushExpr(open_allocator, .statement_while_cond, Token.Idx, start);
                    expr_state = .{ .start = self.pos, .min_bp = 0 };
                    continue :expr_kernel .prefix;
                }
                if (tok == .KwCrash) {
                    const start = self.pos;
                    self.advance();
                    try open_syntax.pushExpr(open_allocator, .statement_crash_body, Token.Idx, start);
                    expr_state = .{ .start = self.pos, .min_bp = 0 };
                    continue :expr_kernel .prefix;
                }
                if (tok == .KwDbg) {
                    const start = self.pos;
                    self.advance();
                    try open_syntax.pushExpr(open_allocator, .statement_dbg_body, Token.Idx, start);
                    expr_state = .{ .start = self.pos, .min_bp = 0 };
                    continue :expr_kernel .prefix;
                }
                if (tok == .KwReturn) {
                    const start = self.pos;
                    self.advance();
                    try open_syntax.pushExpr(open_allocator, .statement_return_body, Token.Idx, start);
                    expr_state = .{ .start = self.pos, .min_bp = 0 };
                    continue :expr_kernel .prefix;
                }
                if (tok == .KwBreak) {
                    const start = self.pos;
                    self.advance();
                    last_statement = try self.addStatement(.{ .@"break" = .{
                        .region = .{ .start = start, .end = self.pos },
                    } });
                    continue :expr_kernel .statement_complete;
                }
                if (tok == .KwContinue) {
                    const start = self.pos;
                    self.advance();
                    last_statement = try self.addStatement(.{ .@"continue" = .{
                        .region = .{ .start = start, .end = self.pos },
                    } });
                    continue :expr_kernel .statement_complete;
                }
            }

            if (statement_type == .top_level) {
                last_statement = try self.addTopLevelUnexpectedStatement();
                continue :expr_kernel .statement_complete;
            }
            const start = self.pos;
            try open_syntax.pushExpr(open_allocator, .statement_expr_body, Token.Idx, start);
            expr_state = .{ .start = start, .min_bp = 0 };
            continue :expr_kernel .prefix;
        },
        .statement_complete => {
            const completed = last_statement orelse base.invariant("parser invariant violated: reached statement_complete without a completed statement", .{});
            last_statement = null;
            if (open_syntax.peekStatement() == .statement_type_associated_statement and
                open_syntax.peekPayload(StatementAssociatedStatementState).expr_block_depth == expr_blocks.depth())
            {
                const state = open_syntax.popStatementPayload(.statement_type_associated_statement, StatementAssociatedStatementState);
                const node_tags = self.store.nodes.field(.tag);
                if (node_tags[@backingInt(completed)] == .expr) {
                    // A malformed expression already has its own report.
                    const expr_node = self.store.nodes.field(.data)[@backingInt(completed)].lhs;
                    if (node_tags[expr_node] != .malformed) {
                        try self.pushDiagnostic(.associated_block_cannot_have_expression, .{
                            .start = state.statement_pos,
                            .end = self.pos,
                        });
                    }
                }
                try self.store.addScratch(AST.Statement, completed);
                continue :expr_kernel .associated_next;
            }
            if (root == .statement and expr_blocks.isEmpty() and associated_blocks.isEmpty()) {
                return completed;
            }
            try self.store.addScratch(AST.Statement, completed);
            continue :expr_kernel .block_next;
        },
        .associated_next => {
            if (self.peek() == .CloseCurly or self.peek() == .EndOfFile) {
                continue :expr_kernel .associated_finish;
            } else {
                try open_syntax.pushStatement(open_allocator, .statement_type_associated_statement, StatementAssociatedStatementState, .{
                    .statement_pos = self.pos,
                    .expr_block_depth = expr_blocks.depth(),
                });
                statement_type = .in_associated_block;
                continue :expr_kernel .statement_start;
            }
        },
        .associated_finish => {
            std.debug.assert(self.peek() == .CloseCurly or self.peek() == .EndOfFile);
            if (self.peek() == .CloseCurly) {
                self.advance();
            } else {
                try self.pushDiagnostic(.expected_expr_close_curly, .{ .start = self.pos, .end = self.pos });
            }
            const associated_state = associated_blocks.leave();
            const assoc_region = AST.TokenizedRegion{ .start = associated_state.start, .end = self.pos };
            try self.exitDeclScope(associated_state.scope, assoc_region);
            if (associated_state.pushed_type_path) {
                _ = self.type_path_stack.pop();
            }
            const associated = AST.Associated{
                .statements = try self.store.spanFrom(AST.Statement, associated_state.scratch_top),
                .scope = associated_state.scope,
                .region = assoc_region,
            };

            if (root == .associated_block and open_syntax.peekAssociated() != .statement_type_decl_associated) {
                return associated;
            }

            const type_decl_state = open_syntax.popAssociatedPayload(.statement_type_decl_associated, TypeDeclAssociatedState);
            switch (type_decl_state.kind) {
                .alias => try self.pushDiagnostic(.type_alias_cannot_have_associated, .{
                    .start = type_decl_state.dot_pos,
                    .end = type_decl_state.dot_pos + 1,
                }),
                .where_alias => try self.pushDiagnostic(.where_alias_cannot_have_associated, .{
                    .start = type_decl_state.dot_pos,
                    .end = type_decl_state.dot_pos + 1,
                }),
                .nominal, .@"opaque" => {},
            }
            const statement_idx = try self.addTypeDeclStatement(.{ .type_decl = .{
                .header = type_decl_state.header,
                .anno = type_decl_state.anno,
                .kind = type_decl_state.kind,
                .where = type_decl_state.where_clause,
                .associated = associated,
                .region = .{ .start = type_decl_state.start, .end = self.pos },
            } }, type_decl_state.type_dependencies, type_decl_state.type_path);
            self.decl_index.setScopeOwner(associated.scope, .{ .associated_type_decl = @backingInt(statement_idx) });
            last_statement = statement_idx;
            continue :expr_kernel .statement_complete;
        },
        .pattern_root_next => {
            if (self.peek() == .EndOfFile) {
                const pattern_count = self.store.scratchTop(AST.Pattern) - pattern_root_state.scratch_top;
                if (pattern_count == 0) {
                    last_pattern = try self.store.addMalformed(AST.Pattern.Idx, .pattern_unexpected_eof, .{ .start = pattern_root_state.outer_start, .end = self.pos });
                } else if (pattern_count == 1) {
                    const single_pattern = self.store.scratchFor(AST.Pattern).items.items[self.store.scratchTop(AST.Pattern) - 1];
                    self.store.clearScratchFrom(AST.Pattern, pattern_root_state.scratch_top);
                    last_pattern = try self.finishAsPattern(single_pattern);
                } else {
                    const patterns = try self.store.spanFrom(AST.Pattern, pattern_root_state.scratch_top);
                    last_pattern = try self.store.addPattern(.{ .alternatives = .{
                        .region = .{ .start = pattern_root_state.outer_start, .end = self.pos },
                        .patterns = patterns,
                    } });
                }
                continue :expr_kernel .pattern_complete;
            } else {
                try pattern_roots.enter(open_allocator, pattern_root_state);
                try open_syntax.pushPatternMarker(open_allocator, .pattern_root);
                pattern_alternatives = pattern_root_state.alternatives;
                continue :expr_kernel .pattern_prefix;
            }
        },
        .pattern_prefix => {
            const tok = self.peek();
            const tok_int = @backingInt(tok);

            if (tok_int < @backingInt(Token.Tag.UpperIdent)) {
                if (tok == .Float) {
                    const start = self.pos;
                    self.advance();
                    const deprecated = try self.addNumberLiteral(start, .frac);
                    const literal = deprecated.literal;
                    const deprecated_region = AST.TokenizedRegion{ .start = start, .end = self.pos };
                    try self.pushDeprecatedNumberSuffixDiagnostic(deprecated.deprecated_suffix, deprecated_region);
                    if (try self.typeSuffixFromDeprecatedSuffix(deprecated.deprecated_suffix)) |type_suffix| {
                        last_pattern = try self.store.addPattern(.{ .typed_frac = .{
                            .region = deprecated_region,
                            .number_tok = start,
                            .type_suffix = type_suffix,
                            .literal = literal,
                        } });
                    } else if (try self.parseOptionalLiteralTypeSuffix()) |type_suffix| {
                        last_pattern = try self.store.addPattern(.{ .typed_frac = .{
                            .region = .{ .start = start, .end = self.pos },
                            .number_tok = start,
                            .type_suffix = type_suffix,
                            .literal = literal,
                        } });
                    } else {
                        last_pattern = try self.store.addPattern(.{ .frac = .{
                            .region = deprecated_region,
                            .number_tok = start,
                            .literal = literal,
                        } });
                    }
                    continue :expr_kernel .pattern_complete;
                }
                if (tok == .StringStart) {
                    last_pattern = try self.parsePatternString();
                    continue :expr_kernel .pattern_complete;
                }
                if (tok == .SingleQuote) {
                    const start = self.pos;
                    self.advance();
                    const type_suffix = try self.parseOptionalLiteralTypeSuffix();
                    last_pattern = try self.store.addPattern(.{ .single_quote = .{
                        .token = start,
                        .type_suffix = type_suffix,
                        .region = .{ .start = start, .end = self.pos },
                    } });
                    continue :expr_kernel .pattern_complete;
                }
                if (tok == .Int) {
                    const start = self.pos;
                    self.advance();
                    const deprecated = try self.addNumberLiteral(start, .int);
                    const literal = deprecated.literal;
                    const deprecated_region = AST.TokenizedRegion{ .start = start, .end = self.pos };
                    try self.pushDeprecatedNumberSuffixDiagnostic(deprecated.deprecated_suffix, deprecated_region);
                    if (try self.typeSuffixFromDeprecatedSuffix(deprecated.deprecated_suffix)) |type_suffix| {
                        last_pattern = try self.store.addPattern(.{ .typed_int = .{
                            .region = deprecated_region,
                            .number_tok = start,
                            .type_suffix = type_suffix,
                            .literal = literal,
                        } });
                    } else if (try self.parseOptionalLiteralTypeSuffix()) |type_suffix| {
                        last_pattern = try self.store.addPattern(.{ .typed_int = .{
                            .region = .{ .start = start, .end = self.pos },
                            .number_tok = start,
                            .type_suffix = type_suffix,
                            .literal = literal,
                        } });
                    } else {
                        last_pattern = try self.store.addPattern(.{ .int = .{
                            .region = deprecated_region,
                            .number_tok = start,
                            .literal = literal,
                        } });
                    }
                    continue :expr_kernel .pattern_complete;
                }
            } else if (tok_int < @backingInt(Token.Tag.OpPlus)) {
                if (tok == .UpperIdent) {
                    const start = self.pos;
                    const qual_result = try self.readQualificationChain(.all_segments);
                    self.pos = qual_result.final_token + 1;
                    if (!qual_result.is_upper) {
                        last_pattern = try self.pushMalformed(AST.Pattern.Idx, .pattern_unexpected_token, start);
                        continue :expr_kernel .pattern_complete;
                    }
                    if (self.peek() == .NoSpaceOpenRound) {
                        self.advance();
                        pattern_tag_args_state = .{
                            .start = start,
                            .final_token = qual_result.final_token,
                            .qualifiers = qual_result.qualifiers,
                            .scratch_top = self.store.scratchTop(AST.Pattern),
                        };
                        continue :expr_kernel .pattern_tag_args_next;
                    }
                    if (self.peek() == .Dot and self.peekN(1) == .NoSpaceOpenRound) {
                        // `Type.(pattern)`—nominal-value destructure, the inverse
                        // of `Type.(value)` construction. Parse the backing
                        // pattern(s) just like tag args, flagged as backing_value.
                        self.advance(); // `.`
                        self.advance(); // `(`
                        pattern_tag_args_state = .{
                            .start = start,
                            .final_token = qual_result.final_token,
                            .qualifiers = qual_result.qualifiers,
                            .scratch_top = self.store.scratchTop(AST.Pattern),
                            .backing_value = true,
                        };
                        continue :expr_kernel .pattern_tag_args_next;
                    }
                    if (self.peek() == .Dot and self.peekN(1) == .OpenCurly) {
                        // `Type.{ fields }` is record-specific shorthand for the
                        // general nominal destructure `Type.({ fields })`.
                        self.advance(); // `.`
                        const record_start = self.pos;
                        self.advance(); // `{`
                        pattern_tag_args_state = .{
                            .start = start,
                            .final_token = qual_result.final_token,
                            .qualifiers = qual_result.qualifiers,
                            .scratch_top = self.store.scratchTop(AST.Pattern),
                            .backing_value = true,
                            .record_shorthand = true,
                        };
                        try open_syntax.pushPattern(open_allocator, .pattern_tag_args, PatternTagArgsState, pattern_tag_args_state);
                        pattern_record_state = .{
                            .start = record_start,
                            .scratch_top = self.store.scratchTop(AST.PatternRecordField),
                            .alternatives = pattern_alternatives,
                        };
                        continue :expr_kernel .pattern_record_next;
                    }
                    last_pattern = try self.store.addPattern(.{ .tag = .{
                        .region = .{ .start = start, .end = self.pos },
                        .args = .{ .span = .{ .start = 0, .len = 0 } },
                        .tag_tok = qual_result.final_token,
                        .qualifiers = qual_result.qualifiers,
                    } });
                    continue :expr_kernel .pattern_complete;
                }
                if (tok == .LowerIdent or tok == .NamedUnderscore) {
                    const start = self.pos;
                    self.advance();
                    last_pattern = try self.store.addPattern(.{ .ident = .{
                        .ident_tok = start,
                        .region = .{ .start = start, .end = self.pos },
                    } });
                    continue :expr_kernel .pattern_complete;
                }
                if (tok == .Underscore) {
                    const start = self.pos;
                    self.advance();
                    last_pattern = try self.store.addPattern(.{ .underscore = .{
                        .region = .{ .start = start, .end = self.pos },
                    } });
                    continue :expr_kernel .pattern_complete;
                }
                if (tok == .OpenRound or tok == .NoSpaceOpenRound) {
                    const start = self.pos;
                    self.advance();
                    pattern_tuple_state = .{ .start = start, .scratch_top = self.store.scratchTop(AST.Pattern) };
                    continue :expr_kernel .pattern_tuple_next;
                }
                if (tok == .OpenSquare) {
                    const start = self.pos;
                    self.advance();
                    pattern_list_state = .{ .start = start, .scratch_top = self.store.scratchTop(AST.Pattern) };
                    continue :expr_kernel .pattern_list_next;
                }
                if (tok == .OpenCurly) {
                    const start = self.pos;
                    self.advance();
                    pattern_record_state = .{
                        .start = start,
                        .scratch_top = self.store.scratchTop(AST.PatternRecordField),
                        .alternatives = pattern_alternatives,
                    };
                    continue :expr_kernel .pattern_record_next;
                }
            } else if (tok_int < @backingInt(Token.Tag.KwApp)) {
                if (tok == .DoubleDot) {
                    const start = self.pos;
                    var name: ?Token.Idx = null;
                    self.advance();
                    if (self.peek() == .KwAs) {
                        self.advance();
                        if (self.peek() != .LowerIdent and self.peek() != .NamedUnderscore) {
                            last_pattern = try self.pushMalformed(AST.Pattern.Idx, .pattern_unexpected_token, start);
                            continue :expr_kernel .pattern_complete;
                        }
                        name = self.pos;
                        self.advance();
                    } else if (self.peek() == .LowerIdent or self.peek() == .NamedUnderscore) {
                        last_pattern = try self.pushMalformed(AST.Pattern.Idx, .pattern_list_rest_old_syntax, self.pos);
                        continue :expr_kernel .pattern_complete;
                    }
                    last_pattern = try self.store.addPattern(.{ .list_rest = .{
                        .region = .{ .start = start, .end = self.pos },
                        .name = name,
                    } });
                    continue :expr_kernel .pattern_complete;
                }
            } else {
                if (tok == .KwVar) {
                    const start = self.pos;
                    self.advance();
                    // `var _name` parses so the compiler can suggest `_$name`.
                    if (self.peek() != .LowerIdent and self.peek() != .NamedUnderscore) {
                        last_pattern = try self.pushMalformed(AST.Pattern.Idx, .var_must_have_ident, self.pos);
                        continue :expr_kernel .pattern_complete;
                    }
                    const ident_tok = self.pos;
                    self.advance();
                    last_pattern = try self.store.addPattern(.{ .var_ident = .{
                        .ident_tok = ident_tok,
                        .region = .{ .start = start, .end = self.pos },
                    } });
                    continue :expr_kernel .pattern_complete;
                }
            }

            last_pattern = try self.pushMalformed(AST.Pattern.Idx, .pattern_unexpected_token, self.pos);
            continue :expr_kernel .pattern_complete;
        },
        .pattern_complete => {
            const completed = last_pattern orelse base.invariant("parser invariant violated: reached pattern_complete without a completed pattern", .{});
            if (open_syntax.peekPattern()) |kind| {
                switch (kind) {
                    .expr_for_pattern => {
                        const state = open_syntax.popPatternPayload(.expr_for_pattern, ExprForPatternState);
                        last_pattern = null;
                        if (self.peek() == .KwIn) {
                            self.advance();
                            try open_syntax.pushExpr(open_allocator, .expr_for_list, ExprForAfterListState, .{
                                .start = state.start,
                                .min_bp = state.min_bp,
                                .kind = state.kind,
                                .pattern = completed,
                            });
                            expr_state = .{ .start = self.pos, .min_bp = 0 };
                            continue :expr_kernel .prefix;
                        }
                        const expr = try self.pushMalformed(AST.Expr.Idx, .for_expected_in, self.pos);
                        expr_finish_state = .{ .start = state.start, .min_bp = state.min_bp, .expr = expr };
                        continue :expr_kernel .suffix;
                    },
                    .expr_lambda_args => {
                        const state = open_syntax.popPatternPayload(.expr_lambda_args, ExprLambdaArgsState);
                        last_pattern = null;
                        try self.store.addScratch(AST.Pattern, completed);
                        if (self.peek() == .Comma) {
                            self.advance();
                        }
                        if (self.peek() == .OpBar or self.peek() == .EndOfFile) {
                            const args_layout = self.directCollectionLayout();
                            if (self.peek() == .OpBar) {
                                self.advance();
                            }
                            const args = try self.store.spanFrom(AST.Pattern, state.scratch_top);
                            try expr_lambda_body_stack.enter(open_allocator, .{
                                .start = state.start,
                                .min_bp = state.min_bp,
                                .args = args,
                                .args_layout = args_layout,
                            });
                            try open_syntax.pushExprMarker(open_allocator, .expr_lambda_body);
                            expr_state = .{ .start = self.pos, .min_bp = 0 };
                            continue :expr_kernel .prefix;
                        }
                        try open_syntax.pushPattern(open_allocator, .expr_lambda_args, ExprLambdaArgsState, state);
                        pattern_root_state = .{
                            .outer_start = self.pos,
                            .scratch_top = self.store.scratchTop(AST.Pattern),
                            .alternatives = .alternatives_forbidden,
                        };
                        continue :expr_kernel .pattern_root_next;
                    },
                    .expr_match_pattern => {
                        const state = open_syntax.popPatternPayload(.expr_match_pattern, ExprMatchBranchAfterPatternState);
                        last_pattern = null;
                        try open_syntax.pushExpr(open_allocator, .expr_match_guard, ExprMatchBranchAfterGuardState, .{
                            .match_start = state.match_start,
                            .min_bp = state.min_bp,
                            .matched = state.matched,
                            .scratch_top = state.scratch_top,
                            .branch_start = state.branch_start,
                            .pattern = completed,
                            .guard = null,
                        });
                        expr_match_guard_depth += 1;
                        if (self.peek() == .KwIf) {
                            self.advance();
                            expr_state = .{ .start = self.pos, .min_bp = 0 };
                            continue :expr_kernel .prefix;
                        }
                        if (self.peek() == .OpArrow) {
                            try self.pushDiagnostic(.match_branch_wrong_arrow, .{ .start = self.pos, .end = self.pos });
                        }
                        if (self.peek() == .OpFatArrow or self.peek() == .OpArrow) {
                            self.advance();
                        } else {
                            try self.pushDiagnostic(.match_branch_missing_arrow, .{ .start = self.pos, .end = self.pos });
                        }
                        _ = open_syntax.popExprPayload(.expr_match_guard, ExprMatchBranchAfterGuardState);
                        expr_match_guard_depth -= 1;
                        try open_syntax.pushExpr(open_allocator, .expr_match_body, ExprMatchBranchAfterBodyState, .{
                            .match_start = state.match_start,
                            .min_bp = state.min_bp,
                            .matched = state.matched,
                            .scratch_top = state.scratch_top,
                            .branch_start = state.branch_start,
                            .pattern = completed,
                            .guard = null,
                        });
                        expr_state = .{ .start = self.pos, .min_bp = 0 };
                        continue :expr_kernel .prefix;
                    },
                    .statement_for_pattern => {
                        const state = open_syntax.popPatternPayload(.statement_for_pattern, StatementForPatternState);
                        last_pattern = null;
                        if (self.peek() == .KwIn) {
                            self.advance();
                            try open_syntax.pushExpr(open_allocator, .statement_for_expr, StatementForExprState, .{
                                .start = state.start,
                                .kind = state.kind,
                                .patt = completed,
                            });
                            expr_state = .{ .start = self.pos, .min_bp = 0 };
                            continue :expr_kernel .prefix;
                        }
                        last_statement = try self.pushMalformed(AST.Statement.Idx, .for_expected_in, self.pos);
                        continue :expr_kernel .statement_complete;
                    },
                    .statement_destructure_pattern => {
                        const start = open_syntax.popPatternPayload(.statement_destructure_pattern, Token.Idx);
                        last_pattern = null;
                        if (self.peek() == .OpAssign) {
                            self.advance();
                            try open_syntax.pushExpr(open_allocator, .statement_decl_body, StatementDeclBodyState, .{
                                .start = start,
                                .pattern = completed,
                            });
                            expr_state = .{ .start = self.pos, .min_bp = 0 };
                            continue :expr_kernel .prefix;
                        }
                        last_statement = try self.pushMalformed(AST.Statement.Idx, .statement_unexpected_token, self.pos);
                        continue :expr_kernel .statement_complete;
                    },
                    .pattern_root => {
                        open_syntax.popPatternMarker(.pattern_root);
                        const state = pattern_roots.leave();
                        last_pattern = null;
                        if (state.alternatives == .alternatives_forbidden) {
                            self.store.clearScratchFrom(AST.Pattern, state.scratch_top);
                            last_pattern = try self.finishAsPattern(completed);
                            continue :expr_kernel .pattern_complete;
                        }
                        if (self.peek() != .OpBar) {
                            if ((self.store.scratchTop(AST.Pattern) - state.scratch_top) == 0) {
                                last_pattern = try self.finishAsPattern(completed);
                                continue :expr_kernel .pattern_complete;
                            }
                            try self.store.addScratch(AST.Pattern, completed);
                            const patterns = try self.store.spanFrom(AST.Pattern, state.scratch_top);
                            last_pattern = try self.store.addPattern(.{ .alternatives = .{
                                .region = .{ .start = state.outer_start, .end = self.pos },
                                .patterns = patterns,
                            } });
                            continue :expr_kernel .pattern_complete;
                        }
                        try self.store.addScratch(AST.Pattern, completed);
                        self.advance();
                        pattern_root_state = state;
                        continue :expr_kernel .pattern_root_next;
                    },
                    .pattern_tag_args => {
                        pattern_tag_args_state = open_syntax.popPatternPayload(.pattern_tag_args, PatternTagArgsState);
                        last_pattern = null;
                        try self.store.addScratch(AST.Pattern, completed);
                        if (pattern_tag_args_state.record_shorthand) {
                            const args = try self.store.spanFrom(AST.Pattern, pattern_tag_args_state.scratch_top);
                            last_pattern = try self.store.addPattern(.{ .tag = .{
                                .region = .{ .start = pattern_tag_args_state.start, .end = self.pos },
                                .args = args,
                                .tag_tok = pattern_tag_args_state.final_token,
                                .qualifiers = pattern_tag_args_state.qualifiers,
                                .has_args = true,
                                .backing_value = true,
                                .record_shorthand = true,
                            } });
                            continue :expr_kernel .pattern_complete;
                        }
                        if (self.peek() == .Comma or self.peek() == .CloseRound) {
                            if (self.peek() == .Comma) {
                                self.advance();
                            }
                            continue :expr_kernel .pattern_tag_args_next;
                        }
                        self.store.clearScratchFrom(AST.Pattern, pattern_tag_args_state.scratch_top);
                        last_pattern = try self.pushMalformed(AST.Pattern.Idx, .pattern_unexpected_token, pattern_tag_args_state.start);
                        continue :expr_kernel .pattern_complete;
                    },
                    .pattern_list => {
                        pattern_list_state = open_syntax.popPatternPayload(.pattern_list, PatternListState);
                        last_pattern = null;
                        try self.store.addScratch(AST.Pattern, completed);
                        if (self.peek() == .Comma or self.peek() == .CloseSquare) {
                            if (self.peek() == .Comma) {
                                self.advance();
                            }
                            continue :expr_kernel .pattern_list_next;
                        }
                        self.store.clearScratchFrom(AST.Pattern, pattern_list_state.scratch_top);
                        last_pattern = try self.pushMalformed(AST.Pattern.Idx, .pattern_unexpected_token, pattern_list_state.start);
                        continue :expr_kernel .pattern_complete;
                    },
                    .pattern_tuple => {
                        pattern_tuple_state = open_syntax.popPatternPayload(.pattern_tuple, PatternTupleState);
                        last_pattern = null;
                        try self.store.addScratch(AST.Pattern, completed);
                        if (self.peek() == .Comma or self.peek() == .CloseRound) {
                            if (self.peek() == .Comma) {
                                self.advance();
                            }
                            continue :expr_kernel .pattern_tuple_next;
                        }
                        self.store.clearScratchFrom(AST.Pattern, pattern_tuple_state.scratch_top);
                        last_pattern = try self.pushMalformed(AST.Pattern.Idx, .pattern_unexpected_token, pattern_tuple_state.start);
                        continue :expr_kernel .pattern_complete;
                    },
                    .pattern_record_field => {
                        const state = open_syntax.popPatternPayload(.pattern_record_field, PatternRecordFieldState);
                        last_pattern = null;
                        const field = try self.store.addPatternRecordField(.{
                            .name = state.name,
                            .value = completed,
                            .rest = false,
                            .region = .{ .start = state.field_start, .end = self.pos },
                        });
                        try self.store.addScratch(AST.PatternRecordField, field);
                        pattern_record_state = .{
                            .start = state.record_start,
                            .scratch_top = state.scratch_top,
                            .alternatives = state.alternatives,
                        };
                        if (self.peek() == .Comma) {
                            self.advance();
                            continue :expr_kernel .pattern_record_next;
                        }
                        if (self.peek() == .CloseCurly) {
                            continue :expr_kernel .pattern_record_finish;
                        }
                        continue :expr_kernel .pattern_record_next;
                    },
                }
            }
            base.invariant("parser invariant violated: pattern completed with no open parent under a {s} root", .{@tagName(root)});
        },
        .pattern_tag_args_next => {
            if (self.peek() == .CloseRound) {
                const layout = self.directCollectionLayout();
                self.advance();
                const args = try self.store.spanFrom(AST.Pattern, pattern_tag_args_state.scratch_top);
                last_pattern = try self.store.addPattern(.{ .tag = .{
                    .region = .{ .start = pattern_tag_args_state.start, .end = self.pos },
                    .args = args,
                    .tag_tok = pattern_tag_args_state.final_token,
                    .qualifiers = pattern_tag_args_state.qualifiers,
                    .has_args = true,
                    .backing_value = pattern_tag_args_state.backing_value,
                } });
                self.store.setCollectionLayout(last_pattern.?, layout);
                continue :expr_kernel .pattern_complete;
            } else {
                if (self.peek() == .EndOfFile) {
                    self.store.clearScratchFrom(AST.Pattern, pattern_tag_args_state.scratch_top);
                    last_pattern = try self.pushMalformed(AST.Pattern.Idx, .pattern_unexpected_token, pattern_tag_args_state.start);
                    continue :expr_kernel .pattern_complete;
                }
                try open_syntax.pushPattern(open_allocator, .pattern_tag_args, PatternTagArgsState, pattern_tag_args_state);
                pattern_root_state = .{
                    .outer_start = self.pos,
                    .scratch_top = self.store.scratchTop(AST.Pattern),
                    .alternatives = .alternatives_allowed,
                };
                continue :expr_kernel .pattern_root_next;
            }
        },
        .pattern_list_next => {
            if (self.peek() == .CloseSquare) {
                continue :expr_kernel .pattern_list_finish;
            } else if (self.peek() == .DoubleDot) {
                const rest_start = self.pos;
                self.advance();
                var rest_name: ?Token.Idx = null;
                if (self.peek() == .KwAs) {
                    self.advance();
                    if (self.peek() == .LowerIdent or self.peek() == .NamedUnderscore) {
                        rest_name = self.pos;
                        self.advance();
                    } else {
                        const tok = self.peek();
                        if (tok != .Comma and tok != .CloseSquare and tok != .EndOfFile) {
                            self.advance();
                        }
                        const diag_region: AST.TokenizedRegion = .{ .start = rest_start, .end = self.pos };
                        try self.pushDiagnostic(.pattern_unexpected_token, diag_region);
                        const malformed_pattern = try self.store.addMalformed(AST.Pattern.Idx, .pattern_unexpected_token, diag_region);
                        try self.store.addScratch(AST.Pattern, malformed_pattern);
                        if (self.peek() == .Comma) {
                            self.advance();
                            continue :expr_kernel .pattern_list_next;
                        }
                        continue :expr_kernel .pattern_list_finish;
                    }
                } else if (self.peek() == .LowerIdent or self.peek() == .NamedUnderscore) {
                    rest_name = self.pos;
                    self.advance();
                    try self.pushDiagnostic(.pattern_list_rest_old_syntax, .{ .start = rest_start, .end = self.pos });
                }
                const rest_pattern = try self.store.addPattern(.{ .list_rest = .{
                    .name = rest_name,
                    .region = .{ .start = rest_start, .end = self.pos },
                } });
                try self.store.addScratch(AST.Pattern, rest_pattern);
                if (self.peek() == .Comma) {
                    self.advance();
                    continue :expr_kernel .pattern_list_next;
                }
                continue :expr_kernel .pattern_list_finish;
            } else {
                if (self.peek() == .EndOfFile) {
                    self.store.clearScratchFrom(AST.Pattern, pattern_list_state.scratch_top);
                    last_pattern = try self.pushMalformed(AST.Pattern.Idx, .pattern_unexpected_token, pattern_list_state.start);
                    continue :expr_kernel .pattern_complete;
                }
                try open_syntax.pushPattern(open_allocator, .pattern_list, PatternListState, pattern_list_state);
                pattern_root_state = .{
                    .outer_start = self.pos,
                    .scratch_top = self.store.scratchTop(AST.Pattern),
                    .alternatives = .alternatives_allowed,
                };
                continue :expr_kernel .pattern_root_next;
            }
        },
        .pattern_list_finish => {
            if (self.peek() == .CloseSquare) {
                const layout = self.directCollectionLayout();
                self.advance();
                const patterns = try self.store.spanFrom(AST.Pattern, pattern_list_state.scratch_top);
                last_pattern = try self.store.addPattern(.{ .list = .{
                    .region = .{ .start = pattern_list_state.start, .end = self.pos },
                    .patterns = patterns,
                } });
                self.store.setCollectionLayout(last_pattern.?, layout);
                continue :expr_kernel .pattern_complete;
            } else {
                self.store.clearScratchFrom(AST.Pattern, pattern_list_state.scratch_top);
                last_pattern = try self.pushMalformed(AST.Pattern.Idx, .pattern_unexpected_token, pattern_list_state.start);
                continue :expr_kernel .pattern_complete;
            }
        },
        .pattern_record_next => {
            if (self.peek() == .CloseCurly) {
                continue :expr_kernel .pattern_record_finish;
            } else if (self.peek() == .DoubleDot) {
                const field_start = self.pos;
                self.advance();
                var name: ?Token.Idx = null;
                if (self.peek() == .LowerIdent) {
                    name = self.pos;
                    self.advance();
                }
                const field = try self.store.addPatternRecordField(.{
                    .name = name,
                    .value = null,
                    .rest = true,
                    .region = .{ .start = field_start, .end = self.pos },
                });
                try self.store.addScratch(AST.PatternRecordField, field);
                if (self.peek() == .Comma) {
                    self.advance();
                    continue :expr_kernel .pattern_record_next;
                }
                continue :expr_kernel .pattern_record_finish;
            } else if (self.peek() == .KwVar and self.peekNext() == .LowerIdent) {
                // `var name` is shorthand for `name: var name`. The field's
                // label and its `var` binder share one token, which is how
                // the shorthand stays distinguishable from the explicit form.
                const field_start = self.pos;
                self.advance();
                const name = self.pos;
                self.advance();
                if (self.peek() != .Comma and self.peek() != .CloseCurly) {
                    while (self.peek() != .EndOfFile and self.peek() != .CloseCurly) {
                        self.advance();
                    }
                    self.store.clearScratchFrom(AST.PatternRecordField, pattern_record_state.scratch_top);
                    last_pattern = try self.pushMalformed(AST.Pattern.Idx, .pattern_var_field_shorthand_has_value, field_start);
                    continue :expr_kernel .pattern_complete;
                }
                const binder = try self.store.addPattern(.{ .var_ident = .{
                    .ident_tok = name,
                    .region = .{ .start = field_start, .end = self.pos },
                } });
                const field = try self.store.addPatternRecordField(.{
                    .name = name,
                    .value = binder,
                    .rest = false,
                    .region = .{ .start = field_start, .end = self.pos },
                });
                try self.store.addScratch(AST.PatternRecordField, field);
                if (self.peek() == .Comma) {
                    self.advance();
                    continue :expr_kernel .pattern_record_next;
                }
                continue :expr_kernel .pattern_record_finish;
            } else if (self.peek() == .LowerIdent) {
                const field_start = self.pos;
                const name = self.pos;
                self.advance();
                if (self.peek() == .Comma or self.peek() == .CloseCurly) {
                    const field = try self.store.addPatternRecordField(.{
                        .name = name,
                        .value = null,
                        .rest = false,
                        .region = .{ .start = field_start, .end = self.pos },
                    });
                    try self.store.addScratch(AST.PatternRecordField, field);
                    if (self.peek() == .Comma) {
                        self.advance();
                        continue :expr_kernel .pattern_record_next;
                    }
                    continue :expr_kernel .pattern_record_finish;
                }
                if (self.peek() != .OpColon) {
                    while (self.peek() != .EndOfFile and self.peek() != .CloseCurly) {
                        self.advance();
                    }
                    last_pattern = try self.pushMalformed(AST.Pattern.Idx, .expected_colon_after_pat_field_name, field_start);
                    continue :expr_kernel .pattern_complete;
                }
                self.advance();
                try open_syntax.pushPattern(open_allocator, .pattern_record_field, PatternRecordFieldState, .{
                    .record_start = pattern_record_state.start,
                    .scratch_top = pattern_record_state.scratch_top,
                    .alternatives = pattern_record_state.alternatives,
                    .field_start = field_start,
                    .name = name,
                });
                pattern_root_state = .{
                    .outer_start = self.pos,
                    .scratch_top = self.store.scratchTop(AST.Pattern),
                    .alternatives = pattern_record_state.alternatives,
                };
                continue :expr_kernel .pattern_root_next;
            } else {
                if (self.peek() == .EndOfFile) {
                    self.store.clearScratchFrom(AST.PatternRecordField, pattern_record_state.scratch_top);
                    last_pattern = try self.pushMalformed(AST.Pattern.Idx, .pattern_unexpected_token, pattern_record_state.start);
                    continue :expr_kernel .pattern_complete;
                }
                const field_start = self.pos;
                try self.pushDiagnostic(.expected_lower_ident_pat_field_name, .{ .start = field_start, .end = field_start + 1 });
                while (self.peek() != .EndOfFile and self.peek() != .CloseCurly) {
                    self.advance();
                }
                if (self.peek() == .CloseCurly) {
                    self.advance();
                }
                last_pattern = try self.store.addMalformed(AST.Pattern.Idx, .expected_lower_ident_pat_field_name, .{ .start = field_start, .end = self.pos });
                continue :expr_kernel .pattern_complete;
            }
        },
        .pattern_record_finish => {
            if (self.peek() == .CloseCurly) {
                const layout = self.directCollectionLayout();
                const fields = try self.store.spanFrom(AST.PatternRecordField, pattern_record_state.scratch_top);
                self.advance();
                last_pattern = try self.store.addPattern(.{ .record = .{
                    .region = .{ .start = pattern_record_state.start, .end = self.pos },
                    .fields = fields,
                } });
                self.store.setCollectionLayout(last_pattern.?, layout);
                continue :expr_kernel .pattern_complete;
            } else {
                last_pattern = try self.pushMalformed(AST.Pattern.Idx, .pattern_unexpected_token, pattern_record_state.start);
                continue :expr_kernel .pattern_complete;
            }
        },
        .pattern_tuple_next => {
            if (self.peek() == .CloseRound) {
                continue :expr_kernel .pattern_tuple_finish;
            } else {
                if (self.peek() == .EndOfFile) {
                    self.store.clearScratchFrom(AST.Pattern, pattern_tuple_state.scratch_top);
                    last_pattern = try self.pushMalformed(AST.Pattern.Idx, .pattern_unexpected_token, pattern_tuple_state.start);
                    continue :expr_kernel .pattern_complete;
                }
                try open_syntax.pushPattern(open_allocator, .pattern_tuple, PatternTupleState, pattern_tuple_state);
                pattern_root_state = .{
                    .outer_start = self.pos,
                    .scratch_top = self.store.scratchTop(AST.Pattern),
                    .alternatives = .alternatives_allowed,
                };
                continue :expr_kernel .pattern_root_next;
            }
        },
        .pattern_tuple_finish => {
            if (self.peek() == .CloseRound) {
                const layout = self.directCollectionLayout();
                self.advance();
                const patterns = try self.store.spanFrom(AST.Pattern, pattern_tuple_state.scratch_top);
                last_pattern = try self.store.addPattern(.{ .tuple = .{
                    .patterns = patterns,
                    .region = .{ .start = pattern_tuple_state.start, .end = self.pos },
                } });
                self.store.setCollectionLayout(last_pattern.?, layout);
                continue :expr_kernel .pattern_complete;
            } else {
                self.store.clearScratchFrom(AST.Pattern, pattern_tuple_state.scratch_top);
                last_pattern = try self.pushMalformed(AST.Pattern.Idx, .pattern_unexpected_token, pattern_tuple_state.start);
                continue :expr_kernel .pattern_complete;
            }
        },
    }
}

/// Run the token parser kernel with a type-annotation goal and return the completed type.
pub fn runTypeAnno(self: *Parser, looking_for_args: TyFnArgs) std.mem.Allocator.Error!AST.TypeAnno.Idx {
    const trace = tracy.trace(@src());
    defer trace.end();

    return try self.runTypeAnnoRoot(looking_for_args);
}

fn recordTypeDependenciesFromTagAnno(self: *Parser, anno_idx: AST.TypeAnno.Idx) std.mem.Allocator.Error!void {
    try self.recordTypeDependenciesFromAnnoWorklist(anno_idx, .tag_payloads_only);
}

const TypeDependencyWalkMode = enum {
    all,
    tag_payloads_only,
};

const TypeDependencyWalkItem = struct {
    anno: AST.TypeAnno.Idx,
    mode: TypeDependencyWalkMode,
};

inline fn appendTypeDependencyAnnoSlice(
    pending_allocator: std.mem.Allocator,
    pending: *std.ArrayList(TypeDependencyWalkItem),
    annos: []const AST.TypeAnno.Idx,
    first: usize,
    mode: TypeDependencyWalkMode,
) std.mem.Allocator.Error!void {
    var i = annos.len;
    while (i > first) {
        i -= 1;
        try pending.append(pending_allocator, .{ .anno = annos[i], .mode = mode });
    }
}

fn recordTypeDependenciesFromAnnoWorklist(
    self: *Parser,
    root: AST.TypeAnno.Idx,
    mode: TypeDependencyWalkMode,
) std.mem.Allocator.Error!void {
    const pending_allocator = self.gpa;
    const pending = &self.type_dependency_pending;
    pending.clearRetainingCapacity();

    try pending.append(pending_allocator, .{ .anno = root, .mode = mode });

    while (pending.pop()) |item| {
        const anno = self.store.getTypeAnno(item.anno);
        switch (item.mode) {
            .tag_payloads_only => if (anno == .apply) {
                const args = self.store.typeAnnoSlice(anno.apply.args);
                try appendTypeDependencyAnnoSlice(pending_allocator, pending, args, 1, .all);
            },
            .all => switch (anno) {
                .ty => |ty| {
                    const token_tag = self.tok_buf.tokens.items(.tag)[ty.token];
                    if (token_tag == .UpperIdent or token_tag == .NoSpaceDotUpperIdent) {
                        try self.recordTypeDependencyFromQualifiedTokens(ty.qualifiers, ty.token);
                    }
                },
                .apply => |apply| {
                    const args = self.store.typeAnnoSlice(apply.args);
                    try appendTypeDependencyAnnoSlice(pending_allocator, pending, args, 0, .all);
                },
                .tag_union => |tag_union| {
                    if (tag_union.ext == .named) {
                        try pending.append(pending_allocator, .{ .anno = tag_union.ext.named.anno, .mode = .all });
                    }
                    const tags = self.store.typeAnnoSlice(tag_union.tags);
                    try appendTypeDependencyAnnoSlice(pending_allocator, pending, tags, 0, .tag_payloads_only);
                },
                .tuple => |tuple| {
                    const elems = self.store.typeAnnoSlice(tuple.annos);
                    try appendTypeDependencyAnnoSlice(pending_allocator, pending, elems, 0, .all);
                },
                .record => |record| {
                    if (record.ext == .named) {
                        try pending.append(pending_allocator, .{ .anno = record.ext.named.anno, .mode = .all });
                    }
                    const fields = self.store.annoRecordFieldSlice(record.fields);
                    var i = fields.len;
                    while (i > 0) {
                        i -= 1;
                        const field = self.store.getAnnoRecordField(fields[i]) catch continue;
                        try pending.append(pending_allocator, .{ .anno = field.ty, .mode = .all });
                    }
                },
                .@"fn" => |func| {
                    try pending.append(pending_allocator, .{ .anno = func.ret, .mode = .all });
                    const args = self.store.typeAnnoSlice(func.args);
                    try appendTypeDependencyAnnoSlice(pending_allocator, pending, args, 0, .all);
                },
                .parens => |parens| {
                    try pending.append(pending_allocator, .{ .anno = parens.anno, .mode = .all });
                },
                .ty_var, .underscore_type_var, .underscore, .malformed => {},
            },
        }
    }
}

fn recordTypeDependencyFromQualifiedTokens(
    self: *Parser,
    qualifiers: Token.Span,
    final_token: Token.Idx,
) std.mem.Allocator.Error!void {
    const top = self.scratch_idents.top();
    defer self.scratch_idents.clearFrom(top);

    for (self.store.tokenSlice(qualifiers)) |token| {
        const ident = self.tok_buf.resolveIdentifier(token) orelse return;
        try self.scratch_idents.append(ident);
    }

    const final_ident = self.tok_buf.resolveIdentifier(final_token) orelse return;
    try self.scratch_idents.append(final_ident);

    try self.decl_index.addTypeDependencySegments(self.scratch_idents.sliceFromStart(top));
}

fn finishRecordExpr(
    self: *Parser,
    start: Token.Idx,
    record_start: Token.Idx,
    fields: AST.RecordField.Span,
    ext: ?AST.Expr.Idx,
    nominal_mapper: ?AST.Expr.Idx,
    layout: AST.CollectionLayout,
) std.mem.Allocator.Error!AST.Expr.Idx {
    if (nominal_mapper) |mapper| {
        const record_expr = try self.store.addExpr(.{ .record = .{
            .fields = fields,
            .ext = ext,
            .region = .{ .start = record_start, .end = self.pos },
        } });
        self.store.setCollectionLayout(record_expr, layout);

        return try self.store.addExpr(.{ .nominal_record = .{
            .mapper = mapper,
            .backing = record_expr,
            .region = .{ .start = start, .end = self.pos },
        } });
    }

    if (ext == null and self.peek() == .NoSpaceDotUpperIdent) {
        const suffix_start = self.pos;
        var final_token = self.pos;
        self.advance();

        const token_scratch_top = self.store.scratchTop(Token);
        while (self.peek() == .NoSpaceDotUpperIdent) {
            try self.store.addScratch(Token, final_token);
            final_token = self.pos;
            self.advance();
        }
        const qualifiers = try self.store.spanFrom(Token, token_scratch_top);
        const mapper = try self.store.addExpr(.{ .tag = .{
            .region = .{ .start = suffix_start, .end = self.pos },
            .token = final_token,
            .qualifiers = qualifiers,
        } });

        const record_builder = try self.store.addExpr(.{ .record_builder = .{
            .mapper = mapper,
            .fields = fields,
            .region = .{ .start = start, .end = self.pos },
        } });
        self.store.setCollectionLayout(record_builder, layout);
        return record_builder;
    }

    const record_expr = try self.store.addExpr(.{ .record = .{
        .fields = fields,
        .ext = ext,
        .region = .{ .start = start, .end = self.pos },
    } });
    self.store.setCollectionLayout(record_expr, layout);

    return record_expr;
}

/// Binding power of the lhs and rhs of a particular operator.
pub const BinOpBp = struct { left: u8, right: u8 };

inline fn isInBinOpTokenRange(tok: Token.Tag) bool {
    const tok_int = @backingInt(tok);
    return tok_int >= @backingInt(Token.Tag.OpPlus) and tok_int <= @backingInt(Token.Tag.OpEquals);
}

const no_bin_op_bp = BinOpBp{ .left = 0, .right = 0 };
const bin_op_bp_table = blk: {
    const start = @backingInt(Token.Tag.OpPlus);
    const len = @backingInt(Token.Tag.OpEquals) - start + 1;
    var table = @as([len]BinOpBp, @splat(no_bin_op_bp));
    // `*`, `/`, `//`, and `%` form a single multiplicative precedence group,
    // left-associative among each other (`right > left` makes a following
    // same-group operator fail `left >= min_bp`, so `1 % 10 // 100` parses as
    // `(1 % 10) // 100`). The group binds tighter than additive (`+`/`-`).
    table[@backingInt(Token.Tag.OpStar) - start] = .{ .left = 32, .right = 33 };
    table[@backingInt(Token.Tag.OpSlash) - start] = .{ .left = 32, .right = 33 };
    table[@backingInt(Token.Tag.OpDoubleSlash) - start] = .{ .left = 32, .right = 33 };
    table[@backingInt(Token.Tag.OpPercent) - start] = .{ .left = 32, .right = 33 };
    table[@backingInt(Token.Tag.OpPlus) - start] = .{ .left = 22, .right = 23 };
    table[@backingInt(Token.Tag.OpBinaryMinus) - start] = .{ .left = 22, .right = 23 };
    table[@backingInt(Token.Tag.OpDoubleQuestion) - start] = .{ .left = 20, .right = 21 };
    // `lhs ? handler` (spaced `?`) binds looser than `??` and tighter than `=`/`==`.
    table[@backingInt(Token.Tag.OpQuestion) - start] = .{ .left = 18, .right = 19 };
    table[@backingInt(Token.Tag.OpEquals) - start] = .{ .left = 17, .right = 17 };
    table[@backingInt(Token.Tag.OpNotEquals) - start] = .{ .left = 15, .right = 15 };
    table[@backingInt(Token.Tag.OpLessThan) - start] = .{ .left = 13, .right = 13 };
    table[@backingInt(Token.Tag.OpGreaterThan) - start] = .{ .left = 11, .right = 11 };
    table[@backingInt(Token.Tag.OpLessThanOrEq) - start] = .{ .left = 9, .right = 9 };
    table[@backingInt(Token.Tag.OpGreaterThanOrEq) - start] = .{ .left = 7, .right = 7 };
    table[@backingInt(Token.Tag.OpAnd) - start] = .{ .left = 6, .right = 5 };
    table[@backingInt(Token.Tag.OpOr) - start] = .{ .left = 4, .right = 3 };
    // Ranges are the loosest binary operators. left < right makes them
    // non-associative (a range cannot nest into its own right operand, so
    // `a..<b..<c` parses left-associatively for canonicalization to reject).
    // right = 3 also means a range cannot be the unparenthesized right operand
    // of `or` (left = 4, right = 3): the expected form is `(a or b)..<c`, not
    // `a or (1..<5)`. Conversely a range DOES swallow `or` on its own right
    // side, so `a..<b or c` parses as `a..<(b or c)` (range is the loosest op).
    table[@backingInt(Token.Tag.OpDoubleDotLessThan) - start] = .{ .left = 2, .right = 3 };
    table[@backingInt(Token.Tag.OpDoubleDotEquals) - start] = .{ .left = 2, .right = 3 };
    break :blk table;
};

inline fn getTokenBPInRange(tok: Token.Tag) BinOpBp {
    return bin_op_bp_table[@backingInt(tok) - @backingInt(Token.Tag.OpPlus)];
}

/// Get the binding power for a Token if it's a operator token, else return null.
pub fn getTokenBP(tok: Token.Tag) ?BinOpBp {
    if (!isInBinOpTokenRange(tok)) return null;
    const bp = getTokenBPInRange(tok);
    return if (bp.left == 0) null else bp;
}

comptime {
    for (@typeInfo(Token.Tag).@"enum".field_values) |field_value| {
        const tok: Token.Tag = @fromBackingInt(@intCast(field_value));
        if (getTokenBP(tok) != null and !isInBinOpTokenRange(tok)) {
            @compileError("binary operator binding-power token outside parser operator range");
        }
    }

    const range_holes = [_]Token.Tag{
        .OpPizza,
        .OpAssign,
        .OpUnaryMinus,
        .OpBang,
        .OpAmpersand,
        .OpBar,
        .OpCaret,
        .OpBackArrow,
    };
    for (range_holes) |tok| {
        if (!isInBinOpTokenRange(tok)) {
            @compileError("expected non-binary operator hole inside parser operator range");
        }
        if (getTokenBP(tok) != null) {
            @compileError("operator range hole unexpectedly has binding power");
        }
    }
}
