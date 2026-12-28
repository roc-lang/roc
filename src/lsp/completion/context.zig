//! Completion context detection module.
//!
//! This module determines what kind of name belongs at a cursor position. A
//! dot right before the name is read from the text. Everywhere else, the
//! parser decides whether the name is part of an expression or of a type.

const std = @import("std");
const base = @import("base");
const parse = @import("parse");
const position = @import("../position.zig");

const Allocator = std.mem.Allocator;
const AST = parse.AST;
const TokenTag = parse.tokenize.Token.Tag;

/// Completion context types
pub const CompletionContext = union(enum) {
    /// After a dot that follows one uppercase name: `Str.` or `List.`
    after_module_dot: []const u8,
    /// After a dot that follows a dotted path of uppercase names:
    /// `MyType.Sub.`. The payload is the path before the dot.
    after_namespace_dot: []const u8,
    /// After the dot of an access on a value: `my_val.`, `f(x).`,
    /// `Mod.value.`, `my_val.na`, `my_val.?na`. The receiver is whatever
    /// expression the document's build has before that dot.
    after_value_dot: struct {
        /// Byte offset of the dot character
        dot_offset: u32,
        /// Whether the access is written `.?`, which reads an optional field
        optional: bool,
    },
    /// Where a type goes: `x : `, `x : List(`, `x : Str -> S`
    type_name,
    /// Where a tag union type declares a tag: `x : [Red, Gr`
    tag_declaration,
    /// General expression context
    expression: struct {
        /// Byte offset whose scope the name is looked up in
        scope_offset: u32,
    },
};

/// Detect completion context from source text with the cursor at the byte
/// offset `cursor_offset`.
pub fn detectCompletionContext(allocator: Allocator, source: []const u8, cursor_offset: u32) Allocator.Error!CompletionContext {
    // Skip any partial identifier being typed
    var word_start = cursor_offset;
    while (word_start > 0 and (std.ascii.isAlphanumeric(source[word_start - 1]) or source[word_start - 1] == '_')) {
        word_start -= 1;
    }

    // Roc's access syntax does not allow whitespace between the dot and the
    // name (`record.field`, not `record. field`), so only an adjacent dot
    // makes the name a member.
    const before = source[0..word_start];
    const optional = std.mem.endsWith(u8, before, ".?");
    const access = if (optional) before[0 .. before.len - 1] else before;
    // `..` spreads the expression or the type that follows it.
    if (std.mem.endsWith(u8, access, ".") and !std.mem.endsWith(u8, access, "..")) {
        return detectDotContext(source, @intCast(access.len - 1), optional);
    }

    return detectNameContext(allocator, source, word_start);
}

/// Decide from the parse of `source` what kind of name starts at `word_start`,
/// which is where the name being typed starts, or the cursor when no name has
/// been typed yet.
fn detectNameContext(allocator: Allocator, source: []const u8, word_start: u32) Allocator.Error!CompletionContext {
    var env = try base.CommonEnv.init(allocator, source);
    defer env.deinit(allocator);
    const ast = try parse.file(allocator, &env);
    defer ast.deinit();

    // The token the name is, or the one that follows the cursor when no name
    // has been typed yet. The parser read that token where the name belongs.
    const tags = ast.tokens.tokens.items(.tag);
    const regions = ast.tokens.tokens.items(.region);
    const following = std.sort.upperBound(base.Region, regions, word_start, endOrder);
    const token: u32 = @intCast(@min(following, regions.len - 1));

    if (namesType(ast, tags, token)) {
        return if (declaresTag(tags, token)) .tag_declaration else .type_name;
    }
    return .{ .expression = .{ .scope_offset = @max(word_start, regions[token].start.offset) } };
}

fn endOrder(offset: u32, region: base.Region) std.math.Order {
    return std.math.order(offset, region.end.offset);
}

/// Whether the parser read a type at `token`, or expected one there.
fn namesType(ast: *const AST, tags: []const TokenTag, token: u32) bool {
    for (ast.parse_diagnostics.items) |diagnostic| {
        if (diagnostic.tag == .ty_anno_unexpected_token and diagnostic.region.start == token) return true;
    }

    // In `List(` and `List(Str, ` the token is the bracket that ends the list
    // the next type goes in.
    const ends_list = (tags[token] == .CloseRound or tags[token] == .CloseSquare) and
        token > 0 and (tags[token - 1] == .Comma or isOpenBracket(tags[token - 1]));

    for (ast.store.nodes.field(.tag), ast.store.nodes.field(.region)) |tag, region| {
        if (!parse.NodeStore.isTypeAnnoTag(tag)) continue;
        if (region.start == token or (ends_list and region.end == token + 1)) return true;
    }
    return false;
}

/// Whether the type at `token` stands directly between the brackets of a tag
/// union, where a name declares a tag.
fn declaresTag(tags: []const TokenTag, token: u32) bool {
    if (token == 0) return false;
    if (tags[token - 1] != .OpenSquare and tags[token - 1] != .Comma) return false;

    var nested: u32 = 0;
    var index = token;
    while (index > 0) {
        index -= 1;
        if (isCloseBracket(tags[index])) {
            nested += 1;
        } else if (isOpenBracket(tags[index])) {
            if (nested > 0) {
                nested -= 1;
                continue;
            }
            // The brackets of a `where` clause list constraints, not tags.
            return tags[index] == .OpenSquare and (index == 0 or tags[index - 1] != .KwWhere);
        }
    }
    return false;
}

fn isOpenBracket(tag: TokenTag) bool {
    return tag == .OpenRound or tag == .NoSpaceOpenRound or tag == .OpenSquare or tag == .OpenCurly;
}

fn isCloseBracket(tag: TokenTag) bool {
    return tag == .CloseRound or tag == .CloseSquare or tag == .CloseCurly;
}

/// Detect the specific dot context of the access whose dot is at `dot_offset`.
///
/// A path of uppercase names before the dot names a module, a type or a
/// nested type, none of which is a value with a type of its own, so its
/// members are looked up by that name. Every other dot is an access on a
/// value.
fn detectDotContext(source: []const u8, dot_offset: u32, optional: bool) CompletionContext {
    var path_start = dot_offset;
    while (path_start > 0) {
        const c = source[path_start - 1];
        if (std.ascii.isAlphanumeric(c) or c == '_' or c == '.') {
            path_start -= 1;
        } else {
            break;
        }
    }
    // A path starts after the `..` that spreads it.
    if (std.mem.findLast(u8, source[path_start..dot_offset], "..")) |spread| path_start += @intCast(spread + 2);

    const path = source[path_start..dot_offset];
    if (isUppercasePath(path)) {
        if (std.mem.findScalar(u8, path, '.') == null) return .{ .after_module_dot = path };
        return .{ .after_namespace_dot = path };
    }
    return .{ .after_value_dot = .{ .dot_offset = dot_offset, .optional = optional } };
}

/// Whether `path` is one or more dot-separated names that each start with an
/// uppercase letter.
fn isUppercasePath(path: []const u8) bool {
    if (path.len == 0) return false;
    var names = std.mem.splitScalar(u8, path, '.');
    while (names.next()) |name| {
        if (name.len == 0 or !std.ascii.isUpper(name[0])) return false;
    }
    return true;
}

/// The byte offset in `source` of an LSP line/character position.
///
/// `character` counts UTF-16 code units, as the protocol specifies; a
/// `character` past the end of its line means the end of that line, and a
/// line past the last one means the end of the source.
pub fn computeOffset(source: []const u8, line: u32, character: u32) u32 {
    var line_start: usize = 0;
    var current_line: u32 = 0;
    while (current_line < line) : (current_line += 1) {
        const newline = std.mem.findScalarPos(u8, source, line_start, '\n') orelse return @intCast(source.len);
        line_start = newline + 1;
    }
    const line_end = std.mem.findScalarPos(u8, source, line_start, '\n') orelse source.len;
    const text = position.trimEol(source[line_start..line_end]);
    const column = position.utf16ColumnToByteOffset(text, character, .nearest) orelse text.len;
    return @intCast(line_start + column);
}

// Tests

/// The context with the cursor at the `@` in `marked`, and the source without it.
fn expectContext(expected: CompletionContext, comptime marked: []const u8) (Allocator.Error || error{ TestExpectedEqual, TestUnexpectedResult })!void {
    const cursor = comptime std.mem.findScalar(u8, marked, '@').?;
    const source = marked[0..cursor] ++ marked[cursor + 1 ..];
    errdefer std.debug.print("\nin `{s}`\n", .{marked});
    try std.testing.expectEqualDeep(expected, try detectCompletionContext(std.testing.allocator, source, cursor));
}

fn valueDot(dot_offset: u32) CompletionContext {
    return .{ .after_value_dot = .{ .dot_offset = dot_offset, .optional = false } };
}

fn expressionAt(scope_offset: u32) CompletionContext {
    return .{ .expression = .{ .scope_offset = scope_offset } };
}

test "detectCompletionContext: after a dot" {
    try expectContext(.{ .after_module_dot = "Str" }, "x = Str.@");
    try expectContext(.{ .after_module_dot = "Str" }, "x = { ..Str.@ }");
    try expectContext(.{ .after_namespace_dot = "MyType.Sub" }, "x = MyType.Sub.@");
    try expectContext(valueDot(8), "myRecord.@");
    try expectContext(valueDot(12), "myrec.subrec.@");
    try expectContext(valueDot(5), "myrec.sub@");
    try expectContext(valueDot(10), "val.func().@");
    try expectContext(valueDot(20), "Greeting.make(input).@");
    try expectContext(valueDot(9), "Basic.rec.@");
    try expectContext(valueDot(9), "x = { ..p.@ }");
}

test "detectCompletionContext: after an optional access" {
    const access: CompletionContext = .{ .after_value_dot = .{ .dot_offset = 5, .optional = true } };
    try expectContext(access, "x = p.?@");
    try expectContext(access, "x = p.?s@");
}

test "detectCompletionContext: types" {
    try expectContext(.type_name, "x :@");
    try expectContext(.type_name, "x : @");
    try expectContext(.type_name, "x : @\ny = 1");
    try expectContext(.type_name, "x : S@");
    try expectContext(.type_name, "x : { title : N@ }");
    try expectContext(.type_name, "x : { title : @ }");
    try expectContext(.type_name, "x : { title : N@");
    try expectContext(.type_name, "x : Str -> @");
    try expectContext(.type_name, "x : Str -> S@");
    try expectContext(.type_name, "x : Str, S@ -> Str");
    try expectContext(.type_name, "x : List(@)");
    try expectContext(.type_name, "x : List(S@");
    try expectContext(.type_name, "x : Dict(Str, @)");
    try expectContext(.type_name, "x : [Red(S@)]");
    try expectContext(.type_name, "x : a -> a where [a.f : a, S@ -> a]");
    try expectContext(.type_name, "Name : S@");
    try expectContext(.type_name, "Name := S@");
    try expectContext(.type_name, "x = {\n    y : S@\n    y = 1\n    y\n}");
}

test "detectCompletionContext: tags a union declares" {
    try expectContext(.tag_declaration, "x : [R@]");
    try expectContext(.tag_declaration, "x : [Red, G@]");
    try expectContext(.tag_declaration, "x : [Red(Str), G@");
    try expectContext(.tag_declaration, "Color := [Red, @]");
}

test "detectCompletionContext: expressions" {
    try expectContext(expressionAt(0), "@");
    try expectContext(expressionAt(4), "x = @");
    try expectContext(expressionAt(4), "x = val@");
    try expectContext(expressionAt(13), "x = { title: n@ }");
    try expectContext(expressionAt(14), "x = { title: @ }");
    try expectContext(expressionAt(13), "x = { title: n@");
    try expectContext(expressionAt(8), "x = { ..p@, x: 1 }");
    try expectContext(expressionAt(9), "x = { .. p@, x: 1 }");
    try expectContext(expressionAt(8), "x = [1, a@]");
    try expectContext(expressionAt(22), "X := { a : U8 ?? f(1, b@) }");
}

test "computeOffset: first line" {
    const source = "hello world";
    const offset = computeOffset(source, 0, 6);
    try std.testing.expectEqual(@as(u32, 6), offset);
}

test "computeOffset: second line" {
    const source = "hello\nworld";
    const offset = computeOffset(source, 1, 3);
    try std.testing.expectEqual(@as(u32, 9), offset); // 6 (after newline) + 3
}

test "computeOffset: clamps to source length" {
    const source = "hi";
    const offset = computeOffset(source, 0, 100);
    try std.testing.expectEqual(@as(u32, 2), offset);
}
