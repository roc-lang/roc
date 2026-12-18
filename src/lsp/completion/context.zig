//! Completion context detection module.
//!
//! This module provides pure text analysis functions to determine
//! what kind of completion is needed at a given cursor position.

const std = @import("std");
const position = @import("../position.zig");

/// Completion context types
pub const CompletionContext = union(enum) {
    /// After a dot that follows one uppercase name: `Str.` or `List.`
    after_module_dot: []const u8,
    /// After a dot that follows a dotted path of uppercase names:
    /// `MyType.Sub.`. The payload is the path before the dot.
    after_namespace_dot: []const u8,
    /// After the dot of an access on a value: `my_val.`, `f(x).`,
    /// `Mod.value.`, `my_val.na`. The receiver is whatever expression the
    /// document's build has before that dot.
    after_value_dot: struct {
        /// Byte offset of the dot character
        dot_offset: u32,
    },
    /// After a colon (type annotation context)
    after_colon,
    /// General expression context
    expression,
};

/// Detect completion context from source text at the given position.
/// Analyzes the source text to determine what kind of completion is appropriate
/// based on what precedes the cursor position.
pub fn detectCompletionContext(source: []const u8, line: u32, character: u32) CompletionContext {
    const cursor_offset = computeOffset(source, line, character);

    if (cursor_offset == 0 or cursor_offset > source.len) {
        return .expression;
    }

    // Look backwards from cursor to find context
    var pos = cursor_offset;

    // Skip any partial identifier being typed
    while (pos > 0 and (std.ascii.isAlphanumeric(source[pos - 1]) or source[pos - 1] == '_')) {
        pos -= 1;
    }

    // Check for dot immediately (no whitespace skip). Roc value-dot syntax
    // does not allow whitespace between receiver and dot (`record.field`, not
    // `record .field`), so we only recognize a dot that is directly adjacent.
    if (pos > 0 and source[pos - 1] == '.') {
        return detectDotContext(source, pos);
    }

    // For non-dot contexts, skip whitespace to find the context character.
    // This handles `x : Str` where there is a space between colon and type.
    while (pos > 0 and (source[pos - 1] == ' ' or source[pos - 1] == '\t')) {
        pos -= 1;
    }

    if (pos > 0 and source[pos - 1] == ':') {
        return .after_colon;
    }

    return .expression;
}

/// Detect the specific dot context once we know source[pos-1] == '.'.
///
/// A path of uppercase names before the dot names a module, a type or a
/// nested type, none of which is a value with a type of its own, so its
/// members are looked up by that name. Every other dot is an access on a
/// value.
fn detectDotContext(source: []const u8, pos: anytype) CompletionContext {
    const dot_offset = pos - 1;
    var path_start = dot_offset;
    while (path_start > 0) {
        const c = source[path_start - 1];
        if (std.ascii.isAlphanumeric(c) or c == '_' or c == '.') {
            path_start -= 1;
        } else {
            break;
        }
    }

    const path = source[path_start..dot_offset];
    if (isUppercasePath(path)) {
        if (std.mem.findScalar(u8, path, '.') == null) return .{ .after_module_dot = path };
        return .{ .after_namespace_dot = path };
    }
    return .{ .after_value_dot = .{ .dot_offset = @intCast(dot_offset) } };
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

test "detectCompletionContext: after module dot" {
    const source = "Str.";
    const ctx = detectCompletionContext(source, 0, 4);
    try std.testing.expect(ctx == .after_module_dot);
    try std.testing.expectEqualStrings("Str", ctx.after_module_dot);
}

test "detectCompletionContext: after record dot" {
    const source = "myRecord.";
    const ctx = detectCompletionContext(source, 0, 9);
    try std.testing.expect(ctx == .after_value_dot);
    try std.testing.expectEqual(@as(u32, 8), ctx.after_value_dot.dot_offset);
}

test "detectCompletionContext: after nested record dot" {
    const source = "myrec.subrec.";
    const ctx = detectCompletionContext(source, 0, 13);
    try std.testing.expect(ctx == .after_value_dot);
    try std.testing.expectEqual(@as(u32, 12), ctx.after_value_dot.dot_offset);
}

test "detectCompletionContext: partly typed field name" {
    const source = "myrec.sub";
    const ctx = detectCompletionContext(source, 0, 9);
    try std.testing.expect(ctx == .after_value_dot);
    try std.testing.expectEqual(@as(u32, 5), ctx.after_value_dot.dot_offset);
}

test "detectCompletionContext: after a call" {
    const source = "val.func().";
    const ctx = detectCompletionContext(source, 0, 11);
    try std.testing.expect(ctx == .after_value_dot);
    try std.testing.expectEqual(@as(u32, 10), ctx.after_value_dot.dot_offset);
}

test "detectCompletionContext: after a module-qualified call" {
    const source = "Greeting.make(input).";
    const ctx = detectCompletionContext(source, 0, 21);
    try std.testing.expect(ctx == .after_value_dot);
    try std.testing.expectEqual(@as(u32, 20), ctx.after_value_dot.dot_offset);
}

test "detectCompletionContext: after a module-qualified value" {
    const source = "Basic.rec.";
    const ctx = detectCompletionContext(source, 0, 10);
    try std.testing.expect(ctx == .after_value_dot);
    try std.testing.expectEqual(@as(u32, 9), ctx.after_value_dot.dot_offset);
}

test "detectCompletionContext: after a nested type path" {
    const source = "x = MyType.Sub.";
    const ctx = detectCompletionContext(source, 0, 15);
    try std.testing.expect(ctx == .after_namespace_dot);
    try std.testing.expectEqualStrings("MyType.Sub", ctx.after_namespace_dot);
}

test "detectCompletionContext: after colon" {
    const source = "x :";
    const ctx = detectCompletionContext(source, 0, 3);
    try std.testing.expectEqual(CompletionContext.after_colon, ctx);
}

test "detectCompletionContext: expression context" {
    const source = "x = ";
    const ctx = detectCompletionContext(source, 0, 4);
    try std.testing.expectEqual(CompletionContext.expression, ctx);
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
