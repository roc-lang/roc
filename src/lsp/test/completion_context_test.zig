//! Unit tests for completion context detection.
//!
//! These tests exercise token and cursor classification only. They must stay
//! out of the integration root because they do not require SyntaxChecker,
//! BuildEnv, compiled builtins, or checked Roc modules.

const std = @import("std");
const completion_context = @import("lsp").completion;

test "completion context detects after_value_dot for lowercase identifier" {
    const source = "main = my_var.";
    const context = completion_context.detectCompletionContext(source, 0, 14);
    if (std.meta.activeTag(context) != .after_value_dot) return error.TestUnexpectedResult;
    try std.testing.expectEqualStrings("my_var", context.after_value_dot.access_chain);
}

test "completion context detects after_module_dot for uppercase identifier" {
    const source = "main = Str.";
    const context = completion_context.detectCompletionContext(source, 0, 11);
    if (std.meta.activeTag(context) != .after_module_dot) return error.TestUnexpectedResult;
    try std.testing.expectEqualStrings("Str", context.after_module_dot);
}

test "completion context detects after_receiver_dot for chained call" {
    const source = "main = val.func().";
    const context = completion_context.detectCompletionContext(source, 0, 18);
    if (std.meta.activeTag(context) != .after_receiver_dot) return error.TestUnexpectedResult;
    try std.testing.expectEqual(@as(u32, 17), context.after_receiver_dot.dot_offset);
}

test "completion context detects expression context" {
    const source = "main = ";
    const context = completion_context.detectCompletionContext(source, 0, 7);
    if (std.meta.activeTag(context) != .expression) return error.TestUnexpectedResult;
}

test "completion context detects after_colon for type annotation" {
    const source = "foo : ";
    const context = completion_context.detectCompletionContext(source, 0, 6);
    if (std.meta.activeTag(context) != .after_colon) return error.TestUnexpectedResult;
}

// Completion position conversion (the LSP offset and UTF-16 bugs issue).
// computeOffset must map an LSP position (UTF-16 `character`) to the byte offset
// it names: a cursor on the empty line after a trailing newline stays at EOF
// instead of wrapping to line 0, `character` counts UTF-16 code units rather
// than bytes, and a `character` past the end of a line clamps to that line's end.
test "issue 13544: computeOffset on trailing empty line after final newline points at EOF" {
    const source = "Str.\n";
    try std.testing.expectEqual(@as(u32, 5), completion_context.computeOffset(source, 1, 0));
}

test "issue 13544: computeOffset converts UTF-16 character to UTF-8 byte offset" {
    // "é" is 2 UTF-8 bytes but 1 UTF-16 code unit, so character 2 is just after "é."
    const source = "\u{e9}.\nx";
    try std.testing.expectEqual(@as(u32, 3), completion_context.computeOffset(source, 0, 2));
}

test "issue 13544: computeOffset clamps character past end of line to that line's end" {
    const source = "ab\ncd";
    try std.testing.expectEqual(@as(u32, 2), completion_context.computeOffset(source, 0, 10));
}
