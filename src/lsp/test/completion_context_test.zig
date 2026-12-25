//! Unit tests for completion position conversion.
//!
//! These tests exercise the mapping from an LSP position to a byte offset
//! only. They must stay out of the integration root because they do not require
//! SyntaxChecker, BuildEnv, compiled builtins, or checked Roc modules.

const std = @import("std");
const completion_context = @import("lsp").completion;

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
