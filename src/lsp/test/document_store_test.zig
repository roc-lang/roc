//! Tests for the LSP document store.

const std = @import("std");
const document_store = @import("lsp").document_store;
const DocumentStore = document_store.DocumentStore;

test "document store upserts and retrieves documents" {
    const allocator = std.testing.allocator;
    var store = DocumentStore.init(allocator);
    defer store.deinit();

    try store.upsert("file:///test", 1, "hello");
    const doc = store.get("file:///test") orelse return error.MissingDocument;
    try std.testing.expectEqual(@as(i64, 1), doc.version);
    try std.testing.expectEqualStrings("hello", doc.text);
}

test "document store applies incremental changes" {
    const allocator = std.testing.allocator;
    var store = DocumentStore.init(allocator);
    defer store.deinit();

    try store.upsert("file:///test", 1, "hello world");
    try store.applyRangeReplacement(
        "file:///test",
        2,
        .{ .start_line = 0, .start_character = 6, .end_line = 0, .end_character = 11 },
        "roc",
    );

    const doc = store.get("file:///test") orelse return error.MissingDocument;
    try std.testing.expectEqual(@as(i64, 2), doc.version);
    try std.testing.expectEqualStrings("hello roc", doc.text);
}

test "document store applies batched incremental changes" {
    const allocator = std.testing.allocator;
    var store = DocumentStore.init(allocator);
    defer store.deinit();

    try store.upsert("file:///test", 1, "first");

    const changes = [_]DocumentStore.ContentChange{
        .{
            .text = "\nsecond line",
            .range = .{
                .start_line = 0,
                .start_character = 5,
                .end_line = 0,
                .end_character = 5,
            },
        },
        .{
            .text = "SECOND",
            .range = .{
                .start_line = 1,
                .start_character = 0,
                .end_line = 1,
                .end_character = 6,
            },
        },
    };

    try store.applyContentChanges("file:///test", 3, &changes);

    const doc = store.get("file:///test") orelse return error.MissingDocument;
    try std.testing.expectEqual(@as(i64, 3), doc.version);
    try std.testing.expectEqualStrings("first\nSECOND line", doc.text);
}

test "document store refuses a character past the end of its line" {
    const allocator = std.testing.allocator;
    var store = DocumentStore.init(allocator);
    defer store.deinit();

    try store.upsert("file:///test", 1, "abc\ndefghijkl\nxyz");

    // Line 0 holds three characters. A client that miscounts and asks for
    // column 6 must be refused: resolving it against the rest of the document
    // would land inside line 1 and the edit would delete the newline with it.
    try std.testing.expectError(error.InvalidPosition, store.applyRangeReplacement(
        "file:///test",
        2,
        .{ .start_line = 0, .start_character = 6, .end_line = 0, .end_character = 6 },
        "!",
    ));

    const doc = store.get("file:///test") orelse return error.MissingDocument;
    try std.testing.expectEqual(@as(i64, 1), doc.version);
    try std.testing.expectEqualStrings("abc\ndefghijkl\nxyz", doc.text);
}

test "document store edits the end of a CRLF line" {
    const allocator = std.testing.allocator;
    var store = DocumentStore.init(allocator);
    defer store.deinit();

    try store.upsert("file:///test", 1, "abc\r\ndef");

    // Column 3 is the end of line 0's content: the `\r` belongs to the EOL, not
    // to the line, so an insert there stays in front of it.
    try store.applyRangeReplacement(
        "file:///test",
        2,
        .{ .start_line = 0, .start_character = 3, .end_line = 0, .end_character = 3 },
        "!",
    );

    const doc = store.get("file:///test") orelse return error.MissingDocument;
    try std.testing.expectEqualStrings("abc!\r\ndef", doc.text);
}

test "document store leaves the document unchanged when a later change in a batch fails" {
    const allocator = std.testing.allocator;
    var store = DocumentStore.init(allocator);
    defer store.deinit();

    try store.upsert("file:///test", 1, "abc\ndef");

    const changes = [_]DocumentStore.ContentChange{
        .{
            .text = "XYZ",
            .range = .{ .start_line = 0, .start_character = 0, .end_line = 0, .end_character = 3 },
        },
        .{
            .text = "!",
            .range = .{ .start_line = 5, .start_character = 0, .end_line = 5, .end_character = 0 },
        },
    };

    try std.testing.expectError(error.InvalidPosition, store.applyContentChanges("file:///test", 2, &changes));

    const doc = store.get("file:///test") orelse return error.MissingDocument;
    try std.testing.expectEqual(@as(i64, 1), doc.version);
    try std.testing.expectEqualStrings("abc\ndef", doc.text);
}

/// How many bytes of text a batch of `line_count` one-character inserts
/// touches, in each order a client may send them: bottom to top (as editors
/// send multi-cursor edits), top to bottom, and right to left along one line.
fn textBytesTouchedForEditCount(line_count: usize) !usize {
    const allocator = std.testing.allocator;
    var store = DocumentStore.init(allocator);
    defer store.deinit();

    var lines: std.ArrayList(u8) = .empty;
    defer lines.deinit(allocator);
    for (0..line_count) |_| try lines.appendSlice(allocator, "x = 1\n");
    var one_line: std.ArrayList(u8) = .empty;
    defer one_line.deinit(allocator);
    for (0..line_count) |_| try one_line.appendSlice(allocator, "x = 1;");

    const changes = try allocator.alloc(DocumentStore.ContentChange, line_count);
    defer allocator.free(changes);

    const before = @atomicLoad(usize, &document_store.text_bytes_touched, .monotonic);

    try store.upsert("file:///lines", 1, lines.items);
    for (changes, 0..) |*change, i| {
        const line = line_count - 1 - i;
        change.* = .{ .text = "y", .range = .{ .start_line = line, .start_character = 0, .end_line = line, .end_character = 0 } };
    }
    try store.applyContentChanges("file:///lines", 2, changes);
    for (changes, 0..) |*change, line| {
        change.* = .{ .text = "y", .range = .{ .start_line = line, .start_character = 2, .end_line = line, .end_character = 2 } };
    }
    try store.applyContentChanges("file:///lines", 3, changes);

    try store.upsert("file:///one-line", 1, one_line.items);
    for (changes, 0..) |*change, i| {
        const column = 6 * (line_count - 1 - i);
        change.* = .{ .text = "y", .range = .{ .start_line = 0, .start_character = column, .end_line = 0, .end_character = column + 1 } };
    }
    try store.applyContentChanges("file:///one-line", 2, changes);

    const after = @atomicLoad(usize, &document_store.text_bytes_touched, .monotonic);

    const edited = store.get("file:///lines") orelse return error.MissingDocument;
    try std.testing.expect(std.mem.startsWith(u8, edited.text, "yxy = 1\nyxy = 1\n"));
    const edited_line = store.get("file:///one-line") orelse return error.MissingDocument;
    try std.testing.expect(std.mem.startsWith(u8, edited_line.text, "y = 1;y = 1;"));
    return after - before;
}

test "a batch of edits touches text linear in the document size" {
    if (@import("builtin").mode != .debug) return error.SkipZigTest;

    const small = try textBytesTouchedForEditCount(256);
    const medium = try textBytesTouchedForEditCount(512);
    const large = try textBytesTouchedForEditCount(1024);
    const first_increase = medium - small;
    const second_increase = large - medium;
    if (second_increase > 2 * first_increase) {
        std.debug.print(
            "edits touched {d} / {d} / {d} bytes for 256 / 512 / 1024 lines; increases {d} then {d}\n",
            .{ small, medium, large, first_increase, second_increase },
        );
        return error.TestUnexpectedResult;
    }
}
