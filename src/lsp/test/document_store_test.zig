//! Tests for the LSP document store.

const std = @import("std");
const document_store = @import("lsp").document_store;
const position = @import("lsp").position;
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
fn textBytesTouchedForEditCount(line_count: usize) (std.mem.Allocator.Error || error{ NoChanges, DocumentNotFound, InvalidRange, InvalidPosition, MissingDocument, TestUnexpectedResult })!usize {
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

/// The document after `changes`, applied one at a time by scanning each
/// position's line from the start of the document, or the error the batch
/// fails with.
fn referenceApply(allocator: std.mem.Allocator, original: []const u8, changes: []const DocumentStore.ContentChange) (std.mem.Allocator.Error || error{ InvalidRange, InvalidPosition })![]u8 {
    var text: std.ArrayList(u8) = .empty;
    errdefer text.deinit(allocator);
    try text.appendSlice(allocator, original);
    for (changes) |change| {
        const range = change.range orelse {
            text.clearRetainingCapacity();
            try text.appendSlice(allocator, change.text);
            continue;
        };
        const start = try referenceOffset(text.items, range.start_line, range.start_character);
        const end = try referenceOffset(text.items, range.end_line, range.end_character);
        if (start > end) return error.InvalidRange;
        try text.replaceRange(allocator, start, end - start, change.text);
    }
    return text.toOwnedSlice(allocator);
}

fn referenceOffset(text: []const u8, line: usize, character: usize) error{InvalidPosition}!usize {
    var line_start: usize = 0;
    for (0..line) |_| {
        line_start = 1 + (std.mem.findScalarPos(u8, text, line_start, '\n') orelse return error.InvalidPosition);
    }
    const line_end = if (std.mem.findScalarPos(u8, text, line_start, '\n')) |newline| newline + 1 else text.len;
    const column = position.utf16ColumnToByteOffset(position.trimEol(text[line_start..line_end]), character, .exact) orelse
        return error.InvalidPosition;
    return line_start + column;
}

fn randomText(random: std.Random, buffer: *std.ArrayList(u8), max_pieces: usize) std.mem.Allocator.Error!void {
    const pieces = [_][]const u8{ "a", "b", " ", "\n", "\n", "\r\n", "\r", "é", "€", "😀", "\xff", "\xe2\x82", "\xf0\x9f" };
    buffer.clearRetainingCapacity();
    for (0..random.uintAtMost(usize, max_pieces)) |_| {
        try buffer.appendSlice(std.testing.allocator, pieces[random.uintLessThan(usize, pieces.len)]);
    }
}

test "batched edits match applying each edit by scanning from the start of the document" {
    const allocator = std.testing.allocator;
    var prng = std.Random.DefaultPrng.init(0x13547);
    const random = prng.random();

    var store = DocumentStore.init(allocator);
    defer store.deinit();

    var document: std.ArrayList(u8) = .empty;
    defer document.deinit(allocator);
    var inserted: [6]std.ArrayList(u8) = @splat(.empty);
    defer for (&inserted) |*text| text.deinit(allocator);
    var changes: [6]DocumentStore.ContentChange = undefined;

    for (0..20_000) |_| {
        try randomText(random, &document, 40);
        try store.upsert("file:///fuzz", 1, document.items);

        const change_count = 1 + random.uintLessThan(usize, changes.len);
        for (changes[0..change_count], inserted[0..change_count]) |*change, *text| {
            try randomText(random, text, 4);
            change.* = .{ .text = text.items };
            if (random.uintLessThan(u8, 16) == 0) continue;
            const start_line = random.uintAtMost(usize, 6);
            const end_line = start_line + random.uintAtMost(usize, 2) -| random.uintAtMost(usize, 1);
            change.range = .{
                .start_line = start_line,
                .start_character = random.uintAtMost(usize, 8),
                .end_line = end_line,
                .end_character = random.uintAtMost(usize, 8),
            };
        }

        const expected = referenceApply(allocator, document.items, changes[0..change_count]);
        defer if (expected) |text| allocator.free(text) else |_| {};
        const actual = store.applyContentChanges("file:///fuzz", 2, changes[0..change_count]);
        const doc = store.get("file:///fuzz") orelse return error.MissingDocument;
        if (expected) |text| {
            try actual;
            try std.testing.expectEqual(@as(i64, 2), doc.version);
            try std.testing.expectEqualStrings(text, doc.text);
        } else |err| {
            try std.testing.expectError(err, actual);
            try std.testing.expectEqual(@as(i64, 1), doc.version);
            try std.testing.expectEqualStrings(document.items, doc.text);
        }
    }
}
