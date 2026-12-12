//! Document storage for tracking open text documents in the LSP server.

const std = @import("std");
const builtin = @import("builtin");
const Allocator = std.mem.Allocator;

/// Bytes of document text that edits have scanned or moved, counted in Debug
/// builds so tests can check how the cost of a batch of changes grows.
pub var text_bytes_touched: usize = 0;

fn countTextBytesTouched(count: usize) void {
    if (builtin.mode == .debug) _ = @atomicRmw(usize, &text_bytes_touched, .Add, count, .monotonic);
}

/// Stores the latest contents of each open text document.
pub const DocumentStore = struct {
    allocator: std.mem.Allocator,
    entries: std.StringHashMap(Entry),

    /// Snapshot of a document's contents and version.
    pub const Document = struct {
        text: []u8,
        version: i64,
    };

    /// A stored document. Edits are applied to `text` in place, so its
    /// capacity is kept across changes.
    const Entry = struct {
        text: std.ArrayList(u8),
        version: i64,
    };

    pub const Range = struct {
        start_line: usize,
        start_character: usize,
        end_line: usize,
        end_character: usize,
    };

    /// A text change with an optional range (UTF-16 positions, inclusive-exclusive).
    pub const ContentChange = struct {
        text: []const u8,
        range: ?Range = null,
    };

    /// Creates an empty store backed by the provided allocator.
    pub fn init(allocator: std.mem.Allocator) DocumentStore {
        return .{ .allocator = allocator, .entries = std.StringHashMap(Entry).init(allocator) };
    }

    /// Releases all tracked documents and frees associated memory.
    pub fn deinit(self: *DocumentStore) void {
        var it = self.entries.iterator();
        while (it.next()) |entry| {
            self.allocator.free(entry.key_ptr.*);
            entry.value_ptr.text.deinit(self.allocator);
        }
        self.entries.deinit();
        self.* = undefined;
    }

    /// Inserts or replaces the document at `uri` with the given text and version.
    pub fn upsert(self: *DocumentStore, uri: []const u8, version: i64, text: []const u8) Allocator.Error!void {
        if (self.entries.getPtr(uri)) |entry| {
            entry.text.clearRetainingCapacity();
            try entry.text.appendSlice(self.allocator, text);
            entry.version = version;
            return;
        }

        const owned_uri = try self.allocator.dupe(u8, uri);
        errdefer self.allocator.free(owned_uri);
        var owned_text: std.ArrayList(u8) = .empty;
        errdefer owned_text.deinit(self.allocator);
        try owned_text.appendSlice(self.allocator, text);
        try self.entries.putNoClobber(owned_uri, .{ .text = owned_text, .version = version });
    }

    /// Removes a document from the store, if present.
    pub fn remove(self: *DocumentStore, uri: []const u8) void {
        if (self.entries.fetchRemove(uri)) |removed| {
            self.allocator.free(removed.key);
            var text = removed.value.text;
            text.deinit(self.allocator);
        }
    }

    /// Returns the stored document (if any). The returned slice references memory owned by the store
    /// and stays valid until the document is next changed or removed.
    pub fn get(self: *DocumentStore, uri: []const u8) ?Document {
        const entry = self.entries.getPtr(uri) orelse return null;
        return .{ .text = entry.text.items, .version = entry.version };
    }

    /// Applies a range replacement to an existing document using UTF-16 positions.
    pub fn applyRangeReplacement(self: *DocumentStore, uri: []const u8, version: i64, range: Range, new_text: []const u8) (Allocator.Error || error{ NoChanges, DocumentNotFound, InvalidRange, InvalidPosition })!void {
        const change = ContentChange{ .text = new_text, .range = range };
        try self.applyContentChanges(uri, version, &.{change});
    }

    /// Applies one or more content changes in order, mirroring LSP incremental edits.
    ///
    /// The batch applies as a whole or not at all: a change whose range does
    /// not exist in the text the earlier changes produced leaves the document
    /// as it was.
    ///
    /// A batch of several changes edits the text as a gap buffer whose gap
    /// follows the latest edit, and finds each position by walking from the
    /// latest edit's start. It costs the document's length plus the distance
    /// between consecutive edits, so the bottom-to-top and top-to-bottom
    /// batches editors send take time linear in the document rather than in
    /// edits times document.
    pub fn applyContentChanges(self: *DocumentStore, uri: []const u8, version: i64, changes: []const ContentChange) (Allocator.Error || error{ NoChanges, DocumentNotFound, InvalidRange, InvalidPosition })!void {
        if (changes.len == 0) return error.NoChanges;

        const entry = self.entries.getPtr(uri) orelse return error.DocumentNotFound;

        if (changes.len == 1) {
            try self.applySingleChange(&entry.text, changes[0]);
            entry.version = version;
            return;
        }

        // Every byte of every intermediate document is either original text
        // or inserted text, so this capacity holds each of them in place.
        var capacity = entry.text.items.len;
        for (changes) |change| capacity += change.text.len;
        try entry.text.ensureTotalCapacity(self.allocator, capacity);

        var text: GapText = .{
            .bytes = entry.text.allocatedSlice(),
            .gap_start = entry.text.items.len,
            .gap_end = entry.text.capacity,
        };
        // The bytes each applied change removed, for restoring the document
        // when a later change fails.
        var undo: Undo = .{};
        defer undo.deinit(self.allocator);
        errdefer {
            undo.restore(&text);
            entry.text.items.len = text.finish();
        }

        var cursor: Cursor = .document_start;
        for (changes) |change| {
            var start: Cursor = .document_start;
            var end_offset = text.len();
            if (change.range) |range| {
                start = try text.locate(cursor, range.start_line, range.start_character);
                const end = try text.locate(start, range.end_line, range.end_character);
                if (start.offset > end.offset) return error.InvalidRange;
                end_offset = end.offset;
            }
            try undo.record(self.allocator, &text, start.offset, end_offset, change.text.len);
            text.replace(start.offset, end_offset, change.text);
            // The text before an edit's start is unchanged, so its position
            // still names the same place.
            cursor = start;
        }

        entry.text.items.len = text.finish();
        entry.version = version;
    }

    /// Apply one change in place. Both positions are found before the text
    /// changes, so a failure leaves it as it was.
    fn applySingleChange(self: *DocumentStore, text: *std.ArrayList(u8), change: ContentChange) (Allocator.Error || error{ InvalidRange, InvalidPosition })!void {
        const range = change.range orelse {
            text.clearRetainingCapacity();
            return text.appendSlice(self.allocator, change.text);
        };
        const whole: GapText = .{ .bytes = text.items, .gap_start = text.items.len, .gap_end = text.items.len };
        const start = try whole.locate(.document_start, range.start_line, range.start_character);
        const end = try whole.locate(start, range.end_line, range.end_character);
        if (start.offset > end.offset) return error.InvalidRange;
        countTextBytesTouched(text.items.len - end.offset + change.text.len);
        try text.replaceRange(self.allocator, start.offset, end.offset - start.offset, change.text);
    }

    /// The changes applied so far in a batch, latest last, with the bytes
    /// each one removed.
    const Undo = struct {
        removed: std.ArrayList(u8) = .empty,
        edits: std.ArrayList(Edit) = .empty,

        const Edit = struct { offset: usize, inserted_len: usize, removed_len: usize };

        fn deinit(self: *Undo, gpa: Allocator) void {
            self.removed.deinit(gpa);
            self.edits.deinit(gpa);
        }

        fn record(self: *Undo, gpa: Allocator, text: *const GapText, start: usize, end: usize, inserted_len: usize) Allocator.Error!void {
            try self.edits.ensureUnusedCapacity(gpa, 1);
            try self.removed.ensureUnusedCapacity(gpa, end - start);
            self.edits.appendAssumeCapacity(.{ .offset = start, .inserted_len = inserted_len, .removed_len = end - start });
            countTextBytesTouched(end - start);
            for (start..end) |offset| self.removed.appendAssumeCapacity(text.at(offset));
        }

        /// Reverse every recorded change, latest first.
        fn restore(self: *Undo, text: *GapText) void {
            var removed_end = self.removed.items.len;
            while (self.edits.pop()) |edit| {
                const removed = self.removed.items[removed_end - edit.removed_len .. removed_end];
                text.replace(edit.offset, edit.offset + edit.inserted_len, removed);
                removed_end -= edit.removed_len;
            }
        }
    };

    /// A position in a `GapText`. The bytes from the start of its line up to
    /// `offset` are valid UTF-8, because every cursor is reached by an exact
    /// walk from its line's start or from an earlier cursor on the same line.
    const Cursor = struct {
        line: usize,
        /// UTF-16 code units from the start of the line.
        character: usize,
        /// Byte offset in the document.
        offset: usize,

        const document_start: Cursor = .{ .line = 0, .character = 0, .offset = 0 };
    };

    /// Document text with a gap at the latest edit: `bytes[0..gap_start]`
    /// precedes the gap and `bytes[gap_end..]` follows it. With an empty gap
    /// it is plain text. Offsets passed to
    /// and returned from its methods count document bytes, skipping the gap.
    const GapText = struct {
        bytes: []u8,
        gap_start: usize,
        gap_end: usize,

        fn len(self: *const GapText) usize {
            return self.bytes.len - (self.gap_end - self.gap_start);
        }

        fn at(self: *const GapText, offset: usize) u8 {
            return if (offset < self.gap_start) self.bytes[offset] else self.bytes[offset + self.gap_end - self.gap_start];
        }

        fn moveGap(self: *GapText, offset: usize) void {
            if (offset < self.gap_start) {
                const count = self.gap_start - offset;
                countTextBytesTouched(count);
                std.mem.copyBackwards(u8, self.bytes[self.gap_end - count .. self.gap_end], self.bytes[offset..self.gap_start]);
                self.gap_start = offset;
                self.gap_end -= count;
            } else if (offset > self.gap_start) {
                const count = offset - self.gap_start;
                countTextBytesTouched(count);
                std.mem.copyForwards(u8, self.bytes[self.gap_start..offset], self.bytes[self.gap_end..][0..count]);
                self.gap_start = offset;
                self.gap_end += count;
            }
        }

        /// Replace the bytes from `start` to `end` with `text`, which fits
        /// because the capacity covers every document of the batch. The
        /// replaced bytes are dropped where they lie rather than moved.
        fn replace(self: *GapText, start: usize, end: usize, text: []const u8) void {
            if (end <= self.gap_start) {
                self.moveGap(end);
                self.gap_start = start;
            } else {
                self.moveGap(@max(start, self.gap_start));
                self.gap_end += end - self.gap_start;
                self.gap_start = start;
            }
            std.debug.assert(self.gap_end - self.gap_start >= text.len);
            countTextBytesTouched(text.len);
            @memcpy(self.bytes[self.gap_start..][0..text.len], text);
            self.gap_start += text.len;
        }

        /// Close the gap, leaving the document in `bytes[0..len]`.
        fn finish(self: *GapText) usize {
            const text_len = self.len();
            self.moveGap(text_len);
            return text_len;
        }

        /// Whether `offset` is where its line's content ends: the line's
        /// terminating `\n`, the `\r` of a terminating `\r\n`, or the end of
        /// the document (after any final `\r`, which is no content either).
        fn atLineContentEnd(self: *const GapText, offset: usize) bool {
            const text_len = self.len();
            if (offset == text_len) return true;
            return switch (self.at(offset)) {
                '\n' => true,
                '\r' => offset + 1 == text_len or self.at(offset + 1) == '\n',
                else => false,
            };
        }

        /// The cursor at `line`/`character` (UTF-16 code units), walking from
        /// `from`. A character must land exactly on a character boundary
        /// within its line's content: an edit applied at a miscounted position
        /// would corrupt the document.
        fn locate(self: *const GapText, from: Cursor, line: usize, character: usize) error{InvalidPosition}!Cursor {
            if (line == from.line) {
                if (character >= from.character) return self.walkForward(from, character);
                return self.walkBack(from, character);
            }

            var line_start = from.offset;
            if (line > from.line) {
                var current_line = from.line;
                while (current_line < line) : (current_line += 1) {
                    while (true) {
                        if (line_start == self.len()) return error.InvalidPosition;
                        const byte = self.at(line_start);
                        countTextBytesTouched(1);
                        line_start += 1;
                        if (byte == '\n') break;
                    }
                }
            } else {
                // The line starts after the newline that ends the line before
                // it: the (from.line - line + 1)th newline back from here, if
                // the document has that many.
                var newlines_to_pass = from.line - line + 1;
                while (line_start > 0) {
                    countTextBytesTouched(1);
                    if (self.at(line_start - 1) == '\n') {
                        newlines_to_pass -= 1;
                        if (newlines_to_pass == 0) break;
                    }
                    line_start -= 1;
                }
            }
            return self.walkForward(.{ .line = line, .character = 0, .offset = line_start }, character);
        }

        fn walkForward(self: *const GapText, from: Cursor, character: usize) error{InvalidPosition}!Cursor {
            var units = from.character;
            var offset = from.offset;
            while (units < character) {
                if (self.atLineContentEnd(offset)) return error.InvalidPosition;
                const sequence_len = std.unicode.utf8ByteSequenceLength(self.at(offset)) catch
                    return error.InvalidPosition;
                if (offset + sequence_len > self.len()) return error.InvalidPosition;
                var sequence: [4]u8 = undefined;
                for (sequence[0..sequence_len], 0..) |*byte, i| byte.* = self.at(offset + i);
                countTextBytesTouched(sequence_len);
                const codepoint = std.unicode.utf8Decode(sequence[0..sequence_len]) catch
                    return error.InvalidPosition;
                units += if (codepoint <= 0xFFFF) @as(usize, 1) else 2;
                offset += sequence_len;
            }
            if (units != character) return error.InvalidPosition;
            return .{ .line = from.line, .character = character, .offset = offset };
        }

        /// Walk back along `from`'s line. The bytes behind a cursor are valid
        /// UTF-8, so stepping over continuation bytes finds the same
        /// characters a walk from the line's start would.
        fn walkBack(self: *const GapText, from: Cursor, character: usize) error{InvalidPosition}!Cursor {
            var units = from.character;
            var offset = from.offset;
            while (units > character) {
                var sequence_start = offset - 1;
                while (self.at(sequence_start) & 0xC0 == 0x80) sequence_start -= 1;
                countTextBytesTouched(offset - sequence_start);
                units -= if (offset - sequence_start == 4) @as(usize, 2) else 1;
                offset = sequence_start;
            }
            if (units != character) return error.InvalidPosition;
            return .{ .line = from.line, .character = character, .offset = offset };
        }
    };
};
