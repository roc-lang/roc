//! Tests for `fast_mem`, compiled from the module as its consumers compile it:
//! executable compiles it: without builtin recognition.

const std = @import("std");
const fast_mem = @import("fast_mem");
const memset = fast_mem.memset;
const memcpy = fast_mem.memcpy;
const memmove = fast_mem.memmove;
const memcmp = fast_mem.memcmp;

const max_len = 200;

fn pattern(index: usize) u8 {
    return @truncate(index *% 31 +% 7);
}

test "memset fills exactly the requested bytes at every length and alignment" {
    const guard = 0xA5;
    var buffer: [16 + 200 + 16]u8 align(16) = undefined;
    for (0..16) |offset| {
        for (0..200) |len| {
            @memset(&buffer, guard);
            const fill: u8 = @intCast(len % 251);
            const result = memset(buffer[16 + offset ..].ptr, fill, len);
            try std.testing.expectEqual(@as(?[*]u8, buffer[16 + offset ..].ptr), result);
            for (buffer, 0..) |byte, index| {
                const inside = index >= 16 + offset and index < 16 + offset + len;
                try std.testing.expectEqual(if (inside) fill else guard, byte);
            }
        }
    }
}

test "memset uses only the low byte of a C caller's fill value" {
    // The signature C callers use, called through a pointer so that the
    // compiler can't see the callee.
    const CMemset = *const fn (?[*]u8, c_int, usize) callconv(.c) ?[*]u8;
    var c_memset: CMemset = @ptrCast(&memset);
    _ = &c_memset;
    for (0..64) |len| {
        var buffer: [64]u8 = @splat(0);
        _ = c_memset(&buffer, -1, len);
        for (buffer, 0..) |byte, index| {
            try std.testing.expectEqual(@as(u8, if (index < len) 0xFF else 0), byte);
        }
    }
}

test "memset of zero bytes accepts a null destination" {
    try std.testing.expectEqual(@as(?[*]u8, null), memset(null, 0, 0));
}

test "memcpy copies exactly the requested bytes at every length and alignment" {
    const guard = 0xA5;
    var source: [16 + max_len]u8 align(16) = undefined;
    for (&source, 0..) |*byte, index| byte.* = pattern(index);
    var buffer: [16 + max_len + 16]u8 align(16) = undefined;
    for (0..16) |src_offset| {
        for (0..16) |dest_offset| {
            for (0..max_len) |len| {
                @memset(&buffer, guard);
                const dest = buffer[16 + dest_offset ..].ptr;
                try std.testing.expectEqual(@as(?[*]u8, dest), memcpy(dest, source[src_offset..].ptr, len));
                for (buffer, 0..) |byte, index| {
                    const start = 16 + dest_offset;
                    const inside = index >= start and index < start + len;
                    try std.testing.expectEqual(if (inside) pattern(src_offset + index - start) else guard, byte);
                }
            }
        }
    }
}

test "memmove copies correctly however the source and destination overlap" {
    const move_max_len = 80;
    // Room for a destination a whole copy below or above the source.
    const src_base = move_max_len + 1;
    var buffer: [src_base + 16 + 2 * move_max_len + 1]u8 = undefined;
    var expected: @TypeOf(buffer) = undefined;
    for (0..move_max_len) |len| {
        for (src_base..src_base + 16) |src_start| {
            // Every destination from one past a whole copy below the source to
            // one past a whole copy above it: both directions of overlap, the
            // same position, and no overlap.
            for (src_start - (len + 1)..src_start + len + 2) |dest_start| {
                for (&buffer, 0..) |*byte, index| byte.* = pattern(index);
                expected = buffer;
                for (0..len) |i| expected[dest_start + i] = pattern(src_start + i);
                try std.testing.expectEqual(@as(?[*]u8, buffer[dest_start..].ptr), memmove(buffer[dest_start..].ptr, buffer[src_start..].ptr, len));
                try std.testing.expectEqualSlices(u8, &expected, &buffer);
            }
        }
    }
}

test "memcmp reports the first differing byte at every length and position" {
    var left: [max_len]u8 = undefined;
    var right: [max_len]u8 = undefined;
    for (&left, 0..) |*byte, index| byte.* = pattern(index);
    for (0..max_len) |len| {
        right = left;
        try std.testing.expectEqual(@as(c_int, 0), memcmp(&left, &right, len));
        for (0..len) |at| {
            right = left;
            right[at] +%= 1;
            // A later difference in the other direction must not matter.
            if (at + 1 < len) right[at + 1] -%= 1;
            const expected = @as(c_int, left[at]) - @as(c_int, right[at]);
            try std.testing.expectEqual(expected, memcmp(&left, &right, len));
            try std.testing.expectEqual(-expected, memcmp(&right, &left, len));
        }
    }
}

test "zero-byte copies and comparisons accept null pointers" {
    try std.testing.expectEqual(@as(?[*]u8, null), memcpy(null, null, 0));
    try std.testing.expectEqual(@as(?[*]u8, null), memmove(null, null, 0));
    try std.testing.expectEqual(@as(c_int, 0), memcmp(null, null, 0));
}
