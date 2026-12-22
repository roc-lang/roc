//! Substring search in time linear in the searched text. String patterns
//! compare short literals inline and search long ones with a Two-Way search
//! whose constant-size plan is derived from the literal; the string builtins
//! derive the same plan from a runtime delimiter. Repeated prefixes cannot
//! multiply the work in either direction.

const std = @import("std");
const builtin = @import("builtin");

/// Test-only count of source bytes the searches compare, so tests can check
/// that the work grows linearly with the text.
pub var test_byte_comparisons: usize = 0;

inline fn countComparisons(count: usize) void {
    if (builtin.is_test) test_byte_comparisons += count;
}

/// The longest delimiter searched by inline comparison instead of a `Plan`.
pub const max_inline_len = 16;

/// The Two-Way critical factorization of a delimiter.
pub const Plan = struct {
    /// Where the delimiter splits into the prefix and its maximal suffix.
    cut: usize,
    /// Zero when the prefix does not repeat with the suffix's period.
    period: usize,

    pub fn init(text: []const u8) Plan {
        return initDirected(text, .forward);
    }

    /// The plan for `findLast`: the factorization of the delimiter read from
    /// its last byte to its first.
    pub fn initLast(text: []const u8) Plan {
        return initDirected(text, .backward);
    }

    fn initDirected(text: []const u8, comptime direction: Direction) Plan {
        std.debug.assert(text.len != 0);
        const a = maximalSuffix(text, false, direction);
        const b = maximalSuffix(text, true, direction);
        const plan = if (b.cut > a.cut) b else a;
        for (0..plan.cut) |i| {
            if (at(text, i, direction) != at(text, plan.period + i, direction)) {
                return .{ .cut = plan.cut, .period = 0 };
            }
        }
        return plan;
    }

    /// The maximal suffix under one of the two byte orders, and its period.
    fn maximalSuffix(text: []const u8, reverse: bool, comptime direction: Direction) Plan {
        var cut: usize = 0;
        var j: usize = 0;
        var k: usize = 1;
        var period: usize = 1;
        while (k < text.len - j) {
            const a = at(text, cut + k - 1, direction);
            const b = at(text, j + k, direction);
            if (a == b) {
                if (k == period) {
                    j += period;
                    k = 1;
                } else k += 1;
            } else if ((a > b) != reverse) {
                j += k;
                k = 1;
                period = j + 1 - cut;
            } else {
                cut = j + 1;
                j = cut;
                k = 1;
                period = 1;
            }
        }
        return .{ .cut = cut, .period = period };
    }

    /// Search from `start`, returning the source length on a miss. The
    /// nonempty needle makes this sentinel distinct from every valid start.
    pub fn find(plan: Plan, source: []const u8, start: usize, needle: []const u8) usize {
        std.debug.assert(start <= source.len and needle.len != 0);
        const first = firstCandidate(source, start, needle) orelse return source.len;
        return switch (first) {
            .match => |index| index,
            .miss => |index| plan.findAfter(source, index, needle),
        };
    }

    /// Two-Way search for the first match starting after `miss`, a start
    /// that does not match.
    fn findAfter(plan: Plan, source: []const u8, miss: usize, needle: []const u8) usize {
        const shift = if (plan.period != 0) plan.period else @max(plan.cut, needle.len - plan.cut + 1);
        const overlap = if (plan.period != 0) needle.len - shift else 0;
        var pos = miss + 1;
        var known: usize = 0;
        while (pos <= source.len - needle.len) {
            // Bulk-skip positions whose final byte cannot match. The
            // searched suffix advances monotonically, including when the
            // needle is periodic; a skip discards the overlap proof.
            const end = pos + (needle.len - 1);
            if (source[end] != needle[needle.len - 1]) {
                const next = findByte(source, end + 1, needle[needle.len - 1]) orelse return source.len;
                pos += next - end;
                known = 0;
            }
            var i = @max(plan.cut, known);
            while (i < needle.len and needle[i] == source[pos + i]) i += 1;
            countComparisons(i - @max(plan.cut, known) + 1);
            if (i < needle.len) {
                pos += i - plan.cut + 1;
                known = 0;
                continue;
            }
            i = plan.cut;
            while (i > known and needle[i - 1] == source[pos + i - 1]) i -= 1;
            countComparisons(plan.cut - i + 1);
            if (i <= known) return pos;
            pos += shift;
            known = overlap;
        }
        return source.len;
    }

    /// The start of the last occurrence of `needle` in `source`, searching
    /// from the end with a plan from `initLast`. This is `find` run over both
    /// texts read backward.
    pub fn findLast(plan: Plan, source: []const u8, needle: []const u8) ?usize {
        std.debug.assert(needle.len != 0);
        return switch (lastCandidate(source, needle) orelse return null) {
            .match => |index| index,
            .miss => |index| plan.findLastBefore(source, index, needle),
        };
    }

    /// Backward Two-Way search for the last match starting before `miss`, a
    /// start that does not match.
    fn findLastBefore(plan: Plan, source: []const u8, miss: usize, needle: []const u8) ?usize {
        const n = source.len;
        const m = needle.len;
        // A match ending at backward position `pos` starts at `n - pos - m`.
        const last = n - m;
        const shift = if (plan.period != 0) plan.period else @max(plan.cut, m - plan.cut + 1);
        const overlap = if (plan.period != 0) m - shift else 0;
        var pos = n - m - miss + 1;
        var known: usize = 0;
        while (pos <= last) {
            const end = pos + (m - 1);
            if (at(source, end, .backward) != needle[0]) {
                const byte = findByteLast(source[0 .. n - 1 - end], needle[0]) orelse return null;
                pos += (n - 1 - byte) - end;
                known = 0;
                if (pos > last) return null;
            }
            var i = @max(plan.cut, known);
            while (i < m and at(needle, i, .backward) == at(source, pos + i, .backward)) i += 1;
            countComparisons(i - @max(plan.cut, known) + 1);
            if (i < m) {
                pos += i - plan.cut + 1;
                known = 0;
                continue;
            }
            i = plan.cut;
            while (i > known and at(needle, i - 1, .backward) == at(source, pos + i - 1, .backward)) i -= 1;
            countComparisons(plan.cut - i + 1);
            if (i <= known) return n - pos - m;
            pos += shift;
            known = overlap;
        }
        return null;
    }
};

/// Where a search's candidate probing stopped: at a match, or at a start
/// that does not match, from which the Two-Way search continues.
const Candidate = union(enum) { match: usize, miss: usize };

/// Probe the starts at or after `start` whose byte begins the needle,
/// comparing the needle at each. Ordinary text has few false starts, so this
/// usually settles the search without a `Plan`. Comparing at every candidate
/// would make periodic input quadratic, so probing stops at the first
/// candidate whose comparison would take the bytes compared past the bytes
/// scanned plus one needle length. That keeps the work linear, and the
/// Two-Way search continues from that candidate.
fn firstCandidate(source: []const u8, start: usize, needle: []const u8) ?Candidate {
    if (needle.len > source.len - start) return null;
    const starts = source[0 .. source.len - needle.len + 1];
    var budget = needle.len;
    var pos = start;
    while (true) {
        const candidate = findByte(starts, pos, needle[0]) orelse return null;
        budget += candidate - pos;
        var i: usize = 1;
        while (i < needle.len and source[candidate + i] == needle[i]) i += 1;
        countComparisons(i);
        if (i == needle.len) return .{ .match = candidate };
        if (i > budget) return .{ .miss = candidate };
        budget -= i;
        pos = candidate + 1;
    }
}

/// `firstCandidate` for a backward search, probing from the end the starts
/// whose match would end with the needle's final byte.
fn lastCandidate(source: []const u8, needle: []const u8) ?Candidate {
    if (needle.len > source.len) return null;
    const m = needle.len;
    // Byte `i` of `ends` ends a match starting at `i`.
    var ends = source[m - 1 ..];
    var budget = m;
    while (true) {
        const candidate = findByteLast(ends, needle[m - 1]) orelse return null;
        budget += ends.len - 1 - candidate;
        var i: usize = 1;
        while (i < m and source[candidate + m - 1 - i] == needle[m - 1 - i]) i += 1;
        countComparisons(i);
        if (i == m) return .{ .match = candidate };
        if (i > budget) return .{ .miss = candidate };
        budget -= i;
        ends = ends[0..candidate];
    }
}

/// The start of the first occurrence of a nonempty `needle` in `source`.
/// The `Plan` is derived only once the first candidate misses.
pub fn findFirst(source: []const u8, needle: []const u8) ?usize {
    std.debug.assert(needle.len != 0);
    if (needle.len == 1) return findByte(source, 0, needle[0]);
    return switch (firstCandidate(source, 0, needle) orelse return null) {
        .match => |index| index,
        .miss => |index| {
            const found = Plan.init(needle).findAfter(source, index, needle);
            return if (found == source.len) null else found;
        },
    };
}

/// The start of the last occurrence of a nonempty `needle` in `source`.
/// The `Plan` is derived only once the last candidate misses.
pub fn findLast(source: []const u8, needle: []const u8) ?usize {
    std.debug.assert(needle.len != 0);
    if (needle.len == 1) return findByteLast(source, needle[0]);
    return switch (lastCandidate(source, needle) orelse return null) {
        .match => |index| index,
        .miss => |index| Plan.initLast(needle).findLastBefore(source, index, needle),
    };
}

/// Whether the target has vectors for `std.mem`'s byte scans. The builtins
/// bitcode the LLVM backend links is built for a target-neutral baseline
/// without them, where those scans compare one byte at a time.
const has_byte_vectors = std.simd.suggestVectorLength(u8) != null;

/// The first `byte` in `source` at or after `start`.
fn findByte(source: []const u8, start: usize, byte: u8) ?usize {
    if (comptime has_byte_vectors) return std.mem.findScalarPos(u8, source, start, byte);
    return findByteByWords(source, start, byte);
}

/// The last `byte` in `source`.
fn findByteLast(source: []const u8, byte: u8) ?usize {
    if (comptime has_byte_vectors) return std.mem.findScalarLast(u8, source, byte);
    return findByteLastByWords(source, byte);
}

const Word = usize;
const word_size = @sizeOf(Word);
const ones: Word = std.math.maxInt(Word) / 255;
const high_bits: Word = ones * 0x80;
const low_bits: Word = ones * 0x7f;

/// The high bit of each byte where `word` has a zero byte, possibly with
/// stray high bits in bytes above the lowest zero byte: the lowest set bit
/// is exact.
inline fn lowestZeroByte(word: Word) Word {
    return (word -% ones) & ~word & high_bits;
}

/// The high bit of each byte where `word` has a zero byte, and no other
/// bits.
inline fn zeroBytes(word: Word) Word {
    return ~(((word & low_bits) +% low_bits) | word | low_bits);
}

inline fn wordAt(source: []const u8, i: usize) Word {
    return std.mem.readInt(Word, source[i..][0..word_size], .little);
}

/// `findByte` reading a machine word at a time.
fn findByteByWords(source: []const u8, start: usize, byte: u8) ?usize {
    const pattern = ones * byte;
    var i = start;
    // Two words per iteration share one branch.
    while (i + 2 * word_size <= source.len) : (i += 2 * word_size) {
        const low = lowestZeroByte(wordAt(source, i) ^ pattern);
        const high = lowestZeroByte(wordAt(source, i + word_size) ^ pattern);
        if ((low | high) != 0) {
            return if (low != 0) i + @ctz(low) / 8 else i + word_size + @ctz(high) / 8;
        }
    }
    if (i + word_size <= source.len) {
        const zeros = lowestZeroByte(wordAt(source, i) ^ pattern);
        if (zeros != 0) return i + @ctz(zeros) / 8;
        i += word_size;
    }
    while (i < source.len) : (i += 1) {
        if (source[i] == byte) return i;
    }
    return null;
}

/// `findByteLast` reading a machine word at a time.
fn findByteLastByWords(source: []const u8, byte: u8) ?usize {
    const pattern = ones * byte;
    var end = source.len;
    // Two words per iteration share one branch.
    while (end >= 2 * word_size) : (end -= 2 * word_size) {
        const high = zeroBytes(wordAt(source, end - word_size) ^ pattern);
        const low = zeroBytes(wordAt(source, end - 2 * word_size) ^ pattern);
        if ((high | low) != 0) {
            return if (high != 0) end - 1 - @clz(high) / 8 else end - word_size - 1 - @clz(low) / 8;
        }
    }
    if (end >= word_size) {
        const zeros = zeroBytes(wordAt(source, end - word_size) ^ pattern);
        if (zeros != 0) return end - 1 - @clz(zeros) / 8;
        end -= word_size;
    }
    while (end > 0) {
        end -= 1;
        if (source[end] == byte) return end;
    }
    return null;
}

const Direction = enum { forward, backward };

/// Byte `i` of `text` read in `direction`.
inline fn at(text: []const u8, i: usize, comptime direction: Direction) u8 {
    return switch (direction) {
        .forward => text[i],
        .backward => text[text.len - 1 - i],
    };
}

test "Two-Way search agrees with a direct search over every short binary word" {
    var source: [8]u8 = undefined;
    var needle: [5]u8 = undefined;
    for (1..needle.len + 1) |m| {
        for (0..@as(usize, 1) << @intCast(m)) |bits| {
            for (needle[0..m], 0..) |*b, i| b.* = @intCast((bits >> @intCast(i)) & 1);
            const plan = Plan.init(needle[0..m]);
            for (0..1 << source.len) |word| {
                for (&source, 0..) |*b, i| b.* = @intCast((word >> @intCast(i)) & 1);
                for (0..source.len + 1) |start| {
                    const expected = std.mem.findPos(u8, &source, start, needle[0..m]) orelse source.len;
                    try std.testing.expectEqual(expected, plan.find(&source, start, needle[0..m]));
                }
            }
        }
    }
}

test "backward Two-Way search agrees with a direct search over every short binary word" {
    var source: [8]u8 = undefined;
    var needle: [5]u8 = undefined;
    for (1..needle.len + 1) |m| {
        for (0..@as(usize, 1) << @intCast(m)) |bits| {
            for (needle[0..m], 0..) |*b, i| b.* = @intCast((bits >> @intCast(i)) & 1);
            const plan = Plan.initLast(needle[0..m]);
            for (0..1 << source.len) |word| {
                for (&source, 0..) |*b, i| b.* = @intCast((word >> @intCast(i)) & 1);
                for (0..source.len + 1) |len| {
                    try std.testing.expectEqual(
                        std.mem.findLast(u8, source[0..len], needle[0..m]),
                        plan.findLast(source[0..len], needle[0..m]),
                    );
                }
            }
        }
    }
}

test "word-at-a-time byte scans agree with a direct scan" {
    var source: [3 * word_size + 3]u8 = undefined;
    for (&source, 0..) |*b, i| b.* = @intCast(i % 7);
    for (0..source.len + 1) |len| {
        for (0..8) |byte_int| {
            const byte: u8 = @intCast(byte_int);
            for (0..len + 1) |start| {
                try std.testing.expectEqual(std.mem.findScalarPos(u8, source[0..len], start, byte), findByteByWords(source[0..len], start, byte));
            }
            try std.testing.expectEqual(std.mem.findScalarLast(u8, source[0..len], byte), findByteLastByWords(source[0..len], byte));
        }
    }
    // Bytes that differ from the sought one only in their high or low bit.
    var mixed: [2 * word_size]u8 = undefined;
    for (&mixed, 0..) |*b, i| b.* = if (i % 2 == 0) 0x81 else 0x00;
    for (0..mixed.len + 1) |len| {
        for ([_]u8{ 0x80, 0x01, 0x81, 0x00, 0xff }) |byte| {
            try std.testing.expectEqual(std.mem.findScalarPos(u8, mixed[0..len], 0, byte), findByteByWords(mixed[0..len], 0, byte));
            try std.testing.expectEqual(std.mem.findScalarLast(u8, mixed[0..len], byte), findByteLastByWords(mixed[0..len], byte));
        }
    }
}

test "findFirst and findLast agree with a direct search over every short binary word" {
    var source: [8]u8 = undefined;
    var needle: [5]u8 = undefined;
    for (1..needle.len + 1) |m| {
        for (0..@as(usize, 1) << @intCast(m)) |bits| {
            for (needle[0..m], 0..) |*b, i| b.* = @intCast((bits >> @intCast(i)) & 1);
            for (0..1 << source.len) |word| {
                for (&source, 0..) |*b, i| b.* = @intCast((word >> @intCast(i)) & 1);
                for (0..source.len + 1) |len| {
                    try std.testing.expectEqual(std.mem.find(u8, source[0..len], needle[0..m]), findFirst(source[0..len], needle[0..m]));
                    try std.testing.expectEqual(std.mem.findLast(u8, source[0..len], needle[0..m]), findLast(source[0..len], needle[0..m]));
                }
            }
        }
    }
}
