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
        if (needle.len > source.len - start) return source.len;
        // Ordinary text often contains no false starts. One vectorized
        // scan and comparison handles it without entering the Two-Way
        // loop. Do this only once: repeating the full comparison for each
        // candidate would make periodic input quadratic.
        const last = source.len - needle.len;
        const first = std.mem.findScalarPos(u8, source[0 .. last + 1], start, needle[0]) orelse return source.len;
        countComparisons(needle.len);
        if (std.mem.eql(u8, source[first..][0..needle.len], needle)) return first;
        const shift = if (plan.period != 0) plan.period else @max(plan.cut, needle.len - plan.cut + 1);
        const overlap = if (plan.period != 0) needle.len - shift else 0;
        var pos = first + 1;
        var known: usize = 0;
        while (pos <= source.len - needle.len) {
            // Bulk-skip positions whose final byte cannot match. The
            // searched suffix advances monotonically, including when the
            // needle is periodic; a skip discards the overlap proof.
            const end = pos + (needle.len - 1);
            if (source[end] != needle[needle.len - 1]) {
                const next = std.mem.findScalarPos(u8, source, end + 1, needle[needle.len - 1]) orelse return source.len;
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
        if (needle.len > source.len) return null;
        const n = source.len;
        const m = needle.len;
        // A match ending at backward position `pos` starts at `n - pos - m`.
        const last = n - m;
        const first_byte = std.mem.findScalarLast(u8, source[m - 1 ..], needle[m - 1]) orelse return null;
        const first = n - 1 - (m - 1 + first_byte);
        countComparisons(m);
        if (std.mem.eql(u8, source[n - first - m ..][0..m], needle)) return n - first - m;
        const shift = if (plan.period != 0) plan.period else @max(plan.cut, m - plan.cut + 1);
        const overlap = if (plan.period != 0) m - shift else 0;
        var pos = first + 1;
        var known: usize = 0;
        while (pos <= last) {
            const end = pos + (m - 1);
            if (at(source, end, .backward) != needle[0]) {
                const byte = std.mem.findScalarLast(u8, source[0 .. n - 1 - end], needle[0]) orelse return null;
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

/// The start of the first occurrence of a nonempty `needle` in `source`.
pub fn findFirst(source: []const u8, needle: []const u8) ?usize {
    std.debug.assert(needle.len != 0);
    if (needle.len == 1) return std.mem.findScalar(u8, source, needle[0]);
    const index = Plan.init(needle).find(source, 0, needle);
    return if (index == source.len) null else index;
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
