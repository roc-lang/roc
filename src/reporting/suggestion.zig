//! "Did you mean ...?" suggestions: which of the names valid where a name was
//! written is close enough to it to be what the writer meant.

const std = @import("std");
const Allocator = std.mem.Allocator;

/// The candidate `written` most likely misspells, among candidates offered
/// one at a time. Closeness is the optimal string alignment distance
/// (insertions, deletions, substitutions, and swaps of adjacent characters),
/// and a candidate is close enough when that distance is at most a third of
/// `written`'s length, or 1 for names shorter than 6 characters, and the edits
/// keep at least one character of the shorter of the two (so `b` never
/// suggests `a`). A candidate spelled exactly like `written` is never
/// suggested. Ties go to the earlier candidate.
pub fn Closest(comptime Value: type) type {
    return struct {
        const Self = @This();

        written: []const u8,
        /// Distance rows sized for the longest candidate that can be close
        /// enough, reused for every candidate.
        rows: []usize,
        best: ?Value = null,
        /// One more than the largest distance that can still win.
        best_distance: usize,

        pub fn init(allocator: Allocator, written: []const u8) Allocator.Error!Self {
            const max_distance = @max(1, written.len / 3);
            return .{
                .written = written,
                .rows = try allocator.alloc(usize, 3 * (written.len + max_distance + 1)),
                .best_distance = max_distance + 1,
            };
        }

        pub fn deinit(self: *Self, allocator: Allocator) void {
            allocator.free(self.rows);
        }

        /// Offer `candidate`, which `value` stands for.
        pub fn consider(self: *Self, candidate: []const u8, value: Value) void {
            // Nothing beats a single edit, since an exact match never wins.
            if (self.best_distance == 1) return;
            // The distance is at least the difference in length, so most
            // candidates are ruled out without computing it.
            const longer = @max(self.written.len, candidate.len);
            const shorter = @min(self.written.len, candidate.len);
            if (longer - shorter >= self.best_distance) return;
            const distance = boundedDistance(self.rows, self.written, candidate, self.best_distance);
            if (distance > 0 and distance < self.best_distance and distance < shorter) {
                self.best = value;
                self.best_distance = distance;
            }
        }
    };
}

/// The index of the candidate `written` most likely misspells, or null when
/// no candidate is close enough, by the rule `Closest` describes.
pub fn closestCandidate(allocator: Allocator, written: []const u8, candidates: []const []const u8) Allocator.Error!?usize {
    var closest = try Closest(usize).init(allocator, written);
    defer closest.deinit(allocator);
    for (candidates, 0..) |candidate, index| closest.consider(candidate, index);
    return closest.best;
}

/// The optimal string alignment distance between `a` and `b`.
pub fn editDistance(allocator: Allocator, a: []const u8, b: []const u8) Allocator.Error!usize {
    const rows = try allocator.alloc(usize, 3 * (b.len + 1));
    defer allocator.free(rows);
    return boundedDistance(rows, a, b, @max(a.len, b.len) + 1);
}

/// The optimal string alignment distance between `a` and `b` when it is less
/// than `limit`, and otherwise `limit`. `rows` holds at least
/// `3 * (b.len + 1)` entries.
///
/// A distance below `limit` only passes through cells within `limit - 1` of
/// the diagonal, so only those are computed; cells beside that band read as
/// `limit`. Computation stops once two consecutive rows reach `limit`, since
/// every later cell derives from them.
fn boundedDistance(rows: []usize, a: []const u8, b: []const u8, limit: usize) usize {
    const width = b.len + 1;
    std.debug.assert(limit > 0 and rows.len >= 3 * width);
    if (@max(a.len, b.len) - @min(a.len, b.len) >= limit) return limit;
    const band = limit - 1;

    var two_back = rows[0..width];
    var previous = rows[width .. 2 * width];
    var current = rows[2 * width .. 3 * width];

    for (previous, 0..) |*cell, j| cell.* = @min(j, limit);
    var previous_min: usize = 0;
    for (a, 1..) |a_char, i| {
        const lo = if (i > band) i - band else 1;
        const hi = @min(b.len, i + band);
        current[lo - 1] = @min(i, limit);
        var row_min = current[lo - 1];
        var j = lo;
        while (j <= hi) : (j += 1) {
            const b_char = b[j - 1];
            const cost: usize = @intFromBool(a_char != b_char);
            var distance = @min(@min(previous[j] + 1, current[j - 1] + 1), previous[j - 1] + cost);
            if (i > 1 and j > 1 and a_char == b[j - 2] and a[i - 2] == b_char) {
                distance = @min(distance, two_back[j - 2] + 1);
            }
            current[j] = @min(distance, limit);
            row_min = @min(row_min, current[j]);
        }
        if (hi < b.len) current[hi + 1] = limit;
        if (row_min >= limit and previous_min >= limit) return limit;
        previous_min = row_min;

        const recycled = two_back;
        two_back = previous;
        previous = current;
        current = recycled;
    }
    return previous[b.len];
}

test "editDistance counts edits and adjacent swaps" {
    const gpa = std.testing.allocator;
    try std.testing.expectEqual(@as(usize, 0), try editDistance(gpa, "speed", "speed"));
    try std.testing.expectEqual(@as(usize, 1), try editDistance(gpa, "sped", "speed"));
    try std.testing.expectEqual(@as(usize, 1), try editDistance(gpa, "seped", "speed"));
    // spellchecker:ignore-next-line
    try std.testing.expectEqual(@as(usize, 1), try editDistance(gpa, "spead", "speed"));
    try std.testing.expectEqual(@as(usize, 3), try editDistance(gpa, "", "dev"));
    try std.testing.expectEqual(@as(usize, 3), try editDistance(gpa, "dev", ""));
}

test "closestCandidate suggests only likely misspellings" {
    const gpa = std.testing.allocator;
    const levels = [_][]const u8{ "dev", "interpreter", "speed", "size" };
    try std.testing.expectEqual(@as(?usize, 2), try closestCandidate(gpa, "sped", &levels));
    // spellchecker:ignore-next-line
    try std.testing.expectEqual(@as(?usize, 1), try closestCandidate(gpa, "interpeter", &levels));
    try std.testing.expectEqual(@as(?usize, null), try closestCandidate(gpa, "less_nice", &levels));
    try std.testing.expectEqual(@as(?usize, null), try closestCandidate(gpa, "x", &levels));
    const short = [_][]const u8{ "a", "up", "t" };
    try std.testing.expectEqual(@as(?usize, 1), try closestCandidate(gpa, "upp", &short));
    try std.testing.expectEqual(@as(?usize, null), try closestCandidate(gpa, "b", &short));
    try std.testing.expectEqual(@as(?usize, null), try closestCandidate(gpa, "nt", &short));
    const with_exact = [_][]const u8{ "upp", "up" };
    try std.testing.expectEqual(@as(?usize, 1), try closestCandidate(gpa, "upp", &with_exact));
}

test "boundedDistance agrees with the full distance below its limit" {
    const gpa = std.testing.allocator;
    var prng = std.Random.DefaultPrng.init(0x13600);
    const random = prng.random();
    var a_buf: [8]u8 = undefined;
    var b_buf: [8]u8 = undefined;
    var rows: [3 * (b_buf.len + 1)]usize = undefined;
    for (0..2000) |_| {
        const a = a_buf[0..random.uintAtMost(usize, a_buf.len)];
        const b = b_buf[0..random.uintAtMost(usize, b_buf.len)];
        for (a) |*c| c.* = 'a' + random.uintLessThan(u8, 3);
        for (b) |*c| c.* = 'a' + random.uintLessThan(u8, 3);
        const full = try referenceDistance(gpa, a, b);
        for (1..a_buf.len + 2) |limit| {
            try std.testing.expectEqual(@min(full, limit), boundedDistance(&rows, a, b, limit));
        }
    }
}

/// The optimal string alignment distance by its textbook definition, over a
/// full matrix.
fn referenceDistance(gpa: Allocator, a: []const u8, b: []const u8) Allocator.Error!usize {
    const width = b.len + 1;
    const d = try gpa.alloc(usize, (a.len + 1) * width);
    defer gpa.free(d);
    for (0..a.len + 1) |i| {
        for (0..width) |j| {
            if (i == 0 or j == 0) {
                d[i * width + j] = i + j;
                continue;
            }
            const cost: usize = @intFromBool(a[i - 1] != b[j - 1]);
            var best = @min(@min(d[(i - 1) * width + j] + 1, d[i * width + j - 1] + 1), d[(i - 1) * width + j - 1] + cost);
            if (i > 1 and j > 1 and a[i - 1] == b[j - 2] and a[i - 2] == b[j - 1]) {
                best = @min(best, d[(i - 2) * width + j - 2] + 1);
            }
            d[i * width + j] = best;
        }
    }
    return d[a.len * width + b.len];
}
