//! Checks that a count grows with input size no faster than linearly.
//!
//! A count here is deterministic, such as allocator calls, allocated bytes or
//! type store entries, never a timing, so a check gives the same answer on
//! every run. Allocation counts can differ between build modes, but not the
//! way they grow.
//!
//! A count can include a fixed part, such as setting up a checker, that does
//! not depend on the size. The check therefore compares the count each extra
//! unit of size adds between consecutive sizes, in which that fixed part
//! cancels.

const std = @import("std");

/// How a count can move within one step between sizes, which sets the most
/// each extra unit of size may add at a step, relative to the step before it.
/// Sizes four times apart give linear costs a ratio near 1, n log n costs
/// about 1.3 and quadratic costs 4.
///
/// A large linear term can hide a small quadratic one. For a count
/// a·n + b·n² at sizes s, 4s and 16s the ratio is (a + 20bs) / (a + 5bs), so
/// a bound of 3/2 fails when a < 25·b·s and a bound of 2 only when
/// a < 10·b·s. A larger smallest size catches smaller quadratic terms.
pub const Steps = enum {
    /// Each extra unit of size adds about the same amount, as with allocator
    /// calls or type store entries. Bound: 3/2.
    even,
    /// The count can jump at a step, as with bytes of containers that double
    /// their capacity. Bound: 2.
    uneven,

    fn maxMarginalRatio(self: Steps) struct { num: u128, den: u128 } {
        return switch (self) {
            .even => .{ .num = 3, .den = 2 },
            .uneven => .{ .num = 2, .den = 1 },
        };
    }
};

/// The smallest ratio between consecutive sizes. Closer sizes would let a
/// quadratic cost pass as linear: sizes twice apart give it a marginal ratio
/// of 2.
const min_size_ratio = 4;

/// Fails when `counts`, measured at `sizes`, grow faster than linearly for
/// a count whose steps are `steps`, printing every measurement under the
/// label `label_fmt` formats.
/// `sizes` is strictly increasing, each at least `min_size_ratio` times the
/// one before, with at least three of them.
pub fn expectLinearGrowth(
    steps: Steps,
    sizes: []const usize,
    counts: []const usize,
    comptime label_fmt: []const u8,
    label_args: anytype,
) error{TestUnexpectedGrowth}!void {
    if (growsLinearly(steps, sizes, counts)) return;
    std.debug.print(label_fmt ++ " grows faster than linearly:\n", label_args);
    for (sizes, counts) |size, count| std.debug.print("    size {d}: {d}\n", .{ size, count });
    return error.TestUnexpectedGrowth;
}

fn growsLinearly(steps: Steps, sizes: []const usize, counts: []const usize) bool {
    std.debug.assert(sizes.len >= 3);
    std.debug.assert(sizes.len == counts.len);
    for (sizes[0 .. sizes.len - 1], sizes[1..]) |smaller, larger| {
        std.debug.assert(smaller > 0);
        std.debug.assert(larger >= min_size_ratio * smaller);
    }

    const ratio = steps.maxMarginalRatio();
    for (1..sizes.len - 1) |i| {
        // Cross-multiplied so integer division cannot round either side:
        // (c[i+1] - c[i]) / (s[i+1] - s[i]) <= ratio * (c[i] - c[i-1]) / (s[i] - s[i-1]).
        const earlier: u128 = increase(counts[i - 1], counts[i]) * (sizes[i + 1] - sizes[i]);
        const later: u128 = increase(counts[i], counts[i + 1]) * (sizes[i] - sizes[i - 1]);
        if (later * ratio.den > ratio.num * earlier) return false;
    }
    return true;
}

/// How much a count grew between two sizes; a count that shrank grew by 0.
fn increase(smaller_size_count: usize, larger_size_count: usize) u128 {
    return larger_size_count -| smaller_size_count;
}

test "growsLinearly accepts linear and n log n counts" {
    const sizes = [_]usize{ 16, 64, 256 };
    for (std.enums.values(Steps)) |steps| {
        try std.testing.expect(growsLinearly(steps, &sizes, &.{ 1000 + 3 * 16, 1000 + 3 * 64, 1000 + 3 * 256 }));
        try std.testing.expect(growsLinearly(steps, &sizes, &.{ 16 * 4, 64 * 6, 256 * 8 }));
    }
}

test "growsLinearly rejects a quadratic count" {
    for (std.enums.values(Steps)) |steps| try std.testing.expect(!growsLinearly(steps, &.{ 16, 64, 256 }, &.{ 1000 + 16 * 16, 1000 + 64 * 64, 1000 + 256 * 256 }));
}

test "growsLinearly rejects a quadratic term hidden under a larger linear one" {
    // 40n + n^2 / 2: the linear term is most of the count at the smallest
    // size, but still under 10·b·s = 80, so even the uneven bound sees the
    // quadratic one.
    for (std.enums.values(Steps)) |steps| try std.testing.expect(!growsLinearly(steps, &.{ 16, 64, 256 }, &.{ 40 * 16 + 16 * 16 / 2, 40 * 64 + 64 * 64 / 2, 40 * 256 + 256 * 256 / 2 }));
}

test "growsLinearly rejects a count that starts growing only at the largest size" {
    for (std.enums.values(Steps)) |steps| try std.testing.expect(!growsLinearly(steps, &.{ 16, 64, 256 }, &.{ 1000, 1000, 1001 }));
}

test "growsLinearly rejects under the even bound a quadratic term the uneven bound misses" {
    // 120n + n^2 / 2: the linear term is between 10·b·s = 80 and
    // 25·b·s = 200, so the marginal ratio is 1.75.
    const sizes = [_]usize{ 16, 64, 256 };
    const counts = [_]usize{ 120 * 16 + 16 * 16 / 2, 120 * 64 + 64 * 64 / 2, 120 * 256 + 256 * 256 / 2 };
    try std.testing.expect(!growsLinearly(.even, &sizes, &counts));
    try std.testing.expect(growsLinearly(.uneven, &sizes, &counts));
}
