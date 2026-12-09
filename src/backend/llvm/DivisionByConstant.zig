//! Unsigned 128-bit division by a constant as a multiply-high and shifts.
//!
//! No target Roc compiles to has a 128-bit divide instruction, and LLVM turns
//! a 128-bit `udiv` by most constants into a call to the generic division
//! routine. For a divisor `d` known at compile time, `x / d` equals
//! `mulhi(x >> pre_shift, magic) >> post_shift` (with the `add` correction
//! below when the magic number needs 129 bits), the 128-bit form of the
//! Granlund–Montgomery reciprocal that LLVM uses for 64-bit divisors.
const std = @import("std");

/// How to compute `x / d` for one constant `d >= 2`.
pub const Plan = union(enum) {
    /// `d` is `1 << shift`: `q = x >> shift`.
    shift: u7,
    /// `d > 2^127`, so the quotient is 0 or 1: `q = x >= d`.
    compare,
    multiply: Magic,
};

/// The plan for dividing by `d`, which must be at least 2.
pub fn planFor(d: u128) Plan {
    std.debug.assert(d >= 2);
    if (std.math.isPowerOfTwo(d)) return .{ .shift = @intCast(@ctz(d)) };
    if (d > 1 << 127) return .compare;
    return .{ .multiply = magicWithLeadingZeros(d, 0, true) };
}

/// How to divide by one constant `2 < d < 2^127` that is not a power of two.
///
/// Without `add`: `q = mulhi(x >> pre_shift, magic) >> post_shift`.
/// With `add` (and `pre_shift == 0`): `t = mulhi(x, magic)`, then
/// `q = (((x - t) >> 1) + t) >> post_shift`.
pub const Magic = struct {
    magic: u128,
    add: bool,
    pre_shift: u7,
    post_shift: u7,
};

/// Hacker's Delight `magicu2`, with the numerator's known leading zero bits
/// (`leading_zeros`) shrinking the range the reciprocal must be exact over.
/// An even divisor whose reciprocal would need the `add` correction is
/// divided by its odd part instead, after shifting the numerator right by the
/// divisor's trailing zero count: the numerator then has that many leading
/// zeros, which always removes the need for the correction.
fn magicWithLeadingZeros(d: u128, leading_zeros: u7, allow_even_divisor_shift: bool) Magic {
    const signed_min: u128 = 1 << 127;
    const signed_max: u128 = signed_min - 1;
    const all_ones = @as(u128, std.math.maxInt(u128)) >> leading_zeros;

    // The largest numerator in range whose remainder modulo `d` is `d - 1`.
    const nc = all_ones -% ((all_ones +% 1 -% d) % d);
    std.debug.assert(nc % d == d - 1);

    var add = false;
    var p: u32 = 127;
    var q1 = signed_min / nc;
    var r1 = signed_min % nc;
    var q2 = signed_max / d;
    var r2 = signed_max % d;
    while (true) {
        p += 1;
        if (r1 >= nc -% r1) {
            q1 = (q1 << 1) +% 1;
            r1 = (r1 << 1) -% nc;
        } else {
            q1 <<= 1;
            r1 <<= 1;
        }
        if (r2 +% 1 >= d -% r2) {
            if (q2 >= signed_max) add = true;
            q2 = (q2 << 1) +% 1;
            r2 = (r2 << 1) +% 1 -% d;
        } else {
            if (q2 >= signed_min) add = true;
            q2 <<= 1;
            r2 = (r2 << 1) +% 1;
        }
        const delta = d -% 1 -% r2;
        if (!(p < 256 and (q1 < delta or (q1 == delta and r1 == 0)))) break;
    }

    if (add and d & 1 == 0 and allow_even_divisor_shift) {
        const pre_shift: u7 = @intCast(@ctz(d));
        var shifted = magicWithLeadingZeros(d >> pre_shift, leading_zeros + pre_shift, false);
        std.debug.assert(!shifted.add and shifted.pre_shift == 0);
        shifted.pre_shift = pre_shift;
        return shifted;
    }

    var post_shift: u7 = @intCast(p - 128);
    if (add) {
        std.debug.assert(post_shift > 0);
        post_shift -= 1;
    }
    return .{ .magic = q2 +% 1, .add = add, .pre_shift = 0, .post_shift = post_shift };
}

fn mulHigh(a: u128, b: u128) u128 {
    return @intCast((@as(u256, a) * b) >> 128);
}

/// `x / d` computed the way the emitted code computes it.
fn divideWith(plan: Plan, d: u128, x: u128) u128 {
    const m = switch (plan) {
        .shift => |shift| return x >> shift,
        .compare => return @intFromBool(x >= d),
        .multiply => |m| m,
    };
    if (m.add) {
        const t = mulHigh(x, m.magic);
        return (((x - t) >> 1) + t) >> m.post_shift;
    }
    return mulHigh(x >> m.pre_shift, m.magic) >> m.post_shift;
}

fn expectExact(d: u128, numerators: []const u128) error{TestExpectedEqual}!void {
    const plan = planFor(d);
    for (numerators) |x| try std.testing.expectEqual(x / d, divideWith(plan, d, x));
    const max = std.math.maxInt(u128);
    for ([_]u128{ 0, 1, d - 1, d, d +% 1, max, max - 1, max - (max % d), max - (max % d) - 1, (max / d) * d - 1 }) |x| {
        try std.testing.expectEqual(x / d, divideWith(plan, d, x));
    }
}

test "division by constant: powers of ten, small and large divisors" {
    var prng = std.Random.DefaultPrng.init(0x13120);
    const random = prng.random();
    var numerators: [256]u128 = undefined;
    for (&numerators, 0..) |*x, i| {
        const bits: u7 = @intCast(i % 128);
        x.* = random.int(u128) >> bits;
    }

    var ten: u128 = 10;
    while (true) {
        try expectExact(ten, &numerators);
        ten = std.math.mul(u128, ten, 10) catch break;
    }

    var d: u128 = 2;
    while (d < 2000) : (d += 1) try expectExact(d, &numerators);

    for (0..2000) |_| {
        const shift: u7 = random.intRangeAtMost(u7, 0, 126);
        const candidate = (random.int(u128) >> shift) | 3;
        try expectExact(candidate, &numerators);
        try expectExact(candidate << @intCast(@min(@clz(candidate), random.intRangeAtMost(u7, 1, 20))), &numerators);
    }

    try expectExact(std.math.maxInt(u128), &numerators);
    try expectExact(std.math.maxInt(u128) - 1, &numerators);
    try expectExact((1 << 127) + 1, &numerators);
    try expectExact((1 << 127) - 1, &numerators);
    try expectExact(1 << 127, &numerators);
    try expectExact(1 << 100, &numerators);
    try expectExact((1 << 64) + 1, &numerators);
    try expectExact(std.math.maxInt(u64), &numerators);
}
