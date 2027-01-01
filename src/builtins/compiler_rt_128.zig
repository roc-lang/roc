//! 128-bit integer arithmetic helpers.
//!
//! Provides public Zig functions for 128-bit operations that would otherwise
//! trigger implicit compiler-rt calls. All operations decompose to native
//! 64-bit arithmetic only.
//
// Adapted from Zig's lib/compiler_rt/ sources, which are MIT licensed:
// Copyright (c) Zig contributors
//
// Permission is hereby granted, free of charge, to any person obtaining a copy
// of this software and associated documentation files (the "Software"), to deal
// in the Software without restriction, including without limitation the rights
// to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
// copies of the Software, and to permit persons to whom the Software is
// furnished to do so, subject to the following conditions:
//
// The above copyright notice and this permission notice shall be included in
// all copies or substantial portions of the Software.
//
// THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
// IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
// FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
// AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
// LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
// OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN
// THE SOFTWARE.

const std = @import("std");
const builtin = @import("builtin");
const ryu = @import("vendor_ryu");
const math = std.math;
const Log2Int = math.Log2Int;
const native_endian = builtin.cpu.arch.endian();

// HalveInt: split a 128-bit int into two 64-bit halves

fn HalveInt(comptime T: type, comptime signed_half: bool) type {
    return extern union {
        pub const bits = @divExact(@typeInfo(T).int.bits, 2);
        pub const HalfTU = @Int(.unsigned, bits);
        pub const HalfTS = @Int(.signed, bits);
        pub const HalfT = if (signed_half) HalfTS else HalfTU;

        all: T,
        s: if (native_endian == .little)
            extern struct { low: HalfT, high: HalfT }
        else
            extern struct { high: HalfT, low: HalfT },
    };
}

// Division helpers

const lo = switch (native_endian) {
    .big => 1,
    .little => 0,
};
const hi = 1 - lo;
const is_wasm = builtin.cpu.arch == .wasm32;

// Shift / widening-multiply helpers
// On 64-bit targets the native <<, >>, and widening * compile to a few
// inline instructions.  On wasm32 they would call __ashlti3 etc., so we
// decompose into u64 (or u32) operations instead.

/// Construct a u128 from two u64 halves without shifts.
pub inline fn from_u64_pair(low_val: u64, high_val: u64) u128 {
    var result: [2]u64 = undefined;
    result[lo] = low_val;
    result[hi] = high_val;
    return @bitCast(result);
}

/// Extract the high 64 bits of a u128 without shifts.
pub inline fn hi64(val: u128) u64 {
    const parts: [2]u64 = @bitCast(val);
    return parts[hi];
}

/// u128 left shift, decomposed to u64 ops on wasm32.
pub inline fn shl(a: u128, shift: u7) u128 {
    if (comptime !is_wasm) return a << shift;
    if (shift == 0) return a;
    const h: [2]u64 = @bitCast(a);
    if (shift >= 64) {
        const s: u6 = @intCast(shift - 64);
        return @bitCast([2]u64{ 0, h[lo] << s });
    }
    const s: u6 = @intCast(shift);
    const inv: u6 = @intCast(@as(u7, 64) - shift);
    return @bitCast([2]u64{ h[lo] << s, (h[hi] << s) | (h[lo] >> inv) });
}

/// u128 logical right shift, decomposed to u64 ops on wasm32.
pub inline fn shr(a: u128, shift: u7) u128 {
    if (comptime !is_wasm) return a >> shift;
    if (shift == 0) return a;
    const h: [2]u64 = @bitCast(a);
    if (shift >= 64) {
        const s: u6 = @intCast(shift - 64);
        return @bitCast([2]u64{ h[hi] >> s, 0 });
    }
    const s: u6 = @intCast(shift);
    const inv: u6 = @intCast(@as(u7, 64) - shift);
    return @bitCast([2]u64{ (h[lo] >> s) | (h[hi] << inv), h[hi] >> s });
}

/// i128 arithmetic right shift, decomposed to u64 ops on wasm32.
pub inline fn shr_i128(a: i128, shift: u7) i128 {
    if (comptime !is_wasm) return a >> shift;
    if (shift == 0) return a;
    const h: [2]u64 = @bitCast(@as(u128, @bitCast(a)));
    const hi_s: i64 = @bitCast(h[hi]);
    if (shift >= 64) {
        const s: u6 = @intCast(shift - 64);
        return @bitCast([2]u64{ @bitCast(hi_s >> s), @bitCast(hi_s >> 63) });
    }
    const s: u6 = @intCast(shift);
    const inv: u6 = @intCast(@as(u7, 64) - shift);
    return @bitCast([2]u64{ (h[lo] >> s) | (@as(u64, @bitCast(hi_s)) << inv), @bitCast(hi_s >> s) });
}

/// u64 × u64 → u128 widening multiply, decomposed to u32 ops on wasm32.
pub inline fn mul_u64_wide(a: u64, b: u64) u128 {
    if (comptime !is_wasm) return @as(u128, a) * @as(u128, b);
    // Decompose each u64 into two u32 halves, then four u32×u32→u64 products.
    const a_lo: u64 = a & 0xFFFFFFFF;
    const a_hi: u64 = a >> 32;
    const b_lo: u64 = b & 0xFFFFFFFF;
    const b_hi: u64 = b >> 32;

    const p0 = a_lo * b_lo;
    const p1 = a_hi * b_lo;
    const p2 = a_lo * b_hi;
    const p3 = a_hi * b_hi;

    const mid_result = @addWithOverflow(p1, p2);
    const mid: u64 = mid_result[0];
    const mid_carry: u64 = @as(u64, mid_result[1]) << 32;

    const result_lo = p0 +% (mid << 32);
    const lo_carry: u64 = if (result_lo < p0) 1 else 0;
    const result_hi = p3 +% (mid >> 32) +% mid_carry +% lo_carry;

    return @bitCast([2]u64{ result_lo, result_hi });
}

fn divwide_generic(comptime T: type, _u1: T, _u0: T, v_: T, r: *T) T {
    const HalfT = HalveInt(T, false).HalfT;
    var v = v_;

    const b = @as(T, 1) << (@bitSizeOf(T) / 2);
    var un64: T = undefined;
    var un10: T = undefined;

    const s: Log2Int(T) = @intCast(@clz(v));
    if (s > 0) {
        v <<= s;
        un64 = (_u1 << s) | (_u0 >> @intCast((@bitSizeOf(T) - @as(T, @intCast(s)))));
        un10 = _u0 << s;
    } else {
        un64 = _u1;
        un10 = _u0;
    }

    const vn1 = v >> (@bitSizeOf(T) / 2);
    const vn0 = v & std.math.maxInt(HalfT);

    const un1 = un10 >> (@bitSizeOf(T) / 2);
    const un0 = un10 & std.math.maxInt(HalfT);

    var q1 = un64 / vn1;
    var rhat = un64 -% q1 *% vn1;

    while (q1 >= b or q1 * vn0 > b * rhat + un1) {
        q1 -= 1;
        rhat += vn1;
        if (rhat >= b) break;
    }

    const un21 = un64 *% b +% un1 -% q1 *% v;

    var q0 = un21 / vn1;
    rhat = un21 -% q0 *% vn1;

    while (q0 >= b or q0 * vn0 > b * rhat + un0) {
        q0 -= 1;
        rhat += vn1;
        if (rhat >= b) break;
    }

    r.* = (un21 *% b +% un0 -% q0 *% v) >> s;
    return q1 *% b +% q0;
}

fn divwide(comptime T: type, _u1: T, _u0: T, v: T, r: *T) T {
    if (@inComptime()) {
        return divwide_generic(T, _u1, _u0, v, r);
    } else if (T == u64 and builtin.target.cpu.arch == .x86_64 and builtin.target.os.tag != .windows) {
        var rem: T = undefined;
        const quo = asm (
            \\divq %[v]
            : [_] "={rax}" (-> T),
              [_] "={rdx}" (rem),
            : [v] "r" (v),
              [_] "{rax}" (_u0),
              [_] "{rdx}" (_u1),
        );
        r.* = rem;
        return quo;
    } else {
        return divwide_generic(T, _u1, _u0, v, r);
    }
}

fn DivMod(comptime T: type) type {
    return struct {
        quot: T,
        rem: T,
    };
}

fn udivmod(comptime T: type, a_: T, b_: T) DivMod(T) {
    const HalfT = HalveInt(T, false).HalfT;
    const SignedT = @Int(.signed, @bitSizeOf(T));

    if (b_ > a_) {
        return .{ .quot = 0, .rem = a_ };
    }

    const a: [2]HalfT = @bitCast(a_);
    const b: [2]HalfT = @bitCast(b_);
    var q: [2]HalfT = undefined;
    var r: [2]HalfT = undefined;

    if (b[hi] == 0) {
        r[hi] = 0;
        if (a[hi] < b[lo]) {
            q[hi] = 0;
            q[lo] = divwide(HalfT, a[hi], a[lo], b[lo], &r[lo]);
        } else {
            q[hi] = a[hi] / b[lo];
            q[lo] = divwide(HalfT, a[hi] % b[lo], a[lo], b[lo], &r[lo]);
        }
        return .{ .quot = @bitCast(q), .rem = @bitCast(r) };
    }

    const shift: Log2Int(T) = @clz(b[hi]) - @clz(a[hi]);
    var af: T = @bitCast(a);
    var bf = shl(@as(T, @bitCast(b)), @intCast(shift));
    q = @bitCast(@as(T, 0));

    for (0..shift + 1) |_| {
        q[lo] <<= 1;
        const s = shr_i128(@as(SignedT, @bitCast(bf -% af -% 1)), @bitSizeOf(T) - 1);
        q[lo] |= @intCast(s & 1);
        af -= bf & @as(T, @bitCast(s));
        bf = shr(bf, 1);
    }
    return .{ .quot = @bitCast(q), .rem = @bitCast(af) };
}

/// Exact quotient of the 256-bit value `high:low` by `divisor`, or null when
/// the quotient needs more than 128 bits. This is long division in 64-bit
/// digits (Hacker's Delight `divlu` with 128-bit words), so it costs a fixed
/// handful of 64-bit divisions regardless of the operands.
pub fn udiv_u256_by_u128(high: u128, low: u128, divisor: u128) ?u128 {
    std.debug.assert(divisor != 0);
    if (high >= divisor) return null;
    if (high == 0) return udivmod(u128, low, divisor).quot;

    const d: [2]u64 = @bitCast(divisor);
    if (d[hi] == 0) {
        // `high < divisor < 2^64`, so each step divides a two-digit value
        // whose quotient fits in one digit.
        const l: [2]u64 = @bitCast(low);
        var rem: u64 = @truncate(high);
        const q1 = divwide(u64, rem, l[hi], d[lo], &rem);
        const q0 = divwide(u64, rem, l[lo], d[lo], &rem);
        return from_u64_pair(q0, q1);
    }

    // Normalize so the divisor's top bit is set; `high < divisor` keeps the
    // shifted top word below the shifted divisor.
    const shift: u7 = @intCast(@clz(d[hi]));
    const v = shl(divisor, shift);
    const top = if (shift == 0) high else shl(high, shift) | shr(low, @intCast(@as(u8, 128) - shift));
    const rest: [2]u64 = @bitCast(shl(low, shift));
    const v_digits: [2]u64 = @bitCast(v);

    const q1 = divlu_digit(top, rest[hi], v_digits[hi], v_digits[lo]);
    const partial = from_u64_pair(rest[hi], @truncate(top)) -% mul_u64_by_u128_wrapping(q1, v);
    const q0 = divlu_digit(partial, rest[lo], v_digits[hi], v_digits[lo]);
    return from_u64_pair(q0, q1);
}

/// One quotient digit of `divlu`: floor((top * 2^64 + next) / (vn1 * 2^64 + vn0))
/// for a normalized divisor and `top` below it.
fn divlu_digit(top: u128, next: u64, vn1: u64, vn0: u64) u64 {
    const digit_base: u128 = @as(u128, 1) << 64;
    const estimate = udivmod(u128, top, vn1);
    var qhat = estimate.quot;
    var rhat = estimate.rem;
    while (qhat >= digit_base or mul_u64_wide(@intCast(qhat), vn0) > from_u64_pair(next, @intCast(rhat))) {
        qhat -= 1;
        rhat += vn1;
        if (rhat >= digit_base) break;
    }
    return @intCast(qhat);
}

/// `a * b` modulo 2^128.
fn mul_u64_by_u128_wrapping(a: u64, b: u128) u128 {
    const b_digits: [2]u64 = @bitCast(b);
    const high_product: u64 = @truncate(mul_u64_wide(a, b_digits[hi]));
    return mul_u64_wide(a, b_digits[lo]) +% from_u64_pair(0, high_product);
}

// Multiplication helpers

fn DoubleInt(comptime T: type) type {
    if (T == u32 or T == i32) return i64;
    if (T == u64 or T == i64) return i128;
    @compileError("DoubleInt supports only 32-bit and 64-bit integer types");
}

fn muldXi(comptime T: type, a: T, b: T) DoubleInt(T) {
    const DT = DoubleInt(T);
    const word_t = HalveInt(DT, false);
    const bits_in_word_2 = @sizeOf(T) * 8 / 2;
    const lower_mask = (~@as(T, 0)) >> bits_in_word_2;

    var r: word_t = undefined;
    r.s.low = (a & lower_mask) *% (b & lower_mask);
    var t: T = r.s.low >> bits_in_word_2;
    r.s.low &= lower_mask;
    t += (a >> bits_in_word_2) *% (b & lower_mask);
    r.s.low +%= (t & lower_mask) << bits_in_word_2;
    r.s.high = t >> bits_in_word_2;
    t = r.s.low >> bits_in_word_2;
    r.s.low &= lower_mask;
    t +%= (b >> bits_in_word_2) *% (a & lower_mask);
    r.s.low +%= (t & lower_mask) << bits_in_word_2;
    r.s.high +%= t >> bits_in_word_2;
    r.s.high +%= (a >> bits_in_word_2) *% (b >> bits_in_word_2);
    return r.all;
}

fn mulX(comptime T: type, a: T, b: T) T {
    const word_t = HalveInt(T, false);
    const x = word_t{ .all = a };
    const y = word_t{ .all = b };
    var r = word_t{ .all = muldXi(word_t.HalfT, x.s.low, y.s.low) };
    r.s.high +%= x.s.high *% y.s.low +% x.s.low *% y.s.high;
    return r.all;
}

// Public API: 128-bit multiplication

/// Signed 128-bit multiplication, decomposed to 64-bit ops.
pub fn mul_i128(a: i128, b: i128) i128 {
    return mulX(i128, a, b);
}

// Public API: 128-bit division

/// Signed 128-bit truncating division.
pub fn divTrunc_i128(a: i128, b: i128) i128 {
    const s_a = shr_i128(a, 127);
    const s_b = shr_i128(b, 127);
    const an = (a ^ s_a) -% s_a;
    const bn = (b ^ s_b) -% s_b;
    const q = udivmod(u128, @bitCast(an), @bitCast(bn)).quot;
    const s = s_a ^ s_b;
    return (@as(i128, @bitCast(q)) ^ s) -% s;
}

/// Unsigned 128-bit truncating division.
pub fn divTrunc_u128(a: u128, b: u128) u128 {
    return udivmod(u128, a, b).quot;
}

/// Signed 128-bit multiply with overflow detection. Returns the wrapped
/// product and sets `overflow.*` to 1 when the true product is not
/// representable in i128. This is the implementation behind the compiler-rt
/// `__muloti4` symbol that Zig codegen emits for `@mulWithOverflow` on i128.
pub fn mulWithOverflow_i128(a: i128, b: i128, overflow: *c_int) i128 {
    const result = mul_i128(a, b);
    // The divide-back check `result / b != a` catches every overflow except
    // minInt * -1, where the truncating division wraps back to minInt and so
    // compares equal to `a`. Guard that one case explicitly.
    const min = std.math.minInt(i128);
    overflow.* = if (b != 0 and (divTrunc_i128(result, b) != a or (a == min and b == -1))) 1 else 0;
    return result;
}

// Public API: 128-bit remainder / modulo

/// Signed 128-bit truncating remainder (same sign as dividend).
pub fn rem_i128(a: i128, b: i128) i128 {
    const s_a = shr_i128(a, 127);
    const s_b = shr_i128(b, 127);
    const an = (a ^ s_a) -% s_a;
    const bn = (b ^ s_b) -% s_b;
    const r = udivmod(u128, @as(u128, @bitCast(an)), @as(u128, @bitCast(bn))).rem;
    return (@as(i128, @bitCast(r)) ^ s_a) -% s_a;
}

/// Unsigned 128-bit remainder.
pub fn rem_u128(a: u128, b: u128) u128 {
    return udivmod(u128, a, b).rem;
}

/// Signed 128-bit modulo (result has same sign as divisor).
pub fn mod_i128(a: i128, b: i128) i128 {
    const r = rem_i128(a, b);
    // If remainder is nonzero and signs differ, add divisor
    if (r != 0 and ((r ^ b) < 0)) {
        return r + b;
    }
    return r;
}

// Public API: 128-bit <-> float conversions

/// Convert i128 to f32 using only 64-bit operations.
pub fn i128_to_f32(x: i128) f32 {
    if (x == 0) return 0.0;
    const sign: u32 = if (x < 0) 1 else 0;
    const abs_val: u128 = @abs(x);
    const result = u128_to_f32_impl(abs_val);
    return @bitCast(@as(u32, @bitCast(result)) | (sign << 31));
}

/// Convert u128 to f32 using only 64-bit operations.
pub fn u128_to_f32(x: u128) f32 {
    return u128_to_f32_impl(x);
}

fn u128_to_f32_impl(x: u128) f32 {
    if (x == 0) return 0.0;

    const leading_zeros: u8 = @clz(x);
    const bit_pos: u8 = 127 - leading_zeros;

    // f32 has 23 bits of mantissa (+ 1 implicit = 24 significant bits)
    if (bit_pos <= 23) {
        // Value fits exactly in f32 mantissa - truncate to u32 which is native
        const lo_val: u32 = @truncate(x);
        return @floatFromInt(lo_val);
    }

    // Check for overflow: f32 max exponent is 254 (bias 127), so bit_pos 128+ overflows
    if (bit_pos >= 128) return std.math.inf(f32);

    // Shift right to get 24 significant bits
    const shift: u7 = @intCast(bit_pos - 23);
    var mantissa: u32 = @truncate(shr(x, shift));

    // Round to nearest even
    const round_bit: u128 = shr(x, @as(u7, shift) - 1) & 1;
    const sticky_mask: u128 = shl(@as(u128, 1), @as(u7, shift) - 1) - 1;
    const sticky: u128 = if ((x & sticky_mask) != 0) @as(u128, 1) else 0;

    if (round_bit != 0 and (sticky != 0 or (mantissa & 1) != 0)) {
        mantissa += 1;
        if (mantissa == (@as(u32, 1) << 24)) {
            mantissa >>= 1;
            const exponent: u32 = @as(u32, bit_pos) + 1 + 127;
            if (exponent >= 255) return std.math.inf(f32);
            const f32_bits: u32 = (exponent << 23) | (mantissa & ((@as(u32, 1) << 23) - 1));
            return @bitCast(f32_bits);
        }
    }

    const exponent: u32 = @as(u32, bit_pos) + 127;
    if (exponent >= 255) return std.math.inf(f32);
    const f32_bits: u32 = (exponent << 23) | (mantissa & ((@as(u32, 1) << 23) - 1));
    return @bitCast(f32_bits);
}

/// Convert i128 to f64 using only 64-bit operations.
pub fn i128_to_f64(x: i128) f64 {
    if (x == 0) return 0.0;

    const sign: u64 = if (x < 0) 1 else 0;
    const abs_val: u128 = @abs(x);

    const result = u128_to_f64_impl(abs_val);
    // Set sign bit
    return @bitCast(@as(u64, @bitCast(result)) | (sign << 63));
}

/// Convert u128 to f64 using only 64-bit operations.
pub fn u128_to_f64(x: u128) f64 {
    return u128_to_f64_impl(x);
}

fn u128_to_f64_impl(x: u128) f64 {
    if (x == 0) return 0.0;

    // Find the position of the highest set bit
    const leading_zeros: u8 = @clz(x);
    const bit_pos: u8 = 127 - leading_zeros; // 0-indexed position of highest bit

    // f64 has 52 bits of mantissa (+ 1 implicit)
    // We need to extract the top 53 significant bits and round
    if (bit_pos <= 52) {
        // Value fits exactly in f64 mantissa
        // The high part is zero, so the low 64 bits contain everything
        const lo_val: u64 = @truncate(x);
        return @floatFromInt(lo_val);
    }

    // We need to shift right by (bit_pos - 52) to get 53 bits
    const shift: u7 = @intCast(bit_pos - 52);
    var mantissa: u64 = @truncate(shr(x, shift));

    // Round to nearest even
    const round_bit: u128 = shr(x, @as(u7, shift) - 1) & 1;
    const sticky_mask: u128 = shl(@as(u128, 1), @as(u7, shift) - 1) - 1;
    const sticky: u128 = if ((x & sticky_mask) != 0) @as(u128, 1) else 0;

    if (round_bit != 0 and (sticky != 0 or (mantissa & 1) != 0)) {
        mantissa += 1;
        // If mantissa overflows 53 bits, adjust exponent
        if (mantissa == (@as(u64, 1) << 53)) {
            mantissa >>= 1;
            const exponent: u64 = @as(u64, bit_pos) + 1 + 1023;
            const bits: u64 = (exponent << 52) | (mantissa & ((@as(u64, 1) << 52) - 1));
            return @bitCast(bits);
        }
    }

    // Construct the f64: exponent = bit_pos + 1023 (IEEE 754 bias)
    const exponent: u64 = @as(u64, bit_pos) + 1023;
    // Remove the implicit leading 1 bit
    const bits: u64 = (exponent << 52) | (mantissa & ((@as(u64, 1) << 52) - 1));
    return @bitCast(bits);
}

/// Convert an IEEE binary float to i128 (truncating toward zero) using only
/// integer operations after reading that float's own representation.
fn float_to_i128(comptime Float: type, x: Float) i128 {
    if (std.math.isNan(x)) return 0;

    const Bits = if (Float == f32)
        u32
    else if (Float == f64)
        u64
    else
        @compileError("float_to_i128 supports only f32 and f64");
    const fraction_bits: u6 = if (Float == f32) 23 else 52;
    const exponent_bits: u6 = if (Float == f32) 8 else 11;
    const exponent_bias: i64 = if (Float == f32) 127 else 1023;
    const raw: Bits = @bitCast(x);
    const bits: u64 = raw;
    const sign = bits >> (@bitSizeOf(Bits) - 1);
    const exponent_mask = (@as(u64, 1) << exponent_bits) - 1;
    const raw_exp = (bits >> fraction_bits) & exponent_mask;
    const mantissa = bits & ((@as(u64, 1) << fraction_bits) - 1);

    if (raw_exp == 0) return 0; // zero or subnormal
    const exp: i64 = @as(i64, @intCast(raw_exp)) - exponent_bias;

    if (exp < 0) return 0; // |x| < 1
    if (exp >= 127) {
        // Overflow: saturate
        return if (sign != 0) std.math.minInt(i128) else std.math.maxInt(i128);
    }

    const full_mantissa: u128 = (@as(u128, 1) << fraction_bits) | @as(u128, mantissa);
    var result: u128 = undefined;
    if (exp >= fraction_bits) {
        const shift: u7 = @intCast(exp - fraction_bits);
        result = shl(full_mantissa, shift);
    } else {
        const shift: u7 = @intCast(fraction_bits - exp);
        result = shr(full_mantissa, shift);
    }

    if (sign != 0) {
        return -%@as(i128, @intCast(result));
    } else {
        return @intCast(result);
    }
}

/// Convert an IEEE binary float to u128 (truncating toward zero) using only
/// integer operations after reading that float's own representation.
fn float_to_u128(comptime Float: type, x: Float) u128 {
    if (std.math.isNan(x)) return 0;

    const Bits = if (Float == f32)
        u32
    else if (Float == f64)
        u64
    else
        @compileError("float_to_u128 supports only f32 and f64");
    const fraction_bits: u6 = if (Float == f32) 23 else 52;
    const exponent_bits: u6 = if (Float == f32) 8 else 11;
    const exponent_bias: i64 = if (Float == f32) 127 else 1023;
    const raw: Bits = @bitCast(x);
    const bits: u64 = raw;
    const sign = bits >> (@bitSizeOf(Bits) - 1);
    if (sign != 0) return 0; // negative -> 0 for unsigned

    const exponent_mask = (@as(u64, 1) << exponent_bits) - 1;
    const raw_exp = (bits >> fraction_bits) & exponent_mask;
    const mantissa = bits & ((@as(u64, 1) << fraction_bits) - 1);

    if (raw_exp == 0) return 0;
    const exp: i64 = @as(i64, @intCast(raw_exp)) - exponent_bias;

    if (exp < 0) return 0;
    if (exp >= 128) return std.math.maxInt(u128);

    const full_mantissa: u128 = (@as(u128, 1) << fraction_bits) | @as(u128, mantissa);
    if (exp >= fraction_bits) {
        const shift: u7 = @intCast(exp - fraction_bits);
        return shl(full_mantissa, shift);
    } else {
        const shift: u7 = @intCast(fraction_bits - exp);
        return shr(full_mantissa, shift);
    }
}

/// Convert F32 to I128 by decoding binary32 directly and truncating toward zero.
pub fn f32_to_i128(x: f32) i128 {
    return float_to_i128(f32, x);
}

/// Convert F64 to I128 by decoding binary64 directly and truncating toward zero.
pub fn f64_to_i128(x: f64) i128 {
    return float_to_i128(f64, x);
}

/// Convert F32 to U128 by decoding binary32 directly and truncating toward zero.
pub fn f32_to_u128(x: f32) u128 {
    return float_to_u128(f32, x);
}

/// Convert F64 to U128 by decoding binary64 directly and truncating toward zero.
pub fn f64_to_u128(x: f64) u128 {
    return float_to_u128(f64, x);
}

// Integer formatting (avoids Zig formatting helpers, which call @rem on u128)

/// Format a u128 as a decimal string into the provided buffer.
/// Returns the slice of `buf` that contains the formatted number.
/// Buffer must be at least 39 bytes (max u128 is 39 digits).
pub fn u128_to_str(buf: []u8, val: u128) FormatResult {
    return u128_to_str_inner(buf, val);
}

/// Result of formatting a 128-bit integer into a buffer.
pub const FormatResult = struct {
    str: []const u8,
    start: usize,
};

/// The largest power of ten that fits in a u64.
const pow10_19: u64 = 10_000_000_000_000_000_000;

/// "00" through "99", so digits can be written two at a time.
const digit_pairs = "00010203040506070809101112131415161718192021222324252627282930313233343536373839" ++
    "40414243444546474849505152535455565758596061626364656667686970717273747576777879" ++
    "8081828384858687888990919293949596979899";

fn digitPair(value: u64) [2]u8 {
    std.debug.assert(value < 100);
    return digit_pairs[@as(usize, @intCast(value)) * 2 ..][0..2].*;
}

/// Write one digit at a time without a lookup table or a wide division
/// libcall. Above u64, carry the remainder (0..9) into each next 32-bit
/// limb, so even the largest dividend fits in a u64.
fn compactDecimal(buf: []u8, val: u128) FormatResult {
    var pos = buf.len;
    var high = hi64(val);
    var low: u64 = @truncate(val);
    while (high != 0) {
        const middle = ((high % 10) << 32) | (low >> 32);
        const last = ((middle % 10) << 32) | (low & 0xffff_ffff);
        high /= 10;
        low = ((middle / 10) << 32) | (last / 10);
        pos -= 1;
        buf[pos] = '0' + @as(u8, @intCast(last % 10));
    }
    while (true) {
        pos -= 1;
        buf[pos] = '0' + @as(u8, @intCast(low % 10));
        low /= 10;
        if (low == 0) break;
    }
    return .{ .str = buf[pos..], .start = pos };
}

test "compact decimal carries across both 32-bit limbs and the u64 boundary" {
    var buf: [40]u8 = undefined;
    const cases = [_]struct { u128, []const u8 }{
        .{ 0, "0" },
        .{ 9, "9" },
        .{ 10, "10" },
        .{ math.maxInt(u32), "4294967295" },
        .{ math.maxInt(u64), "18446744073709551615" },
        .{ 1 << 64, "18446744073709551616" },
        .{ 1 << 96, "79228162514264337593543950336" },
        .{ 1 << 127, "170141183460469231731687303715884105728" },
        .{ math.maxInt(u128), "340282366920938463463374607431768211455" },
    };
    for (cases) |case| {
        const result = compactDecimal(&buf, case[0]);
        try std.testing.expectEqualStrings(case[1], result.str);
        try std.testing.expectEqual(buf.len, result.start + result.str.len);
    }
}

/// Writes `val` in decimal so the digits end at `buf.len`. Outside size
/// payloads, values past the u64 range are split into 19-digit chunks with
/// one 128-bit division each, then written two digits at a time.
fn u128_to_str_inner(buf: []u8, val: u128) FormatResult {
    if (comptime @import("llvm_payload.zig").compact) return compactDecimal(buf, val);
    var pos: usize = buf.len;
    var v = val;
    while (v > math.maxInt(u64)) {
        const split = udivmod(u128, v, pow10_19);
        var chunk: u64 = @intCast(split.rem);
        // 19 digits, zeros included: nine pairs, then the leading digit.
        for (0..9) |_| {
            pos -= 2;
            buf[pos..][0..2].* = digitPair(chunk % 100);
            chunk /= 100;
        }
        pos -= 1;
        buf[pos] = '0' + @as(u8, @intCast(chunk));
        v = split.quot;
    }

    var low: u64 = @intCast(v);
    while (low >= 100) {
        pos -= 2;
        buf[pos..][0..2].* = digitPair(low % 100);
        low /= 100;
    }
    if (low >= 10) {
        pos -= 2;
        buf[pos..][0..2].* = digitPair(low);
    } else {
        pos -= 1;
        buf[pos] = '0' + @as(u8, @intCast(low));
    }
    return .{ .str = buf[pos..], .start = pos };
}

/// Format an i128 as a decimal string into the provided buffer.
/// Returns the slice of `buf` that contains the formatted number.
/// Buffer must be at least 40 bytes (max i128 is 39 digits + sign).
pub fn i128_to_str(buf: []u8, val: i128) FormatResult {
    if (val < 0) {
        const abs: u128 = if (val == std.math.minInt(i128))
            @as(u128, @bitCast(val))
        else
            @intCast(-val);
        const result = u128_to_str_inner(buf, abs);
        const sign_pos = result.start - 1;
        buf[sign_pos] = '-';
        return .{ .str = buf[sign_pos..], .start = sign_pos };
    }
    return u128_to_str_inner(buf, @as(u128, @intCast(val)));
}

/// Return the maximum decimal digit count needed to format an integer type.
pub fn int_string_capacity(comptime T: type) comptime_int {
    const info = @typeInfo(T).int;
    return switch (info.signedness) {
        .signed => switch (info.bits) {
            8 => 4,
            16 => 6,
            32 => 11,
            64 => 20,
            128 => 40,
            else => @compileError("unsupported signed integer width"),
        },
        .unsigned => switch (info.bits) {
            8 => 3,
            16 => 5,
            32 => 10,
            64 => 20,
            128 => 39,
            else => @compileError("unsupported unsigned integer width"),
        },
    };
}

/// Format an integer as decimal text into the provided buffer.
pub fn int_to_str(comptime T: type, buf: []u8, val: T) []const u8 {
    const info = @typeInfo(T).int;
    return switch (info.signedness) {
        .signed => i128_to_str(buf, @as(i128, @intCast(val))).str,
        .unsigned => u128_to_str(buf, @as(u128, @intCast(val))).str,
    };
}

// f64/f32 to string formatting.
// Uses Roc's vendored Ryu binary-to-decimal conversion followed by manual
// decimal formatting, avoiding Zig formatting symbols in compiled programs.

/// Buffer size that `f32_to_str` and `f64_to_str` always fit within: a
/// subnormal f64 in decimal notation is the longest output either produces.
pub const float_string_capacity = 400;

/// Format an f64 as a decimal string into the provided buffer.
/// Uses Ryu binary-to-decimal conversion (u64-only).
/// Returns the slice of `buf` that contains the formatted number.
/// Buffer must be at least `float_string_capacity` bytes.
pub fn f64_to_str(buf: []u8, val: f64) []const u8 {
    return formatFloatDecimal(buf, @bitCast(val), false);
}

/// Format an f32 as a decimal string into the provided buffer.
/// Uses Ryu binary-to-decimal conversion (u64-only).
/// Returns the slice of `buf` that contains the formatted number.
/// Buffer must be at least `float_string_capacity` bytes.
pub fn f32_to_str(buf: []u8, val: f32) []const u8 {
    return formatFloatDecimal(buf, @as(u64, @as(u32, @bitCast(val))), true);
}

/// Format a float to a string using Ryu's binaryToDecimal (u64-only) followed
/// by manual decimal formatting that avoids u128 div/mod. Uses scientific
/// notation (`M.MMMeEE`) for very large/small magnitudes (matches Python's
/// `repr` thresholds: dp_offset > 16 or dp_offset <= -4); decimal otherwise.
pub fn formatFloatDecimal(buf: []u8, val_bits: u64, is_f32: bool) []u8 {
    const tables = &ryu.Backend64_TablesFull;

    const d = if (is_f32)
        ryu.binaryToDecimal(u64, @as(u64, @as(u32, @truncate(val_bits))), 23, 8, false, tables)
    else
        ryu.binaryToDecimal(u64, val_bits, 52, 11, false, tables);

    // Handle special values (NaN, inf)
    if (d.exponent == 0x7fffffff) {
        // NaN sign and payload are intentionally unobservable in Roc.
        if (d.mantissa != 0) {
            @memcpy(buf[0..3], "nan");
            return buf[0..3];
        }

        var pos: usize = 0;
        if (d.sign) {
            buf[0] = '-';
            pos = 1;
        }
        @memcpy(buf[pos..][0..3], "inf");
        return buf[0 .. pos + 3];
    }

    var pos: usize = 0;
    if (d.sign) {
        buf[pos] = '-';
        pos += 1;
    }

    if (d.mantissa == 0) {
        buf[pos] = '0';
        return buf[0 .. pos + 1];
    }

    // d represents: mantissa * 10^exponent
    const mantissa = d.mantissa;
    const olength = u64DecimalDigits(mantissa);
    const dp_offset: i32 = d.exponent + @as(i32, @intCast(olength));

    if (dp_offset > 16 or dp_offset <= -4) {
        // Scientific notation: M.MMMeEE, where the exponent is dp_offset - 1.
        // Extract digits MSB-first into a temp buffer.
        var digits: [20]u8 = undefined;
        var m = mantissa;
        var i = olength;
        while (i > 0) {
            i -= 1;
            digits[i] = '0' + @as(u8, @intCast(m % 10));
            m /= 10;
        }

        buf[pos] = digits[0];
        pos += 1;
        if (olength > 1) {
            buf[pos] = '.';
            pos += 1;
            @memcpy(buf[pos..][0 .. olength - 1], digits[1..olength]);
            pos += olength - 1;
        }
        buf[pos] = 'e';
        pos += 1;

        const sci_exp: i32 = dp_offset - 1;
        const exp_abs: u64 = if (sci_exp < 0) blk: {
            buf[pos] = '-';
            pos += 1;
            break :blk @intCast(-sci_exp);
        } else @intCast(sci_exp);
        const exp_digits = u64DecimalDigits(exp_abs);
        writeU64Digits(buf[pos..], exp_abs, exp_digits);
        pos += exp_digits;
    } else if (dp_offset <= 0) {
        // 0.000001234—number is less than 1
        buf[pos] = '0';
        buf[pos + 1] = '.';
        pos += 2;
        const zeros: usize = @intCast(-dp_offset);
        @memset(buf[pos..][0..zeros], '0');
        pos += zeros;
        writeU64Digits(buf[pos..], mantissa, olength);
        pos += olength;
    } else {
        const dp_uoffset: usize = @intCast(dp_offset);
        if (dp_uoffset >= olength) {
            // 123456000—integer, possibly with trailing zeros
            writeU64Digits(buf[pos..], mantissa, olength);
            pos += olength;
            const trailing = dp_uoffset - olength;
            if (trailing > 0) {
                @memset(buf[pos..][0..trailing], '0');
                pos += trailing;
            }
        } else {
            // 123.456—decimal point within digits
            const frac_len = olength - dp_uoffset;
            var m = mantissa;

            // Extract fractional digits (least significant first, then reverse)
            var frac_digits: [20]u8 = undefined;
            for (0..frac_len) |i| {
                frac_digits[frac_len - 1 - i] = '0' + @as(u8, @intCast(m % 10));
                m /= 10;
            }

            // m now holds the integer part
            writeU64Digits(buf[pos..], m, dp_uoffset);
            pos += dp_uoffset;
            buf[pos] = '.';
            pos += 1;
            @memcpy(buf[pos..][0..frac_len], frac_digits[0..frac_len]);
            pos += frac_len;
        }
    }

    return buf[0..pos];
}

/// Count decimal digits in a u64 value (assumes v > 0).
pub fn u64DecimalDigits(v: u64) usize {
    if (v >= 10000000000000000) return 17;
    if (v >= 1000000000000000) return 16;
    if (v >= 100000000000000) return 15;
    if (v >= 10000000000000) return 14;
    if (v >= 1000000000000) return 13;
    if (v >= 100000000000) return 12;
    if (v >= 10000000000) return 11;
    if (v >= 1000000000) return 10;
    if (v >= 100000000) return 9;
    if (v >= 10000000) return 8;
    if (v >= 1000000) return 7;
    if (v >= 100000) return 6;
    if (v >= 10000) return 5;
    if (v >= 1000) return 4;
    if (v >= 100) return 3;
    if (v >= 10) return 2;
    return 1;
}

/// Write u64 as decimal digits to buf (most significant first).
pub fn writeU64Digits(buf: []u8, v_: u64, count: usize) void {
    var v = v_;
    var i: usize = count;
    while (i > 0) {
        i -= 1;
        buf[i] = '0' + @as(u8, @intCast(v % 10));
        v /= 10;
    }
}

/// Compute 10^exp for i128 via lookup table. No runtime multiplication.
/// exp must be 0..38 (10^38 fits in i128; 10^39 would overflow).
pub fn pow10_i128(exp: u6) i128 {
    const table = comptime blk: {
        var t: [39]i128 = undefined;
        t[0] = 1;
        for (1..39) |i| {
            t[i] = t[i - 1] * 10;
        }
        break :blk t;
    };
    return table[exp];
}
