//! Builtin decimal operations and data structures for the Roc runtime.
//!
//! This module provides the core implementation of Roc's Dec type, a fixed-point
//! decimal number with 18 decimal places. It includes arithmetic operations,
//! parsing, formatting, and conversions for precise decimal calculations
//! without floating-point precision issues.
const std = @import("std");
const i128h = @import("compiler_rt_128.zig");
const decimal_parse = @import("decimal_parse.zig");

const U256 = @import("num.zig").U256;
const TestEnv = @import("utils.zig").TestEnv;
const WithOverflow = @import("utils.zig").WithOverflow;
const NumParseResult = @import("num.zig").NumParseResult;
const NumPrefixParseResult = @import("num.zig").NumPrefixParseResult;
const prefix_parse_not_a_number = @import("num.zig").prefix_parse_not_a_number;
const prefix_parse_out_of_range = @import("num.zig").prefix_parse_out_of_range;
const RocOps = @import("host_abi.zig").RocOps;
const RocStr = @import("str.zig").RocStr;
const mul_u128 = @import("num.zig").mul_u128;
const math = std.math;

/// Format an i128 as decimal into a buffer, returning the number of bytes written.
fn printI128Decimal(buf: []u8, val: i128) usize {
    var tmp: [40]u8 = undefined;
    const text = i128h.i128_to_str(&tmp, val).str;
    @memcpy(buf[0..text.len], text);
    return text.len;
}

/// Round the exact rational `scaled / 10^18` to the nearest `f32` or `f64`,
/// ties to even, in one step. Converting the attos to a float first and then
/// dividing by `10^18` rounds twice and can land one ULP off; converting to
/// binary32 through binary64 has the same double-rounding problem.
///
/// Every nonzero Dec magnitude lies in [2^-60, 2^68), so the result is always
/// a normal number of either width and the scaled numerator and denominator
/// below stay under 2^114.
fn scaledI128ToFloat(comptime F: type, scaled: i128) F {
    const Bits = @Int(.unsigned, @bitSizeOf(F));
    const mantissa_bits = math.floatMantissaBits(F);
    const exponent_bias = (1 << (math.floatExponentBits(F) - 1)) - 1;

    if (scaled == 0) return 0.0;

    const negative = scaled < 0;
    const raw: u128 = @bitCast(scaled);
    const magnitude = if (negative) 0 -% raw else raw;
    const scale: u128 = @intCast(RocDec.one_point_zero_i128);

    const magnitude_bit: i32 = 127 - @as(i32, @intCast(@clz(magnitude)));
    const scale_bit: i32 = 127 - @as(i32, @intCast(@clz(scale)));
    var exponent = magnitude_bit - scale_bit;

    // Correct the bit-length estimate to floor(log2(magnitude / scale)).
    if (exponent >= 0) {
        if (i128h.shr(magnitude, @intCast(exponent)) < scale) exponent -= 1;
    } else {
        if (i128h.shl(magnitude, @intCast(-exponent)) < scale) exponent -= 1;
    }

    const significand_shift = mantissa_bits - exponent;
    const numerator: u128 = if (significand_shift >= 0)
        i128h.shl(magnitude, @intCast(significand_shift))
    else
        magnitude;
    const denominator: u128 = if (significand_shift >= 0)
        scale
    else
        i128h.shl(scale, @intCast(-significand_shift));

    var significand: Bits = @intCast(i128h.divTrunc_u128(numerator, denominator));
    const remainder = i128h.rem_u128(numerator, denominator);
    const twice_remainder = i128h.shl(remainder, 1);
    if (twice_remainder > denominator or (twice_remainder == denominator and (significand & 1) != 0)) {
        significand += 1;
    }

    if (significand == (@as(Bits, 1) << (mantissa_bits + 1))) {
        significand >>= 1;
        exponent += 1;
    }

    const sign_bit: Bits = @intFromBool(negative);
    const biased_exponent: Bits = @intCast(exponent + exponent_bias);
    const fraction = significand & ((@as(Bits, 1) << mantissa_bits) - 1);
    return @bitCast((sign_bit << (@bitSizeOf(F) - 1)) | (biased_exponent << mantissa_bits) | fraction);
}

/// Roc's fixed-point decimal runtime representation.
///
/// `num` stores the decimal value scaled by 10^18, so `1.0` is represented as
/// `1_000_000_000_000_000_000`. The extern layout is part of the C ABI used by
/// generated code and builtin exports. Roc lays out Dec 16-aligned on every
/// target; `align(16)` keeps that on 32-bit Arm, where `i128` is 8-aligned.
/// It does not change how a Dec is passed: AAPCS32 passes a composite aligned
/// to more than 8 bytes as if it were 8-aligned.
pub const RocDec = extern struct {
    num: i128 align(16),

    pub const decimal_places: u5 = 18;
    pub const max_digits: u6 = 39;
    pub const max_str_length: u6 = max_digits + 2; // + 2 here to account for the sign & decimal dot

    pub const min: RocDec = .{ .num = math.minInt(i128) };
    pub const max: RocDec = .{ .num = math.maxInt(i128) };

    pub const one_point_zero_i128: i128 = math.pow(i128, 10, RocDec.decimal_places);
    pub const one_point_zero: RocDec = .{ .num = one_point_zero_i128 };
    pub const neg_one_point_zero: RocDec = .{ .num = -one_point_zero_i128 };
    pub const e: RocDec = fromComptimeFloat(math.e);
    pub const pi: RocDec = fromComptimeFloat(math.pi);
    pub const tau: RocDec = fromComptimeFloat(math.tau);
    pub const half_pi: RocDec = fromComptimeFloat(math.pi / 2.0);
    pub const ln2: RocDec = fromComptimeFloat(math.ln2);

    pub const two_point_zero: RocDec = .{ .num = one_point_zero_i128 * 2 };
    pub const zero_point_five: RocDec = .{ .num = one_point_zero_i128 / 2 };

    pub fn fromU64(num: u64) RocDec {
        return .{ .num = i128h.mul_i128(@as(i128, num), one_point_zero_i128) };
    }

    fn fromComptimeFloat(comptime num: comptime_float) RocDec {
        const scale: comptime_float = @floatFromInt(one_point_zero_i128);
        return .{ .num = @intFromFloat(num * scale) };
    }

    /// Convert a fraction represented as numerator / 10^denominator_power to RocDec.
    /// For example, 314 with power 2 represents 3.14 (314 / 100).
    pub fn fromFraction(numerator: i128, denominator_power: u8) RocDec {
        // decimal_places is 18, so scale_power = 18 - denominator_power (clamped to 0)
        const scale_power: u7 = if (denominator_power >= decimal_places)
            0
        else
            decimal_places - @as(u5, @intCast(denominator_power));
        const scale = i128h.pow10_i128(@intCast(scale_power));
        return .{ .num = i128h.mul_i128(numerator, scale) };
    }

    pub fn toF64(dec: RocDec) f64 {
        return scaledI128ToFloat(f64, dec.num);
    }

    // All parse failures currently map to null; the Roc wrapper reports that as
    // BadNumStr.
    pub fn fromStr(roc_str: RocStr) ?RocDec {
        if (roc_str.isEmpty()) {
            return null;
        }

        return @call(.always_inline, RocDec.fromNonemptySlice, .{roc_str.asSlice()});
    }

    // This a separate function because the compiler uses it.
    pub fn fromNonemptySlice(roc_str_slice: []const u8) ?RocDec {
        return .{ .num = decimal_parse.parseScaledI128(roc_str_slice, decimal_places) orelse return null };
    }

    /// Format this Dec value into the provided buffer, returning the slice containing the result.
    /// The buffer must be at least `max_str_length` bytes.
    /// This is the allocation-free version; use `to_str` if you need a RocStr.
    pub fn format_to_buf(self: RocDec, buf: *[max_str_length]u8) []const u8 {
        // Special case
        if (self.num == 0) {
            buf[0] = '0';
            buf[1] = '.';
            buf[2] = '0';
            return buf[0..3];
        }

        const num = self.num;
        const is_negative = num < 0;

        // Format the backing i128 into an array of digit (ascii) characters (u8s)
        // Uses i128h helpers to avoid compiler_rt 128-bit div/mod intrinsics.
        var digit_bytes_storage: [max_digits + 1]u8 = undefined;
        var num_digits = printI128Decimal(&digit_bytes_storage, num);
        var digit_bytes: [*]u8 = digit_bytes_storage[0..];

        var position: usize = 0;

        // if negative, the first character is a negating minus
        if (is_negative) {
            buf[position] = '-';
            position += 1;

            // but also, we have one fewer digit than we have characters
            num_digits -= 1;

            // and we drop the minus to make later arithmetic correct
            digit_bytes += 1;
        }

        // Get the slice for before the decimal point
        var before_digits_offset: usize = 0;
        if (num_digits > decimal_places) {
            // we have more digits than fit after the decimal point,
            // so we must have digits before the decimal point
            before_digits_offset = num_digits - decimal_places;

            for (digit_bytes[0..before_digits_offset]) |c| {
                buf[position] = c;
                position += 1;
            }
        } else {
            // otherwise there are no actual digits before the decimal point
            // but we format it with a '0'
            buf[position] = '0';
            position += 1;
        }

        // we've done everything before the decimal point, so now we can put the decimal point in
        buf[position] = '.';
        position += 1;

        // Count trailing base-10 zeros directly from the digit characters.
        // This avoids i128 modulo arithmetic which produces incorrect results on wasm32.
        var trailing_zeros: u6 = 0;
        {
            var i = num_digits;
            while (i > 0) {
                i -= 1;
                if (digit_bytes[i] == '0') {
                    trailing_zeros += 1;
                } else {
                    break;
                }
            }
        }
        if (trailing_zeros >= decimal_places) {
            // add just a single zero if all decimal digits are zero
            buf[position] = '0';
            position += 1;
        } else {
            // Figure out if we need to prepend any zeros to the after decimal point
            // For example, for the number 0.000123 we need to prepend 3 zeros after the decimal point
            const after_zeros_num = if (num_digits < decimal_places) decimal_places - num_digits else 0;

            var i: usize = 0;
            while (i < after_zeros_num) : (i += 1) {
                buf[position] = '0';
                position += 1;
            }

            // otherwise append the decimal digits except the trailing zeros
            for (digit_bytes[before_digits_offset .. num_digits - trailing_zeros]) |c| {
                buf[position] = c;
                position += 1;
            }
        }

        return buf[0..position];
    }

    pub fn to_str(self: RocDec, roc_ops: *RocOps) RocStr {
        var buf: [max_str_length]u8 = undefined;
        const len = self.format_to_buf(&buf).len;
        return RocStr.init(&buf, len, roc_ops);
    }

    pub fn toI128(self: RocDec) i128 {
        return self.num;
    }

    /// Extract the whole number part of a Dec via truncating division.
    /// Truncates toward zero: -1.5 → -1, 1.5 → 1
    pub fn toWholeInt(self: RocDec) i128 {
        return i128h.divTrunc_i128(self.num, one_point_zero_i128);
    }

    /// Convert a whole number to Dec representation.
    /// Returns null if the integer would overflow Dec's range.
    pub fn fromWholeInt(int: i128) ?RocDec {
        const result = @import("num.zig").mulWithOverflow(i128, int, one_point_zero_i128);
        return if (result.has_overflowed) null else RocDec{ .num = result.value };
    }

    pub fn eq(self: RocDec, other: RocDec) bool {
        return self.num == other.num;
    }

    pub fn neq(self: RocDec, other: RocDec) bool {
        return self.num != other.num;
    }

    pub fn negate(self: RocDec) ?RocDec {
        const negated = math.negate(self.num) catch null;
        return if (negated) |n| .{ .num = n } else null;
    }

    pub fn abs(self: RocDec) error{OutOfRange}!RocDec {
        const absolute = @abs(self.num);
        if (absolute <= @as(u128, @intCast(std.math.maxInt(i128)))) {
            return RocDec{ .num = @intCast(absolute) };
        }
        return error.OutOfRange;
    }

    pub fn addWithOverflow(self: RocDec, other: RocDec) WithOverflow(RocDec) {
        const answer = @addWithOverflow(self.num, other.num);

        return .{ .value = RocDec{ .num = answer[0] }, .has_overflowed = answer[1] == 1 };
    }

    pub fn add(
        self: RocDec,
        other: RocDec,
        roc_ops: *RocOps,
    ) RocDec {
        const answer = RocDec.addWithOverflow(self, other);

        if (answer.has_overflowed) {
            roc_ops.crash("Decimal addition overflowed!");
        } else {
            return answer.value;
        }
    }

    pub fn subWithOverflow(self: RocDec, other: RocDec) WithOverflow(RocDec) {
        const answer = @subWithOverflow(self.num, other.num);

        return .{ .value = RocDec{ .num = answer[0] }, .has_overflowed = answer[1] == 1 };
    }

    pub fn sub(
        self: RocDec,
        other: RocDec,
        roc_ops: *RocOps,
    ) RocDec {
        const answer = RocDec.subWithOverflow(self, other);

        if (answer.has_overflowed) {
            roc_ops.crash("Decimal subtraction overflowed!");
        } else {
            return answer.value;
        }
    }

    /// Rescale the exact product toward zero, returning the signed bound on overflow.
    pub fn mulWithOverflow(self: RocDec, other: RocDec) WithOverflow(RocDec) {
        const negative = (self.num < 0) != (other.num < 0);
        const magnitude = @call(.always_inline, mul_and_decimalize, .{ @abs(self.num), @abs(other.num) });
        // Bounds apply after rescaling, and the negative range has one extra
        // representable magnitude. Neither input needs to fit as a positive i128.
        const limit = @as(u128, std.math.maxInt(i128)) + @intFromBool(negative);
        if (magnitude.has_overflowed or magnitude.value > limit) {
            return .{ .value = if (negative) RocDec.min else RocDec.max, .has_overflowed = true };
        }
        const bits = if (negative) 0 -% magnitude.value else magnitude.value;
        return .{ .value = .{ .num = @bitCast(bits) }, .has_overflowed = false };
    }

    pub fn mulSaturated(self: RocDec, other: RocDec) RocDec {
        // mulWithOverflow returns the signed bound on overflow.
        return self.mulWithOverflow(other).value;
    }

    pub fn trunc(
        self: RocDec,
        roc_ops: *RocOps,
    ) RocDec {
        return RocDec.sub(
            self,
            self.fract(),
            roc_ops,
        );
    }

    pub fn fract(self: RocDec) RocDec {
        const abs_num: u128 = @abs(self.num);
        const digits = i128h.rem_u128(abs_num, @as(u128, @intCast(RocDec.one_point_zero.num)));
        const digits_i128: i128 = @intCast(digits);

        return RocDec{ .num = if (self.num < 0) -digits_i128 else digits_i128 };
    }

    // Returns the nearest integer to self. If a value is half-way between two integers, round away from 0.0.
    pub fn round(
        arg1: RocDec,
        roc_ops: *RocOps,
    ) RocDec {
        // this rounds towards zero
        const tmp = arg1.trunc(roc_ops);

        const fract_num = arg1.fract().num;
        const abs_fract: i128 = if (fract_num < 0) -fract_num else fract_num;

        if (abs_fract >= RocDec.zero_point_five.num) {
            const one_signed: i128 = if (arg1.num < 0) -RocDec.one_point_zero.num else RocDec.one_point_zero.num;
            return RocDec.add(
                tmp,
                RocDec{ .num = one_signed },
                roc_ops,
            );
        } else {
            return tmp;
        }
    }

    // Returns the largest integer less than or equal to itself
    // Returns the smallest integer greater than or equal to itself
    pub fn powInt(
        base: RocDec,
        exponent: i128,
        roc_ops: *RocOps,
    ) RocDec {
        if (exponent < 0) {
            return RocDec.div(RocDec.one_point_zero, base.powNonNegative(-exponent, roc_ops), roc_ops);
        }
        return base.powNonNegative(exponent, roc_ops);
    }

    /// `base` raised to `exponent` by squaring, multiplying in the same
    /// order as `x^(2k) = x^k * x^k` and `x^(2k+1) = x * x^(2k)`, so every
    /// rounding matches. Builtins never recurse: a reserved-low-memory wasm
    /// module's stack checks need every compiler-owned call chain to have a
    /// static depth.
    fn powNonNegative(base: RocDec, exponent: i128, roc_ops: *RocOps) RocDec {
        if (exponent == 0) return RocDec.one_point_zero;
        const magnitude: u128 = @intCast(exponent);
        var bit_index: u7 = @intCast(127 - @clz(magnitude));
        var result = RocDec.mul(base, RocDec.one_point_zero, roc_ops);
        while (bit_index > 0) {
            bit_index -= 1;
            result = RocDec.mul(result, result, roc_ops);
            if ((magnitude >> bit_index) & 1 != 0) result = RocDec.mul(base, result, roc_ops);
        }
        return result;
    }

    pub fn pow(
        base: RocDec,
        exponent: RocDec,
        roc_ops: *RocOps,
    ) RocDec {
        if (exponent.trunc(roc_ops).num == exponent.num) {
            return base.powInt(
                i128h.divTrunc_i128(exponent.num, RocDec.one_point_zero_i128),
                roc_ops,
            );
        } else if (base.num <= 0) {
            roc_ops.crash("Decimal power is undefined for non-positive base and fractional exponent!");
        } else {
            const log_base = decLnPositive(base, roc_ops);
            const scaled_exponent = RocDec.mul(log_base, exponent, roc_ops);
            return decExp(scaled_exponent, roc_ops);
        }
    }

    pub fn sqrt(
        self: RocDec,
        roc_ops: *RocOps,
    ) RocDec {
        // sqrt(-n) is an error
        if (self.num < 0) {
            roc_ops.crash("Decimal square root of a negative number!");
        }

        return decSqrtNonNegative(self);
    }

    pub fn mul(
        self: RocDec,
        other: RocDec,
        roc_ops: *RocOps,
    ) RocDec {
        const answer = @call(.always_inline, RocDec.mulWithOverflow, .{ self, other });

        if (answer.has_overflowed) {
            roc_ops.crash("Decimal multiplication overflowed!");
        } else {
            return answer.value;
        }
    }

    pub fn div(
        self: RocDec,
        other: RocDec,
        roc_ops: *RocOps,
    ) RocDec {
        const numerator_i128 = self.num;
        const denominator_i128 = other.num;

        // (n / 0) is an error
        if (denominator_i128 == 0) {
            roc_ops.crash("Decimal division by 0!");
        }

        // (0 / n) is always 0
        if (numerator_i128 == 0) {
            return RocDec{ .num = 0 };
        }

        // If they're both negative, or if neither is negative, the final answer
        // is positive or zero. If one is negative and the denominator isn't, the
        // final answer is negative (or zero, in which case final sign won't matter).
        //
        // It's important that we do this in terms of negatives, because doing
        // it in terms of positives can cause bugs when one is zero.
        const is_answer_negative = (numerator_i128 < 0) != (denominator_i128 < 0);

        // Keep the sign separate while calculating with unsigned magnitudes.
        // The magnitude of minInt(i128) is 2^127, which fits in u128 even though
        // it does not fit in a positive i128.
        const numerator_u128 = @abs(numerator_i128);
        const denominator_u128 = @abs(denominator_i128);

        const numerator_u256: U256 = mul_u128(numerator_u128, comptime math.pow(u128, 10, decimal_places));
        const answer = i128h.udiv_u256_by_u128(numerator_u256.hi, numerator_u256.lo, denominator_u128) orelse
            roc_ops.crash("Decimal division overflow!");

        if (is_answer_negative) {
            const negative_limit = i128h.shl(@as(u128, 1), 127);
            if (answer > negative_limit) {
                roc_ops.crash("Decimal division overflow!");
            }

            return RocDec{ .num = @bitCast(0 -% answer) };
        } else {
            if (answer > @as(u128, @intCast(math.maxInt(i128)))) {
                roc_ops.crash("Decimal division overflow!");
            }

            return RocDec{ .num = @intCast(answer) };
        }
    }

    pub fn log(self: RocDec, roc_ops: *RocOps) RocDec {
        return decLnPositive(self, roc_ops);
    }

    pub fn sin(self: RocDec) RocDec {
        return decSinCos(self).sin;
    }

    pub fn cos(self: RocDec) RocDec {
        return decSinCos(self).cos;
    }

    pub fn tan(self: RocDec, roc_ops: *RocOps) RocDec {
        const pair = decSinCos(self);
        return RocDec.div(pair.sin, pair.cos, roc_ops);
    }

    pub fn asin(self: RocDec, roc_ops: *RocOps) RocDec {
        if (self.num > RocDec.one_point_zero.num or self.num < RocDec.neg_one_point_zero.num) {
            roc_ops.crash("Decimal asin input is outside [-1, 1]!");
        }
        if (self.num == RocDec.one_point_zero.num) return RocDec.half_pi;
        if (self.num == RocDec.neg_one_point_zero.num) return RocDec{ .num = -RocDec.half_pi.num };

        const squared = RocDec.mul(self, self, roc_ops);
        const complement = RocDec.sub(RocDec.one_point_zero, squared, roc_ops);
        const denominator = RocDec.sqrt(complement, roc_ops);
        return RocDec.atan(RocDec.div(self, denominator, roc_ops), roc_ops);
    }

    pub fn acos(self: RocDec, roc_ops: *RocOps) RocDec {
        return RocDec.sub(RocDec.half_pi, RocDec.asin(self, roc_ops), roc_ops);
    }

    /// Vectoring CORDIC on jointly normalized integer coordinates. No division,
    /// floating conversion, or overflowing negation (including Dec.lowest).
    pub fn atan2(y_arg: RocDec, x_arg: RocDec, _: *RocOps) RocDec {
        if (y_arg.num == 0) return .{ .num = if (x_arg.num < 0) RocDec.pi.num else 0 };
        if (x_arg.num == 0) return .{ .num = if (y_arg.num < 0) -RocDec.half_pi.num else RocDec.half_pi.num };
        const ax: u128 = @abs(x_arg.num);
        const ay: u128 = @abs(y_arg.num);
        // Put the largest magnitude's leading bit at bit 120. This leaves
        // ample CORDIC growth headroom and over 60 guard bits below Dec's
        // angular precision, even for the smallest nonzero coordinates.
        const leading = @clz(@max(ax, ay));
        var x: i128 = undefined;
        var y: i128 = undefined;
        if (leading >= 7) {
            const shift: u7 = @intCast(leading - 7);
            x = @intCast(ax << shift);
            y = @intCast(ay << shift);
        } else {
            const shift: u7 = @intCast(7 - leading);
            x = @intCast(ax >> shift);
            y = @intCast(ay >> shift);
        }
        var angle: i128 = 0;
        for (dec_cordic_atan, 0..) |step, i| {
            if (y == 0) break;
            const shift: u7 = @intCast(i);
            const dx = i128h.shr_i128(x, shift);
            const dy = i128h.shr_i128(y, shift);
            if (y > 0) {
                x += dy;
                y -= dx;
                angle += step;
            } else {
                x -= dy;
                y += dx;
                angle -= step;
            }
        }
        if (x_arg.num < 0) angle = RocDec.pi.num - angle;
        return .{ .num = if (y_arg.num < 0) -angle else angle };
    }

    pub fn atan(self: RocDec, roc_ops: *RocOps) RocDec {
        if (self.num > RocDec.one_point_zero.num) {
            const reciprocal = RocDec.div(RocDec.one_point_zero, self, roc_ops);
            return RocDec.sub(RocDec.half_pi, decAtanReduced(reciprocal), roc_ops);
        }
        if (self.num < RocDec.neg_one_point_zero.num) {
            const reciprocal = RocDec.div(RocDec.one_point_zero, self, roc_ops);
            return RocDec.sub(RocDec{ .num = -RocDec.half_pi.num }, decAtanReduced(reciprocal), roc_ops);
        }
        return decAtanReduced(self);
    }

    pub fn rem(
        self: RocDec,
        other: RocDec,
        roc_ops: *RocOps,
    ) RocDec {
        // (n % 0) is an error
        if (other.num == 0) {
            roc_ops.crash("Decimal remainder by 0!");
        }

        // For Dec, remainder is straightforward since both operands have the same scaling factor
        return RocDec{ .num = i128h.rem_i128(self.num, other.num) };
    }

    pub fn mod(
        self: RocDec,
        other: RocDec,
        roc_ops: *RocOps,
    ) RocDec {
        // (n % 0) is an error
        if (other.num == 0) {
            roc_ops.crash("Decimal modulo by 0!");
        }

        // Both operands share the same scaling factor, so the truncated
        // remainder of the raw values is the truncated remainder of the Decs.
        const remainder = i128h.rem_i128(self.num, other.num);
        if (remainder == 0) {
            return RocDec{ .num = 0 };
        }

        // Modulo carries the sign of the divisor: when the truncated remainder
        // has the opposite sign, shift it by the divisor to flip its sign.
        if ((remainder > 0) != (other.num > 0)) {
            return RocDec{ .num = remainder +% other.num };
        }
        return RocDec{ .num = remainder };
    }
};

const dec_cordic_k = RocDec{ .num = 607252935008881256 };

const dec_cordic_atan = [_]i128{
    785398163397448309,
    463647609000806116,
    244978663126864154,
    124354994546761435,
    62418809995957348,
    31239833430268276,
    15623728620476830,
    7812341060101111,
    3906230131966971,
    1953122516478818,
    976562189559319,
    488281211194898,
    244140620149361,
    122070311893670,
    61035156174208,
    30517578115526,
    15258789061315,
    7629394531101,
    3814697265606,
    1907348632810,
    953674316405,
    476837158203,
    238418579101,
    119209289550,
    59604644775,
    29802322387,
    14901161193,
    7450580596,
    3725290298,
    1862645149,
    931322574,
    465661287,
    232830643,
    116415321,
    58207660,
    29103830,
    14551915,
    7275957,
    3637978,
    1818989,
    909494,
    454747,
    227373,
    113686,
    56843,
    28421,
    14210,
    7105,
    3552,
    1776,
    888,
    444,
    222,
    111,
    55,
    27,
    13,
    6,
    3,
    1,
    0,
    0,
    0,
    0,
};

const DecSinCos = struct {
    sin: RocDec,
    cos: RocDec,
};

fn decSqrtNonNegative(value: RocDec) RocDec {
    const raw: u128 = @intCast(value.num);
    const scaled = mul_u128(raw, @as(u128, @intCast(RocDec.one_point_zero_i128)));
    const root = intSqrtU256(scaled);
    return RocDec{ .num = @intCast(root) };
}

fn intSqrtU256(value: U256) u128 {
    var low: u128 = 0;
    var high: u128 = @intCast(math.maxInt(i128));
    var answer: u128 = 0;

    while (low <= high) {
        const mid = low + i128h.shr(high - low, 1);
        const square = mul_u128(mid, mid);

        if (u256Le(square, value)) {
            answer = mid;
            low = mid + 1;
        } else if (mid == 0) {
            break;
        } else {
            high = mid - 1;
        }
    }

    return answer;
}

fn u256Le(lhs: U256, rhs: U256) bool {
    return lhs.hi < rhs.hi or (lhs.hi == rhs.hi and lhs.lo <= rhs.lo);
}

fn decLnPositive(value: RocDec, roc_ops: *RocOps) RocDec {
    if (value.num <= 0) {
        roc_ops.crash("Decimal log is undefined for non-positive input!");
    }

    var reduced = value;
    var power_of_two: i128 = 0;
    while (reduced.num >= RocDec.two_point_zero.num) {
        reduced = RocDec.div(reduced, RocDec.two_point_zero, roc_ops);
        power_of_two += 1;
    }
    while (reduced.num < RocDec.one_point_zero.num) {
        reduced = RocDec.mul(reduced, RocDec.two_point_zero, roc_ops);
        power_of_two -= 1;
    }

    const numerator = RocDec.sub(reduced, RocDec.one_point_zero, roc_ops);
    const denominator = RocDec.add(reduced, RocDec.one_point_zero, roc_ops);
    const z = RocDec.div(numerator, denominator, roc_ops);
    const z_squared = RocDec.mul(z, z, roc_ops);

    var term = z;
    var sum = RocDec{ .num = 0 };
    var divisor: i128 = 1;
    while (term.num != 0) {
        const divisor_dec = RocDec.fromWholeInt(divisor).?;
        const next = RocDec.div(term, divisor_dec, roc_ops);
        if (next.num == 0) break;
        sum = RocDec.add(sum, next, roc_ops);
        term = RocDec.mul(term, z_squared, roc_ops);
        divisor += 2;
    }

    var result = RocDec.mul(RocDec.two_point_zero, sum, roc_ops);
    if (power_of_two != 0) {
        const power_dec = RocDec.fromWholeInt(power_of_two).?;
        const correction = RocDec.mul(power_dec, RocDec.ln2, roc_ops);
        result = RocDec.add(result, correction, roc_ops);
    }
    return result;
}

fn decExp(value: RocDec, roc_ops: *RocOps) RocDec {
    const quotient = RocDec.div(value, RocDec.ln2, roc_ops);
    const whole_quotient = RocDec.trunc(quotient, roc_ops);
    const exponent = whole_quotient.toWholeInt();
    const reduced = RocDec.sub(value, RocDec.mul(whole_quotient, RocDec.ln2, roc_ops), roc_ops);
    return decScaleByPowerOfTwo(decExpReduced(reduced, roc_ops), exponent, roc_ops);
}

fn decExpReduced(value: RocDec, roc_ops: *RocOps) RocDec {
    var sum = RocDec.one_point_zero;
    var term = RocDec.one_point_zero;
    var divisor: i128 = 1;

    while (true) {
        const divisor_dec = RocDec.fromWholeInt(divisor).?;
        const next = RocDec.div(RocDec.mul(term, value, roc_ops), divisor_dec, roc_ops);
        if (next.num == 0) break;
        sum = RocDec.add(sum, next, roc_ops);
        term = next;
        divisor += 1;
    }

    return sum;
}

fn decScaleByPowerOfTwo(value: RocDec, exponent: i128, roc_ops: *RocOps) RocDec {
    var result = value;
    var remaining = exponent;
    while (remaining > 0) {
        result = RocDec.mul(result, RocDec.two_point_zero, roc_ops);
        remaining -= 1;
    }
    while (remaining < 0 and result.num != 0) {
        result = RocDec.div(result, RocDec.two_point_zero, roc_ops);
        remaining += 1;
    }
    return result;
}

/// `2^257 / (pi * 10^18)`, truncated to an integer and split into its high and
/// low 128 bits. A magnitude in attos times this constant is the angle measured
/// in quarter turns (`x / (pi/2)`) with 256 fraction bits. Truncating the
/// constant errs by under `2^-129` quarter turns over the whole Dec range.
const dec_quarter_turns_per_atto_hi: u128 = 0xbbe5a1480eec5abfd;
const dec_quarter_turns_per_atto_lo: u128 = 0xcdf0c24f3961c8d69ea841066b15a84c;

/// `pi/2 * 10^18 * 2^64`, rounded to the nearest integer: one quarter turn in
/// attos with 64 extra fraction bits.
const dec_attos_per_quarter_turn_q64: u128 = 0x15cc96efd11924eb3b37e5fc72b895fe;

/// Sine and cosine of a Dec angle. The angle is reduced exactly: it is
/// converted to quarter turns with a 256-bit-precise `2/pi`, rounded to the
/// nearest quarter turn, and the remainder (at most an eighth of a turn) is
/// converted back to attos. Reducing modulo the 18-place `Dec.tau` instead
/// would err by about `1.5e-19` per radian of input, which grows past the
/// 18th place well inside the Dec range.
fn decSinCos(value: RocDec) DecSinCos {
    const magnitude: u128 = @abs(value.num);

    // magnitude * 2/pi as integer quarter turns plus a 128-bit fraction. The
    // dropped low product word only lowers the fraction by under 2^-128.
    const high = mul_u128(magnitude, dec_quarter_turns_per_atto_hi);
    const low = mul_u128(magnitude, dec_quarter_turns_per_atto_lo);
    const fraction_sum = @addWithOverflow(high.lo, low.hi);
    const whole_turns_low: u2 = @truncate(high.hi +% @as(u128, fraction_sum[1]));

    // Reading the fraction as signed rounds to the nearest quarter turn: a
    // fraction of at least one half becomes the negative distance to the next.
    const centered: i128 = @bitCast(fraction_sum[0]);
    const quadrant: u2 = whole_turns_low +% @intFromBool(centered < 0);

    const scaled = mul_u128(@abs(centered), dec_attos_per_quarter_turn_q64);
    const reduced_magnitude: i128 = @intCast(i128h.shr(scaled.hi, 64) + (i128h.shr(scaled.hi, 63) & 1));
    const reduced = RocDec{ .num = if (centered < 0) -reduced_magnitude else reduced_magnitude };

    const pair = decCordicSinCos(reduced);
    var result: DecSinCos = switch (quadrant) {
        0 => pair,
        1 => .{ .sin = pair.cos, .cos = .{ .num = -pair.sin.num } },
        2 => .{ .sin = .{ .num = -pair.sin.num }, .cos = .{ .num = -pair.cos.num } },
        3 => .{ .sin = .{ .num = -pair.cos.num }, .cos = pair.sin },
    };
    if (value.num < 0) result.sin.num = -result.sin.num;
    return result;
}

fn decCordicSinCos(angle: RocDec) DecSinCos {
    var x = dec_cordic_k.num;
    var y: i128 = 0;
    var z = angle.num;

    for (dec_cordic_atan, 0..) |atan_step, i| {
        const shift: u7 = @intCast(i);
        const x_shift = i128h.shr_i128(x, shift);
        const y_shift = i128h.shr_i128(y, shift);
        if (z >= 0) {
            x -= y_shift;
            y += x_shift;
            z -= atan_step;
        } else {
            x += y_shift;
            y -= x_shift;
            z += atan_step;
        }
    }

    return .{
        .sin = RocDec{ .num = y },
        .cos = RocDec{ .num = x },
    };
}

fn decAtanReduced(value: RocDec) RocDec {
    var x = RocDec.one_point_zero.num;
    var y = value.num;
    var z: i128 = 0;

    for (dec_cordic_atan, 0..) |atan_step, i| {
        if (y == 0) break;

        const shift: u7 = @intCast(i);
        const x_shift = i128h.shr_i128(x, shift);
        const y_shift = i128h.shr_i128(y, shift);
        if (y > 0) {
            x += y_shift;
            y -= x_shift;
            z += atan_step;
        } else {
            x -= y_shift;
            y += x_shift;
            z -= atan_step;
        }
    }

    return RocDec{ .num = z };
}

fn mul_and_decimalize(a: u128, b: u128) WithOverflow(u128) {
    const answer_u256 = mul_u128(a, b);

    var lhs_hi = answer_u256.hi;
    var lhs_lo = answer_u256.lo;

    // For P = a*b <= 2^254 and S = 10^18, floor(P/S) equals
    // floor((P+1)*floor(2^315/S)/2^315). The reciprocal's downward error
    // is less than (P+1)/2^315 < 1/S, so adding 1 preserves the exact quotient.
    // This avoids a general wide division without sacrificing any precision.

    // Add 1.
    // Magnitudes are at most 2^127, so the product plus one fits in 256 bits.
    var answer = @addWithOverflow(lhs_lo, 1);
    lhs_lo = answer[0];
    var overflowed = answer[1];
    lhs_hi = blk: {
        if (overflowed == 1) {
            break :blk lhs_hi + 1;
        } else {
            break :blk lhs_hi + 0;
        }
    };

    // This needs to do multiplication in a way that expands,
    // since we throw away 315 bits we care only about the higher end, not lower.
    // So like need to do high low mult with 2 U256's and then bitshift.
    // I bet this has a lot of room for multiplication optimization.
    const rhs_hi: u128 = 0x9392ee8e921d5d073aff322e62439fcf;
    const rhs_lo: u128 = 0x32d7f344649470f90cac0c573bf9e1b5;

    const ea = mul_u128(lhs_lo, rhs_lo);
    const gf = mul_u128(lhs_hi, rhs_lo);
    const jh = mul_u128(lhs_lo, rhs_hi);
    const lk = mul_u128(lhs_hi, rhs_hi);

    const e = ea.hi;
    // const _a = ea.lo;

    const g = gf.hi;
    const f = gf.lo;

    const j = jh.hi;
    const h = jh.lo;

    const l = lk.hi;
    const k = lk.lo;

    // b = e + f + h
    answer = @addWithOverflow(e, f);
    const e_plus_f = answer[0];
    overflowed = answer[1];
    var b_carry1: u128 = undefined;
    if (overflowed == 1) {
        b_carry1 = 1;
    } else {
        b_carry1 = 0;
    }

    answer = @addWithOverflow(e_plus_f, h);
    overflowed = answer[1];
    var b_carry2: u128 = undefined;
    if (overflowed == 1) {
        b_carry2 = 1;
    } else {
        b_carry2 = 0;
    }

    // c = carry + g + j + k // it doesn't say +k but I think it should be?
    answer = @addWithOverflow(g, j);
    const g_plus_j = answer[0];
    overflowed = answer[1];
    var c_carry1: u128 = undefined;
    if (overflowed == 1) {
        c_carry1 = 1;
    } else {
        c_carry1 = 0;
    }

    answer = @addWithOverflow(g_plus_j, k);
    const g_plus_j_plus_k = answer[0];
    overflowed = answer[1];
    var c_carry2: u128 = undefined;
    if (overflowed == 1) {
        c_carry2 = 1;
    } else {
        c_carry2 = 0;
    }

    answer = @addWithOverflow(g_plus_j_plus_k, b_carry1);
    const c_without_bcarry2 = answer[0];
    overflowed = answer[1];
    var c_carry3: u128 = undefined;
    if (overflowed == 1) {
        c_carry3 = 1;
    } else {
        c_carry3 = 0;
    }

    answer = @addWithOverflow(c_without_bcarry2, b_carry2);
    const c = answer[0];
    overflowed = answer[1];
    var c_carry4: u128 = undefined;
    if (overflowed == 1) {
        c_carry4 = 1;
    } else {
        c_carry4 = 0;
    }

    // d = carry + l
    answer = @addWithOverflow(l, c_carry1);
    overflowed = answer[1];
    answer = @addWithOverflow(answer[0], c_carry2);
    overflowed = overflowed | answer[1];
    answer = @addWithOverflow(answer[0], c_carry3);
    overflowed = overflowed | answer[1];
    answer = @addWithOverflow(answer[0], c_carry4);
    overflowed = overflowed | answer[1];
    const d = answer[0];

    // Final 512bit value is d, c, b, a
    // need to right shift 315 times
    // 315 - 256 is 59. So shift c right 59 times.
    // d takes up the higher space above c, so shift it left by (128 - 59 = 69).

    // The upper 69 bits must be zero for the quotient to fit in u128.
    // The caller checks the sign-dependent i128 bound after rescaling.
    const d_high_bits = i128h.shr(d, 59);
    const shifted = i128h.shr(c, 59) | i128h.shl(d, 69);
    const has_overflowed = overflowed != 0 or d_high_bits != 0;
    return .{
        .value = shifted,
        .has_overflowed = has_overflowed,
    };
}

const testing = std.testing;
const expectEqual = testing.expectEqual;
const expectEqualSlices = std.testing.expectEqualSlices;

// exports

/// Parse a Dec from the longest Dec token at the start of `bytes`.
///
/// A Dec token is `sign? (D+ | D+ . D* | . D+) (e sign? D (_? D)*)?` with `_`
/// only between digits. A matched token that is not exactly representable as a
/// Dec (out of range, or more fractional precision than Dec has) reports
/// `prefix_parse_out_of_range`, exactly as `from_str` of that token fails.
pub fn parsePrefix(bytes: []const u8) NumPrefixParseResult(i128) {
    const consumed = decimal_parse.prefixLen(bytes, .dec);
    if (consumed == 0) {
        return .{ .value = 0, .consumed = 0, .errorcode = prefix_parse_not_a_number };
    }
    if (RocDec.fromNonemptySlice(bytes[0..consumed])) |dec| {
        return .{ .value = dec.num, .consumed = consumed, .errorcode = 0 };
    }
    return .{ .value = 0, .consumed = consumed, .errorcode = prefix_parse_out_of_range };
}

/// C ABI parse wrapper. Returns errorcode 0 with the scaled i128 on success, or
/// errorcode 1 with value 0 for any invalid or out-of-range decimal string.
pub fn fromStr(arg: RocStr) callconv(.c) NumParseResult(i128) {
    if (@call(.always_inline, RocDec.fromStr, .{arg})) |dec| {
        return .{ .errorcode = 0, .value = dec.num };
    } else {
        return .{ .errorcode = 1, .value = 0 };
    }
}

/// C ABI allocator-backed string wrapper for Dec formatting.
pub fn to_str(
    arg: RocDec,
    roc_ops: *RocOps,
) callconv(.c) RocStr {
    return @call(.always_inline, RocDec.to_str, .{ arg, roc_ops });
}

/// C ABI conversion wrapper from Dec to f64.
pub fn toF64(arg: RocDec) callconv(.c) f64 {
    return @call(.always_inline, RocDec.toF64, .{arg});
}

/// Convert Dec to F32 (lossy conversion)
pub fn toF32(arg: RocDec) callconv(.c) f32 {
    return scaledI128ToFloat(f32, arg.num);
}

/// Convert Dec to F32 with range check - returns null if out of range
pub fn toF32Try(arg: RocDec) ?f32 {
    return toF32(arg);
}

/// Convert Dec to integer by truncating the fractional part (wrapping on overflow)
pub fn toIntWrap(comptime T: type, arg: RocDec) T {
    // Divide by one_point_zero_i128 to get the integer part
    const whole_part = i128h.divTrunc_i128(arg.num, RocDec.one_point_zero_i128);
    // Truncate to the target type (wrapping)
    // First cast the i128 to u128, then truncate to the target size, then cast back to T if needed
    const as_u128: u128 = @bitCast(whole_part);
    const truncated = @as(@Int(.unsigned, @bitSizeOf(T)), @truncate(as_u128));
    return @bitCast(truncated);
}

/// Convert Dec to integer by truncating the fractional part (returns null if out of range)
pub fn toIntTry(comptime T: type, arg: RocDec) ?T {
    // Divide by one_point_zero_i128 to get the integer part
    const whole_part = i128h.divTrunc_i128(arg.num, RocDec.one_point_zero_i128);
    // Check if it fits in the target type
    if (whole_part < math.minInt(T) or whole_part > math.maxInt(T)) {
        return null;
    }
    return @intCast(whole_part);
}

/// C ABI conversion wrapper from u64 to Dec. Every u64 value fits in Dec.
pub fn fromU64C(arg: u64) callconv(.c) i128 {
    return @call(.always_inline, RocDec.fromU64, .{arg}).toI128();
}

/// C ABI wrapper that returns the raw scaled i128 backing a Dec.
pub fn toI128(arg: RocDec) callconv(.c) i128 {
    return @call(.always_inline, RocDec.toI128, .{arg});
}

/// C ABI division wrapper. Crashes through RocOps on division by zero or
/// overflow and otherwise returns the scaled i128 result.
pub fn divC(
    arg1: RocDec,
    arg2: RocDec,
    roc_ops: *RocOps,
) callconv(.c) i128 {
    return @call(.always_inline, RocDec.div, .{ arg1, arg2, roc_ops }).num;
}

/// Truncating division: divide and truncate to the nearest integer toward zero.
pub fn divTruncC(
    arg1: RocDec,
    arg2: RocDec,
    roc_ops: *RocOps,
) callconv(.c) i128 {
    const quotient = @call(.always_inline, RocDec.div, .{ arg1, arg2, roc_ops });
    return @call(.always_inline, RocDec.trunc, .{ quotient, roc_ops }).num;
}

/// C ABI truncated-remainder wrapper. The result carries the sign of the
/// dividend. Crashes through RocOps on a zero divisor.
pub fn remC(
    arg1: RocDec,
    arg2: RocDec,
    roc_ops: *RocOps,
) callconv(.c) i128 {
    return @call(.always_inline, RocDec.rem, .{ arg1, arg2, roc_ops }).num;
}

/// C ABI modulo wrapper. The result carries the sign of the divisor. Crashes
/// through RocOps on a zero divisor.
pub fn modC(
    arg1: RocDec,
    arg2: RocDec,
    roc_ops: *RocOps,
) callconv(.c) i128 {
    return @call(.always_inline, RocDec.mod, .{ arg1, arg2, roc_ops }).num;
}

/// C ABI power wrapper. Domain errors, division by zero, and overflow crash
/// through RocOps.
pub fn powC(
    arg1: RocDec,
    arg2: RocDec,
    roc_ops: *RocOps,
) callconv(.c) i128 {
    return @call(.always_inline, RocDec.pow, .{ arg1, arg2, roc_ops }).num;
}

/// C ABI square-root wrapper. Negative inputs and overflow crash through
/// RocOps.
pub fn sqrtC(
    arg: RocDec,
    roc_ops: *RocOps,
) callconv(.c) i128 {
    return @call(.always_inline, RocDec.sqrt, .{ arg, roc_ops }).num;
}

/// C ABI sine wrapper returning the scaled i128 result.
pub fn sinC(arg: RocDec, _: *RocOps) callconv(.c) i128 {
    return @call(.always_inline, RocDec.sin, .{arg}).num;
}

/// C ABI cosine wrapper returning the scaled i128 result.
pub fn cosC(arg: RocDec, _: *RocOps) callconv(.c) i128 {
    return @call(.always_inline, RocDec.cos, .{arg}).num;
}

/// C ABI tangent wrapper. Division by zero or overflow crashes through RocOps.
pub fn tanC(arg: RocDec, roc_ops: *RocOps) callconv(.c) i128 {
    return @call(.always_inline, RocDec.tan, .{ arg, roc_ops }).num;
}

/// C ABI arcsine wrapper. Inputs outside [-1, 1] and arithmetic failures crash
/// through RocOps.
pub fn asinC(arg: RocDec, roc_ops: *RocOps) callconv(.c) i128 {
    return @call(.always_inline, RocDec.asin, .{ arg, roc_ops }).num;
}

/// C ABI arccosine wrapper. Inputs outside [-1, 1] and arithmetic failures
/// crash through RocOps.
pub fn acosC(arg: RocDec, roc_ops: *RocOps) callconv(.c) i128 {
    return @call(.always_inline, RocDec.acos, .{ arg, roc_ops }).num;
}

/// C ABI arctangent wrapper returning the scaled i128 result. Arithmetic
/// failures crash through RocOps.
pub fn atanC(arg: RocDec, roc_ops: *RocOps) callconv(.c) i128 {
    return @call(.always_inline, RocDec.atan, .{ arg, roc_ops }).num;
}

/// C ABI two-coordinate arctangent, in (y, x) order.
pub fn atan2C(y: RocDec, x: RocDec, roc_ops: *RocOps) callconv(.c) i128 {
    return RocDec.atan2(y, x, roc_ops).num;
}

/// C ABI multiplication wrapper that crashes through RocOps on overflow.
pub fn mulOrPanicC(
    arg1: RocDec,
    arg2: RocDec,
    roc_ops: *RocOps,
) callconv(.c) RocDec {
    return @call(.always_inline, RocDec.mul, .{ arg1, arg2, roc_ops });
}

/// C ABI multiplication wrapper that saturates after fixed-point rescaling.
pub fn mulSaturatedC(arg1: RocDec, arg2: RocDec, _: *RocOps) callconv(.c) RocDec {
    return arg1.mulSaturated(arg2);
}

fn expectRocDecConstant(actual: RocDec, expected_text: []const u8) error{ InvalidExpectedDecimal, TestExpectedEqual }!void {
    const expected = RocDec.fromNonemptySlice(expected_text) orelse return error.InvalidExpectedDecimal;
    try std.testing.expectEqual(expected, actual);

    var buf: [RocDec.max_str_length]u8 = undefined;
    try std.testing.expectEqualStrings(expected_text, actual.format_to_buf(&buf));
}

test "math constants use fixed-point std.math values" {
    try expectRocDecConstant(RocDec.e, "2.718281828459045235");
    try expectRocDecConstant(RocDec.pi, "3.141592653589793238");
    try expectRocDecConstant(RocDec.tau, "6.283185307179586476");
    try expectRocDecConstant(RocDec.half_pi, "1.570796326794896619");
    try expectRocDecConstant(RocDec.ln2, "0.693147180559945309");
}

test "math constants preserve exact fixed-point relationships" {
    try std.testing.expectEqual(RocDec.pi.num * 2, RocDec.tau.num);
    try std.testing.expectEqual(@divTrunc(RocDec.pi.num, 2), RocDec.half_pi.num);
}

test "fromU64" {
    const dec = RocDec.fromU64(25);

    try std.testing.expectEqual(RocDec{ .num = 25000000000000000000 }, dec);
}

test "Dec converts to F64 with a single rounding" {
    // Converting the attos to F64 and then dividing by 10^18 rounds twice and
    // lands one ULP below these correctly rounded results.
    try std.testing.expectEqual(
        @as(u64, 4648384523032925649),
        @as(u64, @bitCast(toF64(.{ .num = 588136937715748052072 }))),
    );
    try std.testing.expectEqual(
        @as(u64, 4651276074496769445),
        @as(u64, @bitCast(toF64(.{ .num = 916868279749458966999 }))),
    );
    try std.testing.expectEqual(
        @as(u64, 4651276074496769445) | (@as(u64, 1) << 63),
        @as(u64, @bitCast(toF64(.{ .num = -916868279749458966999 }))),
    );
    try std.testing.expectEqual(@as(f64, 0.0), toF64(.{ .num = 0 }));
    try std.testing.expectEqual(@as(f64, 1.0), toF64(RocDec.one_point_zero));
    try std.testing.expectEqual(@as(f64, 1e-18), toF64(.{ .num = 1 }));
    try std.testing.expectEqual(@as(u64, 4909612291065004972) | (@as(u64, 1) << 63), @as(u64, @bitCast(toF64(RocDec.min))));
}

test "Dec converts to F32 directly without a binary64 intermediate" {
    // This exact Dec value lies on the side of an F32 rounding boundary that
    // a Dec -> F64 -> F32 double rounding gets wrong by one F32 ULP.
    try std.testing.expectEqual(
        @as(u32, 0x341c_4fc9),
        @as(u32, @bitCast(toF32(.{ .num = 145576585453 }))),
    );
    try std.testing.expectEqual(
        @as(u32, 0xb41c_4fc9),
        @as(u32, @bitCast(toF32(.{ .num = -145576585453 }))),
    );
}

fn expectParseDecText(text: []const u8, expected: ?i128, roc_ops: *RocOps) error{TestExpectedEqual}!void {
    const roc_str = RocStr.fromSlice(text, roc_ops);
    defer roc_str.decref(roc_ops);

    const expected_dec: ?RocDec = if (expected) |num| .{ .num = num } else null;
    try std.testing.expectEqual(expected_dec, RocDec.fromStr(roc_str));
}

test "fromStr: empty" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.init("", 0, test_env.getOps());
    const dec = RocDec.fromStr(roc_str);

    try std.testing.expectEqual(dec, null);
}

test "fromStr: 0" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.init("0", 1, test_env.getOps());
    const dec = RocDec.fromStr(roc_str);

    try std.testing.expectEqual(RocDec{ .num = 0 }, dec.?);
}

test "fromStr: 123.45" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.init("123.45", 6, test_env.getOps());
    const dec = RocDec.fromStr(roc_str);

    try std.testing.expectEqual(RocDec{ .num = 123450000000000000000 }, dec.?);
}

test "fromStr: decimal exponent notation issue 10550" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Repro for https://github.com/roc-lang/roc/issues/10550.
    try expectParseDecText("2e5", 200_000_000_000_000_000_000_000, test_env.getOps());
    try expectParseDecText("+2E5", 200_000_000_000_000_000_000_000, test_env.getOps());
    try expectParseDecText("2_0e4", 200_000_000_000_000_000_000_000, test_env.getOps());
    try expectParseDecText("1.25e2", 125_000_000_000_000_000_000, test_env.getOps());
    try expectParseDecText("1e-18", 1, test_env.getOps());
    try expectParseDecText("10e-19", 1, test_env.getOps());
    try expectParseDecText("1e-19", null, test_env.getOps());
    try expectParseDecText("0e999999999999999999999999999999999999", 0, test_env.getOps());
    try expectParseDecText("0e-999999999999999999999999999999999999", 0, test_env.getOps());
}

test "fromStr: exponent notation preserves exact Dec boundaries" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    try expectParseDecText("170141183460469231731687303715884105727e-18", std.math.maxInt(i128), test_env.getOps());
    try expectParseDecText("-170141183460469231731687303715884105728e-18", std.math.minInt(i128), test_env.getOps());
    try expectParseDecText("170141183460469231731687303715884105728e-18", null, test_env.getOps());
    try expectParseDecText("-170141183460469231731687303715884105729e-18", null, test_env.getOps());

    try expectParseDecText(
        "0.123456789012345678000000000000000000000000000000000000000000",
        123_456_789_012_345_678,
        test_env.getOps(),
    );
    try expectParseDecText(
        "0.123456789012345678000000000000000000000000000000000000000001",
        null,
        test_env.getOps(),
    );
}

test "fromStr: rejects malformed decimal exponent notation" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    inline for (.{ "e5", ".e5", "2e", "2e+", "2_e5", "2e_5", "2e5_", "2ee5", "2e5.0" }) |text| {
        try expectParseDecText(text, null, test_env.getOps());
    }
}

test "fromStr: .45" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.init(".45", 3, test_env.getOps());
    const dec = RocDec.fromStr(roc_str);

    try std.testing.expectEqual(RocDec{ .num = 450000000000000000 }, dec.?);
}

test "fromStr: -.45" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.init("-.45", 4, test_env.getOps());
    const dec = RocDec.fromStr(roc_str);

    try std.testing.expectEqual(RocDec{ .num = -450000000000000000 }, dec.?);
}

test "fromStr: -0.45" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.init("-0.45", 5, test_env.getOps());
    const dec = RocDec.fromStr(roc_str);

    try std.testing.expectEqual(RocDec{ .num = -450000000000000000 }, dec.?);
}

test "fromStr: -123" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.init("-123", 4, test_env.getOps());
    const dec = RocDec.fromStr(roc_str);

    try std.testing.expectEqual(RocDec{ .num = -123000000000000000000 }, dec.?);
}

test "fromStr: -123.45" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.init("-123.45", 7, test_env.getOps());
    const dec = RocDec.fromStr(roc_str);

    try std.testing.expectEqual(RocDec{ .num = -123450000000000000000 }, dec.?);
}

test "fromStr: abc" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.init("abc", 3, test_env.getOps());
    const dec = RocDec.fromStr(roc_str);

    try std.testing.expectEqual(dec, null);
}

test "fromStr: .123.1" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.init(".123.1", 6, test_env.getOps());
    const dec = RocDec.fromStr(roc_str);

    try std.testing.expectEqual(dec, null);
}

test "to_str: 123.45" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var dec: RocDec = .{ .num = 123450000000000000000 };
    var res_roc_str = dec.to_str(test_env.getOps());

    const res_slice: []const u8 = "123.45"[0..];
    try std.testing.expectEqualSlices(u8, res_slice, res_roc_str.asSlice());
}

test "to_str: -123.45" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var dec: RocDec = .{ .num = -123450000000000000000 };
    var res_roc_str = dec.to_str(test_env.getOps());

    const res_slice: []const u8 = "-123.45"[0..];
    try std.testing.expectEqualSlices(u8, res_slice, res_roc_str.asSlice());
}

test "to_str: 123.0" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var dec: RocDec = .{ .num = 123000000000000000000 };
    var res_roc_str = dec.to_str(test_env.getOps());

    const res_slice: []const u8 = "123.0"[0..];
    try std.testing.expectEqualSlices(u8, res_slice, res_roc_str.asSlice());
}

test "to_str: -123.0" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var dec: RocDec = .{ .num = -123000000000000000000 };
    var res_roc_str = dec.to_str(test_env.getOps());

    const res_slice: []const u8 = "-123.0"[0..];
    try std.testing.expectEqualSlices(u8, res_slice, res_roc_str.asSlice());
}

test "to_str: 0.45" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var dec: RocDec = .{ .num = 450000000000000000 };
    var res_roc_str = dec.to_str(test_env.getOps());

    const res_slice: []const u8 = "0.45"[0..];
    try std.testing.expectEqualSlices(u8, res_slice, res_roc_str.asSlice());
}

test "to_str: -0.45" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var dec: RocDec = .{ .num = -450000000000000000 };
    var res_roc_str = dec.to_str(test_env.getOps());

    const res_slice: []const u8 = "-0.45"[0..];
    try std.testing.expectEqualSlices(u8, res_slice, res_roc_str.asSlice());
}

test "to_str: 0.00045" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var dec: RocDec = .{ .num = 450000000000000 };
    var res_roc_str = dec.to_str(test_env.getOps());

    const res_slice: []const u8 = "0.00045"[0..];
    try std.testing.expectEqualSlices(u8, res_slice, res_roc_str.asSlice());
}

test "to_str: -0.00045" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var dec: RocDec = .{ .num = -450000000000000 };
    var res_roc_str = dec.to_str(test_env.getOps());

    const res_slice: []const u8 = "-0.00045"[0..];
    try std.testing.expectEqualSlices(u8, res_slice, res_roc_str.asSlice());
}

test "to_str: 123.1111111111111 (big str)" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var dec: RocDec = .{ .num = 123111111111111000000 };
    var res_roc_str = dec.to_str(test_env.getOps());
    errdefer res_roc_str.decref(test_env.getOps());
    defer res_roc_str.decref(test_env.getOps());

    const res_slice: []const u8 = "123.111111111111"[0..];
    try std.testing.expectEqualSlices(u8, res_slice, res_roc_str.asSlice());
}

test "to_str: 123.111111111111444444 (max number of decimal places)" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var dec: RocDec = .{ .num = 123111111111111444444 };
    var res_roc_str = dec.to_str(test_env.getOps());
    errdefer res_roc_str.decref(test_env.getOps());
    defer res_roc_str.decref(test_env.getOps());

    const res_slice: []const u8 = "123.111111111111444444"[0..];
    try std.testing.expectEqualSlices(u8, res_slice, res_roc_str.asSlice());
}

test "to_str: 12345678912345678912.111111111111111111 (max number of digits)" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var dec: RocDec = .{ .num = 12345678912345678912111111111111111111 };
    var res_roc_str = dec.to_str(test_env.getOps());
    errdefer res_roc_str.decref(test_env.getOps());
    defer res_roc_str.decref(test_env.getOps());

    const res_slice: []const u8 = "12345678912345678912.111111111111111111"[0..];
    try std.testing.expectEqualSlices(u8, res_slice, res_roc_str.asSlice());
}

test "to_str: std.math.maxInt" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var dec: RocDec = .{ .num = std.math.maxInt(i128) };
    var res_roc_str = dec.to_str(test_env.getOps());
    errdefer res_roc_str.decref(test_env.getOps());
    defer res_roc_str.decref(test_env.getOps());

    const res_slice: []const u8 = "170141183460469231731.687303715884105727"[0..];
    try std.testing.expectEqualSlices(u8, res_slice, res_roc_str.asSlice());
}

test "to_str: std.math.minInt" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var dec: RocDec = .{ .num = std.math.minInt(i128) };
    var res_roc_str = dec.to_str(test_env.getOps());
    errdefer res_roc_str.decref(test_env.getOps());
    defer res_roc_str.decref(test_env.getOps());

    const res_slice: []const u8 = "-170141183460469231731.687303715884105728"[0..];
    try std.testing.expectEqualSlices(u8, res_slice, res_roc_str.asSlice());
}

test "to_str: 0" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var dec: RocDec = .{ .num = 0 };
    var res_roc_str = dec.to_str(test_env.getOps());

    const res_slice: []const u8 = "0.0"[0..];
    try std.testing.expectEqualSlices(u8, res_slice, res_roc_str.asSlice());
}

test "add: 0" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var dec: RocDec = .{ .num = 0 };

    try std.testing.expectEqual(RocDec{ .num = 0 }, dec.add(.{ .num = 0 }, test_env.getOps()));
}

test "sub: 0" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var dec: RocDec = .{ .num = 1 };

    try std.testing.expectEqual(RocDec{ .num = 1 }, dec.sub(.{ .num = 0 }, test_env.getOps()));
}

test "abs: Dec.lowest is out of range" {
    try std.testing.expectError(error.OutOfRange, RocDec.min.abs());
}

test "mul: exact fixed-point oracle across signs, fractions, and bounds" {
    const cases = comptime blk: {
        @setEvalBranchQuota(100_000);
        const scale = RocDec.one_point_zero_i128;
        const min = std.math.minInt(i128);
        const max = std.math.maxInt(i128);
        const inputs = [_]i128{
            min,                                     min + 1,                                min + 2,           @divTrunc(min, 2),     @divTrunc(min, 2) - 1,
            -68056473384187692692500000000000000000, -scale * 5 / 2,                         -scale * 2,        -scale - 1,            -scale,
            -scale + 1,                              -scale / 2,                             -1,                0,                     1,
            scale / 2,                               scale - 1,                              scale,             scale + 1,             scale * 2,
            scale * 5 / 2,                           68056473384187692692500000000000000000, @divTrunc(max, 2), @divTrunc(max, 2) + 1, max - 1,
            max,
        };
        const Case = struct { a: i128, b: i128, value: i128, overflow: bool };
        var result: [inputs.len * inputs.len]Case = undefined;
        var index = 0;
        for (inputs) |a| {
            for (inputs) |b| {
                const exact = @divTrunc(@as(i256, a) * @as(i256, b), scale);
                result[index] = .{
                    .a = a,
                    .b = b,
                    .value = @intCast(std.math.clamp(exact, min, max)),
                    .overflow = exact < min or exact > max,
                };
                index += 1;
            }
        }
        break :blk result;
    };
    for (cases) |case| {
        const actual = RocDec.mulWithOverflow(.{ .num = case.a }, .{ .num = case.b });
        try std.testing.expectEqual(case.overflow, actual.has_overflowed);
        if (!case.overflow) try std.testing.expectEqual(case.value, actual.value.num);
    }
}

test "mul: by 0" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var dec: RocDec = .{ .num = -2 };

    try std.testing.expectEqual(RocDec{ .num = 0 }, dec.mul(.{ .num = 0 }, test_env.getOps()));
}

test "mul: by 1" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var dec: RocDec = RocDec.fromU64(15);

    try std.testing.expectEqual(RocDec.fromU64(15), dec.mul(RocDec.fromU64(1), test_env.getOps()));
}

test "div: 0 / 2" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var dec: RocDec = RocDec.fromU64(0);

    try std.testing.expectEqual(RocDec.fromU64(0), dec.div(RocDec.fromU64(2), test_env.getOps()));
}

// https://github.com/roc-lang/roc/issues/10563
test "div: Dec.lowest / 2" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    try expectRocDecConstant(
        RocDec.min.div(RocDec.fromU64(2), test_env.getOps()),
        "-85070591730234615865.843651857942052864",
    );
}

test "div: Dec.lowest boundary operands" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    try std.testing.expectEqual(RocDec.min, RocDec.min.div(RocDec.one_point_zero, test_env.getOps()));
    try std.testing.expectEqual(RocDec.one_point_zero, RocDec.min.div(RocDec.min, test_env.getOps()));
    try std.testing.expectEqual(RocDec{ .num = 0 }, RocDec.one_point_zero.div(RocDec.min, test_env.getOps()));
    try expectRocDecConstant(
        RocDec.min.div(RocDec.fromWholeInt(-2).?, test_env.getOps()),
        "85070591730234615865.843651857942052864",
    );
    try expectRocDecConstant(
        RocDec.max.div(RocDec.min, test_env.getOps()),
        "-0.999999999999999999",
    );
}

test "div: 8 / 5" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var dec: RocDec = RocDec.fromU64(8);
    const res: RocDec = RocDec.fromStr(RocStr.init("1.6", 3, test_env.getOps())).?;
    try std.testing.expectEqual(res, dec.div(RocDec.fromU64(5), test_env.getOps()));
}

test "div: 10 / 3" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var numerator: RocDec = RocDec.fromU64(10);
    const denom: RocDec = RocDec.fromU64(3);

    var roc_str = RocStr.init("3.333333333333333333", 20, test_env.getOps());
    errdefer roc_str.decref(test_env.getOps());
    defer roc_str.decref(test_env.getOps());

    const res: RocDec = RocDec.fromStr(roc_str).?;

    try std.testing.expectEqual(res, numerator.div(denom, test_env.getOps()));
}

test "div: 341 / 341" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var number1: RocDec = RocDec.fromU64(341);
    const number2: RocDec = RocDec.fromU64(341);
    try std.testing.expectEqual(RocDec.fromU64(1), number1.div(number2, test_env.getOps()));
}

test "div: 342 / 343" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var number1: RocDec = RocDec.fromU64(342);
    const number2: RocDec = RocDec.fromU64(343);
    const roc_str = RocStr.init("0.997084548104956268", 20, test_env.getOps());
    try std.testing.expectEqual(RocDec.fromStr(roc_str), number1.div(number2, test_env.getOps()));
}

test "div: 680 / 340" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var number1: RocDec = RocDec.fromU64(680);
    const number2: RocDec = RocDec.fromU64(340);
    try std.testing.expectEqual(RocDec.fromU64(2), number1.div(number2, test_env.getOps()));
}

test "div: 500 / 1000" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const number1: RocDec = RocDec.fromU64(500);
    const number2: RocDec = RocDec.fromU64(1000);
    const roc_str = RocStr.init("0.5", 3, test_env.getOps());
    try std.testing.expectEqual(RocDec.fromStr(roc_str), number1.div(number2, test_env.getOps()));
}

test "log: 1" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    try std.testing.expectEqual(RocDec.fromU64(0), RocDec.log(RocDec.fromU64(1), test_env.getOps()));
}

test "fract: 0" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.init("0", 1, test_env.getOps());
    var dec = RocDec.fromStr(roc_str).?;

    try std.testing.expectEqual(RocDec{ .num = 0 }, dec.fract());
}

test "fract: 123.45" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.init("123.45", 6, test_env.getOps());
    var dec = RocDec.fromStr(roc_str).?;

    try std.testing.expectEqual(RocDec{ .num = 450000000000000000 }, dec.fract());
}

test "fract: -123.45" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.init("-123.45", 7, test_env.getOps());
    var dec = RocDec.fromStr(roc_str).?;

    try std.testing.expectEqual(RocDec{ .num = -450000000000000000 }, dec.fract());
}

test "fract: -0.00045" {
    const dec: RocDec = .{ .num = -450000000000000 };
    const res = dec.fract();

    try std.testing.expectEqual(dec.num, res.num);
}

test "trunc: 0" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.init("0", 1, test_env.getOps());
    var dec = RocDec.fromStr(roc_str).?;

    try std.testing.expectEqual(RocDec{ .num = 0 }, dec.trunc(test_env.getOps()));
}

test "trunc: 123.45" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.init("123.45", 6, test_env.getOps());
    var dec = RocDec.fromStr(roc_str).?;

    try std.testing.expectEqual(RocDec{ .num = 123000000000000000000 }, dec.trunc(test_env.getOps()));
}

test "trunc: -123.45" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.init("-123.45", 7, test_env.getOps());
    var dec = RocDec.fromStr(roc_str).?;

    try std.testing.expectEqual(RocDec{ .num = -123000000000000000000 }, dec.trunc(test_env.getOps()));
}

test "trunc: -0.00045" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const dec: RocDec = .{ .num = -450000000000000 };
    const res = dec.trunc(test_env.getOps());

    try std.testing.expectEqual(RocDec{ .num = 0 }, res);
}

test "round: 123.45" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.init("123.45", 6, test_env.getOps());
    var dec = RocDec.fromStr(roc_str).?;

    try std.testing.expectEqual(RocDec{ .num = 123000000000000000000 }, dec.round(test_env.getOps()));
}

test "round: -123.45" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.init("-123.45", 7, test_env.getOps());
    var dec = RocDec.fromStr(roc_str).?;

    try std.testing.expectEqual(RocDec{ .num = -123000000000000000000 }, dec.round(test_env.getOps()));
}

test "round: 0.5" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.init("0.5", 3, test_env.getOps());
    var dec = RocDec.fromStr(roc_str).?;

    try std.testing.expectEqual(RocDec.one_point_zero, dec.round(test_env.getOps()));
}

test "round: -0.5" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.init("-0.5", 4, test_env.getOps());
    var dec = RocDec.fromStr(roc_str).?;

    try std.testing.expectEqual(RocDec{ .num = -1000000000000000000 }, dec.round(test_env.getOps()));
}

test "powInt: 3.1 ^ 0" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.init("3.1", 3, test_env.getOps());
    var dec = RocDec.fromStr(roc_str).?;

    try std.testing.expectEqual(RocDec.one_point_zero, dec.powInt(0, test_env.getOps()));
}

test "powInt: 3.1 ^ 1" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.init("3.1", 3, test_env.getOps());
    var dec = RocDec.fromStr(roc_str).?;

    try std.testing.expectEqual(dec, dec.powInt(1, test_env.getOps()));
}

test "powInt: 2 ^ 2" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.init("4", 1, test_env.getOps());
    const dec = RocDec.fromStr(roc_str).?;

    try std.testing.expectEqual(dec, RocDec.two_point_zero.powInt(2, test_env.getOps()));
}

test "pow: 0.5 ^ 2.0" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.init("0.25", 4, test_env.getOps());
    const dec = RocDec.fromStr(roc_str).?;

    try std.testing.expectEqual(dec, RocDec.zero_point_five.pow(RocDec.two_point_zero, test_env.getOps()));
}

fn expectApproxDec(expected: RocDec, actual: RocDec, tolerance: u128) error{TestUnexpectedResult}!void {
    const diff: u128 = @abs(expected.num - actual.num);
    try std.testing.expect(diff <= tolerance);
}

fn decFromText(text: []const u8) error{InvalidExpectedDecimal}!RocDec {
    return RocDec.fromNonemptySlice(text) orelse error.InvalidExpectedDecimal;
}

fn comptimeDecFromText(comptime text: []const u8) RocDec {
    @setEvalBranchQuota(100_000);
    return RocDec.fromNonemptySlice(text) orelse @compileError("invalid Dec fixture: " ++ text);
}

const DecExactUnaryCase = struct {
    input: RocDec,
    expected: RocDec,
};

const DecOracleUnaryOp = enum {
    sin,
    cos,
    tan,
    asin,
    acos,
    atan,
    log,
};

const DecOracleUnaryCase = struct {
    input: RocDec,
    expected: RocDec,
    max_error_raw: u128,
};

const DecOracleBinaryOp = enum {
    pow,
};

const DecOracleBinaryCase = struct {
    lhs: RocDec,
    rhs: RocDec,
    expected: RocDec,
    max_error_raw: u128,
};

fn comptimeDecToF128(comptime dec: RocDec) f128 {
    return @as(f128, @floatFromInt(dec.num)) / @as(f128, @floatFromInt(RocDec.one_point_zero_i128));
}

fn comptimeDecFromF128Trunc(comptime value: f128) RocDec {
    const scaled = value * @as(f128, @floatFromInt(RocDec.one_point_zero_i128));
    if (scaled > @as(f128, @floatFromInt(math.maxInt(i128)))) {
        @compileError("Dec oracle fixture overflowed above max Dec");
    }
    if (scaled < @as(f128, @floatFromInt(math.minInt(i128)))) {
        @compileError("Dec oracle fixture overflowed below min Dec");
    }
    return RocDec{ .num = @intFromFloat(scaled) };
}

fn comptimeSqrtExpected(comptime input: RocDec) RocDec {
    @setEvalBranchQuota(20_000);
    if (input.num < 0) @compileError("sqrt fixture input must be non-negative");

    const scaled = mul_u128(@as(u128, @intCast(input.num)), @as(u128, @intCast(RocDec.one_point_zero_i128)));
    var low: u128 = 0;
    var high: u128 = @intCast(math.maxInt(i128));
    var answer: u128 = 0;

    while (low <= high) {
        const mid = low + ((high - low) / 2);
        const square = mul_u128(mid, mid);
        if (u256Le(square, scaled)) {
            answer = mid;
            low = mid + 1;
        } else if (mid == 0) {
            break;
        } else {
            high = mid - 1;
        }
    }

    return RocDec{ .num = @intCast(answer) };
}

fn buildSqrtSpecCases(comptime input_texts: []const []const u8) [input_texts.len]DecExactUnaryCase {
    var cases: [input_texts.len]DecExactUnaryCase = undefined;
    inline for (input_texts, 0..) |text, i| {
        const input = comptimeDecFromText(text);
        cases[i] = .{
            .input = input,
            .expected = comptimeSqrtExpected(input),
        };
    }
    return cases;
}

fn decUnaryOracle(comptime op: DecOracleUnaryOp, comptime input: RocDec) RocDec {
    const x = comptimeDecToF128(input);
    const expected = switch (op) {
        .sin => @sin(x),
        .cos => @cos(x),
        .tan => @tan(x),
        .asin => math.asin(x),
        .acos => math.acos(x),
        .atan => math.atan(x),
        .log => @log(x),
    };
    return comptimeDecFromF128Trunc(expected);
}

fn buildUnaryOracleCases(
    comptime op: DecOracleUnaryOp,
    comptime input_texts: []const []const u8,
    comptime max_error_raw: u128,
) [input_texts.len]DecOracleUnaryCase {
    var cases: [input_texts.len]DecOracleUnaryCase = undefined;
    inline for (input_texts, 0..) |text, i| {
        const input = comptimeDecFromText(text);
        cases[i] = .{
            .input = input,
            .expected = decUnaryOracle(op, input),
            .max_error_raw = max_error_raw,
        };
    }
    return cases;
}

fn decBinaryOracle(comptime op: DecOracleBinaryOp, comptime lhs: RocDec, comptime rhs: RocDec) RocDec {
    const x = comptimeDecToF128(lhs);
    const y = comptimeDecToF128(rhs);
    const expected = switch (op) {
        .pow => @exp(@log(x) * y),
    };
    return comptimeDecFromF128Trunc(expected);
}

fn buildBinaryOracleCases(
    comptime op: DecOracleBinaryOp,
    comptime input_texts: []const [2][]const u8,
    comptime max_error_raw: u128,
) [input_texts.len]DecOracleBinaryCase {
    var cases: [input_texts.len]DecOracleBinaryCase = undefined;
    inline for (input_texts, 0..) |pair, i| {
        const lhs = comptimeDecFromText(pair[0]);
        const rhs = comptimeDecFromText(pair[1]);
        cases[i] = .{
            .lhs = lhs,
            .rhs = rhs,
            .expected = decBinaryOracle(op, lhs, rhs),
            .max_error_raw = max_error_raw,
        };
    }
    return cases;
}

fn expectDecWithin(expected: RocDec, actual: RocDec, max_error_raw: u128) error{TestUnexpectedResult}!void {
    const diff: u128 = @abs(expected.num - actual.num);
    if (diff > max_error_raw) {
        std.debug.print(
            "expected Dec raw {d}, actual raw {d}, max error {d}, actual error {d}\n",
            .{ expected.num, actual.num, max_error_raw, diff },
        );
        return error.TestUnexpectedResult;
    }
}

const dec_sqrt_spec_cases = buildSqrtSpecCases(&.{
    "0.0",
    "0.000000000000000001",
    "0.25",
    "1.0",
    "1.44",
    "2.0",
    "9.0",
    "12321.0",
});

const dec_sin_oracle_cases = buildUnaryOracleCases(.sin, &.{
    "-6.283185307179586476",
    "-3.141592653589793238",
    "-1.570796326794896619",
    "-0.785398163397448309",
    "-0.5",
    "0.0",
    "0.5",
    "0.785398163397448309",
    "1.570796326794896619",
    "3.141592653589793238",
    "6.283185307179586476",
}, 50_000);

const dec_cos_oracle_cases = buildUnaryOracleCases(.cos, &.{
    "-6.283185307179586476",
    "-3.141592653589793238",
    "-1.570796326794896619",
    "-0.785398163397448309",
    "-0.5",
    "0.0",
    "0.5",
    "0.785398163397448309",
    "1.570796326794896619",
    "3.141592653589793238",
    "6.283185307179586476",
}, 50_000);

const dec_tan_oracle_cases = buildUnaryOracleCases(.tan, &.{
    "-1.0",
    "-0.785398163397448309",
    "-0.5",
    "-0.1",
    "0.0",
    "0.1",
    "0.5",
    "0.785398163397448309",
    "1.0",
}, 150_000);

const dec_asin_oracle_cases = buildUnaryOracleCases(.asin, &.{
    "-1.0",
    "-0.5",
    "-0.1",
    "0.0",
    "0.1",
    "0.5",
    "1.0",
}, 75_000);

const dec_acos_oracle_cases = buildUnaryOracleCases(.acos, &.{
    "-1.0",
    "-0.5",
    "-0.1",
    "0.0",
    "0.1",
    "0.5",
    "1.0",
}, 75_000);

const dec_atan_oracle_cases = buildUnaryOracleCases(.atan, &.{
    "-10.0",
    "-1.0",
    "-0.5",
    "-0.1",
    "0.0",
    "0.1",
    "0.5",
    "1.0",
    "10.0",
}, 75_000);

const dec_log_oracle_cases = buildUnaryOracleCases(.log, &.{
    "0.1",
    "0.5",
    "1.0",
    "2.0",
    "10.0",
    "100.0",
}, 100_000);

const dec_pow_oracle_cases = buildBinaryOracleCases(.pow, &.{
    .{ "0.25", "0.5" },
    .{ "1.5", "2.25" },
    .{ "2.0", "0.5" },
    .{ "4.0", "0.5" },
    .{ "9.0", "0.5" },
    .{ "10.0", "0.5" },
}, 150_000);

test "sqrt: 2.0 truncates to fixed-point precision" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const two = RocDec.two_point_zero;
    const expected = RocDec{ .num = 1414213562373095048 };

    try std.testing.expectEqual(expected, two.sqrt(test_env.getOps()));
}

test "sqrt fixtures match exact fixed-point spec" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    inline for (dec_sqrt_spec_cases) |case| {
        try std.testing.expectEqual(case.expected, case.input.sqrt(test_env.getOps()));
    }
}

test "Dec rem carries sign of dividend; mod carries sign of divisor" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const whole = struct {
        fn dec(n: i128) RocDec {
            return RocDec{ .num = n * RocDec.one_point_zero_i128 };
        }
    }.dec;

    const Case = struct {
        lhs: RocDec,
        rhs: RocDec,
        expected_rem: RocDec,
        expected_mod: RocDec,
    };

    const cases = [_]Case{
        .{ .lhs = whole(7), .rhs = whole(3), .expected_rem = whole(1), .expected_mod = whole(1) },
        .{ .lhs = whole(-7), .rhs = whole(3), .expected_rem = whole(-1), .expected_mod = whole(2) },
        .{ .lhs = whole(7), .rhs = whole(-3), .expected_rem = whole(1), .expected_mod = whole(-2) },
        .{ .lhs = whole(-7), .rhs = whole(-3), .expected_rem = whole(-1), .expected_mod = whole(-1) },
        .{ .lhs = whole(0), .rhs = whole(3), .expected_rem = whole(0), .expected_mod = whole(0) },
        .{ .lhs = whole(6), .rhs = whole(3), .expected_rem = whole(0), .expected_mod = whole(0) },
        .{
            .lhs = RocDec.fromFraction(55, 1),
            .rhs = whole(2),
            .expected_rem = RocDec.fromFraction(15, 1),
            .expected_mod = RocDec.fromFraction(15, 1),
        },
        .{
            .lhs = RocDec.fromFraction(-55, 1),
            .rhs = whole(2),
            .expected_rem = RocDec.fromFraction(-15, 1),
            .expected_mod = RocDec.fromFraction(5, 1),
        },
    };

    for (cases) |case| {
        try std.testing.expectEqual(case.expected_rem.num, remC(case.lhs, case.rhs, test_env.getOps()));
        try std.testing.expectEqual(case.expected_mod.num, modC(case.lhs, case.rhs, test_env.getOps()));
    }
}

test "Dec trig matches f128 oracle envelope" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    inline for (dec_sin_oracle_cases) |case| {
        try expectDecWithin(case.expected, case.input.sin(), case.max_error_raw);
    }
    inline for (dec_cos_oracle_cases) |case| {
        try expectDecWithin(case.expected, case.input.cos(), case.max_error_raw);
    }
    inline for (dec_tan_oracle_cases) |case| {
        try expectDecWithin(case.expected, case.input.tan(test_env.getOps()), case.max_error_raw);
    }
}

test "Dec inverse trig matches f128 oracle envelope" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    inline for (dec_asin_oracle_cases) |case| {
        try expectDecWithin(case.expected, case.input.asin(test_env.getOps()), case.max_error_raw);
    }
    inline for (dec_acos_oracle_cases) |case| {
        try expectDecWithin(case.expected, case.input.acos(test_env.getOps()), case.max_error_raw);
    }
    inline for (dec_atan_oracle_cases) |case| {
        try expectDecWithin(case.expected, case.input.atan(test_env.getOps()), case.max_error_raw);
    }
}

test "Dec log and fractional pow match f128 oracle envelope" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    inline for (dec_log_oracle_cases) |case| {
        try expectDecWithin(case.expected, case.input.log(test_env.getOps()), case.max_error_raw);
    }
    inline for (dec_pow_oracle_cases) |case| {
        try expectDecWithin(case.expected, case.lhs.pow(case.rhs, test_env.getOps()), case.max_error_raw);
    }
}

test "cordic trig identities" {
    const tolerance: u128 = 10_000;

    try expectApproxDec(RocDec{ .num = 0 }, (RocDec{ .num = 0 }).sin(), tolerance);
    try expectApproxDec(RocDec.one_point_zero, (RocDec{ .num = 0 }).cos(), tolerance);
    try expectApproxDec(RocDec.one_point_zero, RocDec.half_pi.sin(), tolerance);
    try expectApproxDec(RocDec{ .num = 0 }, RocDec.half_pi.cos(), tolerance);
}

test "cordic trig range reduction and quadrant signs" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const tolerance: u128 = 20_000;
    const quarter_pi = RocDec{ .num = @divTrunc(RocDec.pi.num, 4) };
    const neg_half_pi = RocDec{ .num = -RocDec.half_pi.num };

    try expectApproxDec(RocDec{ .num = 0 }, RocDec.pi.sin(), tolerance);
    try expectApproxDec(RocDec.neg_one_point_zero, RocDec.pi.cos(), tolerance);
    try expectApproxDec(RocDec{ .num = 0 }, RocDec.tau.sin(), tolerance);
    try expectApproxDec(RocDec.one_point_zero, RocDec.tau.cos(), tolerance);
    try expectApproxDec(RocDec.neg_one_point_zero, neg_half_pi.sin(), tolerance);
    try expectApproxDec(RocDec{ .num = 0 }, neg_half_pi.cos(), tolerance);
    try expectApproxDec(RocDec.one_point_zero, quarter_pi.tan(test_env.getOps()), tolerance);
}

test "Dec sin, cos and tan reduce large angles exactly" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // References from a 200-digit decimal evaluation, rounded to the nearest
    // atto. The large inputs need the exact reduction: modulo the 18-place
    // Dec.tau, sin(10^6) is off by 1.4e-13 and sin(10^20) in its first digit.
    const Case = struct { input: i128, sin: i128, cos: i128, tan: i128 };
    const cases = [_]Case{
        .{ .input = 1000000000000000000, .sin = 841470984807896507, .cos = 540302305868139717, .tan = 1557407724654902231 },
        .{ .input = 3000000000000000000, .sin = 141120008059867222, .cos = -989992496600445457, .tan = -142546543074277805 },
        .{ .input = 4000000000000000000, .sin = -756802495307928251, .cos = -653643620863611915, .tan = 1157821282349577583 },
        .{ .input = 5000000000000000000, .sin = -958924274663138469, .cos = 283662185463226264, .tan = -3380515006246585637 },
        .{ .input = 7000000000000000000, .sin = 656986598718789090, .cos = 753902254343304638, .tan = 871447982724318736 },
        .{ .input = -2000000000000000000, .sin = -909297426825681695, .cos = -416146836547142387, .tan = 2185039863261518992 },
        .{ .input = 1000000000000000000000000, .sin = -349993502171292952, .cos = 936752127533144787, .tan = -373624453987599029 },
        .{ .input = -1000000000000000000000000, .sin = 349993502171292952, .cos = 936752127533144787, .tan = 373624453987599029 },
        .{ .input = 100000000000000000000000000000000000000, .sin = -645251285265780844, .cos = 763970404441728300, .tan = -844602463019884254 },
        .{ .input = 123456789012345678901234567890123456789, .sin = 368335614963361111, .cos = 929692892706813474, .tan = 396190632253783257 },
        .{ .input = math.minInt(i128), .sin = 988229642639096191, .cos = -152977689253708615, .tan = -6459959275500291207 },
        .{ .input = math.maxInt(i128), .sin = -988229642639096190, .cos = -152977689253708616, .tan = 6459959275500291165 },
    };

    const sin_cos_tolerance: u128 = 100;
    for (cases) |case| {
        const input = RocDec{ .num = case.input };
        try expectDecWithin(.{ .num = case.sin }, input.sin(), sin_cos_tolerance);
        try expectDecWithin(.{ .num = case.cos }, input.cos(), sin_cos_tolerance);
        // tan divides by the cosine, which scales the error by up to 1/cos^2.
        const tan_tolerance: u128 = sin_cos_tolerance * 64;
        try expectDecWithin(.{ .num = case.tan }, input.tan(test_env.getOps()), tan_tolerance);
    }
}

test "cordic atan and inverse trig identities" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const tolerance: u128 = 10_000;

    try expectApproxDec(RocDec{ .num = 785398163397448309 }, RocDec.one_point_zero.atan(test_env.getOps()), tolerance);
    try expectApproxDec(RocDec.half_pi, RocDec.one_point_zero.asin(test_env.getOps()), tolerance);
    try expectApproxDec(RocDec{ .num = 0 }, RocDec.one_point_zero.acos(test_env.getOps()), tolerance);
}

test "cordic atan handles negative values and reciprocal reduction" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const tolerance: u128 = 20_000;
    const ten = RocDec.fromU64(10);
    const tenth = RocDec.div(RocDec.one_point_zero, ten, test_env.getOps());
    const atan_ten = ten.atan(test_env.getOps());
    const atan_tenth = tenth.atan(test_env.getOps());

    try expectApproxDec(RocDec{ .num = -785398163397448309 }, RocDec.neg_one_point_zero.atan(test_env.getOps()), tolerance);
    try expectApproxDec(RocDec.half_pi, RocDec.add(atan_ten, atan_tenth, test_env.getOps()), tolerance);
}

test "inverse trig maps back through trig functions" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const tolerance: u128 = 50_000;
    const half = RocDec.zero_point_five;

    try expectApproxDec(half, half.asin(test_env.getOps()).sin(), tolerance);
    try expectApproxDec(half, half.acos(test_env.getOps()).cos(), tolerance);
    try expectApproxDec(RocDec{ .num = -RocDec.half_pi.num }, RocDec.neg_one_point_zero.asin(test_env.getOps()), tolerance);
    try expectApproxDec(RocDec.pi, RocDec.neg_one_point_zero.acos(test_env.getOps()), tolerance);
}

test "fractional pow uses deterministic fixed-point exp ln path" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const four = RocDec.fromU64(4);
    const half = RocDec.zero_point_five;

    try expectApproxDec(RocDec.two_point_zero, four.pow(half, test_env.getOps()), 10_000);
}

test "pow covers integer negative and fractional exponents" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const three = RocDec.fromU64(3);
    const nine = RocDec.fromU64(9);
    const quarter = try decFromText("0.25");
    const neg_three = try decFromText("-3.0");

    try expectRocDecConstant(RocDec.two_point_zero.pow(try decFromText("10.0"), test_env.getOps()), "1024.0");
    try expectRocDecConstant(RocDec.two_point_zero.pow(neg_three, test_env.getOps()), "0.125");
    try expectApproxDec(three, nine.pow(RocDec.zero_point_five, test_env.getOps()), 10_000);
    try expectApproxDec(RocDec.zero_point_five, quarter.pow(RocDec.zero_point_five, test_env.getOps()), 10_000);
}

test "toIntWrap wraps instead of trapping when the whole part exceeds the destination" {
    // A Dec's whole part reaches ~1.7e20, well past i64/u64 range, so every
    // destination width has to wrap rather than trap.
    // Expectations are written as literals rather than derived with the same
    // @truncate/@bitCast the implementation uses, so a regression in that half
    // of toIntWrap cannot move the test along with it.
    // 2e19 as a Dec; 2e19 - 2^64 = 1553255926290448384.
    const big = RocDec{ .num = 20000000000000000000000000000000000000 };
    try std.testing.expectEqual(@as(i128, 20000000000000000000), toIntWrap(i128, big));
    try std.testing.expectEqual(@as(u128, 20000000000000000000), toIntWrap(u128, big));
    try std.testing.expectEqual(@as(u64, 1553255926290448384), toIntWrap(u64, big));
    try std.testing.expectEqual(@as(i64, 1553255926290448384), toIntWrap(i64, big));

    // Negative values wrap the same way.
    const big_neg = RocDec{ .num = -20000000000000000000000000000000000000 };
    try std.testing.expectEqual(@as(i128, -20000000000000000000), toIntWrap(i128, big_neg));

    // Ordinary in-range values are unaffected.
    const fifty_six = RocDec{ .num = 56000000000000000000 };
    try std.testing.expectEqual(@as(u8, 56), toIntWrap(u8, fifty_six));
    try std.testing.expectEqual(@as(i64, 56), toIntWrap(i64, fifty_six));
}

test "Dec atan2 f128 oracle within 64 attos across full coordinate range" {
    var env = TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const Case = struct { x: i128, y: i128, expected: RocDec };
    const cases = comptime blk: {
        @setEvalBranchQuota(2_000_000);
        const inputs = [_]i128{ std.math.minInt(i128), -1_000_000_000_000_000_000, -1, 0, 1, 200_000_000_000_000_000, 1_000_000_000_000_000_000, std.math.maxInt(i128) };
        var result: [inputs.len * inputs.len]Case = undefined;
        var index = 0;
        for (inputs) |x| for (inputs) |y| {
            var angle: f128 = if (x == 0) (if (y == 0) @as(f128, 0) else @as(f128, std.math.pi) / 2) else std.math.atan(@abs(@as(f128, @floatFromInt(y)) / @as(f128, @floatFromInt(x))));
            if (x < 0) angle = std.math.pi - angle;
            if (y < 0) angle = -angle;
            result[index] = .{ .x = x, .y = y, .expected = comptimeDecFromF128Trunc(angle) };
            index += 1;
        };
        break :blk result;
    };
    for (cases) |case| try expectDecWithin(case.expected, RocDec.atan2(.{ .num = case.y }, .{ .num = case.x }, env.getOps()), 64);
    try std.testing.expectEqual(@as(i128, 0), RocDec.atan2(.{ .num = 0 }, .{ .num = 0 }, env.getOps()).num);
    try std.testing.expectEqual(RocDec.pi.num, RocDec.atan2(.{ .num = 0 }, .{ .num = -1 }, env.getOps()).num);
}

fn expectDecPrefixOk(text: []const u8, expected_text: []const u8, consumed: usize) (@import("num.zig").PrefixTestError || error{InvalidExpectedDecimal})!void {
    const result = parsePrefix(text);
    try std.testing.expectEqual(@as(u8, 0), result.errorcode);
    try std.testing.expectEqual(@as(u64, consumed), result.consumed);
    try std.testing.expectEqual(try decFromText(expected_text), RocDec{ .num = result.value });
}

fn expectDecPrefixErr(text: []const u8, errorcode: u8, consumed: usize) @import("num.zig").PrefixTestError!void {
    const result = parsePrefix(text);
    try std.testing.expectEqual(errorcode, result.errorcode);
    try std.testing.expectEqual(@as(u64, consumed), result.consumed);
}

test "parsePrefix Dec mantissa and exponent forms" {
    try expectDecPrefixOk("1.", "1", 2);
    try expectDecPrefixOk("1.x", "1", 2);
    try expectDecPrefixOk("-.5,", "-0.5", 3);
    try expectDecPrefixOk("1.5e3]", "1500", 5);
    try expectDecPrefixOk("2e-1 ", "0.2", 4);
    try expectDecPrefixOk("2e", "2", 1);
    try expectDecPrefixOk("2e+", "2", 1);
    try expectDecPrefixOk("2e-", "2", 1);
    try expectDecPrefixOk("1_000.5_0,", "1000.5", 9);
    try expectDecPrefixOk("1_", "1", 1);
    try expectDecPrefixOk("1._5", "1", 2);
    try expectDecPrefixOk("1.2.3", "1.2", 3);
    try expectDecPrefixOk("1e-18,", "0.000000000000000001", 5);
    try expectDecPrefixOk("0x1", "0", 1);
    try expectDecPrefixOk("170141183460469231731.687303715884105727,", "170141183460469231731.687303715884105727", 40);

    try expectDecPrefixErr("", prefix_parse_not_a_number, 0);
    try expectDecPrefixErr("-", prefix_parse_not_a_number, 0);
    try expectDecPrefixErr(".", prefix_parse_not_a_number, 0);
    try expectDecPrefixErr("inf", prefix_parse_not_a_number, 0);
    try expectDecPrefixErr("nan", prefix_parse_not_a_number, 0);
    try expectDecPrefixErr(" 1", prefix_parse_not_a_number, 0);
}

test "parsePrefix Dec reports inexact and out-of-range tokens as out of range" {
    // A Dec token that is not exactly representable (more than 18 fractional
    // digits of precision) fails `from_str` for a non-range reason. It is still
    // a complete token, so the prefix result is `prefix_parse_out_of_range`.
    try expectDecPrefixErr("0.1234567890123456789,", prefix_parse_out_of_range, 21);
    try expectDecPrefixErr("1e-19,", prefix_parse_out_of_range, 5);
    try expectDecPrefixErr("170141183460469231731.687303715884105728,", prefix_parse_out_of_range, 40);
    try expectDecPrefixErr("1e40", prefix_parse_out_of_range, 4);
}

fn decPrefixLen(bytes: []const u8) usize {
    return decimal_parse.prefixLen(bytes, .dec);
}

fn decWhole(bytes: []const u8) ?i128 {
    if (bytes.len == 0) return null;
    const parsed = RocDec.fromNonemptySlice(bytes) orelse return null;
    return parsed.num;
}

test "parsePrefix Dec properties over generated token compositions" {
    var prng = std.Random.DefaultPrng.init(0x7010_dec0_0001);
    const random = prng.random();
    var buf: [48]u8 = undefined;

    var iteration: usize = 0;
    while (iteration < 20_000) : (iteration += 1) {
        const text = @import("num.zig").prefix_parse_testing.randomText(random, &buf);
        try @import("num.zig").prefix_parse_testing.expectProperties(i128, text, decPrefixLen, parsePrefix, decWhole);
    }
}

test "udiv_u256_by_u128 matches 256-bit division" {
    var prng = std.Random.DefaultPrng.init(0x5eed_dec0);
    const random = prng.random();
    const edge_values = [_]u128{
        1,                        2,                         3,                     10,
        std.math.maxInt(u64) - 1, std.math.maxInt(u64),      @as(u128, 1) << 64,    (@as(u128, 1) << 64) + 1,
        @as(u128, 1) << 127,      std.math.maxInt(u128) - 1, std.math.maxInt(u128), comptime math.pow(u128, 10, RocDec.decimal_places),
    };
    var case: usize = 0;
    while (case < 20_000) : (case += 1) {
        const divisor: u128 = switch (case % 4) {
            0 => edge_values[random.uintLessThan(usize, edge_values.len)],
            1 => random.int(u64) | 1,
            2 => random.int(u128) >> random.uintLessThan(u7, 127),
            else => random.int(u128),
        };
        if (divisor == 0) continue;
        const high: u128 = switch (case % 3) {
            0 => 0,
            1 => random.int(u128) % divisor,
            else => random.int(u128),
        };
        const low: u128 = if (case % 5 == 0) edge_values[random.uintLessThan(usize, edge_values.len)] else random.int(u128);

        const wide = (@as(u256, high) << 128) | low;
        const quotient = wide / divisor;
        const expected: ?u128 = if (quotient > std.math.maxInt(u128)) null else @intCast(quotient);
        try expectEqual(expected, i128h.udiv_u256_by_u128(high, low, divisor));
    }
}
