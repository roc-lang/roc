//! Parser-owned numeric literal data.
//!
//! Numeric syntax is interpreted here, before canonicalization. Later stages
//! consume these facts; they must not parse number token text again.

const std = @import("std");
const builtin = @import("builtin");
const Allocator = std.mem.Allocator;

/// Test-only count of the work spent converting decimal digits to base-256
/// digits, so tests can measure how that work scales: one step per limb
/// update in a direct chunk-by-chunk conversion, plus one step per operand
/// limb handed to big-integer multiplication.
threadlocal var test_decimal_conversion_steps: u64 = 0;

/// Maximum number of bytes a materialized `Num.Numeral` digit list can carry.
/// The checked IR stores these list lengths in `u16` fields.
pub const max_numeral_digit_bytes: usize = 1786;

/// Any nonzero base-10 digit sequence longer than this cannot fit in
/// `max_numeral_digit_bytes` base-256 bytes.
const max_decimal_digits_for_numeral_bytes: u64 = 4300;

/// Index of a parsed numeric literal stored in `NodeStore.numeric_literals`.
pub const Idx = enum(u32) { _ };

/// Source-level numeric token category.
pub const Kind = enum(u8) {
    int,
    frac,
};

/// Deprecated compact suffixes such as `u64` and `dec`.
pub const DeprecatedSuffix = enum(u8) {
    none,
    u8,
    i8,
    u16,
    i16,
    u32,
    i32,
    u64,
    i64,
    u128,
    i128,
    f32,
    f64,
    dec,

    /// Return the modern type name for this deprecated suffix.
    pub fn newTypeName(self: DeprecatedSuffix) ?[]const u8 {
        return switch (self) {
            .none => null,
            .u8 => "U8",
            .i8 => "I8",
            .u16 => "U16",
            .i16 => "I16",
            .u32 => "U32",
            .i32 => "I32",
            .u64 => "U64",
            .i64 => "I64",
            .u128 => "U128",
            .i128 => "I128",
            .f32 => "F32",
            .f64 => "F64",
            .dec => "Dec",
        };
    }

    /// Return the deprecated suffix text as it appears in source.
    pub fn oldText(self: DeprecatedSuffix) ?[]const u8 {
        return switch (self) {
            .none => null,
            .u8 => "u8",
            .i8 => "i8",
            .u16 => "u16",
            .i16 => "i16",
            .u32 => "u32",
            .i32 => "i32",
            .u64 => "u64",
            .i64 => "i64",
            .u128 => "u128",
            .i128 => "i128",
            .f32 => "f32",
            .f64 => "f64",
            .dec => "dec",
        };
    }
};

/// Compact exact integer payload for literals that fit in 128 bits.
pub const IntValue = struct {
    bytes: [16]u8,
    kind: IntKind,

    /// Whether the compact integer payload should be interpreted as signed or unsigned.
    pub const IntKind = enum(u8) {
        i128,
        u128,
    };

    /// Interpret the raw bytes as an `i128`.
    pub fn toI128(self: IntValue) i128 {
        return @bitCast(self.bytes);
    }
};

/// Compact decimal payload for small fractional literals.
pub const SmallDecValue = struct {
    numerator: i16,
    denominator_power_of_ten: u8,
};

/// Compact `Dec` payload: the scaled `i128` as raw bytes, so the payload adds
/// no 16-byte alignment to every stored literal.
pub const DecValue = struct {
    bytes: [16]u8,

    /// Wrap a scaled `Dec` value.
    pub fn fromI128(value: i128) DecValue {
        return .{ .bytes = @bitCast(value) };
    }

    /// Interpret the raw bytes as the scaled `i128`.
    pub fn toI128(self: DecValue) i128 {
        return @bitCast(self.bytes);
    }
};

/// Memory-efficient parsed payload used when the literal fits a common case.
pub const Compact = union(enum) {
    int: IntValue,
    small_dec: SmallDecValue,
    dec: DecValue,
    exact,
    invalid,
};

/// Numeric literal facts stored in `NodeStore`.
pub const Stored = struct {
    kind: Kind,
    compact: Compact,
    digits_start: u32,
    before_len: u32,
    after_len: u32,
    after_decimal_digit_count: u64,
    flags: Flags,

    /// Boolean facts packed into a byte for storage.
    pub const Flags = packed struct(u8) {
        is_negative: bool = false,
        had_decimal_point: bool = false,
        is_materialized: bool = true,
        _padding: u5 = 0,
    };

    /// Return whether the literal has a leading minus sign.
    pub fn isNegative(self: Stored) bool {
        return self.flags.is_negative;
    }

    /// Return whether exact `Num.Numeral` digit lists are stored for this literal.
    pub fn isMaterialized(self: Stored) bool {
        return self.flags.is_materialized;
    }
};

/// Parsed numeric literal facts whose base-256 digits were appended to a
/// caller-owned digit buffer: `before_len` digits before the decimal point,
/// then `after_len` digits after it.
pub const Parsed = struct {
    kind: Kind,
    compact: Compact,
    before_len: usize,
    after_len: usize,
    after_decimal_digit_count: u64,
    is_negative: bool,
    had_decimal_point: bool,
    is_materialized: bool,
};

/// Parsed numeric literal with an owned base-256 digit buffer.
pub const Owned = struct {
    kind: Kind,
    compact: Compact,
    digits: []u8,
    before: []const u8,
    after: []const u8,
    after_decimal_digit_count: u64,
    is_negative: bool,
    had_decimal_point: bool,
    is_materialized: bool,

    /// Free the owned digit buffer.
    pub fn deinit(self: Owned, allocator: std.mem.Allocator) void {
        allocator.free(self.digits);
    }
};

/// The value facts the tokenizer records for a number token while it scans
/// the token's digits, so no later stage reads the token's text again.
///
/// When `flags.exact` is set the value is `±significand * 10^exponent10`
/// written exactly as the token spells it: `significand` holds every
/// mantissa digit from the first nonzero one (trailing zeros included, the
/// decimal point removed), and `exponent10` is the written exponent minus the
/// count of digits after the decimal point. A base-prefixed integer has
/// `exponent10 == 0` and its digits' value in `significand`. `parseScanned`
/// turns such a record into the same facts `parseInto` derives from the
/// token's text. When `flags.exact` is clear the literal does not fit this
/// form (too many digits or an exponent too large) and its facts come from
/// `parseInto`.
pub const Scanned = struct {
    significand: u64,
    exponent10: i32,
    suffix: DeprecatedSuffix,
    flags: Flags,

    /// Boolean facts packed into a byte for storage.
    pub const Flags = packed struct(u8) {
        exact: bool = true,
        is_negative: bool = false,
        had_decimal_point: bool = false,
        _padding: u5 = 0,
    };

    /// Most significant decimal digits an exact record holds: every
    /// 19-digit decimal number fits a u64.
    pub const max_significant_digits = 19;
    /// Largest `exponent10` of an exact record, so the integer value
    /// `significand * 10^exponent10` fits a u128.
    pub const max_exponent10 = 19;
    /// Largest written exponent magnitude the tokenizer accumulates exactly.
    pub const max_written_exponent: u32 = 999_999_999;

    /// A record whose value facts come from `parseInto`.
    pub const inexact: Scanned = .{ .significand = 0, .exponent10 = 0, .suffix = .none, .flags = .{ .exact = false } };
};

/// The base-256 digits `parseScanned` produces: `before_len` digits before
/// the decimal point, then `after_len` digits after it, most significant first.
pub const ScannedDigits = struct {
    bytes: [24]u8 = undefined,
    before_len: u8 = 0,
    after_len: u8 = 0,

    /// The digits before the decimal point.
    pub fn before(self: *const ScannedDigits) []const u8 {
        return self.bytes[0..self.before_len];
    }

    /// The digits after the decimal point.
    pub fn after(self: *const ScannedDigits) []const u8 {
        return self.bytes[self.before_len..][0..self.after_len];
    }

    /// Both digit runs, before then after.
    pub fn all(self: *const ScannedDigits) []const u8 {
        return self.bytes[0 .. @as(usize, self.before_len) + self.after_len];
    }

    fn appendMagnitude(self: *ScannedDigits, magnitude: u128) u8 {
        const start = @as(usize, self.before_len) + self.after_len;
        const len: u8 = @intCast((@bitSizeOf(u128) - @clz(magnitude) + 7) / 8);
        var index: u8 = 0;
        while (index < len) : (index += 1) {
            const shift: u7 = @intCast((len - 1 - index) * 8);
            self.bytes[start + index] = @truncate(magnitude >> shift);
        }
        return len;
    }
};

const pow10_u64 = blk: {
    var table: [20]u64 = undefined;
    table[0] = 1;
    for (1..table.len) |index| table[index] = table[index - 1] * 10;
    break :blk table;
};

/// 10^0 through 10^18, the powers `compactScannedFrac` scales by.
const pow10_u128 = blk: {
    var table: [19]u128 = undefined;
    table[0] = 1;
    for (1..table.len) |index| table[index] = table[index - 1] * 10;
    break :blk table;
};

/// Derive a literal's numeric facts from the tokenizer's exact record, with
/// its base-256 digits written to `digits`. The result equals what
/// `parseInto` derives from the same token's suffix-free text.
pub fn parseScanned(scanned: Scanned, kind: Kind, digits: *ScannedDigits) Parsed {
    std.debug.assert(scanned.flags.exact);
    const is_negative = scanned.flags.is_negative;
    digits.* = .{};
    switch (kind) {
        .int => {
            std.debug.assert(scanned.exponent10 == 0 and !scanned.flags.had_decimal_point);
            const magnitude = scanned.significand;
            digits.before_len = digits.appendMagnitude(magnitude);
            const value: i128 = if (is_negative) -@as(i128, magnitude) else magnitude;
            return .{
                .kind = .int,
                .compact = .{ .int = .{ .bytes = @bitCast(value), .kind = .i128 } },
                .before_len = digits.before_len,
                .after_len = 0,
                .after_decimal_digit_count = 0,
                .is_negative = is_negative,
                .had_decimal_point = false,
                .is_materialized = true,
            };
        },
        .frac => {
            const significand = scanned.significand;
            var before: u128 = undefined;
            var after: u64 = undefined;
            var scale: u64 = undefined;
            if (scanned.exponent10 >= 0) {
                std.debug.assert(scanned.exponent10 <= Scanned.max_exponent10);
                before = @as(u128, significand) * pow10_u64[@intCast(scanned.exponent10)];
                after = 0;
                scale = 0;
            } else {
                scale = @intCast(-@as(i64, scanned.exponent10));
                if (scale >= pow10_u64.len) {
                    before = 0;
                    after = significand;
                } else {
                    before = significand / pow10_u64[@intCast(scale)];
                    after = significand % pow10_u64[@intCast(scale)];
                }
            }
            digits.before_len = digits.appendMagnitude(before);
            digits.after_len = digits.appendMagnitude(after);
            return .{
                .kind = .frac,
                .compact = compactScannedFrac(before, after, scale, is_negative),
                .before_len = digits.before_len,
                .after_len = digits.after_len,
                .after_decimal_digit_count = scale,
                .is_negative = is_negative,
                .had_decimal_point = scanned.flags.had_decimal_point,
                .is_materialized = true,
            };
        },
    }
}

/// `compactFrac` for a fractional value given as integers: `before` and the
/// `scale`-digit fraction `after`.
fn compactScannedFrac(before: u128, after: u64, scale: u64, is_negative: bool) Compact {
    var trimmed_after = after;
    var trimmed_scale = scale;
    if (trimmed_after == 0) {
        trimmed_scale = 0;
    } else {
        while (trimmed_after % 10 == 0) {
            trimmed_after /= 10;
            trimmed_scale -= 1;
        }
    }
    if (trimmed_scale > 18) return .exact;
    const shift: u32 = @intCast(trimmed_scale);
    const scaled = @mulWithOverflow(before, pow10_u128[shift]);
    if (scaled[1] != 0) return .exact;
    const combined = @addWithOverflow(scaled[0], trimmed_after);
    if (combined[1] != 0) return .exact;
    const magnitude = combined[0];

    if (magnitude <= @as(u128, std.math.maxInt(i16)) + @intFromBool(is_negative)) {
        const signed: i32 = if (is_negative) -@as(i32, @intCast(magnitude)) else @intCast(magnitude);
        return .{ .small_dec = .{
            .numerator = @intCast(signed),
            .denominator_power_of_ten = @intCast(trimmed_scale),
        } };
    }

    const dec_scaled = @mulWithOverflow(magnitude, pow10_u128[18 - shift]);
    if (dec_scaled[1] != 0) return .exact;
    const max_positive: u128 = @intCast(std.math.maxInt(i128));
    const limit = if (is_negative) max_positive + 1 else max_positive;
    if (dec_scaled[0] > limit) return .exact;
    if (is_negative) {
        if (dec_scaled[0] == max_positive + 1) return .{ .dec = .fromI128(std.math.minInt(i128)) };
        return .{ .dec = .fromI128(-@as(i128, @intCast(dec_scaled[0]))) };
    }
    return .{ .dec = .fromI128(@intCast(dec_scaled[0])) };
}

/// A numeric token's text split from its deprecated suffix, if any.
pub const Split = struct {
    number_text: []const u8,
    deprecated_suffix: DeprecatedSuffix,
};

/// Source split for a token that used a deprecated numeric suffix.
pub const DeprecatedSuffixSource = struct {
    number_text: []const u8,
    deprecated_suffix: DeprecatedSuffix,
    deprecated_suffix_text: []const u8,
};

const DecimalParts = struct {
    before: []u8,
    after: []u8,
    after_decimal_digit_count: u64,
    is_materialized: bool,

    fn deinit(self: DecimalParts, allocator: std.mem.Allocator) void {
        allocator.free(self.before);
        allocator.free(self.after);
    }
};

/// Where a parse appends a literal's base-256 digits.
const DigitOut = struct {
    list: *std.ArrayList(u8),
    allocator: Allocator,
};

/// Exact digit facts of a literal whose digits were appended to a `DigitOut`.
const Exact = struct {
    before_len: usize,
    after_len: usize,
    after_decimal_digit_count: u64,
    is_negative: bool,
    had_decimal_point: bool,
    is_materialized: bool,
};

/// Parse a numeric token into an owned digit buffer. `parseInto` is the
/// form that appends the digits to a buffer the caller keeps.
pub fn parse(allocator: std.mem.Allocator, raw_text: []const u8, kind: Kind) std.mem.Allocator.Error!Owned {
    var digits: std.ArrayList(u8) = .empty;
    defer digits.deinit(allocator);
    const parsed = try parseInto(allocator, &digits, allocator, splitSource(raw_text, kind).number_text, kind);
    const owned_digits = try digits.toOwnedSlice(allocator);
    return .{
        .kind = parsed.kind,
        .compact = parsed.compact,
        .digits = owned_digits,
        .before = owned_digits[0..parsed.before_len],
        .after = owned_digits[parsed.before_len..][0..parsed.after_len],
        .after_decimal_digit_count = parsed.after_decimal_digit_count,
        .is_negative = parsed.is_negative,
        .had_decimal_point = parsed.had_decimal_point,
        .is_materialized = parsed.is_materialized,
    };
}

/// Parse the suffix-free text of a numeric token into exact base-256 digit
/// facts and a compact payload when possible. The digits are appended to
/// `digits`; temporaries come from `scratch`. On error `digits` is unchanged.
pub fn parseInto(
    scratch: std.mem.Allocator,
    digits: *std.ArrayList(u8),
    digits_allocator: std.mem.Allocator,
    number_text: []const u8,
    kind: Kind,
) std.mem.Allocator.Error!Parsed {
    const out = DigitOut{ .list = digits, .allocator = digits_allocator };
    const digits_start = digits.items.len;
    errdefer digits.shrinkRetainingCapacity(digits_start);
    const invalid = Parsed{
        .kind = kind,
        .compact = .invalid,
        .before_len = 0,
        .after_len = 0,
        .after_decimal_digit_count = 0,
        .is_negative = false,
        .had_decimal_point = kind == .frac,
        .is_materialized = true,
    };
    switch (kind) {
        .int => {
            const exact = parseExactInteger(scratch, out, number_text) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                error.InvalidNumeral => return invalid,
            };
            return parsedFrom(kind, compactInt(number_text) orelse .exact, exact);
        },
        .frac => {
            if (number_text.len == 0) return invalid;
            const is_negative = number_text[0] == '-';
            const first: usize = @intFromBool(is_negative);
            if (first >= number_text.len) return invalid;
            const parts = decimalParts(scratch, number_text[first..]) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                error.InvalidNumeral => return invalid,
            };
            defer parts.deinit(scratch);
            const had_decimal_point = std.mem.findScalar(u8, number_text[first..], '.') != null;
            const exact = exactDecimal(scratch, out, parts, is_negative, had_decimal_point) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                error.InvalidNumeral => return invalid,
            };
            return parsedFrom(kind, compactFrac(parts, is_negative), exact);
        },
    }
}

fn parsedFrom(kind: Kind, compact: Compact, exact: Exact) Parsed {
    return .{
        .kind = kind,
        .compact = compact,
        .before_len = exact.before_len,
        .after_len = exact.after_len,
        .after_decimal_digit_count = exact.after_decimal_digit_count,
        .is_negative = exact.is_negative,
        .had_decimal_point = exact.had_decimal_point,
        .is_materialized = exact.is_materialized,
    };
}

/// Split a numeric token of `kind` into its number text and deprecated suffix.
pub fn splitSource(text: []const u8, kind: Kind) Split {
    const end = numberTextEnd(text, kind);
    if (end >= text.len) return .{ .number_text = text, .deprecated_suffix = .none };
    return .{ .number_text = text[0..end], .deprecated_suffix = deprecatedSuffixFromText(text[end..]) };
}

/// Return the deprecated suffix represented by `text`, or `.none`.
pub fn deprecatedSuffixFromText(text: []const u8) DeprecatedSuffix {
    inline for (comptime std.enums.values(DeprecatedSuffix)) |suffix| {
        const old_text = comptime suffix.oldText() orelse continue;
        if (std.mem.eql(u8, text, old_text)) return suffix;
    }
    return .none;
}

/// Split deprecated numeric suffix text from a raw source token.
pub fn deprecatedSuffixFromSource(text: []const u8) DeprecatedSuffixSource {
    const int_end = numberTextEnd(text, .int);
    if (int_end < text.len) {
        const suffix = deprecatedSuffixFromText(text[int_end..]);
        if (suffix != .none) {
            return .{
                .number_text = text[0..int_end],
                .deprecated_suffix = suffix,
                .deprecated_suffix_text = text[int_end..],
            };
        }
    }

    const frac_end = numberTextEnd(text, .frac);
    if (frac_end < text.len) {
        const suffix = deprecatedSuffixFromText(text[frac_end..]);
        if (suffix != .none) {
            return .{
                .number_text = text[0..frac_end],
                .deprecated_suffix = suffix,
                .deprecated_suffix_text = text[frac_end..],
            };
        }
    }

    return .{
        .number_text = text,
        .deprecated_suffix = .none,
        .deprecated_suffix_text = "",
    };
}

/// A base prefix letter (the `x` of `0x1F`): its lowercase spelling, the
/// uppercase spelling that is accepted with a diagnostic, and its radix.
pub const BasePrefix = struct { lower: u8, upper: u8, radix: u8 };

/// Every base prefix a number literal can open with, after its leading `0`.
pub const base_prefixes = [_]BasePrefix{
    .{ .lower = 'x', .upper = 'X', .radix = 16 },
    .{ .lower = 'o', .upper = 'O', .radix = 8 },
    .{ .lower = 'b', .upper = 'B', .radix = 2 },
};

/// The byte that may separate the digits of a number literal.
pub const digit_separator = '_';

/// Whether `byte` is a digit of `radix`.
pub inline fn isDigitInRadix(byte: u8, radix: u8) bool {
    const value = digitValue(byte) orelse return false;
    return value < radix;
}

/// The value of `byte` as a digit of `radix`, or null when it is not one.
pub inline fn digitInRadix(byte: u8, comptime radix: u8) ?u8 {
    const value = digitValue(byte) orelse return null;
    return if (value < radix) value else null;
}

/// Whether `byte` opens the exponent of a fractional literal.
pub inline fn isExponentMarker(byte: u8) bool {
    return byte == 'e' or byte == 'E';
}

/// The radix of an unsigned integer literal and the length of its base
/// prefix: 10 and 0 unless the text opens with `0` and a base prefix letter.
fn radixAndPrefixLen(unsigned_text: []const u8) struct { u8, usize } {
    if (unsigned_text.len > 1 and unsigned_text[0] == '0') {
        inline for (base_prefixes) |prefix| {
            if (unsigned_text[1] == prefix.lower or unsigned_text[1] == prefix.upper) return .{ prefix.radix, 2 };
        }
    }
    return .{ 10, 0 };
}

fn numberTextEnd(text: []const u8, kind: Kind) usize {
    var index: usize = if (text.len > 0 and text[0] == '-') 1 else 0;
    if (index >= text.len) return text.len;

    const radix, const prefix_len = radixAndPrefixLen(text[index..]);
    if (prefix_len != 0) {
        index += prefix_len;
        while (index < text.len and isDigitOrSeparator(text[index], radix)) : (index += 1) {}
        return index;
    }

    while (index < text.len and isDigitOrSeparator(text[index], 10)) : (index += 1) {}

    if (kind == .frac and index < text.len and text[index] == '.') {
        index += 1;
        while (index < text.len and isDigitOrSeparator(text[index], 10)) : (index += 1) {}
    }

    if (kind == .frac and index < text.len and isExponentMarker(text[index])) {
        const exponent_start = index;
        index += 1;
        if (index < text.len and (text[index] == '+' or text[index] == '-')) index += 1;
        const digits_start = index;
        while (index < text.len and isDigitOrSeparator(text[index], 10)) : (index += 1) {}
        if (digits_start == index) return exponent_start;
    }

    return index;
}

fn isDigitOrSeparator(byte: u8, radix: u8) bool {
    return isDigitInRadix(byte, radix) or byte == digit_separator;
}

fn digitValue(byte: u8) ?u8 {
    return switch (byte) {
        '0'...'9' => byte - '0',
        'a'...'f' => byte - 'a' + 10,
        'A'...'F' => byte - 'A' + 10,
        else => null,
    };
}

fn parseExactInteger(scratch: std.mem.Allocator, out: DigitOut, text: []const u8) (Allocator.Error || error{InvalidNumeral})!Exact {
    if (text.len == 0) return error.InvalidNumeral;
    const is_negative = text[0] == '-';
    var first_digit: usize = @intFromBool(is_negative);
    if (first_digit >= text.len) return error.InvalidNumeral;

    const radix, const prefix_len = radixAndPrefixLen(text[first_digit..]);
    first_digit += prefix_len;
    if (first_digit >= text.len) return error.InvalidNumeral;

    const magnitude_digits = trimLeadingZeros(text[first_digit..]);
    if (!sourceDigitsMayFitBase256(magnitude_digits, radix)) {
        return unmaterializedExact(is_negative, false, 0);
    }

    const start = out.list.items.len;
    const before_len = try intDigitsToBase256(scratch, out, magnitude_digits, radix);
    if (before_len > max_numeral_digit_bytes) {
        out.list.shrinkRetainingCapacity(start);
        return unmaterializedExact(is_negative, false, 0);
    }

    return .{
        .before_len = before_len,
        .after_len = 0,
        .after_decimal_digit_count = 0,
        .is_negative = is_negative,
        .had_decimal_point = false,
        .is_materialized = true,
    };
}

fn exactDecimal(
    scratch: std.mem.Allocator,
    out: DigitOut,
    parts: DecimalParts,
    is_negative: bool,
    had_decimal_point: bool,
) (Allocator.Error || error{InvalidNumeral})!Exact {
    if (!parts.is_materialized) {
        return unmaterializedExact(is_negative, had_decimal_point, parts.after_decimal_digit_count);
    }

    const start = out.list.items.len;
    const before_len = try decimalDigitsToBase256(scratch, out, trimLeadingZeros(parts.before));
    const after_len = try decimalDigitsToBase256(scratch, out, parts.after);
    if (before_len > max_numeral_digit_bytes or after_len > max_numeral_digit_bytes) {
        out.list.shrinkRetainingCapacity(start);
        return unmaterializedExact(is_negative, had_decimal_point, parts.after_decimal_digit_count);
    }

    return .{
        .before_len = before_len,
        .after_len = after_len,
        .after_decimal_digit_count = parts.after_decimal_digit_count,
        .is_negative = is_negative,
        .had_decimal_point = had_decimal_point,
        .is_materialized = true,
    };
}

fn decimalParts(allocator: std.mem.Allocator, unsigned_text: []const u8) (Allocator.Error || error{InvalidNumeral})!DecimalParts {
    const exp_index = std.mem.findAny(u8, unsigned_text, "eE");
    const mantissa = unsigned_text[0..(exp_index orelse unsigned_text.len)];
    const exponent: i64 = if (exp_index) |index| blk: {
        const exp_text = unsigned_text[index + 1 ..];
        if (exp_text.len == 0) return error.InvalidNumeral;
        break :blk parseI64NoUnderscores(allocator, exp_text) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.InvalidCharacter, error.Overflow => return error.InvalidNumeral,
        };
    } else 0;

    var before_raw = std.ArrayList(u8).empty;
    defer before_raw.deinit(allocator);
    var after_raw = std.ArrayList(u8).empty;
    defer after_raw.deinit(allocator);

    var saw_point = false;
    var saw_digit = false;
    for (mantissa) |byte| {
        switch (byte) {
            digit_separator => {},
            '.' => {
                if (saw_point) return error.InvalidNumeral;
                saw_point = true;
            },
            '0'...'9' => {
                saw_digit = true;
                if (saw_point) {
                    try after_raw.append(allocator, byte);
                } else {
                    try before_raw.append(allocator, byte);
                }
            },
            else => return error.InvalidNumeral,
        }
    }
    if (!saw_digit) return error.InvalidNumeral;

    if (exponent >= 0) {
        const exponent_u64: u64 = @intCast(exponent);
        const after_len_u64 = usizeToU64(after_raw.items.len) orelse return error.InvalidNumeral;
        if (exponent_u64 <= after_len_u64) {
            const move_count: usize = @intCast(exponent_u64);
            const after_full = after_raw.items[move_count..];
            const after_count = usizeToU64(after_full.len) orelse return error.InvalidNumeral;

            const before = try materializedJoinedDecimalDigits(
                allocator,
                before_raw.items,
                after_raw.items[0..move_count],
                0,
            ) orelse return unmaterializedDecimalParts(allocator, after_count);
            errdefer allocator.free(before);
            const after = try materializedJoinedDecimalDigits(allocator, after_full, &.{}, 0) orelse {
                allocator.free(before);
                return unmaterializedDecimalParts(allocator, after_count);
            };
            errdefer allocator.free(after);
            return .{
                .before = before,
                .after = after,
                .after_decimal_digit_count = after_count,
                .is_materialized = true,
            };
        }

        const zeros_count = exponent_u64 - after_len_u64;
        const before = try materializedJoinedDecimalDigits(
            allocator,
            before_raw.items,
            after_raw.items,
            zeros_count,
        ) orelse return unmaterializedDecimalParts(allocator, 0);
        errdefer allocator.free(before);
        const after: []u8 = &.{};
        errdefer allocator.free(after);
        return .{
            .before = before,
            .after = after,
            .after_decimal_digit_count = 0,
            .is_materialized = true,
        };
    }

    const move_left = std.math.cast(u64, -@as(i128, exponent)) orelse return error.InvalidNumeral;
    const before_len_u64 = usizeToU64(before_raw.items.len) orelse return error.InvalidNumeral;
    const after_raw_len_u64 = usizeToU64(after_raw.items.len) orelse return error.InvalidNumeral;
    const after_count = checkedAddU64(move_left, after_raw_len_u64) orelse return error.InvalidNumeral;

    if (move_left <= before_len_u64) {
        const split: usize = @intCast(before_len_u64 - move_left);
        const before = try materializedJoinedDecimalDigits(allocator, before_raw.items[0..split], &.{}, 0) orelse
            return unmaterializedDecimalParts(allocator, after_count);
        errdefer allocator.free(before);
        const after = try materializedJoinedDecimalDigits(allocator, before_raw.items[split..], after_raw.items, 0) orelse {
            allocator.free(before);
            return unmaterializedDecimalParts(allocator, after_count);
        };
        errdefer allocator.free(after);
        return .{
            .before = before,
            .after = after,
            .after_decimal_digit_count = after_count,
            .is_materialized = true,
        };
    }

    const before: []u8 = &.{};
    errdefer allocator.free(before);
    const after = try materializedJoinedDecimalDigits(allocator, before_raw.items, after_raw.items, 0) orelse {
        allocator.free(before);
        return unmaterializedDecimalParts(allocator, after_count);
    };
    errdefer allocator.free(after);
    return .{
        .before = before,
        .after = after,
        .after_decimal_digit_count = after_count,
        .is_materialized = true,
    };
}

fn unmaterializedExact(
    is_negative: bool,
    had_decimal_point: bool,
    after_decimal_digit_count: u64,
) Exact {
    return .{
        .before_len = 0,
        .after_len = 0,
        .after_decimal_digit_count = after_decimal_digit_count,
        .is_negative = is_negative,
        .had_decimal_point = had_decimal_point,
        .is_materialized = false,
    };
}

fn unmaterializedDecimalParts(
    allocator: std.mem.Allocator,
    after_decimal_digit_count: u64,
) std.mem.Allocator.Error!DecimalParts {
    const before: []u8 = &.{};
    errdefer allocator.free(before);
    const after: []u8 = &.{};
    return .{
        .before = before,
        .after = after,
        .after_decimal_digit_count = after_decimal_digit_count,
        .is_materialized = false,
    };
}

fn materializedJoinedDecimalDigits(
    allocator: std.mem.Allocator,
    first: []const u8,
    second: []const u8,
    trailing_zero_count: u64,
) std.mem.Allocator.Error!?[]u8 {
    const first_nonzero = firstNonZeroJoined(first, second) orelse {
        return &.{};
    };
    const source_tail_len = first.len + second.len - first_nonzero;
    const total_len_u64 = checkedAddU64(
        usizeToU64(source_tail_len) orelse return null,
        trailing_zero_count,
    ) orelse return null;
    if (total_len_u64 > max_decimal_digits_for_numeral_bytes) return null;

    const total_len = std.math.cast(usize, total_len_u64) orelse return null;
    var digits = try allocator.alloc(u8, total_len);
    errdefer allocator.free(digits);

    var out_index: usize = 0;
    if (first_nonzero < first.len) {
        const first_tail = first[first_nonzero..];
        @memcpy(digits[out_index..][0..first_tail.len], first_tail);
        out_index += first_tail.len;
        @memcpy(digits[out_index..][0..second.len], second);
        out_index += second.len;
    } else {
        const second_start = first_nonzero - first.len;
        const second_tail = second[second_start..];
        @memcpy(digits[out_index..][0..second_tail.len], second_tail);
        out_index += second_tail.len;
    }

    const zeros_len: usize = @intCast(trailing_zero_count);
    @memset(digits[out_index..][0..zeros_len], '0');
    return digits;
}

fn firstNonZeroJoined(first: []const u8, second: []const u8) ?usize {
    for (first, 0..) |byte, index| {
        if (byte != '0') return index;
    }
    for (second, 0..) |byte, index| {
        if (byte != '0') return first.len + index;
    }
    return null;
}

fn sourceDigitsMayFitBase256(digits: []const u8, radix: u8) bool {
    var digit_count: u64 = 0;
    for (digits) |byte| {
        if (byte != digit_separator) digit_count += 1;
    }

    const max_source_digits: u64 = switch (radix) {
        2 => @as(u64, max_numeral_digit_bytes) * 8,
        8 => (@as(u64, max_numeral_digit_bytes) * 8 + 2) / 3,
        10 => max_decimal_digits_for_numeral_bytes,
        16 => @as(u64, max_numeral_digit_bytes) * 2,
        else => unreachable, // radixAndPrefixLen yields only 2, 8, 10, or 16
    };
    return digit_count <= max_source_digits;
}

fn compactInt(text: []const u8) ?Compact {
    if (text.len == 0) return null;
    const is_negative = text[0] == '-';
    var first_digit: usize = @intFromBool(is_negative);
    if (first_digit >= text.len) return null;

    const radix, const prefix_len = radixAndPrefixLen(text[first_digit..]);
    first_digit += prefix_len;
    if (first_digit >= text.len) return null;

    const magnitude = parseUnsignedMagnitude(text[first_digit..], radix) orelse return null;
    if (is_negative) {
        const min_i128_magnitude = @as(u128, @intCast(std.math.maxInt(i128))) + 1;
        if (magnitude > min_i128_magnitude) return null;
        const value: i128 = if (magnitude == min_i128_magnitude)
            std.math.minInt(i128)
        else
            -@as(i128, @intCast(magnitude));
        return .{ .int = .{ .bytes = @bitCast(value), .kind = .i128 } };
    }

    if (magnitude <= @as(u128, @intCast(std.math.maxInt(i128)))) {
        return .{ .int = .{ .bytes = @bitCast(@as(i128, @intCast(magnitude))), .kind = .i128 } };
    }
    return .{ .int = .{ .bytes = @bitCast(magnitude), .kind = .u128 } };
}

fn parseUnsignedMagnitude(digits: []const u8, radix: u8) ?u128 {
    var value: u128 = 0;
    var saw_digit = false;
    for (digits) |byte| {
        if (byte == digit_separator) continue;
        const digit = digitValue(byte) orelse return null;
        if (digit >= radix) return null;
        saw_digit = true;

        const multiplied = @mulWithOverflow(value, radix);
        if (multiplied[1] != 0) return null;
        const added = @addWithOverflow(multiplied[0], digit);
        if (added[1] != 0) return null;
        value = added[0];
    }
    if (!saw_digit) return null;
    return value;
}

fn compactFrac(parts: DecimalParts, is_negative: bool) Compact {
    if (!parts.is_materialized) return .exact;

    const trimmed_before = trimLeadingZeros(parts.before);
    const trimmed_after_info = trimTrailingZerosWithCount(parts.after, parts.after_decimal_digit_count);
    const trimmed_after = trimmed_after_info.digits;
    const trimmed_after_count = trimmed_after_info.after_decimal_digit_count;

    if (smallDecFromParts(trimmed_before, trimmed_after, trimmed_after_count, is_negative)) |small| {
        return .{ .small_dec = small };
    }

    if (decFromParts(trimmed_before, trimmed_after, trimmed_after_count, is_negative)) |dec| {
        return .{ .dec = .fromI128(dec) };
    }

    return .exact;
}

fn smallDecFromParts(before: []const u8, after: []const u8, after_count: u64, is_negative: bool) ?SmallDecValue {
    // A scale beyond Dec's 18 decimal places is not representable as a
    // small-dec fast path (it would silently shift the value); such literals
    // take the exact path and fail Dec fit validation instead.
    if (after_count > 18) return null;
    const after_digit_count = usizeToU64(after.len) orelse return null;
    if (after_digit_count > after_count) return null;
    const after_leading_zero_count = after_count - after_digit_count;

    var magnitude: u32 = 0;
    var saw_digit = false;
    for (before) |byte| {
        if (byte < '0' or byte > '9') return null;
        saw_digit = true;
        magnitude = checkedMulAdd(u32, magnitude, 10, byte - '0') orelse return null;
        if (magnitude > @as(u32, @intCast(std.math.maxInt(i16))) + @intFromBool(is_negative)) return null;
    }
    var leading_zero_index: u64 = 0;
    while (leading_zero_index < after_leading_zero_count) : (leading_zero_index += 1) {
        saw_digit = true;
        magnitude = checkedMulAdd(u32, magnitude, 10, 0) orelse return null;
        if (magnitude > @as(u32, @intCast(std.math.maxInt(i16))) + @intFromBool(is_negative)) return null;
    }
    for (after) |byte| {
        if (byte < '0' or byte > '9') return null;
        saw_digit = true;
        magnitude = checkedMulAdd(u32, magnitude, 10, byte - '0') orelse return null;
        if (magnitude > @as(u32, @intCast(std.math.maxInt(i16))) + @intFromBool(is_negative)) return null;
    }
    if (!saw_digit) magnitude = 0;

    const signed: i32 = if (is_negative) -@as(i32, @intCast(magnitude)) else @intCast(magnitude);
    if (signed < std.math.minInt(i16) or signed > std.math.maxInt(i16)) return null;
    return .{
        .numerator = @intCast(signed),
        .denominator_power_of_ten = @intCast(after_count),
    };
}

fn decFromParts(before: []const u8, after: []const u8, after_count: u64, is_negative: bool) ?i128 {
    if (after_count > 18) return null;
    const after_digit_count = usizeToU64(after.len) orelse return null;
    if (after_digit_count > after_count) return null;
    const after_leading_zero_count = after_count - after_digit_count;

    var magnitude: u128 = 0;
    var saw_digit = false;
    for (before) |byte| {
        if (byte < '0' or byte > '9') return null;
        saw_digit = true;
        magnitude = checkedMulAdd(u128, magnitude, 10, byte - '0') orelse return null;
    }
    var leading_zero_index: u64 = 0;
    while (leading_zero_index < after_leading_zero_count) : (leading_zero_index += 1) {
        saw_digit = true;
        magnitude = checkedMulAdd(u128, magnitude, 10, 0) orelse return null;
    }
    for (after) |byte| {
        if (byte < '0' or byte > '9') return null;
        saw_digit = true;
        magnitude = checkedMulAdd(u128, magnitude, 10, byte - '0') orelse return null;
    }
    if (!saw_digit) magnitude = 0;

    var scale_count: u64 = 18 - after_count;
    while (scale_count > 0) : (scale_count -= 1) {
        const multiplied = @mulWithOverflow(magnitude, 10);
        if (multiplied[1] != 0) return null;
        magnitude = multiplied[0];
    }

    const max_positive: u128 = @intCast(std.math.maxInt(i128));
    const max_negative = max_positive + 1;
    const limit = if (is_negative) max_negative else max_positive;
    if (magnitude > limit) return null;
    if (is_negative) {
        if (magnitude == max_negative) return std.math.minInt(i128);
        return -@as(i128, @intCast(magnitude));
    }
    return @intCast(magnitude);
}

fn checkedMulAdd(comptime T: type, value: T, multiplier: T, addend: u8) ?T {
    const multiplied = @mulWithOverflow(value, multiplier);
    if (multiplied[1] != 0) return null;
    const added = @addWithOverflow(multiplied[0], @as(T, @intCast(addend)));
    if (added[1] != 0) return null;
    return added[0];
}

fn checkedAddU64(lhs: u64, rhs: u64) ?u64 {
    const added = @addWithOverflow(lhs, rhs);
    if (added[1] != 0) return null;
    return added[0];
}

fn usizeToU64(value: usize) ?u64 {
    return std.math.cast(u64, value);
}

fn parseI64NoUnderscores(allocator: std.mem.Allocator, text: []const u8) (Allocator.Error || error{ InvalidCharacter, Overflow })!i64 {
    const cleaned = try withoutUnderscores(allocator, text);
    defer allocator.free(cleaned);
    return try std.fmt.parseInt(i64, cleaned, 10);
}

fn withoutUnderscores(allocator: std.mem.Allocator, text: []const u8) std.mem.Allocator.Error![]u8 {
    var count = text.len;
    for (text) |byte| {
        if (byte == digit_separator) count -= 1;
    }
    const out = try allocator.alloc(u8, count);
    var index: usize = 0;
    for (text) |byte| {
        if (byte == digit_separator) continue;
        out[index] = byte;
        index += 1;
    }
    return out;
}

/// Append the base-256 digits of `digits` in `radix`, most significant first,
/// and return how many were appended.
fn intDigitsToBase256(scratch: std.mem.Allocator, out: DigitOut, digits: []const u8, radix: u8) (Allocator.Error || error{InvalidNumeral})!usize {
    if (radix == 10) {
        if (std.mem.findScalar(u8, digits, digit_separator) == null) {
            return decimalDigitsToBase256(scratch, out, digits);
        }
        const cleaned = try withoutUnderscores(scratch, digits);
        defer scratch.free(cleaned);
        return decimalDigitsToBase256(scratch, out, trimLeadingZeros(cleaned));
    }

    // Binary, octal and hexadecimal digits each carry a whole number of bits,
    // so they pack into bytes directly, least significant digit first.
    const bits_per_digit: u4 = switch (radix) {
        2 => 1,
        8 => 3,
        16 => 4,
        else => unreachable, // radixAndPrefixLen yields only 2, 8, 10, or 16
    };

    var bytes_le = std.ArrayList(u8).empty;
    defer bytes_le.deinit(scratch);

    var pending: u16 = 0;
    var pending_bits: u5 = 0;
    var index = digits.len;
    while (index > 0) {
        index -= 1;
        const byte = digits[index];
        if (byte == digit_separator) continue;
        const digit = digitValue(byte) orelse return error.InvalidNumeral;
        if (digit >= radix) return error.InvalidNumeral;
        pending |= @as(u16, digit) << @intCast(pending_bits);
        pending_bits += bits_per_digit;
        if (pending_bits >= 8) {
            try bytes_le.append(scratch, @truncate(pending));
            pending >>= 8;
            pending_bits -= 8;
        }
    }
    if (pending_bits > 0) try bytes_le.append(scratch, @truncate(pending));

    return appendBytesBe(out, bytes_le.items);
}

/// Append the base-256 digits of the decimal `digits`, most significant
/// first, and return how many were appended.
///
/// Splits the digits in two at a power of ten, converts each half, and joins
/// them as `high * 10^k + low`, so the conversion costs a logarithmic number
/// of rounds of Karatsuba multiplication rather than time quadratic in the
/// digit count.
fn decimalDigitsToBase256(scratch: std.mem.Allocator, out: DigitOut, digits: []const u8) (Allocator.Error || error{InvalidNumeral})!usize {
    if (digits.len == 0) return 0;
    for (digits) |byte| {
        if (byte < '0' or byte > '9') return error.InvalidNumeral;
    }

    if (digits.len <= decimal_leaf_digit_count) {
        var limbs: [decimal_leaf_limb_capacity]BigLimb = undefined;
        return appendLimbsBe(out, limbs[0..decimalLeafLimbs(&limbs, digits)]);
    }

    var powers = DecimalSplitPowers{ .allocator = scratch };
    defer powers.deinit();

    var value = try BigInt.init(scratch);
    defer value.deinit();
    try decimalDigitsValue(&value, digits, &powers);

    return appendLimbsBe(out, value.limbs[0..value.len()]);
}

const BigInt = std.math.big.int.Managed;
const BigLimb = std.math.big.Limb;

/// Digit runs at most this long convert directly, one limb-sized chunk at a
/// time; longer runs split in two.
const decimal_leaf_digit_count = 32 * decimal_chunk_digit_count;

/// The largest count of decimal digits whose value always fits in one limb.
const decimal_chunk_digit_count: usize = std.math.log10_int(@as(BigLimb, std.math.maxInt(BigLimb)));

const decimal_chunk_bases = blk: {
    var bases: [decimal_chunk_digit_count + 1]BigLimb = undefined;
    bases[0] = 1;
    for (1..bases.len) |index| bases[index] = bases[index - 1] * 10;
    break :blk bases;
};

/// `powers.items[i]` is `10^(decimal_leaf_digit_count * 2^i)`, the split
/// points of `decimalDigitsValue`, computed as they are first needed.
const DecimalSplitPowers = struct {
    allocator: std.mem.Allocator,
    items: std.ArrayList(BigInt) = .empty,

    fn deinit(self: *DecimalSplitPowers) void {
        for (self.items.items) |*power| power.deinit();
        self.items.deinit(self.allocator);
    }

    fn get(self: *DecimalSplitPowers, index: usize) Allocator.Error!*const BigInt {
        while (self.items.items.len <= index) {
            try self.items.ensureUnusedCapacity(self.allocator, 1);
            var next = try BigInt.init(self.allocator);
            errdefer next.deinit();
            if (self.items.items.len == 0) {
                var ten = try BigInt.initSet(self.allocator, 10);
                defer ten.deinit();
                try next.pow(&ten, decimal_leaf_digit_count);
            } else {
                const previous = &self.items.items[self.items.items.len - 1];
                if (builtin.is_test) test_decimal_conversion_steps += 2 * previous.len();
                try next.mul(previous, previous);
            }
            self.items.appendAssumeCapacity(next);
        }
        return &self.items.items[index];
    }
};

fn decimalDigitsValue(result: *BigInt, digits: []const u8, powers: *DecimalSplitPowers) Allocator.Error!void {
    if (digits.len <= decimal_leaf_digit_count) return decimalLeafValue(result, digits);

    // Split off the longest low run of `decimal_leaf_digit_count * 2^i`
    // digits that leaves a nonempty high run.
    var power_index: usize = 0;
    var low_len: usize = decimal_leaf_digit_count;
    while (low_len * 2 < digits.len) {
        low_len *= 2;
        power_index += 1;
    }

    const split = digits.len - low_len;
    var low = try BigInt.init(result.allocator);
    defer low.deinit();
    try decimalDigitsValue(&low, digits[split..], powers);

    var high = try BigInt.init(result.allocator);
    defer high.deinit();
    try decimalDigitsValue(&high, digits[0..split], powers);

    const power = try powers.get(power_index);
    if (builtin.is_test) test_decimal_conversion_steps += high.len() + power.len();
    try result.mul(&high, power);
    try result.add(result, &low);
}

fn decimalLeafValue(result: *BigInt, digits: []const u8) Allocator.Error!void {
    try result.ensureCapacity(decimal_leaf_limb_capacity);
    const len = decimalLeafLimbs(result.limbs[0..decimal_leaf_limb_capacity], digits);
    if (len == 0) {
        try result.set(0);
    } else {
        result.setMetadata(true, len);
    }
}

/// The most limbs a run of `decimal_leaf_digit_count` digits needs.
const decimal_leaf_limb_capacity = decimal_leaf_digit_count / decimal_chunk_digit_count + 1;

/// Write the value of at most `decimal_leaf_digit_count` decimal `digits` to
/// `limbs`, least significant first, one limb-sized chunk of digits at a time,
/// and return how many limbs it takes.
fn decimalLeafLimbs(limbs: *[decimal_leaf_limb_capacity]BigLimb, digits: []const u8) usize {
    std.debug.assert(digits.len <= decimal_leaf_digit_count);
    var len: usize = 0;

    var index: usize = 0;
    var chunk_len: usize = ((digits.len -% 1) % decimal_chunk_digit_count) + 1;
    while (index < digits.len) {
        var carry: BigLimb = 0;
        for (digits[index..][0..chunk_len]) |byte| carry = carry * 10 + (byte - '0');
        const base = decimal_chunk_bases[chunk_len];
        for (limbs[0..len]) |*limb| {
            if (builtin.is_test) test_decimal_conversion_steps += 1;
            const product = @as(std.math.big.DoubleLimb, limb.*) * base + carry;
            limb.* = @truncate(product);
            carry = @truncate(product >> @bitSizeOf(BigLimb));
        }
        if (carry != 0) {
            limbs[len] = carry;
            len += 1;
        }
        index += chunk_len;
        chunk_len = decimal_chunk_digit_count;
    }
    return len;
}

/// Append the bytes of the little-endian `limbs_le` most significant first,
/// without leading zero bytes, and return how many were appended.
fn appendLimbsBe(out: DigitOut, limbs_le: []const BigLimb) Allocator.Error!usize {
    const byteAt = struct {
        fn f(limbs: []const BigLimb, index: usize) u8 {
            const shift: std.math.Log2Int(BigLimb) = @intCast((index % @sizeOf(BigLimb)) * 8);
            return @truncate(limbs[index / @sizeOf(BigLimb)] >> shift);
        }
    }.f;
    var len = limbs_le.len * @sizeOf(BigLimb);
    while (len > 0 and byteAt(limbs_le, len - 1) == 0) len -= 1;
    try out.list.ensureUnusedCapacity(out.allocator, len);
    var index = len;
    while (index > 0) {
        index -= 1;
        out.list.appendAssumeCapacity(byteAt(limbs_le, index));
    }
    return len;
}

/// Append `bytes_le` most significant first, without leading zero bytes, and
/// return how many were appended.
fn appendBytesBe(out: DigitOut, bytes_le: []const u8) Allocator.Error!usize {
    var len = bytes_le.len;
    while (len > 0 and bytes_le[len - 1] == 0) len -= 1;
    try out.list.ensureUnusedCapacity(out.allocator, len);
    var index = len;
    while (index > 0) {
        index -= 1;
        out.list.appendAssumeCapacity(bytes_le[index]);
    }
    return len;
}

fn trimLeadingZeros(digits: []const u8) []const u8 {
    var start: usize = 0;
    while (start < digits.len and digits[start] == '0') : (start += 1) {}
    return digits[start..];
}

fn trimTrailingZeros(digits: []const u8) []const u8 {
    var end = digits.len;
    while (end > 0 and digits[end - 1] == '0') : (end -= 1) {}
    return digits[0..end];
}

const TrimmedAfter = struct {
    digits: []const u8,
    after_decimal_digit_count: u64,
};

fn trimTrailingZerosWithCount(digits: []const u8, after_decimal_digit_count: u64) TrimmedAfter {
    const trimmed = trimTrailingZeros(digits);
    if (trimmed.len == 0) {
        return .{ .digits = trimmed, .after_decimal_digit_count = 0 };
    }
    const removed = digits.len - trimmed.len;
    return .{
        .digits = trimmed,
        .after_decimal_digit_count = after_decimal_digit_count - removed,
    };
}

test "deprecated suffix source splits without mistaking hex digits for suffixes" {
    const cases = [_]struct {
        text: []const u8,
        number_text: []const u8,
        suffix: DeprecatedSuffix,
        suffix_text: []const u8,
    }{
        .{ .text = "0xE", .number_text = "0xE", .suffix = .none, .suffix_text = "" },
        .{ .text = "0xf", .number_text = "0xf", .suffix = .none, .suffix_text = "" },
        .{ .text = "0xFFu32", .number_text = "0xFF", .suffix = .u32, .suffix_text = "u32" },
        .{ .text = "0b1010i16", .number_text = "0b1010", .suffix = .i16, .suffix_text = "i16" },
        .{ .text = "3.14f64", .number_text = "3.14", .suffix = .f64, .suffix_text = "f64" },
        .{ .text = "1.25e10dec", .number_text = "1.25e10", .suffix = .dec, .suffix_text = "dec" },
    };

    for (cases) |case| {
        const split = deprecatedSuffixFromSource(case.text);
        try std.testing.expectEqualStrings(case.number_text, split.number_text);
        try std.testing.expectEqual(case.suffix, split.deprecated_suffix);
        try std.testing.expectEqualStrings(case.suffix_text, split.deprecated_suffix_text);
    }
}

test "every deprecated suffix is recovered from its source text" {
    inline for (comptime std.enums.values(DeprecatedSuffix)) |suffix| {
        if (suffix.oldText()) |text| try std.testing.expectEqual(suffix, deprecatedSuffixFromText(text));
    }
}

test "deprecated suffix text maps only old numeric spellings" {
    const cases = [_]struct {
        text: []const u8,
        suffix: DeprecatedSuffix,
        type_name: ?[]const u8,
    }{
        .{ .text = "u8", .suffix = .u8, .type_name = "U8" },
        .{ .text = "i8", .suffix = .i8, .type_name = "I8" },
        .{ .text = "u16", .suffix = .u16, .type_name = "U16" },
        .{ .text = "i16", .suffix = .i16, .type_name = "I16" },
        .{ .text = "u32", .suffix = .u32, .type_name = "U32" },
        .{ .text = "i32", .suffix = .i32, .type_name = "I32" },
        .{ .text = "u64", .suffix = .u64, .type_name = "U64" },
        .{ .text = "i64", .suffix = .i64, .type_name = "I64" },
        .{ .text = "u128", .suffix = .u128, .type_name = "U128" },
        .{ .text = "i128", .suffix = .i128, .type_name = "I128" },
        .{ .text = "f32", .suffix = .f32, .type_name = "F32" },
        .{ .text = "f64", .suffix = .f64, .type_name = "F64" },
        .{ .text = "dec", .suffix = .dec, .type_name = "Dec" },
        .{ .text = "U64", .suffix = .none, .type_name = null },
        .{ .text = "int", .suffix = .none, .type_name = null },
    };

    for (cases) |case| {
        const suffix = deprecatedSuffixFromText(case.text);
        try std.testing.expectEqual(case.suffix, suffix);
        if (case.type_name) |type_name| {
            try std.testing.expectEqualStrings(type_name, suffix.newTypeName().?);
            try std.testing.expectEqualStrings(case.text, suffix.oldText().?);
        } else {
            try std.testing.expectEqual(@as(?[]const u8, null), suffix.newTypeName());
            try std.testing.expectEqual(@as(?[]const u8, null), suffix.oldText());
        }
    }
}

test "parse normalizes deprecated suffixes to suffix-free numeric data" {
    var literal = try parse(std.testing.allocator, "123u64", .int);
    defer literal.deinit(std.testing.allocator);

    try std.testing.expect(literal.compact == .int);
    try std.testing.expectEqual(@as(i128, 123), literal.compact.int.toI128());
    try std.testing.expectEqualSlices(u8, &.{123}, literal.before);
    try std.testing.expectEqual(@as(usize, 0), literal.after.len);
}

test "parse exact integers keeps underscore-separated base digits" {
    var hex = try parse(std.testing.allocator, "0x12_34_56_78", .int);
    defer hex.deinit(std.testing.allocator);
    try std.testing.expectEqualSlices(u8, &.{ 0x12, 0x34, 0x56, 0x78 }, hex.before);

    var binary = try parse(std.testing.allocator, "0b1010_0101", .int);
    defer binary.deinit(std.testing.allocator);
    try std.testing.expectEqualSlices(u8, &.{0xa5}, binary.before);

    var octal = try parse(std.testing.allocator, "0o1_777", .int);
    defer octal.deinit(std.testing.allocator);
    try std.testing.expectEqualSlices(u8, &.{ 0x03, 0xff }, octal.before);
}

test "parse exact integers stores base-256 chunks" {
    var literal = try parse(std.testing.allocator, "0x0100_ffff", .int);
    defer literal.deinit(std.testing.allocator);

    try std.testing.expect(literal.compact == .int);
    try std.testing.expectEqualSlices(u8, &.{ 0x01, 0x00, 0xff, 0xff }, literal.before);
    try std.testing.expectEqual(@as(usize, 0), literal.after.len);
}

test "parse exact fractional chunks retain digits after decimal count" {
    var literal = try parse(std.testing.allocator, "0.0010dec", .frac);
    defer literal.deinit(std.testing.allocator);

    try std.testing.expectEqualSlices(u8, &.{}, literal.before);
    try std.testing.expectEqualSlices(u8, &.{10}, literal.after);
    try std.testing.expectEqual(@as(u64, 4), literal.after_decimal_digit_count);
}

test "compact fractional literals trim trailing zero scale consistently" {
    var literal = try parse(std.testing.allocator, "3.0", .frac);
    defer literal.deinit(std.testing.allocator);

    try std.testing.expect(literal.compact == .small_dec);
    try std.testing.expectEqual(@as(i16, 3), literal.compact.small_dec.numerator);
    try std.testing.expectEqual(@as(u8, 0), literal.compact.small_dec.denominator_power_of_ten);
    try std.testing.expectEqualSlices(u8, &.{3}, literal.before);
    try std.testing.expectEqualSlices(u8, &.{}, literal.after);
    try std.testing.expectEqual(@as(u64, 1), literal.after_decimal_digit_count);
}

test "compact fractional literals preserve counted leading zeros after decimal point" {
    var literal = try parse(std.testing.allocator, "1.0000005", .frac);
    defer literal.deinit(std.testing.allocator);

    try std.testing.expect(literal.compact == .dec);
    try std.testing.expectEqual(@as(i128, 1_000_000_500_000_000_000), literal.compact.dec.toI128());
    try std.testing.expectEqualSlices(u8, &.{1}, literal.before);
    try std.testing.expectEqualSlices(u8, &.{5}, literal.after);
    try std.testing.expectEqual(@as(u64, 7), literal.after_decimal_digit_count);
}

test "parse fractional literal with minimum i64 exponent as compact numeral facts" {
    var literal = try parse(std.testing.allocator, "4e-9223372036854775808", .frac);
    defer literal.deinit(std.testing.allocator);

    try std.testing.expect(literal.compact == .exact);
    try std.testing.expectEqualSlices(u8, &.{}, literal.before);
    try std.testing.expectEqualSlices(u8, &.{4}, literal.after);
    try std.testing.expectEqual(@as(u64, 9_223_372_036_854_775_808), literal.after_decimal_digit_count);
    try std.testing.expect(literal.is_materialized);
}

test "parse large positive scientific exponent exactly" {
    var literal = try parse(std.testing.allocator, "1E4000", .frac);
    defer literal.deinit(std.testing.allocator);

    try std.testing.expect(literal.compact == .exact);
    try std.testing.expect(literal.is_materialized);
    try std.testing.expectEqual(@as(u64, 0), literal.after_decimal_digit_count);
    try std.testing.expectEqualSlices(u8, &.{}, literal.after);
    // 10^4000 = 5^4000 * 2^4000: 13,288 bits, the low 4,000 of them zero.
    try std.testing.expectEqual(@as(usize, 1661), literal.before.len);
    try std.testing.expect(literal.before[0] != 0);
    for (literal.before[literal.before.len - 500 ..]) |byte| {
        try std.testing.expectEqual(@as(u8, 0), byte);
    }
}

test "positive scientific exponent past the digit cap stays unmaterialized" {
    // 1E80000 expands to 80,001 digits, past max_decimal_digits_for_numeral_bytes.
    // Converting that many digits to base-256 is quadratic: see
    // https://github.com/roc-lang/roc/issues/13808
    var literal = try parse(std.testing.allocator, "1E80000", .frac);
    defer literal.deinit(std.testing.allocator);

    try std.testing.expect(literal.compact == .exact);
    try std.testing.expect(!literal.is_materialized);
    try std.testing.expectEqual(@as(usize, 0), literal.before.len);
    try std.testing.expectEqual(@as(usize, 0), literal.after.len);
}

test "decimal literal at the digit cap materializes and one digit past it does not" {
    const at_cap: [max_decimal_digits_for_numeral_bytes]u8 = @splat('9');
    var fits = try parse(std.testing.allocator, &at_cap, .int);
    defer fits.deinit(std.testing.allocator);
    try std.testing.expect(fits.is_materialized);
    try std.testing.expect(fits.before.len <= max_numeral_digit_bytes);

    var too_long = try parse(std.testing.allocator, &(at_cap ++ "9".*), .int);
    defer too_long.deinit(std.testing.allocator);
    try std.testing.expect(!too_long.is_materialized);
}

test "parse enormous positive scientific exponent without expanding zeros" {
    // Repro for https://github.com/roc-lang/roc/issues/9561
    var buffer: [4096]u8 = undefined;
    var fixed = std.heap.FixedBufferAllocator.init(&buffer);

    var literal = try parse(fixed.allocator(), "3e6000000000", .frac);
    defer literal.deinit(fixed.allocator());

    try std.testing.expect(literal.compact == .exact);
    try std.testing.expect(!literal.is_negative);
    try std.testing.expectEqual(Kind.frac, literal.kind);
    try std.testing.expect(!literal.had_decimal_point);
    try std.testing.expect(!literal.is_materialized);
    try std.testing.expectEqual(@as(u64, 0), literal.after_decimal_digit_count);
    try std.testing.expectEqual(@as(usize, 0), literal.before.len);
    try std.testing.expectEqual(@as(usize, 0), literal.after.len);
}

fn expectBase256MatchesBigInt(text: []const u8, prefix_len: usize, radix: u8) (Allocator.Error || error{ InvalidBase, InvalidCharacter, TestUnexpectedResult, TestExpectedEqual })!void {
    var literal = try parse(std.testing.allocator, text, .int);
    defer literal.deinit(std.testing.allocator);
    try std.testing.expect(literal.is_materialized);

    var expected = try BigInt.init(std.testing.allocator);
    defer expected.deinit();
    try expected.setString(radix, text[prefix_len..]);
    const expected_len = (expected.bitCountAbs() + 7) / 8;
    const expected_bytes = try std.testing.allocator.alloc(u8, expected_len);
    defer std.testing.allocator.free(expected_bytes);
    if (expected_len > 0) expected.toConst().writeTwosComplement(expected_bytes, .big);

    try std.testing.expectEqualSlices(u8, expected_bytes, literal.before);
}

test "long integer literals convert to the same base-256 digits in every radix" {
    var prng = std.Random.DefaultPrng.init(0x13808);
    const random = prng.random();
    const lengths = [_]usize{
        1,                                2,                                decimal_chunk_digit_count,
        decimal_chunk_digit_count + 1,    decimal_leaf_digit_count - 1,     decimal_leaf_digit_count,
        decimal_leaf_digit_count + 1,     2 * decimal_leaf_digit_count,     2 * decimal_leaf_digit_count + 1,
        5 * decimal_leaf_digit_count + 7, 9 * decimal_leaf_digit_count + 3, 20_000,
    };
    const radixes = [_]struct { radix: u8, prefix: []const u8 }{
        .{ .radix = 10, .prefix = "" },
        .{ .radix = 16, .prefix = "0x" },
        .{ .radix = 8, .prefix = "0o" },
        .{ .radix = 2, .prefix = "0b" },
    };

    var text = std.ArrayList(u8).empty;
    defer text.deinit(std.testing.allocator);
    for (radixes) |radix| {
        for (lengths) |len| {
            for ([_]bool{ false, true }) |zero_heavy| {
                text.clearRetainingCapacity();
                try text.appendSlice(std.testing.allocator, radix.prefix);
                for (0..len) |index| {
                    const digit = if (index == 0)
                        random.intRangeLessThan(u8, 1, radix.radix)
                    else if (zero_heavy and random.boolean())
                        0
                    else
                        random.uintLessThan(u8, radix.radix);
                    try text.append(std.testing.allocator, "0123456789abcdef"[digit]);
                }
                try expectBase256MatchesBigInt(text.items, radix.prefix.len, radix.radix);
            }
        }
    }
}

test "integer literals with leading zeros and separators convert exactly" {
    try expectBase256MatchesBigInt("000123", 0, 10);
    try expectBase256MatchesBigInt("0", 0, 10);
    try expectBase256MatchesBigInt("0x0000", 2, 16);

    var literal = try parse(std.testing.allocator, "1_000_000_000_000_000_000_000", .int);
    defer literal.deinit(std.testing.allocator);
    try std.testing.expectEqualSlices(u8, &.{ 0x36, 0x35, 0xc9, 0xad, 0xc5, 0xde, 0xa0, 0x00, 0x00 }, literal.before);
}

test "a large exponent converts to the exact power of ten" {
    var literal = try parse(std.testing.allocator, "1E20000", .frac);
    defer literal.deinit(std.testing.allocator);

    var ten = try BigInt.initSet(std.testing.allocator, 10);
    defer ten.deinit();
    var expected = try BigInt.init(std.testing.allocator);
    defer expected.deinit();
    try expected.pow(&ten, 20_000);
    const expected_bytes = try std.testing.allocator.alloc(u8, (expected.bitCountAbs() + 7) / 8);
    defer std.testing.allocator.free(expected_bytes);
    expected.toConst().writeTwosComplement(expected_bytes, .big);

    try std.testing.expectEqualSlices(u8, expected_bytes, literal.before);
}

fn decimalConversionStepsFor(text: []const u8) Allocator.Error!u64 {
    test_decimal_conversion_steps = 0;
    var literal = try parse(std.testing.allocator, text, .frac);
    defer literal.deinit(std.testing.allocator);
    return test_decimal_conversion_steps;
}

test "parsing a float literal with a large exponent does work linear in the exponent" {
    // Repro for https://github.com/roc-lang/roc/issues/13808
    // Doubling the exponent of `1E<n>` must at most about double the work of
    // converting the literal's digits. Quadratic conversion quadruples it.
    const small = try decimalConversionStepsFor("1E35000");
    const medium = try decimalConversionStepsFor("1E70000");
    const large = try decimalConversionStepsFor("1E140000");

    try std.testing.expect(medium * 2 <= small * 5);
    try std.testing.expect(large * 2 <= medium * 5);
}
