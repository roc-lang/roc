//! Wrapper functions for the dev backend
//!
//! These wrappers decompose RocStr/RocList structs into individual fields
//! so all arguments fit in registers and avoid platform-specific struct-passing ABI issues.
//! They are used by both:
//! - Native execution (dev evaluator) via direct function pointers
//! - Object file generation (roc build --opt=dev) via symbol references

const std = @import("std");
const builtin = @import("builtin");
const str = @import("str.zig");
const list = @import("list.zig");
const num = @import("num.zig");
const utils = @import("utils.zig");
const erased_callable = @import("erased_callable.zig");
const native_callable = @import("native_callable.zig");
const scoped_arena = @import("scoped_arena.zig");
const rc_callback_abi = @import("rc_callback_abi.zig");
const dec = @import("dec.zig");
const hash = @import("hash.zig");
const crypto = @import("crypto.zig");
const i128h = @import("compiler_rt_128.zig");
const float_math_f32 = @import("float_math/f32.zig");
const float_math_f64 = @import("float_math/f64.zig");
const numeric_conversions = @import("numeric_conversions.zig");

const RocStr = str.RocStr;
const RocList = list.RocList;
const FromUtf8Try = str.FromUtf8Try;
// Use a local opaque pointer type for RocOps to avoid importing host_abi.zig
// which has a tracy dependency. The actual struct layout is handled by utils.zig.
const RocOps = utils.RocOps;
const in_process_host = @import("in_process_host.zig");

/// Field offsets for the dev backend's `Str.split_first` result copy.
pub const StrSplitFirstLayout = extern struct {
    after_offset: u32,
    before_offset: u32,
    found_offset: u32,
};

/// Field offsets for the dev backend's `Str.split_last` result copy.
pub const StrSplitLastLayout = extern struct {
    after_offset: u32,
    before_offset: u32,
    found_offset: u32,
};

/// Field offsets for the dev backend's `Str.drop_prefix_caseless_ascii` result copy.
pub const StrDropPrefixCaselessAsciiLayout = extern struct {
    after_offset: u32,
    found_offset: u32,
};

/// Field offsets for a numeric prefix parse result record `{ err, rest, value }`.
pub const NumPrefixParseLayout = extern struct {
    err_offset: u32,
    rest_offset: u32,
    value_offset: u32,
};

// Re-export commonly used functions
pub const rcNone = utils.rcNone;
pub const copy_fallback = list.copy_fallback;
pub const allocateWithRefcountC = utils.allocateWithRefcountC;
pub const increfDataPtrC = utils.increfDataPtrC;
pub const increfDataPtrSingleThreadC = utils.increfDataPtrSingleThreadC;
pub const decrefDataPtrC = utils.decrefDataPtrC;
pub const decrefDataPtrSingleThreadC = utils.decrefDataPtrSingleThreadC;
pub const freeDataPtrC = utils.freeDataPtrC;
pub const erasedCallableIncref = erased_callable.incref;
pub const erasedCallableDecref = erased_callable.decref;
pub const erasedCallableFree = erased_callable.free;

/// C ABI wrapper for hashing integer-width scalar values.
pub fn roc_builtins_hasher_write_u64(seed: u64, domain: u8, value: u64, width: u8) callconv(.c) u64 {
    return hash.hasher_write_u64(seed, domain, value, width);
}

/// C ABI wrapper for hashing 128-bit scalar values.
pub fn roc_builtins_hasher_write_u128(seed: u64, domain: u8, low: u64, high: u64) callconv(.c) u64 {
    return hash.hasher_write_u128(seed, domain, low, high);
}

/// Store a bit-exact SIMD value into 16 consecutive list bytes, cloning first
/// when the update mode does not permit mutation in place.
pub fn roc_builtins_simd_store_16(out: *RocList, vector_low: u64, vector_high: u64, bytes: ?[*]u8, length: usize, capacity_or_alloc_ptr: usize, index: u64, update_mode: utils.UpdateMode) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    var result = RocList{ .bytes = bytes, .length = length, .capacity_or_alloc_ptr = capacity_or_alloc_ptr };
    if (update_mode == .Immutable) {
        result = list.listClone(result, 1, 1, false, null, utils.rcNone, null, utils.rcNone, roc_ops);
    }
    const vector = @as(u128, vector_low) | (@as(u128, vector_high) << 64);
    @memcpy((result.bytes.? + @as(usize, @intCast(index)))[0..16], std.mem.asBytes(&vector));
    out.* = result;
}

/// Append the 16 bytes of a bit-exact SIMD value to a byte list.
pub fn roc_builtins_simd_append_16(out: *RocList, vector_low: u64, vector_high: u64, bytes: ?[*]u8, length: usize, capacity_or_alloc_ptr: usize, update_mode: utils.UpdateMode) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    var result = RocList{ .bytes = bytes, .length = length, .capacity_or_alloc_ptr = capacity_or_alloc_ptr };
    // Match the byte-list append primitive's hot path: when ownership and
    // capacity already permit this write, avoid the general reserve call.
    if (result.getCapacity() - length < 16 or !result.isExclusive(update_mode, roc_ops)) {
        result = list.listReserveForAppend(result, 1, 16, 1, false, null, utils.rcNone, null, utils.rcNone, update_mode, roc_ops);
    }
    const vector = @as(u128, vector_low) | (@as(u128, vector_high) << 64);
    @memcpy(result.bytes.?[length..][0..16], std.mem.asBytes(&vector));
    result.length = length + 16;
    out.* = result;
}

test "SIMD append preserves shared input and reuses owned capacity" {
    const testing = std.testing;
    const TestEnv = utils.TestEnv;
    var env = TestEnv.init(testing.allocator);
    defer env.deinit();
    const saved_host = in_process_host.enter(env.getOps(), null);
    defer in_process_host.leave(saved_host);
    const tail: [16]u8 = .{ 0, 1, 2, 3, 4, 5, 6, 7, 0x80, 0x81, 0x82, 0x83, 0xfc, 0xfd, 0xfe, 0xff };
    const bits: u128 = @bitCast(tail);
    inline for (.{ false, true }) |shared| {
        for ([_]usize{ 3, 18, 19, 64 }) |capacity| {
            var input = RocList.list_allocate(1, capacity, 1, false, env.getOps());
            input.length = 3;
            @memcpy(input.bytes.?[0..3], "abc");
            if (shared) input.incref(1, false, env.getOps());
            var result: RocList = undefined;
            roc_builtins_simd_append_16(&result, @truncate(bits), @truncate(bits >> 64), input.bytes, input.length, input.capacity_or_alloc_ptr, if (shared) .Immutable else .InPlace);
            defer result.decref(1, 1, false, null, utils.rcNone, env.getOps());
            try testing.expectEqual(@as(usize, 19), result.len());
            try testing.expectEqualStrings("abc", result.bytes.?[0..3]);
            try testing.expectEqualSlices(u8, &tail, result.bytes.?[3..19]);
            if (shared) {
                defer input.decref(1, 1, false, null, utils.rcNone, env.getOps());
                try testing.expect(input.bytes != result.bytes);
                try testing.expectEqualStrings("abc", input.bytes.?[0..3]);
            } else if (capacity >= 19) {
                try testing.expectEqual(input.bytes, result.bytes);
            }
        }
    }
}

/// C ABI wrapper for hashing raw F32 bits.
pub fn roc_builtins_hasher_write_f32_bits(seed: u64, bits: u64) callconv(.c) u64 {
    return hash.hasher_write_f32_bits(seed, @truncate(bits));
}

/// C ABI wrapper for hashing raw F64 bits.
pub fn roc_builtins_hasher_write_f64_bits(seed: u64, bits: u64) callconv(.c) u64 {
    return hash.hasher_write_f64_bits(seed, bits);
}

/// C ABI wrapper for hashing byte-list contents.
pub fn roc_builtins_hasher_write_bytes(seed: u64, domain: u8, bytes: ?[*]const u8, length: usize) callconv(.c) u64 {
    return hash.hasher_write_bytes(seed, domain, bytes, length);
}

/// C ABI wrapper for hashing RocStr contents.
pub fn roc_builtins_hasher_write_str(seed: u64, str_bytes: ?[*]u8, str_len: usize, str_cap: usize) callconv(.c) u64 {
    const value = RocStr{ .bytes = str_bytes, .length = str_len, .capacity_or_alloc_ptr = str_cap };
    const bytes = value.asSlice();
    return hash.hasher_write_bytes(seed, @backingInt(hash.HasherDomain.str), bytes.ptr, bytes.len);
}

/// C ABI wrapper for finalizing a builtin Hasher state.
pub fn roc_builtins_hasher_finish(seed: u64) callconv(.c) u64 {
    return hash.hasher_finish(seed);
}

/// C ABI wrapper for the compiler-owned Dict hash seed.
pub fn roc_builtins_dict_pseudo_seed() callconv(.c) u64 {
    return utils.dictPseudoSeed();
}

/// C ABI wrapper for one-shot SHA-256 hashing.
pub fn roc_builtins_crypto_sha256_hash_bytes(out: *RocList, bytes: ?[*]const u8, len: usize, _: usize) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    out.* = crypto.sha256HashBytes(bytes, len, roc_ops);
}

/// C ABI wrapper for creating an empty serialized SHA-256 state.
pub fn roc_builtins_crypto_sha256_hasher_empty(out: *RocList) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    out.* = crypto.sha256HasherEmpty(roc_ops);
}

/// C ABI wrapper for updating serialized SHA-256 state.
pub fn roc_builtins_crypto_sha256_hasher_write(out: *RocList, state_bytes: ?[*]const u8, state_len: usize, _: usize, input_bytes: ?[*]const u8, input_len: usize, _: usize) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    out.* = crypto.sha256HasherWrite(state_bytes, state_len, input_bytes, input_len, roc_ops);
}

/// C ABI wrapper for finishing serialized SHA-256 state.
pub fn roc_builtins_crypto_sha256_hasher_finish(out: *RocList, state_bytes: ?[*]const u8, state_len: usize, _: usize) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    out.* = crypto.sha256HasherFinish(state_bytes, state_len, roc_ops);
}

/// C ABI wrapper for one-shot BLAKE3 hashing.
pub fn roc_builtins_crypto_blake3_hash_bytes(out: *RocList, bytes: ?[*]const u8, len: usize, _: usize) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    out.* = crypto.blake3HashBytes(bytes, len, roc_ops);
}

/// C ABI wrapper for creating an empty serialized BLAKE3 state.
pub fn roc_builtins_crypto_blake3_hasher_empty(out: *RocList) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    out.* = crypto.blake3HasherEmpty(roc_ops);
}

/// C ABI wrapper for updating serialized BLAKE3 state.
pub fn roc_builtins_crypto_blake3_hasher_write(out: *RocList, state_bytes: ?[*]const u8, state_len: usize, _: usize, input_bytes: ?[*]const u8, input_len: usize, _: usize) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    out.* = crypto.blake3HasherWrite(state_bytes, state_len, input_bytes, input_len, roc_ops);
}

/// C ABI wrapper for finishing serialized BLAKE3 state.
pub fn roc_builtins_crypto_blake3_hasher_finish(out: *RocList, state_bytes: ?[*]const u8, state_len: usize, _: usize) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    out.* = crypto.blake3HasherFinish(state_bytes, state_len, roc_ops);
}

// Import builtin functions we wrap (using actual function names from str.zig and list.zig)
const strToUtf8C = str.strToUtf8C;
const strConcatC = str.strConcatC;
const strContains = str.strContains;
const startsWith = str.startsWith;
const endsWith = str.endsWith;
const strEqual = str.strEqual;
const countUtf8Bytes = str.countUtf8Bytes;
const strCaselessAsciiEquals = str.strCaselessAsciiEquals;
const repeatC = str.repeatC;
const strTrim = str.strTrim;
const strTrimStart = str.strTrimStart;
const strTrimEnd = str.strTrimEnd;
const strSplitOn = str.strSplitOn;
const strJoinWithC = str.strJoinWithC;
const reserveC = str.reserveC;
const strReleaseExcessCapacity = str.strReleaseExcessCapacity;
const withCapacityC = str.withCapacityC;
const strDropPrefix = str.strDropPrefix;
const strDropSuffix = str.strDropSuffix;
const strWithAsciiLowercased = str.strWithAsciiLowercased;
const strWithAsciiUppercased = str.strWithAsciiUppercased;
const fromUtf8Lossy = str.fromUtf8Lossy;

const listConcat = list.listConcat;
const listAppendRangeWithin = list.listAppendRangeWithin;
const listCopyRangeWithin = list.listCopyRangeWithin;
const listAppendLeBytes = list.listAppendLeBytes;
const listAppendSublist = list.listAppendSublist;
const listPrepend = list.listPrepend;
const listSublist = list.listSublist;
const listSublistBorrowed = list.listSublistBorrowed;
const listClear = list.listClear;
const listDropAt = list.listDropAt;
const listReplace = list.listReplace;
const listSet = list.listSet;
const listSwap = list.listSwap;
const listReserve = list.listReserve;
const listReserveForAppend = list.listReserveForAppend;
const listReleaseExcessCapacity = list.listReleaseExcessCapacity;
const listWithCapacity = list.listWithCapacity;
const listAppendUnsafe = list.listAppendUnsafe;
const listDecref = list.listDecref;
const RcDropFn = rc_callback_abi.RcDecrefFn;
const RcQueuedDropFn = rc_callback_abi.RcQueuedDropFn;
const RcIncFn = rc_callback_abi.RcIncrefFn;

// ═══════════════════════════════════════════════════════════════════════════
// String Wrappers
// ═══════════════════════════════════════════════════════════════════════════

/// Wrapper: strToUtf8C(RocStr, *RocOps) -> RocList
pub fn roc_builtins_str_to_utf8(out: *RocList, str_bytes: ?[*]u8, str_len: usize, str_cap: usize) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const arg = RocStr{ .bytes = str_bytes, .length = str_len, .capacity_or_alloc_ptr = str_cap };
    out.* = strToUtf8C(arg, roc_ops);
}

/// Wrapper: strConcatC(RocStr, RocStr, UpdateMode, *RocOps) -> RocStr. The
/// update mode is forwarded to the builtin's uniqueness check; `.InPlace`
/// skips it.
pub fn roc_builtins_str_concat(out: *RocStr, a_bytes: ?[*]u8, a_len: usize, a_cap: usize, b_bytes: ?[*]u8, b_len: usize, b_cap: usize, update_mode: utils.UpdateMode) callconv(.c) void {
    const a = RocStr{ .bytes = a_bytes, .length = a_len, .capacity_or_alloc_ptr = a_cap };
    const b = RocStr{ .bytes = b_bytes, .length = b_len, .capacity_or_alloc_ptr = b_cap };
    // Two small strings into a small one: small enough here to inline at
    // every call site where this bitcode is merged into the app's module, so
    // a chain of them stays in registers. Everything else out of line, its
    // fields passed in registers.
    if (a.isSmallStr() and b.isSmallStr()) {
        const combined_length = a.len() + b.len();
        if (combined_length < @sizeOf(RocStr)) {
            out.* = str.concatSmall(a, b, combined_length);
            return;
        }
    }
    strConcatOutOfLine(out, a_bytes, a_len, a_cap, b_bytes, b_len, b_cap, update_mode);
}

/// Wrapper: strConcatC(RocStr, RocStr, UpdateMode, *RocOps) -> RocStr for
/// the `str_append` low-level: a generated rendering joining a piece onto the
/// string it is building. Same result and ownership as
/// `roc_builtins_str_concat`, inlining the `.InPlace` big-string spare-capacity
/// append directly and routing small `a`, seamless slices, shared `a`, and
/// reallocation through `strConcatOutOfLine`. The update mode is forwarded to
/// the builtin's uniqueness check; `.InPlace` skips it.
pub fn roc_builtins_str_append(out: *RocStr, a_bytes: ?[*]u8, a_len: usize, a_cap: usize, b_bytes: ?[*]u8, b_len: usize, b_cap: usize, update_mode: utils.UpdateMode) callconv(.c) void {
    const a = RocStr{ .bytes = a_bytes, .length = a_len, .capacity_or_alloc_ptr = a_cap };
    const b = RocStr{ .bytes = b_bytes, .length = b_len, .capacity_or_alloc_ptr = b_cap };
    // Fast path for a proven-unique big string with spare capacity: copy `b`
    // inline and bump `length` without crossing into `strConcatOutOfLine`.
    if (update_mode == .InPlace and !a.isSmallStr() and !a.isSeamlessSlice()) {
        const cap = a.getCapacity();
        const blen = b.len();
        const slack = cap - a_len;
        if (blen <= slack) {
            if (b.isSmallStr() and @sizeOf(RocStr) <= slack) {
                const dst: *align(1) str.SmallWords = @ptrCast(a_bytes.? + a_len);
                dst.* = str.smallWords(b);
                out.* = .{ .bytes = a_bytes, .length = a_len + blen, .capacity_or_alloc_ptr = a_cap };
                return;
            }
            if (blen > 0) {
                @memmove(a_bytes.?[a_len .. a_len + blen], b.asU8ptr()[0..blen]);
            }
            out.* = .{ .bytes = a_bytes, .length = a_len + blen, .capacity_or_alloc_ptr = a_cap };
            return;
        }
    }
    strConcatOutOfLine(out, a_bytes, a_len, a_cap, b_bytes, b_len, b_cap, update_mode);
}

noinline fn strConcatOutOfLine(out: *RocStr, a_bytes: ?[*]u8, a_len: usize, a_cap: usize, b_bytes: ?[*]u8, b_len: usize, b_cap: usize, update_mode: utils.UpdateMode) void {
    const roc_ops = in_process_host.ops();
    const a = RocStr{ .bytes = a_bytes, .length = a_len, .capacity_or_alloc_ptr = a_cap };
    const b = RocStr{ .bytes = b_bytes, .length = b_len, .capacity_or_alloc_ptr = b_cap };
    // A big string always carries a heap pointer; a null one means codegen
    // passed the string's fields wrongly.
    std.debug.assert(a.isSmallStr() or a.bytes != null);
    std.debug.assert(b.isSmallStr() or b.bytes != null);
    out.* = strConcatC(a, b, update_mode, roc_ops);
}

/// Wrapper: strContains(RocStr, RocStr) -> bool
pub fn roc_builtins_str_contains(a_bytes: ?[*]u8, a_len: usize, a_cap: usize, b_bytes: ?[*]u8, b_len: usize, b_cap: usize) callconv(.c) bool {
    const a = RocStr{ .bytes = a_bytes, .length = a_len, .capacity_or_alloc_ptr = a_cap };
    const b = RocStr{ .bytes = b_bytes, .length = b_len, .capacity_or_alloc_ptr = b_cap };
    return strContains(a, b);
}

/// Wrapper: startsWith(RocStr, RocStr) -> bool
pub fn roc_builtins_str_starts_with(a_bytes: ?[*]u8, a_len: usize, a_cap: usize, b_bytes: ?[*]u8, b_len: usize, b_cap: usize) callconv(.c) bool {
    const a = RocStr{ .bytes = a_bytes, .length = a_len, .capacity_or_alloc_ptr = a_cap };
    const b = RocStr{ .bytes = b_bytes, .length = b_len, .capacity_or_alloc_ptr = b_cap };
    return startsWith(a, b);
}

/// Wrapper: endsWith(RocStr, RocStr) -> bool
pub fn roc_builtins_str_ends_with(a_bytes: ?[*]u8, a_len: usize, a_cap: usize, b_bytes: ?[*]u8, b_len: usize, b_cap: usize) callconv(.c) bool {
    const a = RocStr{ .bytes = a_bytes, .length = a_len, .capacity_or_alloc_ptr = a_cap };
    const b = RocStr{ .bytes = b_bytes, .length = b_len, .capacity_or_alloc_ptr = b_cap };
    return endsWith(a, b);
}

/// Wrapper: strEqual(RocStr, RocStr) -> bool
pub fn roc_builtins_str_equal(a_bytes: ?[*]u8, a_len: usize, a_cap: usize, b_bytes: ?[*]u8, b_len: usize, b_cap: usize) callconv(.c) bool {
    const a = RocStr{ .bytes = a_bytes, .length = a_len, .capacity_or_alloc_ptr = a_cap };
    const b = RocStr{ .bytes = b_bytes, .length = b_len, .capacity_or_alloc_ptr = b_cap };
    return strEqual(a, b);
}

/// Wrapper: strEqualStaticSmall(RocStr, u64, u64, u64, u64) -> bool
pub fn roc_builtins_str_equal_static_small(a_bytes: ?[*]u8, a_len: usize, a_cap: usize, static_len: u64, word0: u64, word1: u64, word2: u64) callconv(.c) bool {
    const a = RocStr{ .bytes = a_bytes, .length = a_len, .capacity_or_alloc_ptr = a_cap };
    return str.strEqualStaticSmall(a, static_len, word0, word1, word2);
}

/// Wrapper: strStaticSmallWordEq(RocStr, u64, u64, u64) -> bool
pub fn roc_builtins_str_static_small_word_eq(a_bytes: ?[*]u8, a_len: usize, a_cap: usize, offset: u64, active_len: u64, word: u64) callconv(.c) bool {
    const a = RocStr{ .bytes = a_bytes, .length = a_len, .capacity_or_alloc_ptr = a_cap };
    return str.strStaticSmallWordEq(a, offset, active_len, word);
}

/// Wrapper: strStaticSmallWordCaselessEq(RocStr, u64, u64, u64) -> bool
pub fn roc_builtins_str_static_small_word_caseless_eq(a_bytes: ?[*]u8, a_len: usize, a_cap: usize, offset: u64, active_len: u64, word: u64) callconv(.c) bool {
    const a = RocStr{ .bytes = a_bytes, .length = a_len, .capacity_or_alloc_ptr = a_cap };
    return str.strStaticSmallWordCaselessEq(a, offset, active_len, word);
}

/// Wrapper: countUtf8Bytes(RocStr) -> u64
pub fn roc_builtins_str_count_utf8_bytes(str_bytes: ?[*]u8, str_len: usize, str_cap: usize) callconv(.c) u64 {
    const s = RocStr{ .bytes = str_bytes, .length = str_len, .capacity_or_alloc_ptr = str_cap };
    return countUtf8Bytes(s);
}

/// Read one in-bounds UTF-8 code unit without allocating or retaining the string.
pub fn roc_builtins_str_get_utf8_byte_unsafe(str_bytes: ?[*]u8, str_len: usize, str_cap: usize, index: u64) callconv(.c) u8 {
    const s = RocStr{ .bytes = str_bytes, .length = str_len, .capacity_or_alloc_ptr = str_cap };
    return str.getUnsafeC(s, index);
}

/// Build an in-bounds byte substring; ARC retains the shared source allocation.
pub fn roc_builtins_str_substring_unsafe(out: *RocStr, str_bytes: ?[*]u8, str_len: usize, str_cap: usize, start: u64, length: u64) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const s = RocStr{ .bytes = str_bytes, .length = str_len, .capacity_or_alloc_ptr = str_cap };
    out.* = str.substringUnsafeC(s, start, length, roc_ops);
}

/// Search borrowed bytes with the literal's compiled Two-Way plan.
pub fn roc_builtins_str_find_delimiter(bytes: [*]const u8, len: usize, start: usize, needle: [*]const u8, needle_len: usize, cut: usize, period: usize) callconv(.c) usize {
    const plan = @import("delimiter.zig").Plan{ .cut = cut, .period = period };
    return plan.find(bytes[0..len], start, needle[0..needle_len]);
}

/// Wrapper: splitFirst(RocStr, RocStr, *RocOps) -> { before, found, after }
pub fn roc_builtins_str_split_first(out: *anyopaque, a_bytes: ?[*]u8, a_len: usize, a_cap: usize, b_bytes: ?[*]u8, b_len: usize, b_cap: usize, layout: *const StrSplitFirstLayout) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const a = RocStr{ .bytes = a_bytes, .length = a_len, .capacity_or_alloc_ptr = a_cap };
    const b = RocStr{ .bytes = b_bytes, .length = b_len, .capacity_or_alloc_ptr = b_cap };
    const result = str.splitFirst(a, b, roc_ops);
    const out_bytes: [*]u8 = @ptrCast(out);

    @as(*RocStr, @ptrCast(@alignCast(out_bytes + layout.after_offset))).* = result.after;
    @as(*RocStr, @ptrCast(@alignCast(out_bytes + layout.before_offset))).* = result.before;
    @as(*u8, @ptrCast(@alignCast(out_bytes + layout.found_offset))).* = if (result.found) 1 else 0;
}

/// Wrapper: splitLast(RocStr, RocStr, *RocOps) -> { before, found, after }
pub fn roc_builtins_str_split_last(out: *anyopaque, a_bytes: ?[*]u8, a_len: usize, a_cap: usize, b_bytes: ?[*]u8, b_len: usize, b_cap: usize, layout: *const StrSplitLastLayout) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const a = RocStr{ .bytes = a_bytes, .length = a_len, .capacity_or_alloc_ptr = a_cap };
    const b = RocStr{ .bytes = b_bytes, .length = b_len, .capacity_or_alloc_ptr = b_cap };
    const result = str.splitLast(a, b, roc_ops);
    const out_bytes: [*]u8 = @ptrCast(out);

    @as(*RocStr, @ptrCast(@alignCast(out_bytes + layout.after_offset))).* = result.after;
    @as(*RocStr, @ptrCast(@alignCast(out_bytes + layout.before_offset))).* = result.before;
    @as(*u8, @ptrCast(@alignCast(out_bytes + layout.found_offset))).* = if (result.found) 1 else 0;
}

/// Wrapper: strDropPrefixCaselessAscii(RocStr, RocStr, *RocOps) -> { after, found }
pub fn roc_builtins_str_drop_prefix_caseless_ascii(out: *anyopaque, a_bytes: ?[*]u8, a_len: usize, a_cap: usize, b_bytes: ?[*]u8, b_len: usize, b_cap: usize, layout: *const StrDropPrefixCaselessAsciiLayout) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const a = RocStr{ .bytes = a_bytes, .length = a_len, .capacity_or_alloc_ptr = a_cap };
    const b = RocStr{ .bytes = b_bytes, .length = b_len, .capacity_or_alloc_ptr = b_cap };
    const result = str.strDropPrefixCaselessAscii(a, b, roc_ops);
    const out_bytes: [*]u8 = @ptrCast(out);

    @as(*RocStr, @ptrCast(@alignCast(out_bytes + layout.after_offset))).* = result.after;
    @as(*u8, @ptrCast(@alignCast(out_bytes + layout.found_offset))).* = if (result.found) 1 else 0;
}

/// Wrapper: strCaselessAsciiEquals(RocStr, RocStr) -> bool
pub fn roc_builtins_str_caseless_ascii_equals(a_bytes: ?[*]u8, a_len: usize, a_cap: usize, b_bytes: ?[*]u8, b_len: usize, b_cap: usize) callconv(.c) bool {
    const a = RocStr{ .bytes = a_bytes, .length = a_len, .capacity_or_alloc_ptr = a_cap };
    const b = RocStr{ .bytes = b_bytes, .length = b_len, .capacity_or_alloc_ptr = b_cap };
    return strCaselessAsciiEquals(a, b);
}

/// Wrapper: repeatC(RocStr, u64, *RocOps) -> RocStr
pub fn roc_builtins_str_repeat(out: *RocStr, str_bytes: ?[*]u8, str_len: usize, str_cap: usize, count: u64) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const s = RocStr{ .bytes = str_bytes, .length = str_len, .capacity_or_alloc_ptr = str_cap };
    out.* = repeatC(s, count, roc_ops);
}

/// Wrapper: strTrim(RocStr, UpdateMode, *RocOps) -> RocStr. The update mode
/// is forwarded to the builtin's uniqueness check; `.InPlace` skips it.
pub fn roc_builtins_str_trim(out: *RocStr, str_bytes: ?[*]u8, str_len: usize, str_cap: usize, update_mode: utils.UpdateMode) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const s = RocStr{ .bytes = str_bytes, .length = str_len, .capacity_or_alloc_ptr = str_cap };
    out.* = strTrim(s, update_mode, roc_ops);
}

/// Wrapper: strTrimStart(RocStr, UpdateMode, *RocOps) -> RocStr. The update
/// mode is forwarded to the builtin's uniqueness check; `.InPlace` skips it.
pub fn roc_builtins_str_trim_start(out: *RocStr, str_bytes: ?[*]u8, str_len: usize, str_cap: usize, update_mode: utils.UpdateMode) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const s = RocStr{ .bytes = str_bytes, .length = str_len, .capacity_or_alloc_ptr = str_cap };
    out.* = strTrimStart(s, update_mode, roc_ops);
}

/// Wrapper: strTrimEnd(RocStr, UpdateMode, *RocOps) -> RocStr. The update
/// mode is forwarded to the builtin's uniqueness check; `.InPlace` skips it.
pub fn roc_builtins_str_trim_end(out: *RocStr, str_bytes: ?[*]u8, str_len: usize, str_cap: usize, update_mode: utils.UpdateMode) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const s = RocStr{ .bytes = str_bytes, .length = str_len, .capacity_or_alloc_ptr = str_cap };
    out.* = strTrimEnd(s, update_mode, roc_ops);
}

/// Wrapper: strSplitOn(RocStr, RocStr, *RocOps) -> RocList
pub fn roc_builtins_str_split(out: *RocList, a_bytes: ?[*]u8, a_len: usize, a_cap: usize, b_bytes: ?[*]u8, b_len: usize, b_cap: usize) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const a = RocStr{ .bytes = a_bytes, .length = a_len, .capacity_or_alloc_ptr = a_cap };
    const b = RocStr{ .bytes = b_bytes, .length = b_len, .capacity_or_alloc_ptr = b_cap };
    out.* = strSplitOn(a, b, roc_ops);
}

/// Wrapper: strJoinWithC(RocList, RocStr, *RocOps) -> RocStr
pub fn roc_builtins_str_join_with(out: *RocStr, list_bytes: ?[*]u8, list_len: usize, list_cap: usize, sep_bytes: ?[*]u8, sep_len: usize, sep_cap: usize) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    const sep = RocStr{ .bytes = sep_bytes, .length = sep_len, .capacity_or_alloc_ptr = sep_cap };
    out.* = strJoinWithC(l, sep, roc_ops);
}

/// Wrapper: strFromParts([]const RocStr, *RocOps) -> RocStr: an interpolated
/// literal's `count` parts at `parts`, written once. Every part is borrowed.
pub fn roc_builtins_str_from_parts(out: *RocStr, parts: [*]const RocStr, count: usize) callconv(.c) void {
    out.* = str.strFromParts(parts[0..count], in_process_host.ops());
}

noinline fn strFromParts2BigWrapper(out: *RocStr, a: *const RocStr, b: *const RocStr, len_a: usize, len_b: usize, total: usize) void {
    str.strFromParts2Big(out, a, b, len_a, len_b, total, in_process_host.ops());
}

noinline fn strFromParts3BigWrapper(out: *RocStr, a: *const RocStr, b: *const RocStr, c: *const RocStr, len_a: usize, len_b: usize, len_c: usize, total: usize) void {
    str.strFromParts3Big(out, a, b, c, len_a, len_b, len_c, total, in_process_host.ops());
}

/// Wrapper: strFromParts2(*const RocStr, *const RocStr, *RocOps) -> RocStr.
/// Zero-frame leaf fast path for small strings (< 24B); tail-calls the heap path on >= 24B.
pub fn roc_builtins_str_from_parts_2(out: *RocStr, a: *const RocStr, b: *const RocStr) callconv(.c) void {
    const len_a = a.len();
    const len_b = b.len();
    const total = len_a +| len_b;
    if (total >= @sizeOf(RocStr)) {
        @branchHint(.cold);
        return strFromParts2BigWrapper(out, a, b, len_a, len_b, total);
    }
    out.* = RocStr{
        .bytes = null,
        .capacity_or_alloc_ptr = 0,
        .length = @as(usize, RocStr.smallStrFlagByte(total)) << (@bitSizeOf(usize) - 8),
    };
    const dest = out.asU8ptrMut();
    str.copyStrBytesSmall(dest, a.asU8ptr(), len_a);
    str.copyStrBytesSmall(dest + len_a, b.asU8ptr(), len_b);
}

/// Wrapper: strFromParts3(*const RocStr, *const RocStr, *const RocStr, *RocOps) -> RocStr.
/// Zero-frame leaf fast path for small strings (< 24B); tail-calls the heap path on >= 24B.
pub fn roc_builtins_str_from_parts_3(out: *RocStr, a: *const RocStr, b: *const RocStr, c: *const RocStr) callconv(.c) void {
    const len_a = a.len();
    const len_b = b.len();
    const len_c = c.len();
    const total = len_a +| len_b +| len_c;
    if (total >= @sizeOf(RocStr)) {
        @branchHint(.cold);
        return strFromParts3BigWrapper(out, a, b, c, len_a, len_b, len_c, total);
    }
    out.* = RocStr{
        .bytes = null,
        .capacity_or_alloc_ptr = 0,
        .length = @as(usize, RocStr.smallStrFlagByte(total)) << (@bitSizeOf(usize) - 8),
    };
    const dest = out.asU8ptrMut();
    str.copyStrBytesSmall(dest, a.asU8ptr(), len_a);
    str.copyStrBytesSmall(dest + len_a, b.asU8ptr(), len_b);
    str.copyStrBytesSmall(dest + len_a + len_b, c.asU8ptr(), len_c);
}

/// Wrapper: reserveC(RocStr, u64, UpdateMode, *RocOps) -> RocStr. The update
/// mode is forwarded to the builtin's uniqueness check; `.InPlace` skips it.
pub fn roc_builtins_str_reserve(out: *RocStr, str_bytes: ?[*]u8, str_len: usize, str_cap: usize, spare: u64, update_mode: utils.UpdateMode) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const s = RocStr{ .bytes = str_bytes, .length = str_len, .capacity_or_alloc_ptr = str_cap };
    out.* = reserveC(s, spare, update_mode, roc_ops);
}

/// Wrapper: strReleaseExcessCapacity(RocStr, UpdateMode, *RocOps) -> RocStr.
/// The update mode is forwarded to the builtin's uniqueness check; `.InPlace`
/// skips it.
pub fn roc_builtins_str_release_excess_capacity(out: *RocStr, str_bytes: ?[*]u8, str_len: usize, str_cap: usize, update_mode: utils.UpdateMode) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const s = RocStr{ .bytes = str_bytes, .length = str_len, .capacity_or_alloc_ptr = str_cap };
    out.* = strReleaseExcessCapacity(s, update_mode, roc_ops);
}

/// Wrapper: withCapacityC(u64, *RocOps) -> RocStr
pub fn roc_builtins_str_with_capacity(out: *RocStr, capacity: u64) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    out.* = withCapacityC(capacity, roc_ops);
}

/// Wrapper: strDropPrefix(RocStr, RocStr, *RocOps) -> RocStr
pub fn roc_builtins_str_drop_prefix(out: *RocStr, a_bytes: ?[*]u8, a_len: usize, a_cap: usize, b_bytes: ?[*]u8, b_len: usize, b_cap: usize) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const a = RocStr{ .bytes = a_bytes, .length = a_len, .capacity_or_alloc_ptr = a_cap };
    const b = RocStr{ .bytes = b_bytes, .length = b_len, .capacity_or_alloc_ptr = b_cap };
    out.* = strDropPrefix(a, b, roc_ops);
}

/// Wrapper: strDropSuffix(RocStr, RocStr, *RocOps) -> RocStr
pub fn roc_builtins_str_drop_suffix(out: *RocStr, a_bytes: ?[*]u8, a_len: usize, a_cap: usize, b_bytes: ?[*]u8, b_len: usize, b_cap: usize) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const a = RocStr{ .bytes = a_bytes, .length = a_len, .capacity_or_alloc_ptr = a_cap };
    const b = RocStr{ .bytes = b_bytes, .length = b_len, .capacity_or_alloc_ptr = b_cap };
    out.* = strDropSuffix(a, b, roc_ops);
}

/// Wrapper: strWithAsciiLowercased(RocStr, UpdateMode, *RocOps) -> RocStr.
/// The update mode is forwarded to the builtin's uniqueness check; `.InPlace`
/// skips it.
pub fn roc_builtins_str_with_ascii_lowercased(out: *RocStr, str_bytes: ?[*]u8, str_len: usize, str_cap: usize, update_mode: utils.UpdateMode) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const s = RocStr{ .bytes = str_bytes, .length = str_len, .capacity_or_alloc_ptr = str_cap };
    out.* = strWithAsciiLowercased(s, update_mode, roc_ops);
}

/// Wrapper: strWithAsciiUppercased(RocStr, UpdateMode, *RocOps) -> RocStr.
/// The update mode is forwarded to the builtin's uniqueness check; `.InPlace`
/// skips it.
pub fn roc_builtins_str_with_ascii_uppercased(out: *RocStr, str_bytes: ?[*]u8, str_len: usize, str_cap: usize, update_mode: utils.UpdateMode) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const s = RocStr{ .bytes = str_bytes, .length = str_len, .capacity_or_alloc_ptr = str_cap };
    out.* = strWithAsciiUppercased(s, update_mode, roc_ops);
}

/// Wrapper for private validated-byte construction. The input remains borrowed.
pub fn roc_builtins_str_from_utf8_validated(out: *RocStr, bytes: ?[*]u8, len: usize, cap: usize) callconv(.c) void {
    out.* = str.fromUtf8Validated(.{ .bytes = bytes, .length = len, .capacity_or_alloc_ptr = cap }, in_process_host.ops());
}

/// Wrapper for the private inline-sized UTF-16 decode. The input remains borrowed.
pub fn roc_builtins_str_from_utf16_le_short(out: *RocStr, bytes: ?[*]u8, len: usize, cap: usize) callconv(.c) void {
    out.* = str.fromUtf16LeShort(.{ .bytes = bytes, .length = len, .capacity_or_alloc_ptr = cap }, in_process_host.ops());
}
/// Wrapper for the private big-endian UTF-16 byte decode. Borrows its input.
pub fn roc_builtins_str_from_utf16_be_short(out: *RocStr, bytes: ?[*]u8, len: usize, cap: usize) callconv(.c) void {
    out.* = str.fromUtf16BeShort(.{ .bytes = bytes, .length = len, .capacity_or_alloc_ptr = cap }, in_process_host.ops());
}

/// Wrapper for the private inline-sized UTF-32 decode. The input remains borrowed.
pub fn roc_builtins_str_from_utf32_le_short(out: *RocStr, bytes: ?[*]u8, len: usize, cap: usize) callconv(.c) void {
    out.* = str.fromUtf32LeShort(.{ .bytes = bytes, .length = len, .capacity_or_alloc_ptr = cap }, in_process_host.ops());
}
/// Wrapper for the private big-endian UTF-32 byte decode. Borrows its input.
pub fn roc_builtins_str_from_utf32_be_short(out: *RocStr, bytes: ?[*]u8, len: usize, cap: usize) callconv(.c) void {
    out.* = str.fromUtf32BeShort(.{ .bytes = bytes, .length = len, .capacity_or_alloc_ptr = cap }, in_process_host.ops());
}

/// Wrapper: fromUtf8Lossy(RocList, *RocOps) -> RocStr
pub fn roc_builtins_str_from_utf8_lossy(out: *RocStr, list_bytes: ?[*]u8, list_len: usize, list_cap: usize) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    out.* = fromUtf8Lossy(l, roc_ops);
}

/// Wrapper: fromUtf8C(RocList, UpdateMode, *RocOps) -> FromUtf8Try
pub fn roc_builtins_str_from_utf8(out: [*]u8, list_bytes: ?[*]u8, list_len: usize, list_cap: usize) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    const result: FromUtf8Try = str.fromUtf8C(l, .Immutable, roc_ops);
    @as(*FromUtf8Try, @ptrCast(@alignCast(out))).* = result;
}

fn writeDiscriminant(out: [*]u8, offset: u32, size: u32, value: u64, roc_ops: *RocOps) void {
    switch (size) {
        0 => {},
        1 => utils.writeAs(u8, out + offset, @truncate(value), @src()),
        2 => utils.writeAs(u16, out + offset, @truncate(value), @src()),
        4 => utils.writeAs(u32, out + offset, @truncate(value), @src()),
        8 => utils.writeAs(u64, out + offset, value, @src()),
        else => utils.builtinInvariant(roc_ops, "tag union discriminant size is not 0, 1, 2, 4, or 8"),
    }
}

/// Where `roc_builtins_str_from_utf8_result` writes its result: a
/// `Try(Str, { index : U64, problem : Utf8Problem })`, whose `Err` is
/// discriminant 0 and `Ok` is 1 (design.md "Builtins Build Their Own Tag
/// Unions").
pub const StrFromUtf8Layout = extern struct {
    disc_offset: u32,
    disc_size: u32,
    err_index_offset: u32,
    err_problem_offset: u32,
};

/// Converts a UTF-8 byte list to a RocStr, writing the full result union (string or error details) to an output buffer.
pub fn roc_builtins_str_from_utf8_result(out: [*]u8, list_bytes: ?[*]u8, list_len: usize, list_cap: usize, layout: *const StrFromUtf8Layout) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    const result = str.fromUtf8C(l, .Immutable, roc_ops);

    if (result.is_ok) {
        utils.writeAs(RocStr, out, result.string, @src());
        writeDiscriminant(out, layout.disc_offset, layout.disc_size, 1, roc_ops);
        return;
    }

    utils.writeAs(u64, out + layout.err_index_offset, result.byte_index, @src());
    utils.writeAs(u8, out + layout.err_problem_offset, @backingInt(result.problem_code), @src());
    writeDiscriminant(out, layout.disc_offset, layout.disc_size, 0, roc_ops);
}

/// Wrapper: strEscapeAndQuote(RocStr, *RocOps) -> RocStr
pub fn roc_builtins_str_escape_and_quote(out: *RocStr, str_bytes: ?[*]u8, str_len: usize, str_cap: usize) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const arg = RocStr{ .bytes = str_bytes, .length = str_len, .capacity_or_alloc_ptr = str_cap };
    out.* = str.strEscapeAndQuote(arg, roc_ops);
}

/// Wrapper: project a runtime RocStr to the host crash ABI using the actual RocStr storage.
pub fn roc_builtins_crash_str(str_ptr: *const RocStr) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    roc_ops.crash(str_ptr.asSlice());
}

/// Wrapper: project a runtime RocStr to the host dbg ABI using the actual RocStr storage.
pub fn roc_builtins_dbg_str(str_ptr: *const RocStr) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    roc_ops.dbg(str_ptr.asSlice());
}

const ExpectErrRegionRecorder = in_process_host.ExpectErrRegionRecorder;

/// The recorder for a `?` region. The compiler's own process records it
/// directly. The LLVM bitcode flavor is compiled as wasm64 and retargeted, so
/// it references the recorder by name: the compiler's relocatable loader binds
/// the name to the recorder when it loads an in-process object, and a platform
/// executable resolves the weak reference to null. That address is only known at link time, so the null
/// check happens at runtime, and the empty asm keeps the optimizer from
/// assuming the weak reference is defined. Every other platform-role object
/// has no recorder, since only the compiler's process reads the region back.
inline fn expectErrRegionRecorder() ?ExpectErrRegionRecorder {
    if (in_process_host.expectErrRegionRecorder()) |recorder| return recorder;
    if (comptime builtin.target.cpu.arch != .wasm64) return null;
    const recorder = @extern(ExpectErrRegionRecorder, .{ .name = in_process_host.roc_expect_err_region, .linkage = .weak });
    var address: usize = if (recorder) |pointer| @intFromPtr(pointer) else 0;
    asm volatile (""
        : [address] "+r" (address),
    );
    if (address == 0) return null;
    return @ptrFromInt(address);
}

/// Fail a top-level expect whose `?` operator evaluated an Err, reporting the
/// runtime-built message (which includes the rendered Err value) and the
/// source region of the `?` expression. Terminates evaluation via the host's
/// crash callback; the message carries the expect-specific wording.
pub fn roc_builtins_expect_err_str(str_ptr: *const RocStr, region_start: u32, region_end: u32) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    if (expectErrRegionRecorder()) |record| record(region_start, region_end);
    roc_ops.crash(str_ptr.asSlice());
}

const CheckedErrorRecorder = in_process_host.CheckedErrorRecorder;

/// The recorder for a crash at code checking rejected, resolved exactly like
/// `expectErrRegionRecorder`.
inline fn checkedErrorRecorder() ?CheckedErrorRecorder {
    if (in_process_host.checkedErrorRecorder()) |recorder| return recorder;
    if (comptime builtin.target.cpu.arch != .wasm64) return null;
    const recorder = @extern(CheckedErrorRecorder, .{ .name = in_process_host.roc_checked_error_reached, .linkage = .weak });
    var address: usize = if (recorder) |pointer| @intFromPtr(pointer) else 0;
    asm volatile (""
        : [address] "+r" (address),
    );
    if (address == 0) return null;
    return @ptrFromInt(address);
}

/// Crash at code checking rejected and already reported, using static message
/// bytes owned by generated code. Records the fact first, so a test harness
/// counts the evaluation as blocked by that problem rather than as a crash.
pub fn roc_builtins_checked_error_crashed(msg_bytes: [*]const u8, msg_len: usize) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    if (checkedErrorRecorder()) |record| record();
    roc_ops.crash(msg_bytes[0..msg_len]);
}

/// Crash at code checking rejected and already reported, with a runtime
/// RocStr message. Records the fact first, like `roc_builtins_checked_error_crashed`.
pub fn roc_builtins_checked_error_crash_str(str_ptr: *const RocStr) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    if (checkedErrorRecorder()) |record| record();
    roc_ops.crash(str_ptr.asSlice());
}

/// Report a failed `expect` using static message bytes owned by generated code.
pub fn roc_builtins_roc_expect_failed(msg_bytes: [*]const u8, msg_len: usize) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    roc_ops.expectFailed(msg_bytes[0..msg_len]);
}

/// Report a Roc crash using static message bytes owned by generated code.
pub fn roc_builtins_roc_crashed(msg_bytes: [*]const u8, msg_len: usize) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    roc_ops.crash(msg_bytes[0..msg_len]);
}

// ═══════════════════════════════════════════════════════════════════════════
// List Wrappers
// ═══════════════════════════════════════════════════════════════════════════

fn strListElementDecref(context: ?*anyopaque, element: ?[*]u8) callconv(.c) void {
    if (element == null) return;
    const ctx = context orelse unreachable; // roc_builtins_list_decref_str, the only user of this callback, passes roc_ops as its context
    const str_ptr: *RocStr = utils.alignedPtrCast(*RocStr, element.?, @src());
    const roc_ops: *RocOps = utils.alignedPtrCast(*RocOps, @as([*]u8, @ptrCast(ctx)), @src());
    str_ptr.decref(roc_ops);
}

fn requireElementIncref(element_incref: ?RcIncFn, roc_ops: *RocOps) RcIncFn {
    return element_incref orelse utils.builtinInvariant(roc_ops, "list wrapper received no element incref callback for refcounted elements");
}

fn requireElementDecref(element_decref: ?RcDropFn, roc_ops: *RocOps) RcDropFn {
    return element_decref orelse utils.builtinInvariant(roc_ops, "list wrapper received no element decref callback for refcounted elements");
}

/// The element-callback context for a compiled `decref` helper is the
/// helper's own address, so each element visit loads nothing before calling it.
fn elementDecrefContext(callback: RcDropFn) ?*anyopaque {
    return @ptrFromInt(@intFromPtr(callback));
}

/// The element-callback context for a compiled `incref` helper is the
/// helper's own address, so each element visit loads nothing before calling it.
fn elementIncrefContext(callback: RcIncFn) ?*anyopaque {
    return @ptrFromInt(@intFromPtr(callback));
}

fn callbackListElementDecref(context: ?*anyopaque, element: ?[*]u8) callconv(.c) void {
    if (element == null) return;
    const callback: RcDropFn = @ptrFromInt(@intFromPtr(context orelse unreachable)); // every use of this callback in this file pairs it with elementDecrefContext, whose context is the non-null helper address
    callback(element);
}

fn callbackListElementIncref(context: ?*anyopaque, element: ?[*]u8) callconv(.c) void {
    if (element == null) return;
    const callback: RcIncFn = @ptrFromInt(@intFromPtr(context orelse unreachable)); // every use of this callback in this file pairs it with elementIncrefContext, whose context is the non-null helper address
    callback(element, 1);
}

/// Wrapper: listWithCapacity
pub fn roc_builtins_list_with_capacity(out: *RocList, capacity: u64, alignment: u32, element_width: usize, elements_refcounted: bool) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    out.* = listWithCapacity(capacity, alignment, element_width, elements_refcounted, null, @ptrCast(&rcNone), roc_ops);
}

/// Wrapper: listAppendUnsafe
pub fn roc_builtins_list_append_unsafe(out: *RocList, list_bytes: ?[*]u8, list_len: usize, list_cap: usize, element: ?[*]const u8, element_width: usize) callconv(.c) void {
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    out.* = listAppendUnsafe(l, @constCast(element), element_width, @ptrCast(&copy_fallback));
}

/// Wrapper: listMapCanReuse
pub fn roc_builtins_list_map_can_reuse(list_bytes: ?[*]u8, list_len: usize, list_cap: usize) callconv(.c) u8 {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    return @intFromBool(list.listMapCanReuse(l, roc_ops));
}

/// Wrapper: listConcat(RocList, RocList, alignment, element_width, ..., *RocOps) -> RocList.
/// `update_modes` carries one bit per list argument (bit 0 = a, bit 1 = b); a
/// set bit selects `.InPlace` for that argument's uniqueness check, skipping
/// it. The two modes travel as one 8-byte parameter because the dev call
/// builder writes every stack argument as an 8-byte slot, which only matches
/// the C ABI when no two sub-8-byte parameters are adjacent on the stack.
pub fn roc_builtins_list_concat(out: *RocList, a_bytes: ?[*]u8, a_len: usize, a_cap: usize, b_bytes: ?[*]u8, b_len: usize, b_cap: usize, alignment: u32, element_width: usize, elements_refcounted: bool, element_incref: ?RcIncFn, element_decref: ?RcDropFn, update_modes: u64) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const a = RocList{ .bytes = a_bytes, .length = a_len, .capacity_or_alloc_ptr = a_cap };
    const b = RocList{ .bytes = b_bytes, .length = b_len, .capacity_or_alloc_ptr = b_cap };
    const update_mode_a: utils.UpdateMode = if (update_modes & 1 != 0) .InPlace else .Immutable;
    const update_mode_b: utils.UpdateMode = if (update_modes & 2 != 0) .InPlace else .Immutable;
    if (elements_refcounted) {
        const inc_ctx = elementIncrefContext(requireElementIncref(element_incref, roc_ops));
        const dec_ctx = elementDecrefContext(requireElementDecref(element_decref, roc_ops));
        out.* = listConcat(
            a,
            b,
            alignment,
            element_width,
            true,
            inc_ctx,
            &callbackListElementIncref,
            dec_ctx,
            &callbackListElementDecref,
            update_mode_a,
            update_mode_b,
            roc_ops,
        );
    } else {
        out.* = listConcat(a, b, alignment, element_width, false, null, @ptrCast(&rcNone), null, @ptrCast(&rcNone), update_mode_a, update_mode_b, roc_ops);
    }
}

/// Wrapper: listAppendRangeWithin(RocList, start, count, alignment, element_width, ..., *RocOps) -> RocList.
/// The update mode is forwarded to the builtin's uniqueness check; `.InPlace`
/// skips it.
pub fn roc_builtins_list_append_range_within(out: *RocList, list_bytes: ?[*]u8, list_len: usize, list_cap: usize, start: u64, count: u64, alignment: u32, element_width: usize, elements_refcounted: bool, element_incref: ?RcIncFn, element_decref: ?RcDropFn, update_mode: utils.UpdateMode) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    if (elements_refcounted) {
        const inc_ctx = elementIncrefContext(requireElementIncref(element_incref, roc_ops));
        const dec_ctx = elementDecrefContext(requireElementDecref(element_decref, roc_ops));
        out.* = listAppendRangeWithin(l, start, count, alignment, element_width, true, inc_ctx, &callbackListElementIncref, dec_ctx, &callbackListElementDecref, update_mode, roc_ops);
    } else {
        out.* = listAppendRangeWithin(l, start, count, alignment, element_width, false, null, @ptrCast(&rcNone), null, @ptrCast(&rcNone), update_mode, roc_ops);
    }
}

/// Wrapper: listCopyRangeWithin(RocList, dest_index, src_index, count, alignment, element_width, ..., *RocOps) -> RocList.
/// Both ranges are already validated by the caller; overlap behaves like a
/// memmove.
pub fn roc_builtins_list_copy_range_within(out: *RocList, list_bytes: ?[*]u8, list_len: usize, list_cap: usize, dest_index: u64, src_index: u64, count: u64, alignment: u32, element_width: usize, elements_refcounted: bool, element_incref: ?RcIncFn, element_decref: ?RcDropFn) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    if (elements_refcounted) {
        const inc_ctx = elementIncrefContext(requireElementIncref(element_incref, roc_ops));
        const dec_ctx = elementDecrefContext(requireElementDecref(element_decref, roc_ops));
        out.* = listCopyRangeWithin(l, dest_index, src_index, count, alignment, element_width, true, inc_ctx, &callbackListElementIncref, dec_ctx, &callbackListElementDecref, roc_ops);
    } else {
        out.* = listCopyRangeWithin(l, dest_index, src_index, count, alignment, element_width, false, null, @ptrCast(&rcNone), null, @ptrCast(&rcNone), roc_ops);
    }
}

/// Wrapper: listAppendRangeWithinUnsafe(RocList, start, count, element_width, ..., *RocOps) -> RocList.
/// Every ownership and capacity check is already discharged by the caller.
pub fn roc_builtins_list_append_range_within_unsafe(out: *RocList, list_bytes: ?[*]u8, list_len: usize, list_cap: usize, start: u64, count: u64, element_width: usize, elements_refcounted: bool, element_incref: ?RcIncFn) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    if (elements_refcounted) {
        const inc_ctx = elementIncrefContext(requireElementIncref(element_incref, roc_ops));
        out.* = list.listAppendRangeWithinUnsafe(l, start, count, element_width, true, inc_ctx, &callbackListElementIncref, roc_ops);
    } else {
        out.* = list.listAppendRangeWithinUnsafe(l, start, count, element_width, false, null, @ptrCast(&rcNone), roc_ops);
    }
}

/// Wrapper: listSlackUnique(RocList, *RocOps) -> U64: elements appendable in
/// place without any further ownership or capacity check.
pub fn roc_builtins_list_slack_unique(list_bytes: ?[*]u8, list_len: usize, list_cap: usize) callconv(.c) u64 {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    return list.listSlackUnique(l, roc_ops);
}

/// Wrapper: listOwnedUnique(RocList, *RocOps) -> U64: one when element
/// overwrites may run in place without any further ownership check.
pub fn roc_builtins_list_owned_unique(list_bytes: ?[*]u8, list_len: usize, list_cap: usize) callconv(.c) u64 {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    return list.listOwnedUnique(l, roc_ops);
}

/// Wrapper: listAppendSublist(RocList, RocList src, start, len, alignment, element_width, ..., *RocOps) -> RocList.
/// The source list is borrowed: only copied elements gain references. The
/// update mode is forwarded to the destination's uniqueness check; `.InPlace`
/// skips it.
pub fn roc_builtins_list_append_sublist(out: *RocList, list_bytes: ?[*]u8, list_len: usize, list_cap: usize, src_bytes: ?[*]u8, src_len: usize, src_cap: usize, start: u64, len: u64, alignment: u32, element_width: usize, elements_refcounted: bool, element_incref: ?RcIncFn, element_decref: ?RcDropFn, update_mode: utils.UpdateMode) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    const src = RocList{ .bytes = src_bytes, .length = src_len, .capacity_or_alloc_ptr = src_cap };
    if (elements_refcounted) {
        const inc_ctx = elementIncrefContext(requireElementIncref(element_incref, roc_ops));
        const dec_ctx = elementDecrefContext(requireElementDecref(element_decref, roc_ops));
        out.* = listAppendSublist(l, src, start, len, alignment, element_width, true, inc_ctx, &callbackListElementIncref, dec_ctx, &callbackListElementDecref, update_mode, roc_ops);
    } else {
        out.* = listAppendSublist(l, src, start, len, alignment, element_width, false, null, @ptrCast(&rcNone), null, @ptrCast(&rcNone), update_mode, roc_ops);
    }
}

/// Wrapper: listAppendLeBytes(RocList, value, count, alignment, ..., *RocOps) -> RocList.
/// The update mode is forwarded to the builtin's uniqueness check; `.InPlace`
/// skips it.
pub fn roc_builtins_list_append_le_bytes(out: *RocList, list_bytes: ?[*]u8, list_len: usize, list_cap: usize, value: u64, count: u64, alignment: u32, update_mode: utils.UpdateMode) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    out.* = listAppendLeBytes(l, value, count, alignment, update_mode, roc_ops);
}

/// Wrapper: listPrepend(RocList, alignment, element, element_width, ..., *RocOps) -> RocList.
/// The update mode is forwarded to the builtin's uniqueness check; `.InPlace`
/// skips it.
pub fn roc_builtins_list_prepend(out: *RocList, list_bytes: ?[*]u8, list_len: usize, list_cap: usize, alignment: u32, element: ?[*]u8, element_width: usize, elements_refcounted: bool, element_incref: ?RcIncFn, element_decref: ?RcDropFn, update_mode: utils.UpdateMode) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    if (elements_refcounted) {
        const inc_ctx = elementIncrefContext(requireElementIncref(element_incref, roc_ops));
        const dec_ctx = elementDecrefContext(requireElementDecref(element_decref, roc_ops));
        out.* = listPrepend(l, alignment, element, element_width, true, inc_ctx, &callbackListElementIncref, dec_ctx, &callbackListElementDecref, update_mode, &copy_fallback, roc_ops);
    } else {
        out.* = listPrepend(l, alignment, element, element_width, false, null, @ptrCast(&rcNone), null, @ptrCast(&rcNone), update_mode, &copy_fallback, roc_ops);
    }
}

/// Wrapper: listSublist for sublist/drop_first/drop_last/take_first/take_last.
/// The update mode is forwarded to the builtin's uniqueness checks; `.InPlace`
/// skips them.
pub fn roc_builtins_list_sublist(out: *RocList, list_bytes: ?[*]u8, list_len: usize, list_cap: usize, alignment: u32, element_width: usize, start: u64, len: u64, elements_refcounted: bool, element_decref: ?RcDropFn, update_mode: utils.UpdateMode) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    if (elements_refcounted) {
        const dec_ctx = elementDecrefContext(requireElementDecref(element_decref, roc_ops));
        out.* = listSublist(l, alignment, element_width, true, start, len, dec_ctx, &callbackListElementDecref, update_mode, roc_ops);
    } else {
        out.* = listSublist(l, alignment, element_width, false, start, len, null, @ptrCast(&rcNone), update_mode, roc_ops);
    }
}

/// Wrapper for the ARC-selected borrowed List.sublist view.
pub fn roc_builtins_list_sublist_borrowed(out: *RocList, list_bytes: ?[*]u8, list_len: usize, list_cap: usize, element_width: usize, start: u64, len: u64, elements_refcounted: bool) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    out.* = listSublistBorrowed(l, element_width, start, len, elements_refcounted, roc_ops);
}

/// Wrapper: listClear(list) -> List. The update mode is forwarded to the
/// builtin's uniqueness check; `.InPlace` skips it.
pub fn roc_builtins_list_clear(out: *RocList, list_bytes: ?[*]u8, list_len: usize, list_cap: usize, alignment: u32, element_width: usize, elements_refcounted: bool, element_decref: ?RcDropFn, update_mode: utils.UpdateMode) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    if (elements_refcounted) {
        const dec_ctx = elementDecrefContext(requireElementDecref(element_decref, roc_ops));
        out.* = listClear(l, alignment, element_width, true, dec_ctx, &callbackListElementDecref, update_mode, roc_ops);
    } else {
        out.* = listClear(l, alignment, element_width, false, null, @ptrCast(&rcNone), update_mode, roc_ops);
    }
}

/// Wrapper: listDropAt(list, index) -> List. The update mode is forwarded to
/// the builtin's uniqueness check; `.InPlace` skips it.
pub fn roc_builtins_list_drop_at(out: *RocList, list_bytes: ?[*]u8, list_len: usize, list_cap: usize, alignment: u32, element_width: usize, index: u64, elements_refcounted: bool, element_incref: ?RcIncFn, element_decref: ?RcDropFn, update_mode: utils.UpdateMode) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    if (elements_refcounted) {
        const inc_ctx = elementIncrefContext(requireElementIncref(element_incref, roc_ops));
        const dec_ctx = elementDecrefContext(requireElementDecref(element_decref, roc_ops));
        out.* = listDropAt(l, alignment, element_width, true, index, inc_ctx, &callbackListElementIncref, dec_ctx, &callbackListElementDecref, update_mode, roc_ops);
    } else {
        out.* = listDropAt(l, alignment, element_width, false, index, null, @ptrCast(&rcNone), null, @ptrCast(&rcNone), update_mode, roc_ops);
    }
}

/// Wrapper: listReplace for list_set. An `.InPlace` update mode means the
/// compiler proved the list unique, so the uniqueness-checked copy-on-write
/// entry is bypassed in favor of listReplaceInPlace.
pub fn roc_builtins_list_replace(out: *RocList, list_bytes: ?[*]u8, list_len: usize, list_cap: usize, alignment: u32, index: u64, element: ?[*]u8, element_width: usize, out_element: ?[*]u8, elements_refcounted: bool, element_incref: ?RcIncFn, element_decref: ?RcDropFn, update_mode: utils.UpdateMode) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    if (update_mode == .InPlace) {
        out.* = list.listReplaceInPlace(l, index, element, element_width, out_element, &copy_fallback);
        return;
    }
    if (elements_refcounted) {
        const inc_ctx = elementIncrefContext(requireElementIncref(element_incref, roc_ops));
        const dec_ctx = elementDecrefContext(requireElementDecref(element_decref, roc_ops));
        out.* = listReplace(l, alignment, index, element, element_width, true, inc_ctx, &callbackListElementIncref, dec_ctx, &callbackListElementDecref, out_element, &copy_fallback, roc_ops);
    } else {
        out.* = listReplace(l, alignment, index, element, element_width, false, null, @ptrCast(&rcNone), null, @ptrCast(&rcNone), out_element, &copy_fallback, roc_ops);
    }
}

/// Wrapper for list_set. The displaced element is released because it is not
/// returned to Roc code.
pub fn roc_builtins_list_set(out: *RocList, list_bytes: ?[*]u8, list_len: usize, list_cap: usize, alignment: u32, index: u64, element: ?[*]u8, element_width: usize, elements_refcounted: bool, element_incref: ?RcIncFn, element_decref: ?RcDropFn, update_mode: utils.UpdateMode) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    if (elements_refcounted) {
        const inc_ctx = elementIncrefContext(requireElementIncref(element_incref, roc_ops));
        const dec_ctx = elementDecrefContext(requireElementDecref(element_decref, roc_ops));
        out.* = listSet(l, alignment, index, element, element_width, true, inc_ctx, &callbackListElementIncref, dec_ctx, &callbackListElementDecref, update_mode, &copy_fallback, roc_ops);
    } else {
        out.* = listSet(l, alignment, index, element, element_width, false, null, @ptrCast(&rcNone), null, @ptrCast(&rcNone), update_mode, &copy_fallback, roc_ops);
    }
}

/// Wrapper: listSwap for list_swap. The update mode is forwarded to the
/// builtin's uniqueness check; `.InPlace` skips it.
pub fn roc_builtins_list_swap(out: *RocList, list_bytes: ?[*]u8, list_len: usize, list_cap: usize, alignment: u32, element_width: usize, index_1: u64, index_2: u64, elements_refcounted: bool, element_incref: ?RcIncFn, element_decref: ?RcDropFn, update_mode: utils.UpdateMode) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    if (elements_refcounted) {
        const inc_ctx = elementIncrefContext(requireElementIncref(element_incref, roc_ops));
        const dec_ctx = elementDecrefContext(requireElementDecref(element_decref, roc_ops));
        out.* = listSwap(l, alignment, element_width, index_1, index_2, true, inc_ctx, &callbackListElementIncref, dec_ctx, &callbackListElementDecref, update_mode, &copy_fallback, roc_ops);
    } else {
        out.* = listSwap(l, alignment, element_width, index_1, index_2, false, null, @ptrCast(&rcNone), null, @ptrCast(&rcNone), update_mode, &copy_fallback, roc_ops);
    }
}

/// Wrapper: listReserve. The update mode is forwarded to the builtin's
/// uniqueness check; `.InPlace` skips it.
pub fn roc_builtins_list_reserve(out: *RocList, list_bytes: ?[*]u8, list_len: usize, list_cap: usize, alignment: u32, spare: u64, element_width: usize, elements_refcounted: bool, element_incref: ?RcIncFn, element_decref: ?RcDropFn, update_mode: utils.UpdateMode) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    if (elements_refcounted) {
        const inc_ctx = elementIncrefContext(requireElementIncref(element_incref, roc_ops));
        const dec_ctx = elementDecrefContext(requireElementDecref(element_decref, roc_ops));
        out.* = listReserve(l, alignment, spare, element_width, true, inc_ctx, &callbackListElementIncref, dec_ctx, &callbackListElementDecref, update_mode, roc_ops);
    } else {
        out.* = listReserve(l, alignment, spare, element_width, false, null, @ptrCast(&rcNone), null, @ptrCast(&rcNone), update_mode, roc_ops);
    }
}

/// Wrapper: listReserveForAppend. The update mode is forwarded to the
/// builtin's uniqueness check; `.InPlace` skips it.
pub fn roc_builtins_list_reserve_for_append(out: *RocList, list_bytes: ?[*]u8, list_len: usize, list_cap: usize, alignment: u32, spare: u64, element_width: usize, elements_refcounted: bool, element_incref: ?RcIncFn, element_decref: ?RcDropFn, update_mode: utils.UpdateMode) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    if (elements_refcounted) {
        const inc_ctx = elementIncrefContext(requireElementIncref(element_incref, roc_ops));
        const dec_ctx = elementDecrefContext(requireElementDecref(element_decref, roc_ops));
        out.* = listReserveForAppend(l, alignment, spare, element_width, true, inc_ctx, &callbackListElementIncref, dec_ctx, &callbackListElementDecref, update_mode, roc_ops);
    } else {
        out.* = listReserveForAppend(l, alignment, spare, element_width, false, null, @ptrCast(&rcNone), null, @ptrCast(&rcNone), update_mode, roc_ops);
    }
}

/// Wrapper: listReleaseExcessCapacity. The update mode is forwarded to the
/// builtin's uniqueness check; `.InPlace` skips it.
pub fn roc_builtins_list_release_excess_capacity(out: *RocList, list_bytes: ?[*]u8, list_len: usize, list_cap: usize, alignment: u32, element_width: usize, elements_refcounted: bool, element_incref: ?RcIncFn, element_decref: ?RcDropFn, update_mode: utils.UpdateMode) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    if (elements_refcounted) {
        const inc_ctx = elementIncrefContext(requireElementIncref(element_incref, roc_ops));
        const dec_ctx = elementDecrefContext(requireElementDecref(element_decref, roc_ops));
        out.* = listReleaseExcessCapacity(l, alignment, element_width, true, inc_ctx, &callbackListElementIncref, dec_ctx, &callbackListElementDecref, update_mode, roc_ops);
    } else {
        out.* = listReleaseExcessCapacity(l, alignment, element_width, false, null, @ptrCast(&rcNone), null, @ptrCast(&rcNone), update_mode, roc_ops);
    }
}

test "roc_builtins_list_replace InPlace mutates the unique allocation without a uniqueness check" {
    var env = utils.TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const saved_host = in_process_host.enter(env.getOps(), null);
    defer in_process_host.leave(saved_host);

    const data = [_]u8{ 10, 20, 30, 40 };
    const l = RocList.fromSlice(u8, data[0..], false, env.getOps());
    const original_bytes = l.bytes;

    const new_element: u8 = 99;
    var out_element: u8 = 0;
    var out: RocList = undefined;
    roc_builtins_list_replace(&out, l.bytes, l.length, l.capacity_or_alloc_ptr, @alignOf(u8), 2, @ptrCast(@constCast(&new_element)), @sizeOf(u8), @ptrCast(&out_element), false, null, null, .InPlace);
    defer out.decref(@alignOf(u8), @sizeOf(u8), false, null, list.rcNone, env.getOps());

    try std.testing.expectEqual(original_bytes, out.bytes);
    try std.testing.expectEqual(@as(u8, 30), out_element);
    const elements = out.elements(u8).?[0..out.len()];
    try std.testing.expectEqual(@as(u8, 10), elements[0]);
    try std.testing.expectEqual(@as(u8, 20), elements[1]);
    try std.testing.expectEqual(@as(u8, 99), elements[2]);
    try std.testing.expectEqual(@as(u8, 40), elements[3]);
}

test "roc_builtins_list_swap InPlace mutates the unique allocation without a uniqueness check" {
    var env = utils.TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const saved_host = in_process_host.enter(env.getOps(), null);
    defer in_process_host.leave(saved_host);

    const data = [_]u16{ 1, 2, 3 };
    const l = RocList.fromSlice(u16, data[0..], false, env.getOps());
    const original_bytes = l.bytes;

    var out: RocList = undefined;
    roc_builtins_list_swap(&out, l.bytes, l.length, l.capacity_or_alloc_ptr, @alignOf(u16), @sizeOf(u16), 0, 2, false, null, null, .InPlace);
    defer out.decref(@alignOf(u16), @sizeOf(u16), false, null, list.rcNone, env.getOps());

    try std.testing.expectEqual(original_bytes, out.bytes);
    const elements = out.elements(u16).?[0..out.len()];
    try std.testing.expectEqual(@as(u16, 3), elements[0]);
    try std.testing.expectEqual(@as(u16, 2), elements[1]);
    try std.testing.expectEqual(@as(u16, 1), elements[2]);
}

/// Wrapper: incref a list with refcounted elements.
pub fn roc_builtins_list_incref(list_bytes: ?[*]u8, list_len: usize, list_cap: usize, amount: isize, elements_refcounted: bool) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    list.listIncref(l, amount, elements_refcounted, roc_ops);
}

/// Wrapper: incref a list whose allocation is proven thread-confined, so the
/// count update may use plain loads and stores.
pub fn roc_builtins_list_incref_single_thread(list_bytes: ?[*]u8, list_len: usize, list_cap: usize, amount: isize, elements_refcounted: bool) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    l.increfWithAtomicity(amount, elements_refcounted, .single_thread, roc_ops);
}

/// Wrapper: decref a List(Str), including decref of each string element when this releases the last reference
pub fn roc_builtins_list_decref_str(list_bytes: ?[*]u8, list_len: usize, list_cap: usize) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    listDecref(
        l,
        @alignOf(RocStr),
        @sizeOf(RocStr),
        true,
        @ptrCast(roc_ops),
        &strListElementDecref,
        roc_ops,
    );
}

/// Decref a Roc list and optionally run an element decref callback when this releases the last reference.
pub fn roc_builtins_list_decref_with(list_bytes: ?[*]u8, list_len: usize, list_cap: usize, alignment: u32, element_width: usize, element_decref: ?RcDropFn) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    if (element_decref) |callback| {
        const ctx = elementDecrefContext(callback);
        listDecref(
            l,
            alignment,
            element_width,
            true,
            ctx,
            &callbackListElementDecref,
            roc_ops,
        );
    } else {
        decrefDataPtrC(l.getAllocationDataPtr(roc_ops), alignment, false, roc_ops);
    }
}

/// Decref a list whose allocation is proven thread-confined: the list's own
/// count update uses plain loads and stores. Element cleanup runs through the
/// `element_decref` C function pointer, whose ABI carries no atomicity
/// parameter; the caller passes a callback whose body already matches the
/// single-thread statement. Visibility is containment-closed (design.md
/// "Thread-Confined Reference Counts"), so everything reachable from a
/// confined list is confined too.
pub fn roc_builtins_list_decref_with_single_thread(list_bytes: ?[*]u8, list_len: usize, list_cap: usize, alignment: u32, element_width: usize, element_decref: ?RcDropFn) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    if (element_decref) |callback| {
        if (!l.releaseAllocation(.single_thread, roc_ops)) return;
        if (l.getAllocationDataPtr(roc_ops)) |source| {
            const count = l.getAllocationElementCount(true, roc_ops);
            var i: usize = 0;
            while (i < count) : (i += 1) {
                callback(source + i * element_width);
            }
        }
        l.freeAllocation(alignment, true, roc_ops);
    } else {
        decrefDataPtrSingleThreadC(l.getAllocationDataPtr(roc_ops), alignment, false, roc_ops);
    }
}

/// Test stand-in for a compiled single-thread string-element decref helper.
fn strElementDecrefSingleThread(element: ?[*]u8) callconv(.c) void {
    const elem = element orelse return;
    const str_ptr: *RocStr = utils.alignedPtrCast(*RocStr, elem, @src());
    str_ptr.decrefWithAtomicity(.single_thread, in_process_host.ops());
}

test "roc_builtins_list_decref_with_single_thread frees a unique list of strings and its elements exactly once" {
    var env = utils.TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const saved_host = in_process_host.enter(env.getOps(), null);
    defer in_process_host.leave(saved_host);
    const ops = env.getOps();

    const strs = [_]RocStr{
        RocStr.fromSlice("first heap-allocated element, long enough", ops),
        RocStr.fromSlice("second heap-allocated element, long enough", ops),
    };
    const l = RocList.fromSlice(RocStr, strs[0..], true, ops);
    try std.testing.expectEqual(@as(usize, 3), env.getAllocationCount());

    roc_builtins_list_decref_with_single_thread(
        l.bytes,
        l.length,
        l.capacity_or_alloc_ptr,
        @alignOf(RocStr),
        @sizeOf(RocStr),
        &strElementDecrefSingleThread,
    );

    try std.testing.expectEqual(@as(usize, 0), env.getAllocationCount());
}

test "roc_builtins_list_decref_with_single_thread keeps an element alive while another handle shares it" {
    var env = utils.TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const saved_host = in_process_host.enter(env.getOps(), null);
    defer in_process_host.leave(saved_host);
    const ops = env.getOps();

    const shared = RocStr.fromSlice("shared heap-allocated element, long enough", ops);
    // A second handle held outside the list.
    shared.incref(1, ops);
    const strs = [_]RocStr{shared};
    const l = RocList.fromSlice(RocStr, strs[0..], true, ops);
    try std.testing.expectEqual(@as(usize, 2), env.getAllocationCount());

    roc_builtins_list_decref_with_single_thread(
        l.bytes,
        l.length,
        l.capacity_or_alloc_ptr,
        @alignOf(RocStr),
        @sizeOf(RocStr),
        &strElementDecrefSingleThread,
    );

    // The list allocation is gone; the string allocation survives with the
    // outside handle holding its now-unique reference.
    try std.testing.expectEqual(@as(usize, 1), env.getAllocationCount());
    try std.testing.expect(shared.isUnique());
    try std.testing.expectEqualStrings("shared heap-allocated element, long enough", shared.asSlice());

    shared.decrefWithAtomicity(.single_thread, ops);
    try std.testing.expectEqual(@as(usize, 0), env.getAllocationCount());
}

/// Free a Roc list and optionally run an element decref callback first.
pub fn roc_builtins_list_free_with(list_bytes: ?[*]u8, list_len: usize, list_cap: usize, alignment: u32, element_width: usize, element_decref: ?RcDropFn) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };

    if (element_decref) |callback| {
        const ctx = elementDecrefContext(callback);

        if (l.getAllocationDataPtr(roc_ops)) |source| {
            const count = l.getAllocationElementCount(true, roc_ops);
            var i: usize = 0;
            while (i < count) : (i += 1) {
                callbackListElementDecref(ctx, source + i * element_width);
            }
        }

        freeDataPtrC(l.getAllocationDataPtr(roc_ops), alignment, true, roc_ops);
    } else {
        freeDataPtrC(l.getAllocationDataPtr(roc_ops), alignment, false, roc_ops);
    }
}

/// Drop a list whose elements hold more lists of its own teardown (a list
/// on a cycle of its type), visiting the dying lists it reaches in a loop
/// instead of nesting a native frame per list (see `utils.DropQueue`).
///
/// `queue` is the queue of the teardown this call runs inside, or null when
/// it runs inside none. `element_drop` releases what one element holds and
/// receives the queue to pass on.
pub fn roc_builtins_list_drop_queued(list_ptr: *const RocList, alignment: u32, element_width: usize, element_drop: RcQueuedDropFn, queue: ?*utils.DropQueue, mode: utils.DropMode) callconv(.c) void {
    list_ptr.dropQueued(alignment, element_width, @intFromPtr(element_drop), queue, mode, element_drop, callQueuedDrop, in_process_host.ops());
}

fn callQueuedDrop(callback: RcQueuedDropFn, value: [*]u8, queue: *utils.DropQueue) void {
    callback(value, queue);
}

/// Prepare a boxed payload allocation for replacement.
///
/// The returned pointer is unique for the caller. It is either the original
/// payload pointer or a fresh payload copy whose nested refcounted children have
/// been retained.
pub fn roc_builtins_box_prepare_update(payload_ptr: ?[*]u8, payload_size: usize, payload_alignment: u32, payload_has_refcounted_children: bool, payload_incref: ?RcIncFn, payload_decref: ?RcDropFn, update_mode: utils.UpdateMode) callconv(.c) ?[*]u8 {
    const roc_ops = in_process_host.ops();
    if (payload_size == 0 or payload_ptr == null) {
        return payload_ptr;
    }

    if (update_mode == .InPlace or utils.isUnique(payload_ptr, roc_ops)) {
        return payload_ptr;
    }

    const fresh = allocateWithRefcountC(
        payload_size,
        payload_alignment,
        payload_has_refcounted_children,
        roc_ops,
    );
    @memcpy(fresh[0..payload_size], payload_ptr.?[0..payload_size]);

    if (payload_has_refcounted_children) {
        const incref = payload_incref orelse utils.builtinInvariant(roc_ops, "box clone of a payload with refcounted children received no payload incref callback");
        incref(fresh, 1);
    }

    roc_builtins_box_decref_with(payload_ptr, payload_alignment, payload_decref);
    return fresh;
}

/// Prepare a consumed boxed payload for complete overwrite: reuse its
/// allocation in place when unique (dropping any existing refcounted payload
/// children first), or release the shared box and allocate fresh uninitialized
/// storage of the same layout.
pub fn roc_builtins_box_prepare_overwrite(payload_ptr: ?[*]u8, payload_size: usize, payload_alignment: u32, payload_has_refcounted_children: bool, payload_decref: ?RcDropFn, update_mode: utils.UpdateMode) callconv(.c) ?[*]u8 {
    const roc_ops = in_process_host.ops();
    if (payload_size == 0 or payload_ptr == null) {
        return payload_ptr;
    }

    if (update_mode == .InPlace or utils.isUnique(payload_ptr, roc_ops)) {
        if (payload_has_refcounted_children) {
            const decref = payload_decref orelse utils.builtinInvariant(roc_ops, "box overwrite of a payload with refcounted children received no payload decref callback");
            decref(payload_ptr);
        }
        return payload_ptr;
    }

    roc_builtins_box_decref_with(payload_ptr, payload_alignment, payload_decref);
    return allocateWithRefcountC(
        payload_size,
        payload_alignment,
        payload_has_refcounted_children,
        roc_ops,
    );
}

/// Decref a boxed payload, running payload teardown when this releases the
/// box's last reference.
pub fn roc_builtins_box_decref_with(payload_ptr: ?[*]u8, payload_alignment: u32, payload_decref: ?RcDropFn) callconv(.c) void {
    boxDecrefWith(payload_ptr, payload_alignment, payload_decref, .atomic);
}

fn boxDecrefWith(payload_ptr: ?[*]u8, payload_alignment: u32, payload_decref: ?RcDropFn, atomicity: utils.RcAtomicity) void {
    const roc_ops = in_process_host.ops();
    if (!utils.releaseDataPtr(payload_ptr, atomicity, roc_ops)) return;
    if (payload_decref) |callback| callback(payload_ptr);
    freeDataPtrC(payload_ptr, payload_alignment, payload_decref != null, roc_ops);
}

/// Decref a boxed payload whose allocation is proven thread-confined: the box's
/// own count update uses plain loads and stores. Payload teardown runs through
/// the `payload_decref` C function pointer, whose ABI carries no atomicity
/// parameter; the caller passes a callback whose body already matches the
/// single-thread statement (see roc_builtins_list_decref_with_single_thread).
pub fn roc_builtins_box_decref_with_single_thread(payload_ptr: ?[*]u8, payload_alignment: u32, payload_decref: ?RcDropFn) callconv(.c) void {
    boxDecrefWith(payload_ptr, payload_alignment, payload_decref, .single_thread);
}

/// Free a boxed payload and optionally run payload teardown first.
pub fn roc_builtins_box_free_with(payload_ptr: ?[*]u8, payload_alignment: u32, payload_decref: ?RcDropFn) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const payload_has_refcounted_children = payload_decref != null;

    if (payload_decref) |callback| {
        callback(payload_ptr);
    }

    freeDataPtrC(payload_ptr, payload_alignment, payload_has_refcounted_children, roc_ops);
}

/// Drop a box whose payload holds more boxes of its own teardown (a box on a
/// cycle of its type), visiting the dying boxes it reaches in a loop instead
/// of nesting a native frame per box (see `utils.DropQueue` and
/// `roc_builtins_list_drop_queued`).
pub fn roc_builtins_box_drop_queued(payload_ptr: ?[*]u8, payload_alignment: u32, payload_drop: RcQueuedDropFn, queue: ?*utils.DropQueue, mode: utils.DropMode) callconv(.c) void {
    utils.boxDropQueued(payload_ptr, payload_alignment, @intFromPtr(payload_drop), queue, mode, payload_drop, callQueuedDrop, in_process_host.ops());
}

/// Incref a boxed erased callable payload pointer.
pub fn roc_builtins_erased_callable_incref(payload_ptr: ?[*]u8, amount: isize) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    erased_callable.incref(payload_ptr, amount, roc_ops);
}

/// Incref a boxed erased callable whose allocation is proven
/// thread-confined, with a plain count update.
pub fn roc_builtins_erased_callable_incref_single_thread(payload_ptr: ?[*]u8, amount: isize) callconv(.c) void {
    erased_callable.increfWithAtomicity(payload_ptr, amount, .single_thread, in_process_host.ops());
}

/// Decref a boxed erased callable payload pointer, running the payload's
/// `on_drop` callback if the outer refcount reaches zero.
pub fn roc_builtins_erased_callable_decref(payload_ptr: ?[*]u8) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    erased_callable.decref(payload_ptr, roc_ops);
}

/// Decref a boxed erased callable whose allocation is proven thread-confined:
/// the callable's own count update uses plain loads and stores. The `on_drop`
/// callback is selected at closure creation, which is not an RC statement and
/// makes no thread-confinement claim, so capture-level count updates behind it
/// stay atomic (atomic is always sound).
pub fn roc_builtins_erased_callable_decref_single_thread(payload_ptr: ?[*]u8) callconv(.c) void {
    erased_callable.decrefWithAtomicity(payload_ptr, .single_thread, in_process_host.ops());
}

/// Repack a consumed boxed erased callable allocation for a same-layout
/// replacement, reusing the old allocation when uniqueness permits.
pub fn roc_builtins_erased_callable_repack(reuse: ?[*]u8, callable_fn_ptr: erased_callable.CallableFnPtr, on_drop: ?erased_callable.OnDropFn, capture_src: ?[*]const u8, capture_size: usize, update_mode: utils.UpdateMode) callconv(.c) [*]u8 {
    const roc_ops = in_process_host.ops();
    return erased_callable.repack(
        reuse,
        callable_fn_ptr,
        on_drop,
        capture_src,
        capture_size,
        update_mode,
        roc_ops,
    );
}

/// Acquire the worker's record while leaving the nullable reuse unit alive.
pub fn roc_builtins_erased_capture_take(capture: [*]u8, owner: ?[*]u8, retain: RcIncFn, hot_reload: u8) callconv(.c) [*]u8 {
    return erased_callable.takeCapture(capture, owner, retain, hot_reload != 0, in_process_host.ops());
}

/// Free a boxed erased callable payload pointer, running the payload's
/// `on_drop` callback unconditionally first.
pub fn roc_builtins_erased_callable_free(payload_ptr: ?[*]u8) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    erased_callable.free(payload_ptr, roc_ops);
}

/// Enter the loaded dev-shim code image that contains the generated callsite.
pub fn roc_builtins_hot_reload_enter() callconv(.c) ?*anyopaque {
    if (comptime @hasDecl(@import("root"), "roc_hot_reload_enter")) {
        return @import("root").roc_hot_reload_enter(@returnAddress());
    }
    return null;
}

/// Leave a loaded dev-shim code image previously returned by hot_reload_enter.
pub fn roc_builtins_hot_reload_leave(code_ref: ?*anyopaque) callconv(.c) void {
    if (comptime @hasDecl(@import("root"), "roc_hot_reload_leave")) {
        @import("root").roc_hot_reload_leave(code_ref);
    }
}

/// Retain the loaded dev-shim code image that created an erased-callable
/// payload. The retained reference is released by
/// roc_builtins_hot_reload_erased_callable_drop.
pub fn roc_builtins_hot_reload_retain_current() callconv(.c) ?*anyopaque {
    if (comptime @hasDecl(@import("root"), "roc_hot_reload_retain_current")) {
        return @import("root").roc_hot_reload_retain_current(@returnAddress());
    }
    return null;
}

/// Final-drop callback for shim-execution erased callables that carry a
/// hot-reload capture prefix.
///
/// This fills `Payload.on_drop`, so it carries that slot's published host
/// signature and ignores the ops argument like any generated adapter.
pub fn roc_builtins_hot_reload_erased_callable_drop(capture_ptr: ?[*]u8, _: *RocOps) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const header = erased_callable.hotReloadCaptureHeader(capture_ptr) orelse return;
    const root = @import("root");
    if (header.original_on_drop) |original_on_drop| {
        original_on_drop(erased_callable.hotReloadAdjustedCapturePtr(capture_ptr), roc_ops);
    }
    if (comptime @hasDecl(root, "roc_hot_reload_release_retained")) {
        root.roc_hot_reload_release_retained(header.code_ref);
    } else {
        roc_builtins_hot_reload_leave(header.code_ref);
    }
}

/// Retain the state and code image of an independently copied shim capture.
pub fn roc_builtins_hot_reload_erased_callable_copy(capture_ptr: ?[*]u8, amount: isize) callconv(.c) void {
    const header = erased_callable.hotReloadCaptureHeader(capture_ptr) orelse return;
    if (header.original_on_copy) |retain| {
        retain(erased_callable.hotReloadAdjustedCapturePtr(capture_ptr), amount);
    }
    if (comptime @hasDecl(@import("root"), "roc_hot_reload_retain_existing")) {
        for (0..@intCast(amount)) |_| @import("root").roc_hot_reload_retain_existing(header.code_ref);
    }
}

// ═══════════════════════════════════════════════════════════════════════════
// Memory/Refcounting Wrappers (re-export with dev_ prefix for consistency)
// ═══════════════════════════════════════════════════════════════════════════

/// Re-export allocateWithRefcountC
pub fn roc_builtins_allocate_with_refcount(data_bytes: usize, element_alignment: u32, elements_refcounted: bool) callconv(.c) [*]u8 {
    const roc_ops = in_process_host.ops();
    return allocateWithRefcountC(data_bytes, element_alignment, elements_refcounted, roc_ops);
}

/// Re-export increfDataPtrC
pub fn roc_builtins_incref_data_ptr(ptr: ?[*]u8, amount: isize) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    increfDataPtrC(ptr, amount, roc_ops);
}

/// Re-export increfDataPtrSingleThreadC
pub fn roc_builtins_incref_data_ptr_single_thread(ptr: ?[*]u8, amount: isize) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    increfDataPtrSingleThreadC(ptr, amount, roc_ops);
}

/// Re-export decrefDataPtrC
pub fn roc_builtins_decref_data_ptr(ptr: ?[*]u8, alignment: u32, elements_refcounted: bool) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    decrefDataPtrC(ptr, alignment, elements_refcounted, roc_ops);
}

/// Re-export decrefDataPtrSingleThreadC
pub fn roc_builtins_decref_data_ptr_single_thread(ptr: ?[*]u8, alignment: u32, elements_refcounted: bool) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    decrefDataPtrSingleThreadC(ptr, alignment, elements_refcounted, roc_ops);
}

/// Re-export freeDataPtrC
pub fn roc_builtins_free_data_ptr(ptr: ?[*]u8, alignment: u32, elements_refcounted: bool) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    freeDataPtrC(ptr, alignment, elements_refcounted, roc_ops);
}

// ═══════════════════════════════════════════════════════════════════════════
// Numeric Wrappers
// ═══════════════════════════════════════════════════════════════════════════

fn writeRocStrFromSlice(out: *RocStr, slice: []const u8, roc_ops: *RocOps) void {
    const small_string_size = @sizeOf(RocStr);

    if (slice.len < small_string_size) {
        var buf: [small_string_size]u8 = @splat(0);
        @memcpy(buf[0..slice.len], slice);
        buf[small_string_size - 1] = @intCast(slice.len | 0x80);
        @memcpy(std.mem.asBytes(out), &buf);
    } else {
        const heap_ptr = allocateWithRefcountC(slice.len, 1, false, roc_ops);
        @memcpy(heap_ptr[0..slice.len], slice);
        out.* = .{
            .bytes = heap_ptr,
            .capacity_or_alloc_ptr = RocStr.encodeCapacity(slice.len),
            .length = slice.len,
        };
    }
}

/// Wrapper: decToStrC (decomposed i128)
pub fn roc_builtins_dec_to_str(out: *RocStr, value_low: u64, value_high: u64) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const value: i128 = @bitCast(i128h.from_u64_pair(value_low, value_high));
    const d = dec.RocDec{ .num = value };
    var buf: [dec.RocDec.max_str_length]u8 = undefined;
    const slice = d.format_to_buf(&buf);
    writeRocStrFromSlice(out, slice, roc_ops);
}

// ── Numeric conversion wrappers ──

/// Dec (i128) → i64 by truncating division. A Dec's whole part reaches ~1.7e20,
/// past i64, so the excess wraps rather than trapping.
pub fn roc_builtins_dec_to_i64_trunc(low: u64, high: u64) callconv(.c) i64 {
    const val: i128 = @bitCast(i128h.from_u64_pair(low, high));
    return dec.toIntWrap(i64, .{ .num = val });
}

/// i64 → Dec (i128) via output pointers
pub fn roc_builtins_i64_to_dec(out_low: *u64, out_high: *u64, val: i64) callconv(.c) void {
    const result: i128 = if (dec.RocDec.fromWholeInt(@as(i128, val))) |d|
        d.num
    else if (val < 0)
        std.math.minInt(i128)
    else
        std.math.maxInt(i128);
    out_low.* = @truncate(@as(u128, @bitCast(result)));
    out_high.* = i128h.hi64(@as(u128, @bitCast(result)));
}

/// u64 → Dec (i128) via output pointers
pub fn roc_builtins_u64_to_dec(out_low: *u64, out_high: *u64, val: u64) callconv(.c) void {
    const result: i128 = dec.fromU64C(val);
    out_low.* = @truncate(@as(u128, @bitCast(result)));
    out_high.* = i128h.hi64(@as(u128, @bitCast(result)));
}

/// Dec (i128) → f64
pub fn roc_builtins_dec_to_f64(low: u64, high: u64) callconv(.c) f64 {
    const val: i128 = @bitCast(i128h.from_u64_pair(low, high));
    return dec.toF64(dec.RocDec{ .num = val });
}

/// Dec → f32.
pub fn roc_builtins_dec_to_f32(low: u64, high: u64) callconv(.c) f32 {
    const val: i128 = @bitCast(i128h.from_u64_pair(low, high));
    return dec.toF32(dec.RocDec{ .num = val });
}

/// i128 → f64
pub fn roc_builtins_i128_to_f64(low: u64, high: u64) callconv(.c) f64 {
    const val: i128 = @bitCast(i128h.from_u64_pair(low, high));
    return i128h.i128_to_f64(val);
}

/// i128 → f32.
pub fn roc_builtins_i128_to_f32(low: u64, high: u64) callconv(.c) f32 {
    const val: i128 = @bitCast(i128h.from_u64_pair(low, high));
    return i128h.i128_to_f32(val);
}

/// u128 → f64
pub fn roc_builtins_u128_to_f64(low: u64, high: u64) callconv(.c) f64 {
    const val: u128 = i128h.from_u64_pair(low, high);
    return i128h.u128_to_f64(val);
}

/// u128 → f32.
pub fn roc_builtins_u128_to_f32(low: u64, high: u64) callconv(.c) f32 {
    const val: u128 = i128h.from_u64_pair(low, high);
    return i128h.u128_to_f32(val);
}

/// f64 → i128 (saturating) via output pointers
pub fn roc_builtins_f64_to_i128_trunc(out_low: *u64, out_high: *u64, val: f64) callconv(.c) void {
    const result: i128 = i128h.f64_to_i128(val);
    out_low.* = @truncate(@as(u128, @bitCast(result)));
    out_high.* = i128h.hi64(@as(u128, @bitCast(result)));
}

/// f64 → u128 (saturating) via output pointers
pub fn roc_builtins_f64_to_u128_trunc(out_low: *u64, out_high: *u64, val: f64) callconv(.c) void {
    const result: u128 = i128h.f64_to_u128(val);
    out_low.* = @truncate(result);
    out_high.* = i128h.hi64(result);
}

// ── Try-conversion wrappers ──

fn i128InTargetRange(val: i128, target_bits: u32, target_signed: bool) bool {
    return numeric_conversions.i128FitsTarget(val, target_bits, target_signed);
}

fn u128InTargetRange(val: u128, target_bits: u32, target_signed: bool) bool {
    return numeric_conversions.u128FitsTarget(val, target_bits, target_signed);
}

// The conversion wrappers below move results between widths assuming a value's
// low-order bytes come first in memory: narrowing copies the value's first
// bytes, and widening writes it into the first bytes of a larger slot. That
// assumption holds only on a little-endian target.
comptime {
    if (@import("builtin").cpu.arch.endian() == .big) {
        @compileError("the conversion wrappers assume a value's low-order bytes come first, which is false on big-endian targets");
    }
}

/// i128 try convert
pub fn roc_builtins_i128_try_convert(out: [*]u8, val_low: u64, val_high: u64, target_bits: u32, target_is_signed: u32, payload_size: u32, disc_offset: u32) callconv(.c) void {
    const val: i128 = @bitCast(i128h.from_u64_pair(val_low, val_high));
    if (i128InTargetRange(val, target_bits, target_is_signed != 0)) {
        const payload_bytes: [16]u8 = @bitCast(@as(u128, @bitCast(val)));
        @memcpy(out[0..payload_size], payload_bytes[0..payload_size]);
        out[disc_offset] = 1;
    } else {
        out[disc_offset] = 0;
    }
}

/// u128 try convert
pub fn roc_builtins_u128_try_convert(out: [*]u8, val_low: u64, val_high: u64, target_bits: u32, target_is_signed: u32, payload_size: u32, disc_offset: u32) callconv(.c) void {
    const val: u128 = i128h.from_u64_pair(val_low, val_high);
    if (u128InTargetRange(val, target_bits, target_is_signed != 0)) {
        const payload_bytes: [16]u8 = @bitCast(val);
        @memcpy(out[0..payload_size], payload_bytes[0..payload_size]);
        out[disc_offset] = 1;
    } else {
        out[disc_offset] = 0;
    }
}

/// Signed integer try convert
pub fn roc_builtins_int_try_signed(out: [*]u8, val: i64, min_val: i64, max_val: i64, payload_size: u32, disc_offset: u32) callconv(.c) void {
    if (val >= min_val and val <= max_val) {
        const payload_bytes: [8]u8 = @bitCast(val);
        if (payload_size <= 8) {
            @memcpy(out[0..payload_size], payload_bytes[0..payload_size]);
        } else {
            @memcpy(out[0..8], &payload_bytes);
            @memset(out[8..payload_size], 0);
        }
        out[disc_offset] = 1;
    } else {
        out[disc_offset] = 0;
    }
}

/// Unsigned integer try convert
pub fn roc_builtins_int_try_unsigned(out: [*]u8, val: u64, max_val: u64, payload_size: u32, disc_offset: u32) callconv(.c) void {
    if (val <= max_val) {
        const payload_bytes: [8]u8 = @bitCast(@as(i64, @bitCast(val)));
        @memcpy(out[0..payload_size], payload_bytes[0..payload_size]);
        out[disc_offset] = 1;
    } else {
        out[disc_offset] = 0;
    }
}

/// Dec → integer try unsafe
pub fn roc_builtins_dec_to_int_try_unsafe(out: [*]u8, dec_low: u64, dec_high: u64, target_bits: u32, target_is_signed: u32, val_size: u32, success_offset: u32, value_offset: u32) callconv(.c) void {
    const dec_val: i128 = @bitCast(i128h.from_u64_pair(dec_low, dec_high));
    const bits = numeric_conversions.decToIntTryBits(dec_val, target_bits, target_is_signed != 0);

    if (bits) |int_bits| {
        const v_bytes: [16]u8 = @bitCast(int_bits);
        @memcpy(out[value_offset..][0..val_size], v_bytes[0..val_size]);
    }

    out[success_offset] = @intFromBool(bits != null);
}

/// f64 → integer try unsafe
pub fn roc_builtins_f64_to_int_try_unsafe(out: [*]u8, val: f64, target_bits: u32, target_is_signed: u32, val_size: u32, success_offset: u32, value_offset: u32) callconv(.c) void {
    const bits = numeric_conversions.f64ToIntTryBits(val, target_bits, target_is_signed != 0);

    if (bits) |int_bits| {
        const v_bytes: [16]u8 = @bitCast(int_bits);
        @memcpy(out[value_offset..][0..val_size], v_bytes[0..val_size]);
    }

    out[success_offset] = @intFromBool(bits != null);
}

/// f32 → integer try unsafe
pub fn roc_builtins_f32_to_int_try_unsafe(out: [*]u8, val: f32, target_bits: u32, target_is_signed: u32, val_size: u32, success_offset: u32, value_offset: u32) callconv(.c) void {
    const bits = numeric_conversions.floatToIntTryBits(f32, val, target_bits, target_is_signed != 0);

    if (bits) |int_bits| {
        const v_bytes: [16]u8 = @bitCast(int_bits);
        @memcpy(out[value_offset..][0..val_size], v_bytes[0..val_size]);
    }

    out[success_offset] = @intFromBool(bits != null);
}

/// f32 → integer wrapping conversion (writes val_size result bytes to out)
pub fn roc_builtins_f32_to_int_wrap(out: [*]u8, val: f32, target_bits: u32, val_size: u32) callconv(.c) void {
    const bits = numeric_conversions.floatToIntWrapBits(f32, val, target_bits);
    const v_bytes: [16]u8 = @bitCast(bits);
    @memcpy(out[0..val_size], v_bytes[0..val_size]);
}

/// f64 → integer wrapping conversion (writes val_size result bytes to out)
pub fn roc_builtins_f64_to_int_wrap(out: [*]u8, val: f64, target_bits: u32, val_size: u32) callconv(.c) void {
    const bits = numeric_conversions.floatToIntWrapBits(f64, val, target_bits);
    const v_bytes: [16]u8 = @bitCast(bits);
    @memcpy(out[0..val_size], v_bytes[0..val_size]);
}

/// Dec → f32 try unsafe
pub fn roc_builtins_dec_to_f32_try_unsafe(out: [*]u8, dec_low: u64, dec_high: u64, success_offset: u32, value_offset: u32) callconv(.c) void {
    const dec_val: i128 = @bitCast(i128h.from_u64_pair(dec_low, dec_high));
    const f32_val = dec.toF32(dec.RocDec{ .num = dec_val });
    const f32_bytes: [4]u8 = @bitCast(f32_val);
    @memcpy(out[value_offset..][0..4], &f32_bytes);
    out[success_offset] = 1;
}

/// f64 → f32 try unsafe
pub fn roc_builtins_f64_to_f32_try_unsafe(out: [*]u8, val: f64, success_offset: u32, value_offset: u32) callconv(.c) void {
    const f32_val: f32 = @floatCast(val);
    const success = numeric_conversions.f64FitsF32(val);
    const f32_bytes: [4]u8 = @bitCast(f32_val);
    @memcpy(out[value_offset..][0..4], &f32_bytes);
    out[success_offset] = @intFromBool(success);
}

/// i128 → Dec try unsafe
pub fn roc_builtins_i128_to_dec_try_unsafe(out: [*]u8, val_low: u64, val_high: u64, success_offset: u32, value_offset: u32) callconv(.c) void {
    const val: i128 = @bitCast(i128h.from_u64_pair(val_low, val_high));
    const result = dec.RocDec.fromWholeInt(val);
    const success = result != null;
    const dec_val: i128 = if (result) |d| d.num else 0;
    const dec_bytes: [16]u8 = @bitCast(@as(u128, @bitCast(dec_val)));
    @memcpy(out[value_offset..][0..16], &dec_bytes);
    out[success_offset] = @intFromBool(success);
}

/// u128 → Dec try unsafe
pub fn roc_builtins_u128_to_dec_try_unsafe(out: [*]u8, val_low: u64, val_high: u64, success_offset: u32, value_offset: u32) callconv(.c) void {
    const val: u128 = i128h.from_u64_pair(val_low, val_high);
    const fits_i128 = val <= @as(u128, @bitCast(@as(i128, std.math.maxInt(i128))));
    const result: ?dec.RocDec = if (fits_i128) dec.RocDec.fromWholeInt(@as(i128, @bitCast(val))) else null;
    const success = result != null;
    const dec_val: i128 = if (result) |d| d.num else 0;
    const dec_bytes: [16]u8 = @bitCast(@as(u128, @bitCast(dec_val)));
    @memcpy(out[value_offset..][0..16], &dec_bytes);
    out[success_offset] = @intFromBool(success);
}

// ── Dec arithmetic wrappers (decomposed i128) ──

/// A C-ABI wrapper around a two-argument Dec builtin that takes each Dec and
/// returns the result as low and high 64-bit halves.
fn decBinaryWrapper(comptime op: anytype) fn (*u64, *u64, u64, u64, u64, u64) callconv(.c) void {
    return struct {
        fn wrapper(out_low: *u64, out_high: *u64, a_low: u64, a_high: u64, b_low: u64, b_high: u64) callconv(.c) void {
            const a: i128 = @bitCast(i128h.from_u64_pair(a_low, a_high));
            const b: i128 = @bitCast(i128h.from_u64_pair(b_low, b_high));
            const raw = @call(.always_inline, op, .{ dec.RocDec{ .num = a }, dec.RocDec{ .num = b }, in_process_host.ops() });
            const result: u128 = @bitCast(if (@TypeOf(raw) == dec.RocDec) raw.num else raw);
            out_low.* = @truncate(result);
            out_high.* = i128h.hi64(result);
        }
    }.wrapper;
}

/// A C-ABI wrapper around a two-argument 128-bit integer builtin that takes
/// each operand and returns the result as low and high 64-bit halves.
fn int128BinaryWrapper(comptime T: type, comptime op: anytype) fn (*u64, *u64, u64, u64, u64, u64) callconv(.c) void {
    return struct {
        fn wrapper(out_low: *u64, out_high: *u64, a_low: u64, a_high: u64, b_low: u64, b_high: u64) callconv(.c) void {
            const a: T = @bitCast(i128h.from_u64_pair(a_low, a_high));
            const b: T = @bitCast(i128h.from_u64_pair(b_low, b_high));
            const result: u128 = @bitCast(op(a, b, in_process_host.ops()));
            out_low.* = @truncate(result);
            out_high.* = i128h.hi64(result);
        }
    }.wrapper;
}

/// Dec multiply (decomposed)
pub const roc_builtins_dec_mul = decBinaryWrapper(dec.mulOrPanicC);

/// Dec saturating multiply (decomposed)
pub const roc_builtins_dec_mul_saturated = decBinaryWrapper(dec.mulSaturatedC);

/// Dec divide (decomposed)
pub const roc_builtins_dec_div = decBinaryWrapper(dec.divC);

/// Dec divide truncating (decomposed)
pub const roc_builtins_dec_div_trunc = decBinaryWrapper(dec.divTruncC);

/// Dec power (decomposed)
pub const roc_builtins_dec_pow = decBinaryWrapper(dec.powC);

/// Two-coordinate arctangent (y, x).
pub const roc_builtins_dec_atan2 = decBinaryWrapper(dec.atan2C);

/// A C-ABI wrapper around a one-argument Dec builtin that takes the Dec and
/// returns the result as low and high 64-bit halves.
fn decUnaryWrapper(comptime op: anytype) fn (*u64, *u64, u64, u64) callconv(.c) void {
    return struct {
        fn wrapper(out_low: *u64, out_high: *u64, a_low: u64, a_high: u64) callconv(.c) void {
            const a: i128 = @bitCast(i128h.from_u64_pair(a_low, a_high));
            const result: u128 = @bitCast(op(dec.RocDec{ .num = a }, in_process_host.ops()));
            out_low.* = @truncate(result);
            out_high.* = i128h.hi64(result);
        }
    }.wrapper;
}

/// Dec square root (decomposed)
pub const roc_builtins_dec_sqrt = decUnaryWrapper(dec.sqrtC);

/// Dec sine (decomposed)
pub const roc_builtins_dec_sin = decUnaryWrapper(dec.sinC);

/// Dec cosine (decomposed)
pub const roc_builtins_dec_cos = decUnaryWrapper(dec.cosC);

/// Dec tangent (decomposed)
pub const roc_builtins_dec_tan = decUnaryWrapper(dec.tanC);

/// Dec arcsine (decomposed)
pub const roc_builtins_dec_asin = decUnaryWrapper(dec.asinC);

/// Dec arccosine (decomposed)
pub const roc_builtins_dec_acos = decUnaryWrapper(dec.acosC);

/// Dec arctangent (decomposed)
pub const roc_builtins_dec_atan = decUnaryWrapper(dec.atanC);

// ── i128 div/rem wrappers (decomposed) ──

/// u128 checked multiply (decomposed). Returns 1 when the multiplication overflowed.
pub fn roc_builtins_num_mul_with_overflow_u128(out_low: *u64, out_high: *u64, a_low: u64, a_high: u64, b_low: u64, b_high: u64) callconv(.c) c_int {
    const a: u128 = i128h.from_u64_pair(a_low, a_high);
    const b: u128 = i128h.from_u64_pair(b_low, b_high);
    const result = num.mulWithOverflow(u128, a, b);
    out_low.* = @truncate(result.value);
    out_high.* = i128h.hi64(result.value);
    return @intFromBool(result.has_overflowed);
}

/// i128 checked multiply (decomposed). Returns 1 when the multiplication overflowed.
pub fn roc_builtins_num_mul_with_overflow_i128(out_low: *u64, out_high: *u64, a_low: u64, a_high: u64, b_low: u64, b_high: u64) callconv(.c) c_int {
    const a: i128 = @bitCast(i128h.from_u64_pair(a_low, a_high));
    const b: i128 = @bitCast(i128h.from_u64_pair(b_low, b_high));
    const result = num.mulWithOverflow(i128, a, b);
    const bits: u128 = @bitCast(result.value);
    out_low.* = @truncate(bits);
    out_high.* = i128h.hi64(bits);
    return @intFromBool(result.has_overflowed);
}

/// u128 div trunc (decomposed)
pub const roc_builtins_num_div_trunc_u128 = int128BinaryWrapper(u128, num.divTruncU128);

/// i128 div trunc (decomposed)
pub const roc_builtins_num_div_trunc_i128 = int128BinaryWrapper(i128, num.divTruncI128);

/// u128 rem trunc (decomposed)
pub const roc_builtins_num_rem_trunc_u128 = int128BinaryWrapper(u128, num.remTruncU128);

/// i128 rem trunc (decomposed)
pub const roc_builtins_num_rem_trunc_i128 = int128BinaryWrapper(i128, num.remTruncI128);

/// i128 modulo, result carries the sign of the divisor (decomposed)
pub const roc_builtins_num_mod_i128 = int128BinaryWrapper(i128, num.modI128);

// ── i128/u128 shift wrappers (decomposed) ──

/// u128 shift left (decomposed): out = a << shift_amount
pub fn roc_builtins_num_shl_u128(out_low: *u64, out_high: *u64, a_low: u64, a_high: u64, shift_amount: u8) callconv(.c) void {
    const a: u128 = i128h.from_u64_pair(a_low, a_high);
    const s: u7 = @intCast(shift_amount & 127);
    const result = i128h.shl(a, s);
    out_low.* = @truncate(result);
    out_high.* = i128h.hi64(result);
}

/// i128 arithmetic shift right (decomposed): out = a >> shift_amount (sign-extending)
pub fn roc_builtins_num_shr_i128(out_low: *u64, out_high: *u64, a_low: u64, a_high: u64, shift_amount: u8) callconv(.c) void {
    const a: i128 = @bitCast(i128h.from_u64_pair(a_low, a_high));
    const s: u7 = @intCast(shift_amount & 127);
    const result: u128 = @bitCast(i128h.shr_i128(a, s));
    out_low.* = @truncate(result);
    out_high.* = i128h.hi64(result);
}

/// u128 logical shift right (decomposed): out = a >> shift_amount (zero-fill)
pub fn roc_builtins_num_shr_u128(out_low: *u64, out_high: *u64, a_low: u64, a_high: u64, shift_amount: u8) callconv(.c) void {
    const a: u128 = i128h.from_u64_pair(a_low, a_high);
    const s: u7 = @intCast(shift_amount & 127);
    const result = i128h.shr(a, s);
    out_low.* = @truncate(result);
    out_high.* = i128h.hi64(result);
}

// ── Numeric-to-string wrappers ──

fn signedIntToStr(comptime T: type, buf: []u8, val: T) []const u8 {
    return i128h.i128_to_str(buf, @as(i128, @intCast(val))).str;
}

fn unsignedIntToStr(comptime T: type, buf: []u8, val: T) []const u8 {
    return i128h.u128_to_str(buf, @as(u128, @intCast(val))).str;
}

/// Unified integer-to-string wrapper: dispatches on int_width/is_signed
pub fn roc_builtins_int_to_str(out: *RocStr, val_low: u64, val_high: u64, int_width: u8, is_signed: bool) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    var buf: [40]u8 = undefined;
    const result = switch (int_width) {
        1 => if (is_signed)
            signedIntToStr(i8, &buf, @as(i8, @bitCast(@as(u8, @truncate(val_low)))))
        else
            unsignedIntToStr(u8, &buf, @as(u8, @truncate(val_low))),
        2 => if (is_signed)
            signedIntToStr(i16, &buf, @as(i16, @bitCast(@as(u16, @truncate(val_low)))))
        else
            unsignedIntToStr(u16, &buf, @as(u16, @truncate(val_low))),
        4 => if (is_signed)
            signedIntToStr(i32, &buf, @as(i32, @bitCast(@as(u32, @truncate(val_low)))))
        else
            unsignedIntToStr(u32, &buf, @as(u32, @truncate(val_low))),
        8 => if (is_signed)
            signedIntToStr(i64, &buf, @as(i64, @bitCast(val_low)))
        else
            unsignedIntToStr(u64, &buf, val_low),
        16 => blk: {
            const val128: u128 = i128h.from_u64_pair(val_low, val_high);
            break :blk if (is_signed)
                signedIntToStr(i128, &buf, @as(i128, @bitCast(val128)))
            else
                unsignedIntToStr(u128, &buf, val128);
        },
        else => utils.builtinInvariant(roc_ops, "int_to_str integer width is not 1, 2, 4, 8, or 16 bytes"),
    };
    writeRocStrFromSlice(out, result, roc_ops);
}

/// Unified float-to-string wrapper: dispatches on is_f32.
/// Uses Ryu's binaryToDecimal directly and formats manually to avoid
/// pulling in Zig's generic float formatter, which references isPowerOf10
/// (u128 div/mod → __udivti3/__umodti3 compiler_rt symbols).
pub fn roc_builtins_float_to_str(out: *RocStr, val_bits: u64, is_f32: bool) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    out.* = str.floatToStrFromBits(val_bits, is_f32, roc_ops);
}

/// Round an F32 down to an integral F32 value.
pub fn roc_builtins_float_floor_f32(val: f32) callconv(.c) f32 {
    return @floor(val);
}

/// Round an F64 down to an integral F64 value.
pub fn roc_builtins_float_floor(val: f64) callconv(.c) f64 {
    return @floor(val);
}

/// Round an F32 up to an integral F32 value.
pub fn roc_builtins_float_ceiling_f32(val: f32) callconv(.c) f32 {
    return @ceil(val);
}

/// Round an F64 up to an integral F64 value.
pub fn roc_builtins_float_ceiling(val: f64) callconv(.c) f64 {
    return @ceil(val);
}

/// Divide two F32 values and truncate the quotient toward zero.
pub fn roc_builtins_float_div_trunc_f32(lhs: f32, rhs: f32) callconv(.c) f32 {
    return @trunc(lhs / rhs);
}

/// Divide two F64 values and truncate the quotient toward zero.
pub fn roc_builtins_float_div_trunc(lhs: f64, rhs: f64) callconv(.c) f64 {
    return @trunc(lhs / rhs);
}

/// Compute the truncating remainder of two F32 values.
pub fn roc_builtins_float_rem_f32(lhs: f32, rhs: f32) callconv(.c) f32 {
    return @rem(lhs, rhs);
}

/// Compute the truncating remainder of two F64 values.
pub fn roc_builtins_float_rem(lhs: f64, rhs: f64) callconv(.c) f64 {
    return @rem(lhs, rhs);
}

/// Raise an F32 base to an F32 exponent.
pub fn roc_builtins_float_pow_f32(base: f32, exponent: f32) callconv(.c) f32 {
    return float_math_f32.pow(base, exponent);
}

/// Two-coordinate arctangent (y, x).
pub fn roc_builtins_float_atan2_f32(y: f32, x: f32) callconv(.c) f32 {
    return float_math_f32.atan2(y, x);
}

/// Raise an F64 base to an F64 exponent.
pub fn roc_builtins_float_pow(base: f64, exponent: f64) callconv(.c) f64 {
    return float_math_f64.pow(base, exponent);
}

/// Two-coordinate arctangent (y, x).
pub fn roc_builtins_float_atan2(y: f64, x: f64) callconv(.c) f64 {
    return float_math_f64.atan2(y, x);
}

fn floatUnaryWrapper(comptime T: type, comptime op: fn (T) T) fn (T) callconv(.c) T {
    return struct {
        fn wrapper(val: T) callconv(.c) T {
            return op(val);
        }
    }.wrapper;
}

/// Compute the sine of an F32 value.
pub const roc_builtins_float_sin_f32 = floatUnaryWrapper(f32, float_math_f32.sin);
/// Compute the sine of an F64 value.
pub const roc_builtins_float_sin = floatUnaryWrapper(f64, float_math_f64.sin);
/// Compute the cosine of an F32 value.
pub const roc_builtins_float_cos_f32 = floatUnaryWrapper(f32, float_math_f32.cos);
/// Compute the cosine of an F64 value.
pub const roc_builtins_float_cos = floatUnaryWrapper(f64, float_math_f64.cos);
/// Compute the tangent of an F32 value.
pub const roc_builtins_float_tan_f32 = floatUnaryWrapper(f32, float_math_f32.tan);
/// Compute the tangent of an F64 value.
pub const roc_builtins_float_tan = floatUnaryWrapper(f64, float_math_f64.tan);
/// Compute the inverse sine of an F32 value.
pub const roc_builtins_float_asin_f32 = floatUnaryWrapper(f32, float_math_f32.asin);
/// Compute the inverse sine of an F64 value.
pub const roc_builtins_float_asin = floatUnaryWrapper(f64, float_math_f64.asin);
/// Compute the inverse cosine of an F32 value.
pub const roc_builtins_float_acos_f32 = floatUnaryWrapper(f32, float_math_f32.acos);
/// Compute the inverse cosine of an F64 value.
pub const roc_builtins_float_acos = floatUnaryWrapper(f64, float_math_f64.acos);
/// Compute the inverse tangent of an F32 value.
pub const roc_builtins_float_atan_f32 = floatUnaryWrapper(f32, float_math_f32.atan);
/// Compute the inverse tangent of an F64 value.
pub const roc_builtins_float_atan = floatUnaryWrapper(f64, float_math_f64.atan);

test "float floor and ceiling wrappers" {
    try std.testing.expectEqual(@as(f32, 3.0), roc_builtins_float_floor_f32(3.9));
    try std.testing.expectEqual(@as(f32, -4.0), roc_builtins_float_floor_f32(-3.2));
    try std.testing.expectEqual(@as(f64, 3.0), roc_builtins_float_floor(3.9));
    try std.testing.expectEqual(@as(f64, -4.0), roc_builtins_float_floor(-3.2));
    try std.testing.expectEqual(@as(f32, 4.0), roc_builtins_float_ceiling_f32(3.2));
    try std.testing.expectEqual(@as(f64, 4.0), roc_builtins_float_ceiling(3.2));
}

test "float pow wrapper" {
    try std.testing.expectEqual(@as(f32, 8.0), roc_builtins_float_pow_f32(2.0, 3.0));
    try std.testing.expectEqual(@as(f64, 8.0), roc_builtins_float_pow(2.0, 3.0));
}

test "float division truncation and remainder wrappers" {
    try std.testing.expectEqual(@as(f32, -3.0), roc_builtins_float_div_trunc_f32(-7.5, 2.0));
    try std.testing.expectEqual(@as(f64, -3.0), roc_builtins_float_div_trunc(-7.5, 2.0));
    try std.testing.expectEqual(@as(f32, -1.5), roc_builtins_float_rem_f32(-7.5, 2.0));
    try std.testing.expectEqual(@as(f64, -1.5), roc_builtins_float_rem(-7.5, 2.0));
}

test "float trig wrappers" {
    try std.testing.expectEqual(@as(f32, 0.0), roc_builtins_float_sin_f32(0.0));
    try std.testing.expectEqual(@as(f64, 0.0), roc_builtins_float_sin(0.0));
    try std.testing.expectEqual(@as(f32, 1.0), roc_builtins_float_cos_f32(0.0));
    try std.testing.expectEqual(@as(f64, 1.0), roc_builtins_float_cos(0.0));
    try std.testing.expectEqual(@as(f32, 0.0), roc_builtins_float_tan_f32(0.0));
    try std.testing.expectEqual(@as(f64, 0.0), roc_builtins_float_tan(0.0));
}

test "direct float wrapper f32" {
    var env = utils.TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const saved_host = in_process_host.enter(env.getOps(), null);
    defer in_process_host.leave(saved_host);

    var out: RocStr = undefined;
    const bits: u32 = @bitCast(@as(f32, 3.14));
    roc_builtins_float_to_str(&out, bits, true);
    defer out.decref(env.getOps());

    try std.testing.expectEqualStrings("3.14", out.asSlice());
}

// ── Numeric-from-string wrappers ──

fn writeIntParseResult(comptime T: type, out: [*]u8, disc_offset: u32, roc_str: RocStr) void {
    const r = num.parseIntFromStr(T, roc_str);
    const value_bytes = std.mem.asBytes(&r.value);
    @memcpy(out[0..value_bytes.len], value_bytes);
    // Roc discriminants: Err=0, Ok=1 (alphabetically sorted)
    // parseIntFromStr errorcode: 0=success, 1=failure
    // So: Ok discriminant = 1 - errorcode
    out[disc_offset] = 1 - r.errorcode;
}

fn writeFloatParseResult(comptime T: type, out: [*]u8, disc_offset: u32, roc_str: RocStr) void {
    const r = num.parseFloatFromStr(T, roc_str);
    const value_bytes = std.mem.asBytes(&r.value);
    @memcpy(out[0..value_bytes.len], value_bytes);
    out[disc_offset] = 1 - r.errorcode;
}

/// Unified integer-from-string wrapper: parses a string into an integer of the given width.
/// Writes the result directly into the tag union memory at `out`:
///   - Payload (parsed value) at offset 0
///   - Discriminant (Ok=1, Err=0) at disc_offset
pub fn roc_builtins_int_from_str(
    out: [*]u8,
    str_bytes: ?[*]u8,
    str_len: usize,
    str_cap: usize,
    int_width: u8,
    is_signed: bool,
    disc_offset: u32,
) callconv(.c) void {
    const roc_str = RocStr{ .bytes = str_bytes, .length = str_len, .capacity_or_alloc_ptr = str_cap };
    if (is_signed) {
        switch (int_width) {
            1 => writeIntParseResult(i8, out, disc_offset, roc_str),
            2 => writeIntParseResult(i16, out, disc_offset, roc_str),
            4 => writeIntParseResult(i32, out, disc_offset, roc_str),
            8 => writeIntParseResult(i64, out, disc_offset, roc_str),
            16 => writeIntParseResult(i128, out, disc_offset, roc_str),
            else => utils.builtinInvariant(in_process_host.ops(), "integer parse width is not 1, 2, 4, 8, or 16 bytes"),
        }
    } else {
        switch (int_width) {
            1 => writeIntParseResult(u8, out, disc_offset, roc_str),
            2 => writeIntParseResult(u16, out, disc_offset, roc_str),
            4 => writeIntParseResult(u32, out, disc_offset, roc_str),
            8 => writeIntParseResult(u64, out, disc_offset, roc_str),
            16 => writeIntParseResult(u128, out, disc_offset, roc_str),
            else => utils.builtinInvariant(in_process_host.ops(), "integer parse width is not 1, 2, 4, 8, or 16 bytes"),
        }
    }
}

/// Dec-from-string wrapper: parses a string into a Dec (i128).
/// Writes the result directly into the tag union memory at `out`.
pub fn roc_builtins_dec_from_str(
    out: [*]u8,
    str_bytes: ?[*]u8,
    str_len: usize,
    str_cap: usize,
    disc_offset: u32,
) callconv(.c) void {
    const roc_str = RocStr{ .bytes = str_bytes, .length = str_len, .capacity_or_alloc_ptr = str_cap };
    const r = dec.fromStr(roc_str);
    const value_bytes = std.mem.asBytes(&r.value);
    @memcpy(out[0..value_bytes.len], value_bytes);
    out[disc_offset] = 1 - r.errorcode;
}

/// Float-from-string wrapper: parses a string into f32 or f64.
/// Writes the result directly into the tag union memory at `out`.
pub fn roc_builtins_float_from_str(
    out: [*]u8,
    str_bytes: ?[*]u8,
    str_len: usize,
    str_cap: usize,
    float_width: u8,
    disc_offset: u32,
) callconv(.c) void {
    const roc_str = RocStr{ .bytes = str_bytes, .length = str_len, .capacity_or_alloc_ptr = str_cap };
    switch (float_width) {
        4 => writeFloatParseResult(f32, out, disc_offset, roc_str),
        8 => writeFloatParseResult(f64, out, disc_offset, roc_str),
        else => utils.builtinInvariant(in_process_host.ops(), "float parse width is not 4 or 8 bytes"),
    }
}

// ── Numeric prefix parse wrappers ──

/// Which input a numeric prefix parse reads and returns its `rest` as.
const NumPrefixInput = enum { str, utf8 };

fn listBytes(bytes: ?[*]u8, len: usize) []const u8 {
    return if (bytes) |ptr| ptr[0..len] else &.{};
}

fn writeNumPrefixParseResult(
    comptime T: type,
    comptime input: NumPrefixInput,
    out: *anyopaque,
    bytes: ?[*]u8,
    len: usize,
    cap: usize,
    layout: *const NumPrefixParseLayout,
    result: num.NumPrefixParseResult(T),
) void {
    const out_bytes: [*]u8 = @ptrCast(out);
    const value_bytes = std.mem.asBytes(&result.value);
    @memcpy(out_bytes[layout.value_offset..][0..value_bytes.len], value_bytes);
    out_bytes[layout.err_offset] = result.errorcode;

    const roc_ops = in_process_host.ops();
    const consumed: usize = @intCast(result.consumed);
    switch (input) {
        .str => {
            const source = RocStr{ .bytes = bytes, .length = len, .capacity_or_alloc_ptr = cap };
            const rest = if (result.errorcode == 0) str.strFromStrPrefixRest(source, consumed, roc_ops) else RocStr.empty();
            @as(*RocStr, @ptrCast(@alignCast(out_bytes + layout.rest_offset))).* = rest;
        },
        .utf8 => {
            const source = RocList{ .bytes = bytes, .length = len, .capacity_or_alloc_ptr = cap };
            const rest = if (result.errorcode == 0) list.listFromUtf8PrefixRest(source, consumed, roc_ops) else RocList.empty();
            @as(*RocList, @ptrCast(@alignCast(out_bytes + layout.rest_offset))).* = rest;
        },
    }
}

fn intFromPrefix(
    comptime input: NumPrefixInput,
    out: *anyopaque,
    bytes: ?[*]u8,
    len: usize,
    cap: usize,
    input_bytes: []const u8,
    int_width: u8,
    is_signed: bool,
    layout: *const NumPrefixParseLayout,
) void {
    if (is_signed) {
        switch (int_width) {
            1 => writeNumPrefixParseResult(i8, input, out, bytes, len, cap, layout, num.parseIntPrefix(i8, input_bytes)),
            2 => writeNumPrefixParseResult(i16, input, out, bytes, len, cap, layout, num.parseIntPrefix(i16, input_bytes)),
            4 => writeNumPrefixParseResult(i32, input, out, bytes, len, cap, layout, num.parseIntPrefix(i32, input_bytes)),
            8 => writeNumPrefixParseResult(i64, input, out, bytes, len, cap, layout, num.parseIntPrefix(i64, input_bytes)),
            16 => writeNumPrefixParseResult(i128, input, out, bytes, len, cap, layout, num.parseIntPrefix(i128, input_bytes)),
            else => utils.builtinInvariant(in_process_host.ops(), "integer parse width is not 1, 2, 4, 8, or 16 bytes"),
        }
    } else {
        switch (int_width) {
            1 => writeNumPrefixParseResult(u8, input, out, bytes, len, cap, layout, num.parseIntPrefix(u8, input_bytes)),
            2 => writeNumPrefixParseResult(u16, input, out, bytes, len, cap, layout, num.parseIntPrefix(u16, input_bytes)),
            4 => writeNumPrefixParseResult(u32, input, out, bytes, len, cap, layout, num.parseIntPrefix(u32, input_bytes)),
            8 => writeNumPrefixParseResult(u64, input, out, bytes, len, cap, layout, num.parseIntPrefix(u64, input_bytes)),
            16 => writeNumPrefixParseResult(u128, input, out, bytes, len, cap, layout, num.parseIntPrefix(u128, input_bytes)),
            else => utils.builtinInvariant(in_process_host.ops(), "integer parse width is not 1, 2, 4, 8, or 16 bytes"),
        }
    }
}

fn floatFromPrefix(
    comptime input: NumPrefixInput,
    out: *anyopaque,
    bytes: ?[*]u8,
    len: usize,
    cap: usize,
    input_bytes: []const u8,
    float_width: u8,
    layout: *const NumPrefixParseLayout,
) void {
    switch (float_width) {
        4 => writeNumPrefixParseResult(f32, input, out, bytes, len, cap, layout, num.parseFloatPrefix(f32, input_bytes)),
        8 => writeNumPrefixParseResult(f64, input, out, bytes, len, cap, layout, num.parseFloatPrefix(f64, input_bytes)),
        else => utils.builtinInvariant(in_process_host.ops(), "float parse width is not 4 or 8 bytes"),
    }
}

/// `{int}_from_str_prefix`: parse the longest integer token at the start of a
/// borrowed Str into `{ err, rest, value }`. `rest` is owned; empty on error.
pub fn roc_builtins_int_from_str_prefix(out: *anyopaque, bytes: ?[*]u8, len: usize, cap: usize, int_width: u8, is_signed: bool, layout: *const NumPrefixParseLayout) callconv(.c) void {
    // A small Str keeps its bytes inline, so the view must live in this frame.
    const source = RocStr{ .bytes = bytes, .length = len, .capacity_or_alloc_ptr = cap };
    intFromPrefix(.str, out, bytes, len, cap, source.asSlice(), int_width, is_signed, layout);
}

/// `{int}_from_utf8_prefix`: like `roc_builtins_int_from_str_prefix` over a borrowed List(U8).
pub fn roc_builtins_int_from_utf8_prefix(out: *anyopaque, bytes: ?[*]u8, len: usize, cap: usize, int_width: u8, is_signed: bool, layout: *const NumPrefixParseLayout) callconv(.c) void {
    intFromPrefix(.utf8, out, bytes, len, cap, listBytes(bytes, len), int_width, is_signed, layout);
}

/// `dec_from_str_prefix`: parse the longest Dec token at the start of a
/// borrowed Str into `{ err, rest, value }`. `rest` is owned; empty on error.
pub fn roc_builtins_dec_from_str_prefix(out: *anyopaque, bytes: ?[*]u8, len: usize, cap: usize, layout: *const NumPrefixParseLayout) callconv(.c) void {
    // A small Str keeps its bytes inline, so the view must live in this frame.
    const source = RocStr{ .bytes = bytes, .length = len, .capacity_or_alloc_ptr = cap };
    writeNumPrefixParseResult(i128, .str, out, bytes, len, cap, layout, dec.parsePrefix(source.asSlice()));
}

/// `dec_from_utf8_prefix`: like `roc_builtins_dec_from_str_prefix` over a borrowed List(U8).
pub fn roc_builtins_dec_from_utf8_prefix(out: *anyopaque, bytes: ?[*]u8, len: usize, cap: usize, layout: *const NumPrefixParseLayout) callconv(.c) void {
    writeNumPrefixParseResult(i128, .utf8, out, bytes, len, cap, layout, dec.parsePrefix(listBytes(bytes, len)));
}

/// `{f32,f64}_from_str_prefix`: parse the longest float token at the start of a
/// borrowed Str into `{ err, rest, value }`. `rest` is owned; empty on error.
pub fn roc_builtins_float_from_str_prefix(out: *anyopaque, bytes: ?[*]u8, len: usize, cap: usize, float_width: u8, layout: *const NumPrefixParseLayout) callconv(.c) void {
    // A small Str keeps its bytes inline, so the view must live in this frame.
    const source = RocStr{ .bytes = bytes, .length = len, .capacity_or_alloc_ptr = cap };
    floatFromPrefix(.str, out, bytes, len, cap, source.asSlice(), float_width, layout);
}

/// `{f32,f64}_from_utf8_prefix`: like `roc_builtins_float_from_str_prefix` over a borrowed List(U8).
pub fn roc_builtins_float_from_utf8_prefix(out: *anyopaque, bytes: ?[*]u8, len: usize, cap: usize, float_width: u8, layout: *const NumPrefixParseLayout) callconv(.c) void {
    floatFromPrefix(.utf8, out, bytes, len, cap, listBytes(bytes, len), float_width, layout);
}

// ── List reverse wrappers ──

/// Wrapper: listReverse. The update mode is forwarded to the builtin's
/// uniqueness check; `.InPlace` skips it and reverses the elements in place.
pub fn roc_builtins_list_reverse(out: *RocList, list_bytes: ?[*]u8, list_len: usize, list_cap: usize, alignment: u32, element_width: usize, elements_refcounted: bool, element_incref: ?RcIncFn, element_decref: ?RcDropFn, update_mode: utils.UpdateMode) callconv(.c) void {
    const roc_ops = in_process_host.ops();
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    if (elements_refcounted) {
        const inc_ctx = elementIncrefContext(requireElementIncref(element_incref, roc_ops));
        const dec_ctx = elementDecrefContext(requireElementDecref(element_decref, roc_ops));
        out.* = list.listReverse(l, alignment, element_width, true, inc_ctx, &callbackListElementIncref, dec_ctx, &callbackListElementDecref, update_mode, &copy_fallback, roc_ops);
    } else {
        out.* = list.listReverse(l, alignment, element_width, false, null, @ptrCast(&rcNone), null, @ptrCast(&rcNone), update_mode, &copy_fallback, roc_ops);
    }
}

/// i32 modulo (floored division mod, not truncated remainder)
pub fn roc_builtins_i32_mod_by(a: i32, b: i32) callconv(.c) i32 {
    return @mod(a, b);
}

/// i8 modulo (floored division mod, not truncated remainder)
pub fn roc_builtins_i8_mod_by(a: i32, b: i32) callconv(.c) i32 {
    const lhs: i8 = @intCast(a);
    const rhs: i8 = @intCast(b);
    return @intCast(@mod(lhs, rhs));
}

/// u8 modulo (floored division mod, not truncated remainder)
pub fn roc_builtins_u8_mod_by(a: i32, b: i32) callconv(.c) i32 {
    const lhs: u8 = @intCast(a);
    const rhs: u8 = @intCast(b);
    return @intCast(@mod(lhs, rhs));
}

/// i16 modulo (floored division mod, not truncated remainder)
pub fn roc_builtins_i16_mod_by(a: i32, b: i32) callconv(.c) i32 {
    const lhs: i16 = @intCast(a);
    const rhs: i16 = @intCast(b);
    return @intCast(@mod(lhs, rhs));
}

/// u16 modulo (floored division mod, not truncated remainder)
pub fn roc_builtins_u16_mod_by(a: i32, b: i32) callconv(.c) i32 {
    const lhs: u16 = @intCast(a);
    const rhs: u16 = @intCast(b);
    return @intCast(@mod(lhs, rhs));
}

/// u32 modulo (floored division mod, not truncated remainder)
pub fn roc_builtins_u32_mod_by(a: u32, b: u32) callconv(.c) u32 {
    return @mod(a, b);
}

/// i64 modulo (floored division mod, not truncated remainder)
pub fn roc_builtins_i64_mod_by(a: i64, b: i64) callconv(.c) i64 {
    return @mod(a, b);
}

/// u64 modulo (floored division mod, not truncated remainder)
pub fn roc_builtins_u64_mod_by(a: u64, b: u64) callconv(.c) u64 {
    return @mod(a, b);
}

const NumPrefixTestRecord = extern struct {
    rest: [3]usize,
    value: [2]u64,
    err: u8,
};

const num_prefix_test_layout = NumPrefixParseLayout{
    .err_offset = @offsetOf(NumPrefixTestRecord, "err"),
    .rest_offset = @offsetOf(NumPrefixTestRecord, "rest"),
    .value_offset = @offsetOf(NumPrefixTestRecord, "value"),
};

fn numPrefixRecordRestStr(record: *const NumPrefixTestRecord) RocStr {
    return @as(*const RocStr, @ptrCast(&record.rest)).*;
}

fn numPrefixRecordRestList(record: *const NumPrefixTestRecord) RocList {
    return @as(*const RocList, @ptrCast(&record.rest)).*;
}

test "numeric prefix wrappers return an owned rest slice and borrow the input" {
    var env = utils.TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const saved_host = in_process_host.enter(env.getOps(), null);
    defer in_process_host.leave(saved_host);
    const ops = env.getOps();

    const heap_text = "12345,and a tail long enough to live on the heap";
    const source_str = RocStr.init(heap_text, heap_text.len, ops);
    defer source_str.decref(ops);
    try std.testing.expect(!source_str.isSmallStr());

    var record: NumPrefixTestRecord = undefined;
    roc_builtins_int_from_str_prefix(&record, source_str.bytes, source_str.length, source_str.capacity_or_alloc_ptr, 4, false, &num_prefix_test_layout);
    try std.testing.expectEqual(@as(u8, 0), record.err);
    try std.testing.expectEqual(@as(u32, 12345), @as(*const u32, @ptrCast(&record.value)).*);
    const rest_str = numPrefixRecordRestStr(&record);
    try std.testing.expectEqualStrings(heap_text[5..], rest_str.asSlice());
    try std.testing.expect(!source_str.isUnique());
    rest_str.decref(ops);
    try std.testing.expect(source_str.isUnique());

    // On error the rest is empty and the source is not retained.
    roc_builtins_int_from_str_prefix(&record, source_str.bytes, source_str.length, source_str.capacity_or_alloc_ptr, 1, false, &num_prefix_test_layout);
    try std.testing.expectEqual(num.prefix_parse_out_of_range, record.err);
    try std.testing.expectEqual(@as(usize, 0), numPrefixRecordRestStr(&record).len());
    try std.testing.expect(source_str.isUnique());

    const bytes = repeated: {
        const pattern = [_]u8{ '5', 0x0D, 0xFF, 'x', 'y', 'z' };
        var result: [pattern.len * (8)]@TypeOf(pattern[0]) = undefined;
        for (0..(8)) |i| @memcpy(result[i * pattern.len ..][0..pattern.len], &pattern);
        break :repeated result;
    };
    const source_list = RocList.fromSlice(u8, &bytes, false, ops);
    defer source_list.decref(@alignOf(u8), @sizeOf(u8), false, null, list.rcNone, ops);
    roc_builtins_int_from_utf8_prefix(&record, source_list.bytes, source_list.length, source_list.capacity_or_alloc_ptr, 1, false, &num_prefix_test_layout);
    try std.testing.expectEqual(@as(u8, 0), record.err);
    try std.testing.expectEqual(@as(u8, 5), @as(*const u8, @ptrCast(&record.value)).*);
    const rest_list = numPrefixRecordRestList(&record);
    try std.testing.expectEqualSlices(u8, bytes[1..], rest_list.elements(u8).?[0..rest_list.len()]);
    try std.testing.expect(!source_list.isUnique(ops));
    rest_list.decref(@alignOf(u8), @sizeOf(u8), false, null, list.rcNone, ops);
    try std.testing.expect(source_list.isUnique(ops));

    // A fully consumed input has an empty rest and is not retained.
    const whole_list = RocList.fromSlice(u8, "1.5e3", false, ops);
    defer whole_list.decref(@alignOf(u8), @sizeOf(u8), false, null, list.rcNone, ops);
    roc_builtins_dec_from_utf8_prefix(&record, whole_list.bytes, whole_list.length, whole_list.capacity_or_alloc_ptr, &num_prefix_test_layout);
    try std.testing.expectEqual(@as(u8, 0), record.err);
    try std.testing.expectEqual(@as(usize, 0), numPrefixRecordRestList(&record).len());
    try std.testing.expect(whole_list.isUnique(ops));
}

test "numeric prefix Str and List(U8) wrappers agree on generated inputs" {
    var env = utils.TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const saved_host = in_process_host.enter(env.getOps(), null);
    defer in_process_host.leave(saved_host);
    const ops = env.getOps();

    var prng = std.Random.DefaultPrng.init(0x7010_5712_0118);
    const random = prng.random();
    var buf: [48]u8 = undefined;

    var iteration: usize = 0;
    while (iteration < 2_000) : (iteration += 1) {
        const text = num.prefix_parse_testing.randomText(random, &buf);
        const source_str = RocStr.init(text.ptr, text.len, ops);
        defer source_str.decref(ops);
        const source_list = RocList.fromSlice(u8, text, false, ops);
        defer source_list.decref(@alignOf(u8), @sizeOf(u8), false, null, list.rcNone, ops);

        inline for (.{ "int_signed", "int_unsigned", "dec", "f32", "f64" }) |family| {
            var from_str: NumPrefixTestRecord = std.mem.zeroes(NumPrefixTestRecord);
            var from_utf8: NumPrefixTestRecord = std.mem.zeroes(NumPrefixTestRecord);
            const s = .{ source_str.bytes, source_str.length, source_str.capacity_or_alloc_ptr };
            const l = .{ source_list.bytes, source_list.length, source_list.capacity_or_alloc_ptr };
            if (comptime std.mem.eql(u8, family, "int_signed")) {
                roc_builtins_int_from_str_prefix(&from_str, s[0], s[1], s[2], 8, true, &num_prefix_test_layout);
                roc_builtins_int_from_utf8_prefix(&from_utf8, l[0], l[1], l[2], 8, true, &num_prefix_test_layout);
            } else if (comptime std.mem.eql(u8, family, "int_unsigned")) {
                roc_builtins_int_from_str_prefix(&from_str, s[0], s[1], s[2], 16, false, &num_prefix_test_layout);
                roc_builtins_int_from_utf8_prefix(&from_utf8, l[0], l[1], l[2], 16, false, &num_prefix_test_layout);
            } else if (comptime std.mem.eql(u8, family, "dec")) {
                roc_builtins_dec_from_str_prefix(&from_str, s[0], s[1], s[2], &num_prefix_test_layout);
                roc_builtins_dec_from_utf8_prefix(&from_utf8, l[0], l[1], l[2], &num_prefix_test_layout);
            } else if (comptime std.mem.eql(u8, family, "f32")) {
                roc_builtins_float_from_str_prefix(&from_str, s[0], s[1], s[2], 4, &num_prefix_test_layout);
                roc_builtins_float_from_utf8_prefix(&from_utf8, l[0], l[1], l[2], 4, &num_prefix_test_layout);
            } else {
                roc_builtins_float_from_str_prefix(&from_str, s[0], s[1], s[2], 8, &num_prefix_test_layout);
                roc_builtins_float_from_utf8_prefix(&from_utf8, l[0], l[1], l[2], 8, &num_prefix_test_layout);
            }

            try std.testing.expectEqual(from_str.err, from_utf8.err);
            try std.testing.expectEqual(from_str.value, from_utf8.value);
            const rest_str = numPrefixRecordRestStr(&from_str);
            const rest_list = numPrefixRecordRestList(&from_utf8);
            const rest_list_bytes: []const u8 = if (rest_list.elements(u8)) |ptr| ptr[0..rest_list.len()] else &.{};
            try std.testing.expectEqualStrings(rest_str.asSlice(), rest_list_bytes);
            if (from_str.err != 0) try std.testing.expectEqual(@as(usize, 0), rest_str.len());
            rest_str.decref(ops);
            rest_list.decref(@alignOf(u8), @sizeOf(u8), false, null, list.rcNone, ops);
        }
    }
}

/// Invoke a monomorphic callable using its exact LIR ABI.
pub fn roc_builtins_native_callable_call(callable: erased_callable.CallableFnPtr, ret: ?[*]u8, args: ?[*]const u8, capture: ?[*]u8, reuse: ?[*]u8) callconv(.c) void {
    native_callable.call(callable, ret, args, capture, reuse);
}
/// Transfer ARC's deferred call to the waiter's pending cell.
pub fn roc_builtins_native_callable_defer(pending: *native_callable.Pending, callable: erased_callable.CallableFnPtr, closure: [*]u8, args: ?[*]const u8, args_len: usize, transfer: u8) callconv(.c) void {
    native_callable.deferCall(pending, callable, closure, args, args_len, transfer != 0);
}
/// Run a producer-declared chain of pending monomorphic calls, out of line
/// (`native_callable.drivePending`).
pub noinline fn roc_builtins_native_callable_drive(pending: *native_callable.Pending, ret: ?[*]u8) callconv(.c) void {
    native_callable.drive(pending, ret);
}
/// The trampoline's pending cell, when the trampoline invoked this callable.
pub fn roc_builtins_native_callable_caller_cell(out: ?*anyopaque) callconv(.c) ?*native_callable.Pending {
    return native_callable.callerCell(out);
}

/// Allocate `size` bytes aligned to `alignment` from a scoped bump arena.
/// Used directly by backends and as the cold slow path after inline bump checks.
pub fn roc_builtins_scoped_arena_alloc(
    arena: *scoped_arena.ScopedArena,
    size: usize,
    alignment: usize,
) callconv(.c) [*]u8 {
    return arena.alloc(size, alignment, in_process_host.ops());
}

/// Restore a scoped arena to `saved_mark`, releasing any overflow slabs created
/// after the mark (keeping at most one warm spare slab).
pub fn roc_builtins_scoped_arena_reset(
    arena: *scoped_arena.ScopedArena,
    saved_mark: *const scoped_arena.Mark,
) callconv(.c) void {
    arena.reset(saved_mark.*, in_process_host.ops());
}

/// Loop-backedge rewind of a scoped arena to `saved_mark`, keeping at most one
/// root slab warm across iterations while freeing any overflow slabs.
pub fn roc_builtins_scoped_arena_reset_retaining_first_slab(
    arena: *scoped_arena.ScopedArena,
    saved_mark: *const scoped_arena.Mark,
) callconv(.c) void {
    arena.resetRetainingFirstSlab(saved_mark.*, in_process_host.ops());
}

/// Release every active slab and any spare slab owned by a scoped arena.
pub fn roc_builtins_scoped_arena_deinit(arena: *scoped_arena.ScopedArena) callconv(.c) void {
    arena.deinit(in_process_host.ops());
}

/// Initialize an empty `RocList` with capacity `capacity` backed by a scoped arena
/// (no refcount header; lifetime managed by the enclosing arena scope).
pub fn roc_builtins_scoped_arena_list_with_capacity(
    out: *RocList,
    arena: *scoped_arena.ScopedArena,
    capacity: u64,
    alignment: u32,
    element_width: usize,
) callconv(.c) void {
    if (capacity == 0) {
        out.* = RocList.empty();
        return;
    }
    if (element_width == 0) {
        const cap: usize = @intCast(@min(capacity, @as(u64, RocList.max_zero_sized_capacity)));
        out.* = RocList.zeroSized(0, cap);
        return;
    }
    const roc_ops = in_process_host.ops();
    const cap_usize = std.math.cast(usize, capacity) orelse {
        roc_ops.crash("List capacity overflowed address space");
    };
    if (cap_usize > RocList.max_zero_sized_capacity) {
        roc_ops.crash("List capacity overflowed capacity word");
    }
    const total_bytes = std.math.mul(usize, cap_usize, element_width) catch {
        roc_ops.crash("List allocation size overflowed address space");
    };
    const align_usize: usize = @max(@as(usize, alignment), @alignOf(usize));
    const bytes = arena.alloc(total_bytes, align_usize, roc_ops);
    out.* = .{
        .bytes = bytes,
        .length = 0,
        .capacity_or_alloc_ptr = RocList.encodeCapacity(cap_usize),
    };
}

/// Initialize an empty `RocStr` with capacity `capacity` backed by a scoped arena
/// (small capacities remain inline small strings; big capacities have no refcount header).
pub fn roc_builtins_scoped_arena_str_with_capacity(
    out: *RocStr,
    arena: *scoped_arena.ScopedArena,
    capacity: u64,
) callconv(.c) void {
    if (capacity < @sizeOf(RocStr)) {
        out.* = RocStr.empty();
        return;
    }
    const roc_ops = in_process_host.ops();
    const cap_usize = std.math.cast(usize, capacity) orelse {
        roc_ops.crash("Str capacity overflowed address space");
    };
    const max_str_capacity: usize = std.math.maxInt(usize) >> 1;
    if (cap_usize > max_str_capacity) {
        roc_ops.crash("Str capacity overflowed capacity word");
    }
    const bytes = arena.alloc(cap_usize, @sizeOf(usize), roc_ops);
    out.* = .{
        .bytes = bytes,
        .capacity_or_alloc_ptr = RocStr.encodeCapacity(cap_usize),
        .length = 0,
    };
}

/// Reserve capacity for an arena-backed `RocList` (`list_reserve` / `list_reserve_for_append`).
/// `flags`: bit 0 = statically unique (in-place allowed when capacity suffices),
/// bit 1 = geometric growth for append. Old backing slices are abandoned in the
/// arena and reclaimed on arena reset/deinit without individual frees or RC access.
/// Preserves `result_unique = true`: never returns a shared, seamless-slice, or
/// static-data backing buffer verbatim.
pub fn roc_builtins_scoped_arena_list_reserve(
    out: *RocList,
    arena: *scoped_arena.ScopedArena,
    list_bytes: ?[*]u8,
    list_len: usize,
    list_cap: usize,
    alignment: u32,
    element_width: usize,
    spare: u64,
    flags: u64,
) callconv(.c) void {
    const l = RocList{ .bytes = list_bytes, .length = list_len, .capacity_or_alloc_ptr = list_cap };
    const roc_ops = in_process_host.ops();
    const spare_usize = std.math.cast(usize, spare) orelse {
        roc_ops.crash("List capacity overflowed address space");
    };
    const needed = std.math.add(usize, l.length, spare_usize) catch {
        roc_ops.crash("List capacity overflowed address space");
    };
    if (element_width == 0) {
        const old_cap = l.getCapacity();
        const capped = @min(needed, RocList.max_zero_sized_capacity);
        out.* = RocList.zeroSized(l.length, @max(old_cap, capped));
        return;
    }
    const is_in_place = (flags & 1) != 0;
    const for_append = (flags & 2) != 0;
    if (is_in_place and !l.isSeamlessSlice() and l.bytes != null and l.getCapacity() >= needed) {
        out.* = l;
        return;
    }
    if (needed == 0) {
        out.* = RocList.empty();
        return;
    }
    const grown: usize = if (for_append and spare_usize > 0) blk: {
        // Step from `l.length` when reallocating a shared/sliced list so persistent
        // append loops grow O(n) rather than O(2^n).
        const growth_base: usize = if (is_in_place and !l.isSeamlessSlice()) l.getCapacity() else l.length;
        break :blk @max(needed, utils.geometricGrowth(growth_base, element_width));
    } else needed;
    if (grown > RocList.max_zero_sized_capacity) {
        roc_ops.crash("List capacity overflowed capacity word");
    }
    const total_bytes = std.math.mul(usize, grown, element_width) catch {
        roc_ops.crash("List allocation size overflowed address space");
    };
    const align_usize: usize = @max(@as(usize, alignment), @alignOf(usize));
    const new_bytes = arena.alloc(total_bytes, align_usize, roc_ops);
    if (l.length > 0) {
        const copy_bytes = l.length * element_width;
        @memcpy(new_bytes[0..copy_bytes], l.bytes.?[0..copy_bytes]);
    }
    out.* = .{
        .bytes = new_bytes,
        .length = l.length,
        .capacity_or_alloc_ptr = RocList.encodeCapacity(grown),
    };
}

/// Concatenate two arena-backed `RocList`s without touching refcounts or freeing old slices.
/// Preserves `result_unique = true`: never returns a shared, seamless-slice, or
/// static-data backing buffer verbatim.
pub fn roc_builtins_scoped_arena_list_concat(
    out: *RocList,
    arena: *scoped_arena.ScopedArena,
    a_bytes: ?[*]u8,
    a_len: usize,
    a_cap: usize,
    b_bytes: ?[*]u8,
    b_len: usize,
    b_cap: usize,
    alignment: u32,
    element_width: usize,
    update_modes: u64,
) callconv(.c) void {
    const a = RocList{ .bytes = a_bytes, .length = a_len, .capacity_or_alloc_ptr = a_cap };
    const b = RocList{ .bytes = b_bytes, .length = b_len, .capacity_or_alloc_ptr = b_cap };
    const roc_ops = in_process_host.ops();
    const total_len = std.math.add(usize, a.length, b.length) catch {
        roc_ops.crash("List concat length overflowed address space");
    };
    if (total_len > RocList.max_zero_sized_capacity) {
        roc_ops.crash("List concat length overflowed capacity word");
    }
    if (element_width == 0) {
        out.* = RocList.zeroSized(total_len, @max(a.getCapacity(), total_len));
        return;
    }
    const a_unique = (update_modes & 1) != 0;
    const b_unique = (update_modes & 2) != 0;
    const a_byte_len = a.length * element_width;
    const b_byte_len = b.length * element_width;
    if (a_unique and !a.isSeamlessSlice() and a.bytes != null and a.getCapacity() >= total_len) {
        if (b_byte_len > 0) {
            @memcpy(a.bytes.?[a_byte_len .. a_byte_len + b_byte_len], b.bytes.?[0..b_byte_len]);
        }
        out.* = .{
            .bytes = a.bytes,
            .length = total_len,
            .capacity_or_alloc_ptr = a.capacity_or_alloc_ptr,
        };
        return;
    }
    if (a.length == 0 and b_unique and !b.isSeamlessSlice() and b.bytes != null) {
        out.* = b;
        return;
    }
    if (total_len == 0) {
        out.* = RocList.empty();
        return;
    }
    const total_bytes = std.math.mul(usize, total_len, element_width) catch {
        roc_ops.crash("List concat allocation size overflowed address space");
    };
    const align_usize: usize = @max(@as(usize, alignment), @alignOf(usize));
    const new_bytes = arena.alloc(total_bytes, align_usize, roc_ops);
    if (a_byte_len > 0) {
        @memcpy(new_bytes[0..a_byte_len], a.bytes.?[0..a_byte_len]);
    }
    if (b_byte_len > 0) {
        @memcpy(new_bytes[a_byte_len .. a_byte_len + b_byte_len], b.bytes.?[0..b_byte_len]);
    }
    out.* = .{
        .bytes = new_bytes,
        .length = total_len,
        .capacity_or_alloc_ptr = RocList.encodeCapacity(total_len),
    };
}

/// Concatenate two arena-backed `RocStr`s (`str_concat` / `str_append`).
/// `flags`: bit 0 = statically unique `a`, bit 1 = geometric growth (`str_append`).
/// Preserves `result_unique = true`: never aliases shared/borrowed big strings or
/// `.static_data` buffers.
pub fn roc_builtins_scoped_arena_str_concat(
    out: *RocStr,
    arena: *scoped_arena.ScopedArena,
    a_bytes: ?[*]u8,
    a_len: usize,
    a_cap: usize,
    b_bytes: ?[*]u8,
    b_len: usize,
    b_cap: usize,
    flags: u64,
) callconv(.c) void {
    const a = RocStr{ .bytes = a_bytes, .length = a_len, .capacity_or_alloc_ptr = a_cap };
    const b = RocStr{ .bytes = b_bytes, .length = b_len, .capacity_or_alloc_ptr = b_cap };
    const a_slice = a.asSlice();
    const b_slice = b.asSlice();
    const roc_ops = in_process_host.ops();
    const total_len = std.math.add(usize, a_slice.len, b_slice.len) catch {
        roc_ops.crash("Str concat length overflowed address space");
    };
    const is_in_place = (flags & 1) != 0;
    const for_append = (flags & 2) != 0;
    if (is_in_place and !a.isSmallStr() and !a.isSeamlessSlice() and a.bytes != null and a.getCapacity() >= total_len) {
        if (b_slice.len > 0) {
            @memcpy(a.bytes.?[a_slice.len..total_len], b_slice);
        }
        out.* = .{
            .bytes = a.bytes,
            .capacity_or_alloc_ptr = a.capacity_or_alloc_ptr,
            .length = total_len,
        };
        return;
    }
    if (total_len < @sizeOf(RocStr)) {
        var small_bytes: [@sizeOf(RocStr)]u8 = @splat(0);
        if (a_slice.len > 0) @memcpy(small_bytes[0..a_slice.len], a_slice);
        if (b_slice.len > 0) @memcpy(small_bytes[a_slice.len..total_len], b_slice);
        small_bytes[@sizeOf(RocStr) - 1] = RocStr.smallStrFlagByte(total_len);
        @memcpy(std.mem.asBytes(out), &small_bytes);
        return;
    }
    const max_str_capacity: usize = std.math.maxInt(usize) >> 1;
    const growth_base: usize = if (is_in_place and !a.isSmallStr() and !a.isSeamlessSlice()) a.getCapacity() else a_slice.len;
    const new_cap: usize = if (for_append and b_slice.len > 0) @max(total_len, utils.geometricGrowth(growth_base, 1)) else total_len;
    if (new_cap > max_str_capacity) {
        roc_ops.crash("Str capacity overflowed capacity word");
    }
    const new_bytes = arena.alloc(new_cap, @sizeOf(usize), roc_ops);
    if (a_slice.len > 0) @memcpy(new_bytes[0..a_slice.len], a_slice);
    if (b_slice.len > 0) @memcpy(new_bytes[a_slice.len..total_len], b_slice);
    out.* = .{
        .bytes = new_bytes,
        .capacity_or_alloc_ptr = RocStr.encodeCapacity(new_cap),
        .length = total_len,
    };
}

/// Reserve capacity for an arena-backed `RocStr` (`str_reserve`).
/// Preserves `result_unique = true`: never aliases shared big strings or `.static_data`.
pub fn roc_builtins_scoped_arena_str_reserve(
    out: *RocStr,
    arena: *scoped_arena.ScopedArena,
    s_bytes: ?[*]u8,
    s_len: usize,
    s_cap: usize,
    spare: u64,
    update_mode: u64,
) callconv(.c) void {
    const s = RocStr{ .bytes = s_bytes, .length = s_len, .capacity_or_alloc_ptr = s_cap };
    const roc_ops = in_process_host.ops();
    const s_slice = s.asSlice();
    const spare_usize = std.math.cast(usize, spare) orelse {
        roc_ops.crash("Str capacity overflowed address space");
    };
    const needed = std.math.add(usize, s_slice.len, spare_usize) catch {
        roc_ops.crash("Str capacity overflowed address space");
    };
    const is_in_place = (update_mode & 1) != 0;
    if (is_in_place and !s.isSmallStr() and !s.isSeamlessSlice() and s.bytes != null and s.getCapacity() >= needed) {
        out.* = s;
        return;
    }
    if (needed < @sizeOf(RocStr)) {
        var small_bytes: [@sizeOf(RocStr)]u8 = @splat(0);
        if (s_slice.len > 0) @memcpy(small_bytes[0..s_slice.len], s_slice);
        small_bytes[@sizeOf(RocStr) - 1] = RocStr.smallStrFlagByte(s_slice.len);
        @memcpy(std.mem.asBytes(out), &small_bytes);
        return;
    }
    const max_str_capacity: usize = std.math.maxInt(usize) >> 1;
    if (needed > max_str_capacity) {
        roc_ops.crash("Str capacity overflowed capacity word");
    }
    const new_bytes = arena.alloc(needed, @sizeOf(usize), roc_ops);
    if (s_slice.len > 0) {
        @memcpy(new_bytes[0..s_slice.len], s_slice);
    }
    out.* = .{
        .bytes = new_bytes,
        .capacity_or_alloc_ptr = RocStr.encodeCapacity(needed),
        .length = s_slice.len,
    };
}

test "scoped_arena growable list/str builtins preserve result_unique and linear shared growth" {
    var env = utils.TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const ops = env.getOps();
    const saved = in_process_host.enter(ops, null);
    defer in_process_host.leave(saved);

    var arena = scoped_arena.ScopedArena.init();
    defer arena.deinit(ops);

    // 1. `scoped_arena_list_reserve`: `spare == 0` on a shared list with excess capacity MUST NOT alias.
    var shared_list: RocList = undefined;
    roc_builtins_scoped_arena_list_with_capacity(&shared_list, &arena, 10, 8, 8);
    const shared_elems: [*]u64 = @ptrCast(@alignCast(shared_list.bytes.?));
    shared_elems[0] = 11;
    shared_elems[1] = 22;
    shared_list.length = 2;

    var res_shared_zero: RocList = undefined;
    roc_builtins_scoped_arena_list_reserve(&res_shared_zero, &arena, shared_list.bytes, shared_list.length, shared_list.capacity_or_alloc_ptr, 8, 8, 0, 0);
    try std.testing.expect(res_shared_zero.bytes != shared_list.bytes);
    try std.testing.expectEqual(@as(usize, 2), res_shared_zero.length);
    const cloned_elems: [*]u64 = @ptrCast(@alignCast(res_shared_zero.bytes.?));
    try std.testing.expectEqual(@as(u64, 11), cloned_elems[0]);
    try std.testing.expectEqual(@as(u64, 22), cloned_elems[1]);

    // `spare == 0` on a shared empty list with pre-allocated capacity (e.g. `.static_data` `List.with_capacity(100)`)
    // MUST return `RocList.empty()` (bytes == null), never aliasing the buffer.
    var empty_with_cap: RocList = undefined;
    roc_builtins_scoped_arena_list_with_capacity(&empty_with_cap, &arena, 100, 8, 8);
    var res_empty_cap: RocList = undefined;
    roc_builtins_scoped_arena_list_reserve(&res_empty_cap, &arena, empty_with_cap.bytes, 0, empty_with_cap.capacity_or_alloc_ptr, 8, 8, 0, 0);
    try std.testing.expectEqual(@as(?[*]u8, null), res_empty_cap.bytes);
    try std.testing.expectEqual(@as(usize, 0), res_empty_cap.length);

    // 2. `scoped_arena_list_concat`: empty-side concat on shared inputs MUST NOT alias.
    const empty_l = RocList.empty();
    var lc_a: RocList = undefined;
    roc_builtins_scoped_arena_list_concat(&lc_a, &arena, shared_list.bytes, shared_list.length, shared_list.capacity_or_alloc_ptr, empty_l.bytes, 0, empty_l.capacity_or_alloc_ptr, 8, 8, 0);
    try std.testing.expect(lc_a.bytes != shared_list.bytes);
    var lc_b: RocList = undefined;
    roc_builtins_scoped_arena_list_concat(&lc_b, &arena, empty_l.bytes, 0, empty_l.capacity_or_alloc_ptr, shared_list.bytes, shared_list.length, shared_list.capacity_or_alloc_ptr, 8, 8, 0);
    try std.testing.expect(lc_b.bytes != shared_list.bytes);
    var lc_static_empty: RocList = undefined;
    roc_builtins_scoped_arena_list_concat(&lc_static_empty, &arena, empty_with_cap.bytes, 0, empty_with_cap.capacity_or_alloc_ptr, empty_l.bytes, 0, empty_l.capacity_or_alloc_ptr, 8, 8, 0);
    try std.testing.expectEqual(@as(?[*]u8, null), lc_static_empty.bytes);

    // 3. `scoped_arena_str_concat`: never aliases borrowed `b` or shared `a`; preserves unique pre-reserved `a`.
    var big_s: RocStr = undefined;
    roc_builtins_scoped_arena_str_with_capacity(&big_s, &arena, 64);
    const msg = "0123456789abcdefghijklmnopqrstuvwxyz";
    @memcpy(big_s.bytes.?[0..msg.len], msg);
    big_s.length = msg.len;

    const empty_s = RocStr.empty();
    var sc_borrowed_b: RocStr = undefined;
    roc_builtins_scoped_arena_str_concat(&sc_borrowed_b, &arena, empty_s.bytes, empty_s.length, empty_s.capacity_or_alloc_ptr, big_s.bytes, big_s.length, big_s.capacity_or_alloc_ptr, 0);
    try std.testing.expect(sc_borrowed_b.bytes != big_s.bytes);
    try std.testing.expectEqualStrings(msg, sc_borrowed_b.asSlice());

    var sc_shared_a: RocStr = undefined;
    roc_builtins_scoped_arena_str_concat(&sc_shared_a, &arena, big_s.bytes, big_s.length, big_s.capacity_or_alloc_ptr, empty_s.bytes, empty_s.length, empty_s.capacity_or_alloc_ptr, 0);
    try std.testing.expect(sc_shared_a.bytes != big_s.bytes);
    try std.testing.expectEqualStrings(msg, sc_shared_a.asSlice());

    // Unique pre-reserved `Str.with_capacity(64)` + short string preserves capacity in place.
    var uniq_cap: RocStr = undefined;
    roc_builtins_scoped_arena_str_with_capacity(&uniq_cap, &arena, 64);
    const hi_s = RocStr.fromSlice("hi", ops);
    var sc_in_place: RocStr = undefined;
    roc_builtins_scoped_arena_str_concat(&sc_in_place, &arena, uniq_cap.bytes, uniq_cap.length, uniq_cap.capacity_or_alloc_ptr, hi_s.bytes, hi_s.length, hi_s.capacity_or_alloc_ptr, 1);
    try std.testing.expectEqual(uniq_cap.bytes, sc_in_place.bytes);
    try std.testing.expectEqual(@as(usize, 64), sc_in_place.getCapacity());
    try std.testing.expectEqualStrings("hi", sc_in_place.asSlice());

    // 4. `scoped_arena_str_reserve`: shared big string with `needed < @sizeOf(RocStr)` returns fresh small string.
    var shared_short_big: RocStr = undefined;
    roc_builtins_scoped_arena_str_with_capacity(&shared_short_big, &arena, 64);
    @memcpy(shared_short_big.bytes.?[0..5], "hello");
    shared_short_big.length = 5;
    var sr_small: RocStr = undefined;
    roc_builtins_scoped_arena_str_reserve(&sr_small, &arena, shared_short_big.bytes, shared_short_big.length, shared_short_big.capacity_or_alloc_ptr, 5, 0);
    try std.testing.expect(sr_small.isSmallStr());
    try std.testing.expectEqualStrings("hello", sr_small.asSlice());

    // 5. Persistent/shared `for_append` grows linearly (O(n)), NOT exponentially (O(2^n)).
    var cur_l = RocList.empty();
    for (0..40) |i| {
        var next_l: RocList = undefined;
        // flags = 2 (for_append=1, is_in_place=0 -> shared!)
        roc_builtins_scoped_arena_list_reserve(&next_l, &arena, cur_l.bytes, cur_l.length, cur_l.capacity_or_alloc_ptr, 8, 8, 1, 2);
        const dst_elems: [*]u64 = @ptrCast(@alignCast(next_l.bytes.?));
        dst_elems[next_l.length] = i;
        next_l.length += 1;
        cur_l = next_l;
    }
    try std.testing.expectEqual(@as(usize, 40), cur_l.length);
    try std.testing.expect(cur_l.getCapacity() <= 160);

    var cur_s = big_s;
    const one_byte = RocStr.fromSlice("x", ops);
    for (0..40) |_| {
        var next_s: RocStr = undefined;
        // flags = 2 (str_append=1, is_in_place=0 -> shared!)
        roc_builtins_scoped_arena_str_concat(&next_s, &arena, cur_s.bytes, cur_s.length, cur_s.capacity_or_alloc_ptr, one_byte.bytes, one_byte.length, one_byte.capacity_or_alloc_ptr, 2);
        cur_s = next_s;
    }
    try std.testing.expectEqual(msg.len + 40, cur_s.len());
    try std.testing.expect(cur_s.getCapacity() <= (msg.len + 40) * 4);
}
