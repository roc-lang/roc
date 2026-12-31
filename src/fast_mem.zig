//! `memset`, `memcpy`, `memmove` and `memcmp` that move 16 bytes at a time.
//!
//! The compiler executable on musl targets exports `memset` from here: musl
//! leaves it to compiler_rt, whose implementation stores one byte per loop
//! iteration, so every `@memset` and every zero-initialized aggregate the
//! compiler writes would cost a loop iteration per byte. The default
//! platform's MSVC runtime (`src/default_platform/msvc_runtime/`) exports all
//! four, one per archive member, as the image's C memory routines.
//!
//! The module is built with `no_builtin`, so its own loops are never turned
//! back into calls to the routines they implement, and it uses no string
//! instructions.

const builtin = @import("builtin");

comptime {
    if (builtin.abi.isMusl() and !builtin.is_test) {
        @export(&memset, .{ .name = "memset", .linkage = .strong });
    }
}

const Block = @Vector(16, u8);

/// Fill `len` bytes at `dest` with the low byte of `fill`. C passes it as an
/// `int`, and a caller may leave any value in the upper bits.
pub fn memset(dest: ?[*]u8, fill: c_int, len: usize) callconv(.c) ?[*]u8 {
    @setRuntimeSafety(false);
    const c: u8 = @truncate(@as(c_uint, @bitCast(fill)));
    if (len == 0) return dest;
    const d = dest.?;
    if (len < 16) {
        fillShort(d, c, len);
        return dest;
    }
    const block: Block = @splat(c);
    // The first and last 16 bytes are stored unaligned; everything between
    // them is stored in aligned 32-byte steps, and the stores overlap rather
    // than branching on the remainder.
    storeUnaligned(d, block);
    const end = d + len;
    if (len > 32) {
        var p = d + (16 - @intFromPtr(d) % 16);
        while (@intFromPtr(end) - @intFromPtr(p) > 32) : (p += 32) {
            storeAligned(p, block);
            storeAligned(p + 16, block);
        }
        storeUnaligned(end - 32, block);
    }
    storeUnaligned(end - 16, block);
    return dest;
}

/// Copy `len` bytes from `src` to `dest`, which do not overlap.
pub fn memcpy(noalias dest: ?[*]u8, noalias src: ?[*]const u8, len: usize) callconv(.c) ?[*]u8 {
    @setRuntimeSafety(false);
    if (len == 0) return dest;
    if (len <= 32) {
        copyShort(dest.?, src.?, len);
    } else {
        copyForward(dest.?, src.?, len);
    }
    return dest;
}

/// Copy `len` bytes from `src` to `dest`, which may overlap.
pub fn memmove(dest: ?[*]u8, src: ?[*]const u8, len: usize) callconv(.c) ?[*]u8 {
    @setRuntimeSafety(false);
    if (len == 0) return dest;
    const d = dest.?;
    const s = src.?;
    if (len <= 32) {
        copyShort(d, s, len);
    } else if (@intFromPtr(d) <= @intFromPtr(s)) {
        copyForward(d, s, len);
    } else {
        copyBackward(d, s, len);
    }
    return dest;
}

/// Compare `len` bytes, returning the difference of the first pair of bytes
/// that differ, or zero when none do.
pub fn memcmp(left: ?[*]const u8, right: ?[*]const u8, len: usize) callconv(.c) c_int {
    @setRuntimeSafety(false);
    if (len == 0) return 0;
    const l = left.?;
    const r = right.?;
    var i: usize = 0;
    while (len - i >= 16) : (i += 16) {
        const differs: u16 = @bitCast(loadUnaligned(l + i) != loadUnaligned(r + i));
        if (differs != 0) {
            const at = i + @ctz(differs);
            return @as(c_int, l[at]) - @as(c_int, r[at]);
        }
    }
    while (i < len) : (i += 1) {
        if (l[i] != r[i]) return @as(c_int, l[i]) - @as(c_int, r[i]);
    }
    return 0;
}

/// Fill `len` bytes, `1 <= len < 16`, with two overlapping stores of the
/// widest integer that fits.
inline fn fillShort(d: [*]u8, c: u8, len: usize) void {
    if (len >= 8) {
        const word: u64 = @as(u64, c) * 0x0101_0101_0101_0101;
        storeInt(u64, d, word);
        storeInt(u64, d + len - 8, word);
    } else if (len >= 4) {
        const word: u32 = @as(u32, c) * 0x0101_0101;
        storeInt(u32, d, word);
        storeInt(u32, d + len - 4, word);
    } else {
        d[0] = c;
        d[len / 2] = c;
        d[len - 1] = c;
    }
}

/// Copy `len` bytes, `1 <= len <= 32`, as two overlapping pieces of the widest
/// width that fits. Both are loaded before either is stored, so the copy is
/// correct however `dest` and `src` overlap.
inline fn copyShort(d: [*]u8, s: [*]const u8, len: usize) void {
    if (len >= 16) {
        const head = loadUnaligned(s);
        const tail = loadUnaligned(s + len - 16);
        storeUnaligned(d, head);
        storeUnaligned(d + len - 16, tail);
    } else if (len >= 8) {
        const head = loadInt(u64, s);
        const tail = loadInt(u64, s + len - 8);
        storeInt(u64, d, head);
        storeInt(u64, d + len - 8, tail);
    } else if (len >= 4) {
        const head = loadInt(u32, s);
        const tail = loadInt(u32, s + len - 4);
        storeInt(u32, d, head);
        storeInt(u32, d + len - 4, tail);
    } else {
        const first = s[0];
        const middle = s[len / 2];
        const last = s[len - 1];
        d[0] = first;
        d[len / 2] = middle;
        d[len - 1] = last;
    }
}

/// Copy `len > 32` bytes in ascending 16-byte blocks. The last block is loaded
/// before anything is stored and stored last, overlapping the block before it
/// rather than branching on the remainder. Each block is loaded before it is
/// stored, and a store only reaches source bytes below the next block, so the
/// copy is also correct when `dest` is below an overlapping `src`.
inline fn copyForward(d: [*]u8, s: [*]const u8, len: usize) void {
    const tail = loadUnaligned(s + len - 16);
    var i: usize = 0;
    while (len - i > 16) : (i += 16) {
        storeUnaligned(d + i, loadUnaligned(s + i));
    }
    storeUnaligned(d + len - 16, tail);
}

/// Copy `len > 32` bytes in descending 16-byte blocks, mirroring
/// `copyForward`, so the copy is correct when `dest` is above an overlapping
/// `src`.
inline fn copyBackward(d: [*]u8, s: [*]const u8, len: usize) void {
    const head = loadUnaligned(s);
    var i = len;
    while (i > 16) {
        i -= 16;
        storeUnaligned(d + i, loadUnaligned(s + i));
    }
    storeUnaligned(d, head);
}

inline fn loadInt(comptime T: type, p: [*]const u8) T {
    return @as(*align(1) const T, @ptrCast(p)).*;
}

inline fn storeInt(comptime T: type, p: [*]u8, value: T) void {
    @as(*align(1) T, @ptrCast(p)).* = value;
}

inline fn loadUnaligned(p: [*]const u8) Block {
    return @as(*align(1) const Block, @ptrCast(p)).*;
}

inline fn storeUnaligned(p: [*]u8, block: Block) void {
    @as(*align(1) Block, @ptrCast(p)).* = block;
}

inline fn storeAligned(p: [*]u8, block: Block) void {
    @as(*align(16) Block, @ptrCast(@alignCast(p))).* = block;
}
