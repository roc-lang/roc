//! Wyhash implementation
//!
//! Adapted from the Zig compiler at https://codeberg.org/ziglang/zig and licensed under the MIT license. Thanks, Zig team!
const std = @import("std");
const str = @import("str.zig");
const float_bits = @import("float_bits.zig");
const mem = std.mem;

/// Wyhash's mixing constants. The dev backend's inline Hasher emission
/// mixes with the same values.
pub const primes = [_]u64{
    0xa0761d6478bd642f,
    0xe7037ed1a0b428db,
    0x8ebc6af09c88c6e3,
    0x589965cc75374cc3,
    0x1d8e4e27c47d124f,
};

fn read_bytes(comptime bytes: u8, data: []const u8) u64 {
    const T = @Int(.unsigned, 8 * bytes);
    return mem.readInt(T, data[0..bytes], .little);
}

/// The bytes after the last whole block of an input in memory.
const SliceTail = struct {
    bytes: []const u8,

    fn read(self: SliceTail, comptime offset: u5, comptime count: u8) u64 {
        return read_bytes(count, self.bytes[offset..]);
    }
};

/// The bytes after the last whole block of an input held in words, in
/// little-endian order. Bytes past the input are zero.
const WordTail = struct {
    words: [4]u64,

    fn read(self: WordTail, comptime offset: u5, comptime count: u8) u64 {
        comptime std.debug.assert(offset % 8 + count <= 8);
        const shift = 8 * @as(u6, offset % 8);
        return @as(@Int(.unsigned, 8 * count), @truncate(self.words[offset / 8] >> shift));
    }
};

fn read_8bytes_swapped(tail: anytype, comptime offset: u5) u64 {
    return tail.read(offset, 4) << 32 | tail.read(offset + 4, 4);
}

fn mum(a: u64, b: u64) u64 {
    var r = std.math.mulWide(u64, a, b);
    r = (r >> 64) ^ r;
    return @as(u64, @truncate(r));
}

fn mix0(a: u64, b: u64, seed: u64) u64 {
    return mum(a ^ seed ^ primes[0], b ^ seed ^ primes[1]);
}

fn mix1(a: u64, b: u64, seed: u64) u64 {
    return mum(a ^ seed ^ primes[2], b ^ seed ^ primes[3]);
}

// Wyhash version which does not store internal state for handling partial buffers.
// This is needed so that we can maximize the speed for the short key case, which will
// use the non-iterative api which the public Wyhash exposes.
const WyhashStateless = struct {
    seed: u64,
    msg_len: usize,

    pub fn init(seed: u64) WyhashStateless {
        return WyhashStateless{
            .seed = seed,
            .msg_len = 0,
        };
    }

    fn round(self: *WyhashStateless, b: []const u8) void {
        std.debug.assert(b.len == 32);
        self.roundWords(.{ read_bytes(8, b[0..]), read_bytes(8, b[8..]), read_bytes(8, b[16..]), read_bytes(8, b[24..]) });
    }

    fn roundWords(self: *WyhashStateless, words: [4]u64) void {
        self.seed = mix0(words[0], words[1], self.seed) ^ mix1(words[2], words[3], self.seed);
    }

    pub fn update(self: *WyhashStateless, b: []const u8) void {
        std.debug.assert(b.len % 32 == 0);

        var off: usize = 0;
        while (off < b.len) : (off += 32) {
            @call(.always_inline, WyhashStateless.round, .{ self, b[off .. off + 32] });
        }

        self.msg_len += b.len;
    }

    pub fn final(self: *WyhashStateless, b: []const u8) u64 {
        std.debug.assert(b.len < 32);
        return self.finalTail(@intCast(b.len), SliceTail{ .bytes = b });
    }

    /// Mix in the last `rem_len` bytes, which `tail` reads.
    inline fn finalTail(self: *WyhashStateless, rem_len: u5, tail: anytype) u64 {
        const seed = self.seed;

        self.seed = switch (rem_len) {
            0 => seed,
            1 => mix0(tail.read(0, 1), primes[4], seed),
            2 => mix0(tail.read(0, 2), primes[4], seed),
            3 => mix0((tail.read(0, 2) << 8) | tail.read(2, 1), primes[4], seed),
            4 => mix0(tail.read(0, 4), primes[4], seed),
            5 => mix0((tail.read(0, 4) << 8) | tail.read(4, 1), primes[4], seed),
            6 => mix0((tail.read(0, 4) << 16) | tail.read(4, 2), primes[4], seed),
            7 => mix0((tail.read(0, 4) << 24) | (tail.read(4, 2) << 8) | tail.read(6, 1), primes[4], seed),
            8 => mix0(read_8bytes_swapped(tail, 0), primes[4], seed),
            9 => mix0(read_8bytes_swapped(tail, 0), tail.read(8, 1), seed),
            10 => mix0(read_8bytes_swapped(tail, 0), tail.read(8, 2), seed),
            11 => mix0(read_8bytes_swapped(tail, 0), (tail.read(8, 2) << 8) | tail.read(10, 1), seed),
            12 => mix0(read_8bytes_swapped(tail, 0), tail.read(8, 4), seed),
            13 => mix0(read_8bytes_swapped(tail, 0), (tail.read(8, 4) << 8) | tail.read(12, 1), seed),
            14 => mix0(read_8bytes_swapped(tail, 0), (tail.read(8, 4) << 16) | tail.read(12, 2), seed),
            15 => mix0(read_8bytes_swapped(tail, 0), (tail.read(8, 4) << 24) | (tail.read(12, 2) << 8) | tail.read(14, 1), seed),
            16 => mix0(read_8bytes_swapped(tail, 0), read_8bytes_swapped(tail, 8), seed),
            17 => mix0(read_8bytes_swapped(tail, 0), read_8bytes_swapped(tail, 8), seed) ^ mix1(tail.read(16, 1), primes[4], seed),
            18 => mix0(read_8bytes_swapped(tail, 0), read_8bytes_swapped(tail, 8), seed) ^ mix1(tail.read(16, 2), primes[4], seed),
            19 => mix0(read_8bytes_swapped(tail, 0), read_8bytes_swapped(tail, 8), seed) ^ mix1((tail.read(16, 2) << 8) | tail.read(18, 1), primes[4], seed),
            20 => mix0(read_8bytes_swapped(tail, 0), read_8bytes_swapped(tail, 8), seed) ^ mix1(tail.read(16, 4), primes[4], seed),
            21 => mix0(read_8bytes_swapped(tail, 0), read_8bytes_swapped(tail, 8), seed) ^ mix1((tail.read(16, 4) << 8) | tail.read(20, 1), primes[4], seed),
            22 => mix0(read_8bytes_swapped(tail, 0), read_8bytes_swapped(tail, 8), seed) ^ mix1((tail.read(16, 4) << 16) | tail.read(20, 2), primes[4], seed),
            23 => mix0(read_8bytes_swapped(tail, 0), read_8bytes_swapped(tail, 8), seed) ^ mix1((tail.read(16, 4) << 24) | (tail.read(20, 2) << 8) | tail.read(22, 1), primes[4], seed),
            24 => mix0(read_8bytes_swapped(tail, 0), read_8bytes_swapped(tail, 8), seed) ^ mix1(read_8bytes_swapped(tail, 16), primes[4], seed),
            25 => mix0(read_8bytes_swapped(tail, 0), read_8bytes_swapped(tail, 8), seed) ^ mix1(read_8bytes_swapped(tail, 16), tail.read(24, 1), seed),
            26 => mix0(read_8bytes_swapped(tail, 0), read_8bytes_swapped(tail, 8), seed) ^ mix1(read_8bytes_swapped(tail, 16), tail.read(24, 2), seed),
            27 => mix0(read_8bytes_swapped(tail, 0), read_8bytes_swapped(tail, 8), seed) ^ mix1(read_8bytes_swapped(tail, 16), (tail.read(24, 2) << 8) | tail.read(26, 1), seed),
            28 => mix0(read_8bytes_swapped(tail, 0), read_8bytes_swapped(tail, 8), seed) ^ mix1(read_8bytes_swapped(tail, 16), tail.read(24, 4), seed),
            29 => mix0(read_8bytes_swapped(tail, 0), read_8bytes_swapped(tail, 8), seed) ^ mix1(read_8bytes_swapped(tail, 16), (tail.read(24, 4) << 8) | tail.read(28, 1), seed),
            30 => mix0(read_8bytes_swapped(tail, 0), read_8bytes_swapped(tail, 8), seed) ^ mix1(read_8bytes_swapped(tail, 16), (tail.read(24, 4) << 16) | tail.read(28, 2), seed),
            31 => mix0(read_8bytes_swapped(tail, 0), read_8bytes_swapped(tail, 8), seed) ^ mix1(read_8bytes_swapped(tail, 16), (tail.read(24, 4) << 24) | (tail.read(28, 2) << 8) | tail.read(30, 1), seed),
        };

        self.msg_len += rem_len;
        return mum(self.seed ^ self.msg_len, primes[4]);
    }

    pub fn hash(seed: u64, input: []const u8) u64 {
        const aligned_len = input.len - (input.len % 32);

        var c = WyhashStateless.init(seed);
        @call(.always_inline, WyhashStateless.update, .{ &c, input[0..aligned_len] });
        return @call(.always_inline, WyhashStateless.final, .{ &c, input[aligned_len..] });
    }
};

/// Fast non-cryptographic 64bit hash function.
/// See https://github.com/wangyi-fudan/wyhash
pub const Wyhash = struct {
    state: WyhashStateless,

    buf: [32]u8,
    buf_len: usize,

    pub fn init(seed: u64) Wyhash {
        return Wyhash{
            .state = WyhashStateless.init(seed),
            .buf = undefined,
            .buf_len = 0,
        };
    }

    pub fn update(self: *Wyhash, b: []const u8) void {
        var off: usize = 0;

        if (self.buf_len != 0 and self.buf_len + b.len >= 32) {
            off += 32 - self.buf_len;
            @memcpy(self.buf[self.buf_len..][0..off], b[0..off]);
            self.state.update(self.buf[0..]);
            self.buf_len = 0;
        }

        const remain_len = b.len - off;
        const aligned_len = remain_len - (remain_len % 32);
        self.state.update(b[off .. off + aligned_len]);

        const remaining = b[off + aligned_len ..];
        @memcpy(self.buf[self.buf_len..][0..remaining.len], remaining);
        self.buf_len += @as(u8, @intCast(b[off + aligned_len ..].len));
    }

    pub fn final(self: *Wyhash) u64 {
        // const seed = self.state.seed;
        // const rem_len = @intCast(u5, self.buf_len);
        const rem_key = self.buf[0..self.buf_len];

        return self.state.final(rem_key);
    }

    pub fn hash(seed: u64, input: []const u8) u64 {
        return WyhashStateless.hash(seed, input);
    }
};

/// Domain byte mixed before each value written to a builtin Hasher.
pub const HasherDomain = enum(u8) {
    bool = 0x01,
    u8 = 0x02,
    u16 = 0x03,
    u32 = 0x04,
    u64 = 0x05,
    u128 = 0x06,
    i8 = 0x07,
    i16 = 0x08,
    i32 = 0x09,
    i64 = 0x0a,
    i128 = 0x0b,
    f32 = 0x0c,
    f64 = 0x0d,
    dec = 0x0e,
    bytes = 0x0f,
    str = 0x10,
    finish = 0xff,
};

/// Bytes a value's domain byte and length take before the value.
const hasher_frame_bytes = 1 + 8;

/// Values up to this length are hashed with their frame in one block.
const hasher_one_block_max = 32 - 1 - hasher_frame_bytes;

/// The first block of a value of `len` bytes: its domain byte, its length and
/// `value`, its first 23 bytes. The words are computed rather than written to
/// a buffer, because a word that covers bytes of two recent stores cannot be
/// read until both have left the store buffer.
inline fn frameWords(domain: u8, len: u64, value: [3]u64) [4]u64 {
    return .{
        domain | len << 8,
        len >> 56 | value[0] << 8,
        value[0] >> 56 | value[1] << 8,
        value[1] >> 56 | value[2] << 8,
    };
}

/// Hash a frame and the `len` bytes of `value`, at most
/// `hasher_one_block_max` of them.
inline fn hasherFeedWords(seed: u64, domain: u8, len: u5, value: [3]u64) u64 {
    std.debug.assert(len <= hasher_one_block_max);
    var state = WyhashStateless.init(seed);
    return state.finalTail(len + hasher_frame_bytes, WordTail{ .words = frameWords(domain, len, value) });
}

/// The bytes of `bytes`, at most eight, in little-endian order.
fn loadWord(bytes: []const u8) u64 {
    const len = bytes.len;
    std.debug.assert(len <= 8);
    if (len == 8) return read_bytes(8, bytes);
    if (len >= 4) {
        const last = len - 4;
        return read_bytes(4, bytes) | read_bytes(4, bytes[last..]) << @intCast(8 * last);
    }
    if (len == 0) return 0;
    const middle = len / 2;
    const last = len - 1;
    return read_bytes(1, bytes) | read_bytes(1, bytes[middle..]) << @intCast(8 * middle) | read_bytes(1, bytes[last..]) << @intCast(8 * last);
}

/// The bytes of `bytes`, at most `hasher_one_block_max`, in little-endian
/// order. Past eight bytes, the last word is read whole from the end of the
/// input, and the bytes the word before it already holds are shifted out.
fn loadValue(bytes: []const u8) [3]u64 {
    const len = bytes.len;
    std.debug.assert(len <= hasher_one_block_max);
    if (len <= 8) return .{ loadWord(bytes), 0, 0 };
    const first = read_bytes(8, bytes);
    const end = read_bytes(8, bytes[len - 8 ..]);
    if (len <= 16) return .{ first, end >> @intCast(8 * (16 - len)), 0 };
    return .{ first, read_bytes(8, bytes[8..]), end >> @intCast(8 * (24 - len)) };
}

fn hasherFeed(seed: u64, domain: u8, bytes: []const u8) u64 {
    if (bytes.len <= hasher_one_block_max) {
        return hasherFeedWords(seed, domain, @intCast(bytes.len), loadValue(bytes));
    }

    const framed = 32 - hasher_frame_bytes;
    var state = WyhashStateless.init(seed);
    state.roundWords(frameWords(domain, bytes.len, .{ read_bytes(8, bytes), read_bytes(8, bytes[8..]), read_bytes(7, bytes[16..]) }));
    state.msg_len = 32;
    const rest = bytes[framed..];
    const aligned_len = rest.len - rest.len % 32;
    state.update(rest[0..aligned_len]);
    return state.final(rest[aligned_len..]);
}

/// Mix an integer-width scalar into a builtin Hasher state.
pub fn hasher_write_u64(seed: u64, domain: u8, value: u64, width: u8) callconv(.c) u64 {
    return switch (width) {
        1 => hasherFeedWords(seed, domain, 1, .{ @as(u8, @truncate(value)), 0, 0 }),
        2 => hasherFeedWords(seed, domain, 2, .{ @as(u16, @truncate(value)), 0, 0 }),
        4 => hasherFeedWords(seed, domain, 4, .{ @as(u32, @truncate(value)), 0, 0 }),
        8 => hasherFeedWords(seed, domain, 8, .{ value, 0, 0 }),
        else => unreachable, // scalars are 1, 2, 4 or 8 bytes wide
    };
}

/// Mix a 128-bit scalar into a builtin Hasher state.
pub fn hasher_write_u128(seed: u64, domain: u8, low: u64, high: u64) callconv(.c) u64 {
    return hasherFeedWords(seed, domain, 16, .{ low, high, 0 });
}

/// Mix F32 bits into a builtin Hasher state after normalizing both zero and NaN.
pub fn hasher_write_f32_bits(seed: u64, bits: u32) callconv(.c) u64 {
    const normalized = if ((bits & 0x7fff_ffff) == 0)
        0
    else
        float_bits.normalizeF32NanBits(bits);
    return hasher_write_u64(seed, @backingInt(HasherDomain.f32), normalized, 4);
}

/// Mix F64 bits into a builtin Hasher state after normalizing both zero and NaN.
pub fn hasher_write_f64_bits(seed: u64, bits: u64) callconv(.c) u64 {
    const normalized = if ((bits & 0x7fff_ffff_ffff_ffff) == 0)
        0
    else
        float_bits.normalizeF64NanBits(bits);
    return hasher_write_u64(seed, @backingInt(HasherDomain.f64), normalized, 8);
}

/// Mix a byte slice into a builtin Hasher state.
pub fn hasher_write_bytes(seed: u64, domain: u8, bytes: ?[*]const u8, length: usize) callconv(.c) u64 {
    const slice: []const u8 = if (bytes) |ptr| ptr[0..length] else blk: {
        std.debug.assert(length == 0);
        break :blk &.{};
    };
    return hasherFeed(seed, domain, slice);
}

/// Finalize a builtin Hasher state into a hash value.
pub fn hasher_finish(seed: u64) callconv(.c) u64 {
    return hasherFeedWords(seed, @backingInt(HasherDomain.finish), 0, @splat(0));
}

test "float hashing collapses signed zero and every NaN representation" {
    const seed = 0x1234_5678_9abc_def0;

    try std.testing.expectEqual(hasher_write_f32_bits(seed, 0), hasher_write_f32_bits(seed, 0x8000_0000));
    const f32_nan_hash = hasher_write_f32_bits(seed, float_bits.normalized_f32_nan_bits);
    for ([_]u32{ 0x7fc0_0001, 0xffc0_0001, 0x7f80_0001, 0xff80_0001 }) |bits| {
        try std.testing.expectEqual(f32_nan_hash, hasher_write_f32_bits(seed, bits));
    }

    try std.testing.expectEqual(hasher_write_f64_bits(seed, 0), hasher_write_f64_bits(seed, 0x8000_0000_0000_0000));
    const f64_nan_hash = hasher_write_f64_bits(seed, float_bits.normalized_f64_nan_bits);
    for ([_]u64{ 0x7ff8_0000_0000_0001, 0xfff8_0000_0000_0001, 0x7ff0_0000_0000_0001, 0xfff0_0000_0000_0001 }) |bits| {
        try std.testing.expectEqual(f64_nan_hash, hasher_write_f64_bits(seed, bits));
    }
}

test "test vectors" {
    const hash = Wyhash.hash;

    try std.testing.expectEqual(hash(0, ""), 0x0);
    try std.testing.expectEqual(hash(1, "a"), 0xbed235177f41d328);
    try std.testing.expectEqual(hash(2, "abc"), 0xbe348debe59b27c3);
    try std.testing.expectEqual(hash(3, "message digest"), 0x37320f657213a290);
    try std.testing.expectEqual(hash(4, "abcdefghijklmnopqrstuvwxyz"), 0xd0b270e1d8a7019c);
    try std.testing.expectEqual(hash(5, "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789"), 0x602a1894d3bbfe7f);
    try std.testing.expectEqual(hash(6, "12345678901234567890123456789012345678901234567890123456789012345678901234567890"), 0x829e9c148b75970e);
}

test "test vectors streaming" {
    var wh = Wyhash.init(5);
    for ("ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789") |e| {
        wh.update(std.mem.asBytes(&e));
    }
    try std.testing.expectEqual(wh.final(), 0x602a1894d3bbfe7f);

    const pattern = "1234567890";
    const count = 8;
    const result = 0x829e9c148b75970e;
    try std.testing.expectEqual(Wyhash.hash(6, repeated: {
        var repeated_bytes: [pattern.len * 8]u8 = undefined;
        for (0..8) |i| @memcpy(repeated_bytes[i * pattern.len ..][0..pattern.len], pattern);
        break :repeated &repeated_bytes;
    }), result);

    wh = Wyhash.init(6);
    var i: u32 = 0;
    while (i < count) : (i += 1) {
        wh.update(pattern);
    }
    try std.testing.expectEqual(wh.final(), result);
}

test "iterative non-divisible update" {
    var buf: [8192]u8 = undefined;
    for (&buf, 0..) |*e, i| {
        e.* = @as(u8, @truncate(i));
    }

    const seed = 0x128dad08f;

    var end: usize = 32;
    while (end < buf.len) : (end += 32) {
        const non_iterative_hash = Wyhash.hash(seed, buf[0..end]);

        var wy = Wyhash.init(seed);
        var i: usize = 0;
        while (i < end) : (i += 33) {
            wy.update(buf[i..@min(i + 33, end)]);
        }
        const iterative_hash = wy.final();

        try std.testing.expectEqual(iterative_hash, non_iterative_hash);
    }
}

test "hashing a value hashes its domain, length and bytes" {
    var bytes: [140]u8 = undefined;
    for (&bytes, 0..) |*byte, index| byte.* = @truncate(index *% 37 +% 11);
    const seed = 0x1234_5678_9abc_def0;
    for (0..bytes.len + 1) |len| {
        var framed: [hasher_frame_bytes + bytes.len]u8 = undefined;
        framed[0] = 7;
        mem.writeInt(u64, framed[1..9], len, .little);
        @memcpy(framed[hasher_frame_bytes..][0..len], bytes[0..len]);
        const expected = Wyhash.hash(seed, framed[0 .. hasher_frame_bytes + len]);
        try std.testing.expectEqual(expected, hasher_write_bytes(seed, 7, &bytes, len));

        const low = mem.readInt(u64, bytes[0..8], .little);
        switch (len) {
            0 => try std.testing.expectEqual(hasher_write_bytes(seed, @backingInt(HasherDomain.finish), null, 0), hasher_finish(seed)),
            // A narrow scalar's other bytes do not count.
            1, 2, 4, 8 => try std.testing.expectEqual(expected, hasher_write_u64(seed, 7, low, @intCast(len))),
            16 => try std.testing.expectEqual(expected, hasher_write_u128(seed, 7, low, mem.readInt(u64, bytes[8..16], .little))),
            else => {},
        }
    }
}
