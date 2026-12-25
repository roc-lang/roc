//! Freestanding host for the MCU ABI fixture. Zig links it with an Archive output,
//! and Roc links it for an Exe output.

const std = @import("std");
const builtin = @import("builtin");
const options = @import("options");

const RocStr = extern struct {
    bytes: ?[*]const u8,
    capacity_or_alloc_ptr: usize,
    length: usize,
};

const RocList = extern struct {
    bytes: ?[*]u64,
    length: usize,
    capacity_or_alloc_ptr: usize,
};

const RocDec = extern struct {
    num: i128,
};

const Small = extern struct {
    code: u16,
    delta: i8,
    flags: u8,
};

const Packet = extern struct {
    payload: u64,
    tag: enum(u8) { empty, payload },
};

extern fn roc_mcu_main(seed: u8) callconv(.c) u8;
extern fn roc_mcu_add_u128(left: u128, right: u128) callconv(.c) u128;
extern fn roc_mcu_sub_i128(left: i128, right: i128) callconv(.c) i128;
extern fn roc_mcu_check_data(seed: u64) callconv(.c) u8;
extern fn roc_mcu_round_f32(value: f32) callconv(.c) f32;
extern fn roc_mcu_round_f64(value: f64) callconv(.c) f64;
extern fn roc_mcu_round_dec(value: RocDec) callconv(.c) RocDec;
extern fn roc_mcu_round_small(value: Small) callconv(.c) Small;
extern fn roc_mcu_round_packet(value: Packet) callconv(.c) Packet;
// The Roc signature includes a zero-sized argument before the first u64.
extern fn roc_mcu_mixed(
    signed16: i16,
    unsigned16: u16,
    signed32: i32,
    first_word: u64,
    unsigned32: u32,
    signed64: i64,
    last_word: u64,
    byte: u8,
) callconv(.c) u64;
extern fn roc_mcu_chain(hops: u64) callconv(.c) u64;
extern fn roc_mcu_make_box(seed: u64) callconv(.c) *anyopaque;
extern fn roc_mcu_take_box(state: *anyopaque, seed: u64) callconv(.c) bool;
extern const roc_mcu_answer: i64;
extern const roc_mcu_words: RocList;
extern const roc_mcu_zero: u32;

export fn roc_mcu_adjust(seed: u8) callconv(.c) i8 {
    return if (seed == 0) 2 else -3;
}

export fn roc_mcu_echo_u128(value: u128) callconv(.c) u128 {
    return value;
}

export fn roc_mcu_echo_i128(value: i128) callconv(.c) i128 {
    return value;
}

export fn roc_mcu_echo_str(value: RocStr) callconv(.c) RocStr {
    const header = std.mem.asBytes(&value);
    const flag = header[header.len - 1];
    if (flag & 0x80 != 0) {
        const length = flag & 0x7f;
        if (length != 4 or !std.mem.eql(u8, header[0..length], "pico")) exit(5);
    } else {
        const expected = "archive fixture pico";
        if (value.length != expected.len) exit(5);
        const bytes = value.bytes orelse exit(5);
        if (!std.mem.eql(u8, bytes[0..value.length], expected)) exit(5);
    }
    return value;
}

/// The lowest stack address `roc_mcu_chain_step` has run at.
var chain_stack: usize = std.math.maxInt(usize);

export fn roc_mcu_chain_step(value: u64) callconv(.c) u64 {
    chain_stack = @min(chain_stack, @frameAddress());
    var state: u32 = @truncate(value);
    state ^= state << 13;
    state ^= state >> 17;
    state ^= state << 5;
    return state & 0xFFFFF;
}

const list_seed = 0x01234567_89ABCDEF;

export fn roc_mcu_echo_list(value: RocList) callconv(.c) RocList {
    if (value.length != 2) exit(6);
    const elements = value.bytes orelse exit(6);
    if (elements[0] != list_seed or elements[1] != 0xFEDCBA98_76543210) exit(6);
    return value;
}

export fn roc_mcu_echo_box(value: *anyopaque) callconv(.c) *anyopaque {
    return value;
}

const f32_input: f32 = -123.2509765625;
const f32_result: f32 = 0.15625095367431640625;
const f64_input: f64 = -1_048_576.03125;
const f64_result: f64 = 1_234_567.015625;
const dec_input = -123_456_789_012_345_678_123_456_789_012_345_678;
const dec_result = 23_456_789_012_345_678_987_654_321_012_345_678;

export fn roc_mcu_host_round_f32(value: f32) callconv(.c) f32 {
    if (value != f32_input) exit(20);
    return f32_result;
}

export fn roc_mcu_host_round_f64(value: f64) callconv(.c) f64 {
    if (value != f64_input) exit(21);
    return f64_result;
}

export fn roc_mcu_host_round_dec(value: RocDec) callconv(.c) RocDec {
    if (value.num != dec_input + 125_000_000_000_000_000) exit(22);
    return .{ .num = dec_result };
}

export fn roc_mcu_host_round_small(value: Small) callconv(.c) Small {
    if (value.code != 0xC0DF or value.delta != -37 or value.flags != 0xA5) exit(23);
    return .{ .code = 0xDCBA, .delta = -23, .flags = 0x3E };
}

const packet_payload = 0xCDEF_0123_89AB_4567;

export fn roc_mcu_host_round_packet(value: Packet) callconv(.c) Packet {
    switch (value.tag) {
        .empty => return .{ .payload = packet_payload, .tag = .payload },
        .payload => {
            if (value.payload != packet_payload + 1) exit(24);
            return .{ .payload = 0, .tag = .empty };
        },
    }
}

export fn roc_mcu_host_mixed(
    signed16: i16,
    unsigned16: u16,
    signed32: i32,
    first_word: u64,
    unsigned32: u32,
    signed64: i64,
    last_word: u64,
    byte: u8,
) callconv(.c) u64 {
    if (signed16 != -0x3456 or unsigned16 != 0xFEDC or signed32 != -0x1234_5678 or
        first_word != 0xBA98_7654_3210_FEDC or unsigned32 != 0x89AB_CDEF or
        signed64 != -0x1234_5678_9ABC_DEF0 or last_word != 0x1234_5678_90AB_CDEF or byte != 0xEB)
    {
        exit(25);
    }
    return 0x9876_5432_FECD_AB10;
}

// A fresh arena for the fixture's single execution. Roc still releases each allocation.
const Allocation = struct {
    size: usize,
    live: bool,
};

var heap: [4096]u8 align(16) = undefined;
var used: usize = 0;
var live: usize = 0;

export fn roc_alloc(size: usize, alignment: usize) callconv(.c) *anyopaque {
    if (alignment > 16) exit(10);
    const data_alignment = @max(alignment, @alignOf(Allocation));
    const start = std.mem.alignForward(usize, used + @sizeOf(Allocation), data_alignment);
    if (size > heap.len -| start) exit(11);
    const bytes = heap[start..].ptr;
    allocation(bytes).* = .{ .size = size, .live = true };
    used = start + size;
    live += 1;
    return bytes;
}

fn allocation(bytes: [*]u8) *Allocation {
    return @ptrCast(@alignCast(bytes - @sizeOf(Allocation)));
}

export fn roc_dealloc(pointer: ?*anyopaque, _: usize) callconv(.c) void {
    if (pointer) |bytes| {
        const header = allocation(@ptrCast(bytes));
        if (!header.live or live == 0) exit(12);
        header.live = false;
        live -= 1;
    }
}

export fn roc_realloc(
    pointer: ?*anyopaque,
    size: usize,
    alignment: usize,
) callconv(.c) *anyopaque {
    const next = roc_alloc(size, alignment);
    if (pointer) |old| {
        const source: [*]u8 = @ptrCast(old);
        const destination: [*]u8 = @ptrCast(next);
        const header = allocation(source);
        if (!header.live) exit(12);
        const count = @min(size, header.size);
        @memcpy(destination[0..count], source[0..count]);
        roc_dealloc(old, alignment);
    }
    return next;
}

export fn roc_dbg(_: [*]const u8, _: usize) callconv(.c) void {}

export fn roc_expect_failed(_: [*]const u8, _: usize) callconv(.c) void {}

export fn roc_crashed(_: [*]const u8, _: usize) callconv(.c) noreturn {
    exit(13);
}

fn checkAdd(left: u128, right: u128) void {
    const value, const overflow = @addWithOverflow(left, right);
    const expected = if (overflow == 0) value else 0;
    if (roc_mcu_add_u128(left, right) != expected) exit(2);
}

fn checkSub(left: i128, right: i128) void {
    const value, const overflow = @subWithOverflow(left, right);
    const expected = if (overflow == 0) value else 0;
    if (roc_mcu_sub_i128(left, right) != expected) exit(3);
}

fn checkAbi() void {
    if (roc_mcu_round_f32(f32_input) != f32_result) exit(26);
    if (roc_mcu_round_f64(f64_input) != f64_result) exit(27);
    if (roc_mcu_round_dec(.{ .num = dec_input }).num != dec_result) exit(28);

    const small = roc_mcu_round_small(.{ .code = 0xC0DE, .delta = -37, .flags = 0xA5 });
    if (small.code != 0xDCBA or small.delta != -23 or small.flags != 0x3E) exit(29);

    const packet = roc_mcu_round_packet(.{ .payload = 0, .tag = .empty });
    if (packet.tag != .payload or packet.payload != packet_payload) exit(30);
    if (roc_mcu_round_packet(packet).tag != .empty) exit(30);

    const mixed = roc_mcu_mixed(
        -0x3456,
        0xFEDC,
        -0x1234_5678,
        0xBA98_7654_3210_FEDC,
        0x89AB_CDEF,
        -0x1234_5678_9ABC_DEF0,
        0x1234_5678_90AB_CDEF,
        0xEB,
    );
    if (mixed != 0x9876_5432_FECD_AB10) exit(31);
}

fn checkBoxOwnership() void {
    const state = roc_mcu_make_box(list_seed);
    if (live != 2) exit(32);
    if (roc_mcu_check_data(list_seed) != 1 or live != 2) exit(33);
    if (!roc_mcu_take_box(state, list_seed) or live != 0) exit(34);

    const different_state = roc_mcu_make_box(0);
    if (roc_mcu_take_box(different_state, list_seed) or live != 0) exit(35);
}

// The chain's results, computed outside Roc.
const chain_result = 880690;
const long_chain_result = 653225;

fn checkTailCalls() void {
    if (roc_mcu_chain(300) != chain_result) exit(38);
    const short_chain = chain_stack;
    if (roc_mcu_chain(100_000) != long_chain_result) exit(39);
    // The nested call may first happen in the longer chain. A frame kept for
    // every hop would take hundreds of kilobytes.
    if (short_chain - chain_stack > 1024) exit(40);
}

fn checkDataExports() void {
    if (roc_mcu_answer != -0x0123_4567_89AB_CDEF or roc_mcu_zero != 0) exit(36);
    if (roc_mcu_words.length != 2) exit(37);
    const words = roc_mcu_words.bytes orelse exit(37);
    if (words[0] != list_seed or words[1] != 0xFEDC_BA98_7654_3210) exit(37);
}

/// The platform's linker script decides where everything goes in an Exe output.
fn checkPlacement() void {
    const script = struct {
        extern const roc_mcu_flash_start: u8;
        extern const roc_mcu_flash_end: u8;
        extern const roc_mcu_ram_start: u8;
        extern const roc_mcu_ram_end: u8;
    };
    if (@intFromPtr(&script.roc_mcu_flash_start) != 0x1000_0000) exit(41);
    if (@intFromPtr(&script.roc_mcu_ram_start) != 0x2000_0000) exit(41);
    for ([_]usize{ @intFromPtr(&_start), @intFromPtr(&roc_mcu_main) }) |code| {
        if (code < @intFromPtr(&script.roc_mcu_flash_start)) exit(42);
        if (code >= @intFromPtr(&script.roc_mcu_flash_end)) exit(42);
    }
    if (@intFromPtr(&heap) < @intFromPtr(&script.roc_mcu_ram_start)) exit(43);
    if (@intFromPtr(&heap) >= @intFromPtr(&script.roc_mcu_ram_end)) exit(43);
}

export fn _start() callconv(.c) noreturn {
    if (options.linked_by_roc) checkPlacement();
    checkDataExports();
    if (roc_mcu_main(0) != 1 or roc_mcu_main(1) != 0) exit(1);

    checkAdd(0x12345678_9ABCDEF0_FFFFFFFF_FFFFFFFF, 1);
    checkAdd(0x80000000_00000000_00000000_00000000, 1);
    checkAdd(std.math.maxInt(u128), 2);
    checkSub(0x12345678_9ABCDEF0_00000000_00000000, 1);
    checkSub(0, 0x12345678_9ABCDEF0_12345678_9ABCDEF0);
    checkSub(std.math.minInt(i128), 1);
    checkSub(std.math.maxInt(i128), -1);

    var prng = std.Random.DefaultPrng.init(0x2350_2040);
    const random = prng.random();
    const shifts = [_]u7{ 1, 2, 32, 63, 64, 95, 96, 120 };
    for (0..64) |i| {
        const shift = shifts[i % shifts.len];
        checkAdd(random.int(u128) >> shift, random.int(u128) >> shift);
        checkAdd(random.int(u128), random.int(u128));
        checkSub(random.int(i128) >> shift, random.int(i128) >> shift);
        checkSub(random.int(i128), random.int(i128));
    }

    if (roc_mcu_check_data(list_seed) != 1 or used == 0 or live != 0) exit(4);
    checkAbi();
    checkBoxOwnership();
    checkTailCalls();
    exit(0);
}

// Exit the QEMU user-mode runner. The archive and consumer remain freestanding.
fn exit(status: u8) noreturn {
    if (builtin.cpu.arch == .thumb) {
        asm volatile ("svc #0"
            :
            : [status] "{r0}" (@as(u32, status)),
              [syscall] "{r7}" (@as(u32, 1)),
            : .{ .memory = true });
    } else if (builtin.cpu.arch == .riscv32) {
        asm volatile ("ecall"
            :
            : [status] "{a0}" (@as(u32, status)),
              [syscall] "{a7}" (@as(u32, 93)),
            : .{ .memory = true });
    } else {
        @compileError("expected an MCU target");
    }
    @trap();
}

// Cortex-M0+ lowers atomic word operations to libcalls. This consumer runs
// in a single emulated thread and never installs a signal or interrupt handler.
comptime {
    if (builtin.cpu.model == &std.Target.arm.cpu.cortex_m0plus) {
        @export(&loadWord, .{ .name = "__atomic_load_4" });
        @export(&fetchAddWord, .{ .name = "__atomic_fetch_add_4" });
        @export(&fetchSubWord, .{ .name = "__atomic_fetch_sub_4" });
    }
}

fn loadWord(word: *volatile u32, _: c_int) callconv(.c) u32 {
    return word.*;
}

fn fetchAddWord(word: *volatile u32, operand: u32, _: c_int) callconv(.c) u32 {
    const old = word.*;
    word.* = old +% operand;
    return old;
}

fn fetchSubWord(word: *volatile u32, operand: u32, _: c_int) callconv(.c) u32 {
    const old = word.*;
    word.* = old -% operand;
    return old;
}
