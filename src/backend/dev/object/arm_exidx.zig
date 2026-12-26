//! The exception index and handling tables (`.ARM.exidx` and `.ARM.extab`)
//! of the dev backend's arm32 objects (design.md "arm32 Unwind Tables").
//!
//! 32-bit ARM Linux unwinds C++ exceptions, Rust panics and backtraces with
//! these tables, which the Exception Handling ABI for the Arm Architecture
//! (EHABI32) defines, and does not read `.eh_frame`. An index entry covers the
//! code from its function's start up to the next entry's, and names the steps
//! that turn the registers at a call inside that code into the caller's.
//!
//! Every function the backend emits has the same frame but for the registers
//! it saves, so functions that save the same ones share one handling table
//! entry.
//!
//! This file depends on `std` alone.

const std = @import("std");

const Allocator = std.mem.Allocator;

/// One function's code and the registers it saves.
pub const Function = struct {
    /// Bytes from the start of `.text` to its first instruction.
    start: u32,
    /// Bytes from the start of `.text` to the end of its last instruction.
    end: u32,
    /// Bit N is rN: the callee-saved registers the prologue stores, of r4 to
    /// r10. The prologue always saves fp and lr besides.
    callee_saved_mask: u32,
};

/// The routine that interprets the entries `build` writes, number 1 of those
/// EHABI32 defines: steps of any length, no cleanups and no handlers.
pub const personality_routine = "__aeabi_unwind_cpp_pr1";

/// The bytes of one index entry: the function's address, then its handling
/// table entry's address or `cant_unwind`.
pub const index_entry_size = 8;

/// An index entry's second word for code no exception can cross.
pub const cant_unwind: u32 = 1;

/// The section an address in the index is relative to.
pub const Target = enum { text, extab };

/// A word of the index holding its target's offset in `target`, which the
/// linker turns into the target's distance from the word (`R_ARM_PREL31`).
pub const IndexReloc = struct {
    offset: u32,
    target: Target,
};

/// Both tables. `exidx` is the index, in ascending address order.
pub const Tables = struct {
    exidx: []const u8 = &.{},
    extab: []const u8 = &.{},
    relocs: []const IndexReloc = &.{},

    pub fn deinit(self: *Tables, allocator: Allocator) void {
        allocator.free(self.exidx);
        allocator.free(self.extab);
        allocator.free(self.relocs);
        self.* = undefined;
    }
};

const first_saved_register = 4;
const last_saved_register = 10;
const saved_register_count = last_saved_register - first_saved_register + 1;

/// The bits of `Function.callee_saved_mask` a function may set.
pub const saved_register_mask: u32 = ((1 << saved_register_count) - 1) << first_saved_register;

/// How many bytes below fp the prologue stores `reg`, one of r4 to r10.
pub fn savedSlotBelowFp(reg: u5) u32 {
    return 4 * (@as(u32, reg) - first_saved_register + 1);
}

/// The unwind instructions EHABI32 encodes that this backend's frames need.
const Step = struct {
    /// vsp += 4 * (words), for 1 to 64 words.
    fn raise(words: u32) u8 {
        return @intCast(words - 1);
    }
    /// vsp -= 4 * (words), for 1 to 64 words.
    fn lower(words: u32) u8 {
        return 0x40 | @as(u8, @intCast(words - 1));
    }
    /// vsp = r11, the frame pointer.
    const vsp_from_fp: u8 = 0x90 | 11;
    /// Pop the registers in `mask`, of r4 to r15, the lowest from the lowest
    /// address.
    fn pop(mask: u16) [2]u8 {
        return std.mem.toBytes(std.mem.nativeToBig(u16, 0x8000 | (mask >> 4)));
    }
    const finish: u8 = 0xb0;
};

/// The most bytes `steps` writes: vsp from fp and down to the lowest slot, a
/// pop for each saved register, fp and lr, sp.
const max_step_bytes = 2 + 2 * saved_register_count + 2 + 2;

/// The instructions that unwind a frame whose prologue stored the registers
/// in `callee_saved_mask`, up to the implied finish.
///
/// `FrameBuilder.emitPrologueArm32` stores, upwards from its lowest slot,
/// r10 to r4, the caller's fp, lr and the caller's sp, and leaves fp pointing
/// at the caller's. A pop takes the lowest register from the lowest address,
/// so each of r10 to r4 needs one of its own. A slot whose register the
/// function left alone holds nothing and is stepped over.
fn steps(callee_saved_mask: u32, out: *[max_step_bytes]u8) []const u8 {
    std.debug.assert(callee_saved_mask & ~saved_register_mask == 0);
    var len: usize = 0;
    out[len] = Step.vsp_from_fp;
    len += 1;
    if (callee_saved_mask != 0) {
        var reg: u5 = @intCast(31 - @clz(callee_saved_mask));
        out[len] = Step.lower(savedSlotBelowFp(reg) / 4);
        len += 1;
        var skipped: u32 = 0;
        while (reg >= first_saved_register) : (reg -= 1) {
            const bit = @as(u32, 1) << reg;
            if (callee_saved_mask & bit == 0) {
                skipped += 1;
                continue;
            }
            if (skipped != 0) {
                out[len] = Step.raise(skipped);
                len += 1;
                skipped = 0;
            }
            out[len..][0..2].* = Step.pop(@intCast(bit));
            len += 2;
        }
        if (skipped != 0) {
            out[len] = Step.raise(skipped);
            len += 1;
        }
    }
    out[len..][0..2].* = Step.pop((1 << 11) | (1 << 14));
    len += 2;
    out[len..][0..2].* = Step.pop(1 << 13);
    len += 2;
    return out[0..len];
}

/// Append the handling table entry for `callee_saved_mask`: a word naming
/// the personality routine, the number of words that follow and the first two
/// instructions, the other instructions, four to a word, and an empty
/// descriptor list. Instructions fill each word from its most significant
/// byte down.
fn appendHandlingEntry(allocator: Allocator, extab: *std.ArrayList(u8), callee_saved_mask: u32) Allocator.Error!void {
    var buffer: [max_step_bytes]u8 = undefined;
    const bytes = steps(callee_saved_mask, &buffer);
    const rest = bytes[2..];
    const more_words = (rest.len + 3) / 4;
    try appendWord(allocator, extab, .{ 0x81, @intCast(more_words), bytes[0], bytes[1] });
    for (0..more_words) |word| {
        var group: [4]u8 = @splat(Step.finish);
        const part = rest[4 * word .. @min(rest.len, 4 * word + 4)];
        @memcpy(group[0..part.len], part);
        try appendWord(allocator, extab, group);
    }
    try appendWord(allocator, extab, .{ 0, 0, 0, 0 });
}

/// Append a word whose most significant byte is `bytes[0]`.
fn appendWord(allocator: Allocator, out: *std.ArrayList(u8), bytes: [4]u8) Allocator.Error!void {
    try out.appendSlice(allocator, &.{ bytes[3], bytes[2], bytes[1], bytes[0] });
}

/// The tables for `functions`, ascending and apart, in a `.text` of `text_len`
/// bytes. Bytes of `.text` outside every function, such as a pool of
/// messages, get an entry that stops an unwinder, since the entry before would
/// otherwise cover them too.
pub fn build(allocator: Allocator, functions: []const Function, text_len: u32) Allocator.Error!Tables {
    var exidx: std.ArrayList(u8) = .empty;
    errdefer exidx.deinit(allocator);
    var extab: std.ArrayList(u8) = .empty;
    errdefer extab.deinit(allocator);
    var relocs: std.ArrayList(IndexReloc) = .empty;
    errdefer relocs.deinit(allocator);

    // Each saved-register set's entry in `extab`, once it has one.
    var entry_of_set: [1 << saved_register_count]?u32 = @splat(null);
    var covered: u32 = 0;
    for (functions) |function| {
        std.debug.assert(function.start >= covered and function.end > function.start and function.end <= text_len);
        if (function.start != covered) try appendCantUnwind(allocator, &exidx, &relocs, covered);
        const entry = &entry_of_set[function.callee_saved_mask >> first_saved_register];
        const extab_offset = entry.* orelse offset: {
            const offset: u32 = @intCast(extab.items.len);
            try appendHandlingEntry(allocator, &extab, function.callee_saved_mask);
            entry.* = offset;
            break :offset offset;
        };
        try appendIndexWord(allocator, &exidx, &relocs, .text, function.start);
        try appendIndexWord(allocator, &exidx, &relocs, .extab, extab_offset);
        covered = function.end;
    }
    if (covered != text_len) try appendCantUnwind(allocator, &exidx, &relocs, covered);

    const exidx_bytes = try exidx.toOwnedSlice(allocator);
    errdefer allocator.free(exidx_bytes);
    const extab_bytes = try extab.toOwnedSlice(allocator);
    errdefer allocator.free(extab_bytes);
    return .{ .exidx = exidx_bytes, .extab = extab_bytes, .relocs = try relocs.toOwnedSlice(allocator) };
}

fn appendCantUnwind(allocator: Allocator, exidx: *std.ArrayList(u8), relocs: *std.ArrayList(IndexReloc), start: u32) Allocator.Error!void {
    try appendIndexWord(allocator, exidx, relocs, .text, start);
    try exidx.appendSlice(allocator, &std.mem.toBytes(std.mem.nativeToLittle(u32, cant_unwind)));
}

fn appendIndexWord(allocator: Allocator, exidx: *std.ArrayList(u8), relocs: *std.ArrayList(IndexReloc), target: Target, target_offset: u32) Allocator.Error!void {
    // R_ARM_PREL31 reads a signed 31-bit addend from the word.
    std.debug.assert(target_offset < 1 << 30);
    try relocs.append(allocator, .{ .offset = @intCast(exidx.items.len), .target = target });
    try exidx.appendSlice(allocator, &std.mem.toBytes(std.mem.nativeToLittle(u32, target_offset)));
}

fn expectHandlingEntry(callee_saved_mask: u32, expected: []const u32) (Allocator.Error || error{TestExpectedEqual})!void {
    const allocator = std.testing.allocator;
    var extab: std.ArrayList(u8) = .empty;
    defer extab.deinit(allocator);
    try appendHandlingEntry(allocator, &extab, callee_saved_mask);
    try std.testing.expectEqual(expected.len * 4, extab.items.len);
    for (expected, 0..) |word, index| try std.testing.expectEqual(word, std.mem.readInt(u32, extab.items[4 * index ..][0..4], .little));
}

test "a handling entry pops exactly the registers the prologue stored" {
    // vsp = fp; pop {fp, lr}; pop {sp}.
    try expectHandlingEntry(0, &.{ 0x81019b84, 0x808200b0, 0 });
    // r4 alone, in the slot next to fp.
    try expectHandlingEntry(1 << 4, &.{ 0x81029b40, 0x80018480, 0x8200b0b0, 0 });
    // r10 alone, in the lowest slot: the six above it are stepped over.
    try expectHandlingEntry(1 << 10, &.{ 0x81029b46, 0x80400584, 0x808200b0, 0 });
    // r4, r7 and r8: two slots are stepped over between r7 and r4.
    try expectHandlingEntry(1 << 4 | 1 << 7 | 1 << 8, &.{ 0x81039b44, 0x80108008, 0x01800184, 0x808200b0, 0 });
    // Every register. GNU as and LLVM encode `.save` directives for this frame
    // the same way, but pop r4 with the one-byte 0xa0.
    try expectHandlingEntry(saved_register_mask, &.{ 0x81059b46, 0x80408020, 0x80108008, 0x80048002, 0x80018480, 0x8200b0b0, 0 });
}

test "the index covers every byte of the text, and equal frames share an entry" {
    const allocator = std.testing.allocator;
    const functions = [_]Function{
        .{ .start = 0, .end = 16, .callee_saved_mask = 0 },
        .{ .start = 16, .end = 40, .callee_saved_mask = 1 << 4 },
        // 8 bytes of data before this one, and 12 after it.
        .{ .start = 48, .end = 64, .callee_saved_mask = 0 },
    };
    var tables = try build(allocator, &functions, 76);
    defer tables.deinit(allocator);

    const expected = [_][2]u32{ .{ 0, 0 }, .{ 16, 12 }, .{ 40, cant_unwind }, .{ 48, 0 }, .{ 64, cant_unwind } };
    try std.testing.expectEqual(expected.len * index_entry_size, tables.exidx.len);
    var next_reloc: usize = 0;
    for (expected, 0..) |entry, index| {
        const at = index * index_entry_size;
        try std.testing.expectEqual(entry[0], std.mem.readInt(u32, tables.exidx[at..][0..4], .little));
        try std.testing.expectEqual(entry[1], std.mem.readInt(u32, tables.exidx[at + 4 ..][0..4], .little));
        try std.testing.expectEqual(IndexReloc{ .offset = @intCast(at), .target = .text }, tables.relocs[next_reloc]);
        next_reloc += 1;
        if (entry[1] == cant_unwind) continue;
        try std.testing.expectEqual(IndexReloc{ .offset = @intCast(at + 4), .target = .extab }, tables.relocs[next_reloc]);
        next_reloc += 1;
    }
    try std.testing.expectEqual(next_reloc, tables.relocs.len);
    // One entry of three words, one of four.
    try std.testing.expectEqual(@as(usize, 12 + 16), tables.extab.len);
}
