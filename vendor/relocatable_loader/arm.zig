//! A32 (32-bit Arm) instruction fields that ELF relocations patch, and the
//! addends a REL relocation keeps in them, as AAELF32 (the ELF for the Arm
//! Architecture ABI document) defines them.

const std = @import("std");

/// The addend a `b` or `bl` holds: its signed 24-bit word displacement, in
/// bytes.
pub fn branchAddend(inst: u32) i64 {
    const imm24: i24 = @bitCast(@as(u24, @truncate(inst)));
    return @as(i64, imm24) * 4;
}

/// Write `disp`, a byte displacement that is a multiple of 4, into the
/// 24-bit word displacement of a `b` or `bl`.
pub fn writeBranchImm(code: *[4]u8, disp: i26) void {
    std.debug.assert(@rem(disp, 4) == 0);
    const inst = std.mem.readInt(u32, code, .little);
    const imm24: u24 = @bitCast(@as(i24, @intCast(@divExact(disp, 4))));
    std.mem.writeInt(u32, code, (inst & 0xFF00_0000) | imm24, .little);
}

/// The addend a `movw` or `movt` holds: its 16-bit immediate (imm4:imm12),
/// read as a signed value.
pub fn movAddend(inst: u32) i64 {
    const imm16: u16 = @intCast(((inst >> 4) & 0xF000) | (inst & 0xFFF));
    return @as(i16, @bitCast(imm16));
}

/// Write `imm16` into the imm4:imm12 field of a `movw` or `movt`.
pub fn writeMovImm(code: *[4]u8, imm16: u16) void {
    const inst = std.mem.readInt(u32, code, .little);
    const imm4: u32 = imm16 >> 12;
    const imm12: u32 = imm16 & 0xFFF;
    std.mem.writeInt(u32, code, (inst & 0xFFF0_F000) | (imm4 << 16) | imm12, .little);
}

test "a branch's displacement and addend round-trip" {
    var code: [4]u8 = undefined;
    std.mem.writeInt(u32, &code, 0xEBFF_FFFE, .little); // bl . (addend -8)
    try std.testing.expectEqual(@as(i64, -8), branchAddend(std.mem.readInt(u32, &code, .little)));
    writeBranchImm(&code, 0x100);
    try std.testing.expectEqual(@as(u32, 0xEB00_0040), std.mem.readInt(u32, &code, .little));
    writeBranchImm(&code, -(1 << 25));
    try std.testing.expectEqual(@as(i64, -(1 << 25)), branchAddend(std.mem.readInt(u32, &code, .little)));
}

test "a mov immediate and its addend round-trip" {
    var code: [4]u8 = undefined;
    std.mem.writeInt(u32, &code, 0xE30F_0FF0, .little); // movw r0, #0xFFF0
    try std.testing.expectEqual(@as(i64, -16), movAddend(std.mem.readInt(u32, &code, .little)));
    writeMovImm(&code, 0x1234);
    try std.testing.expectEqual(@as(u32, 0xE301_0234), std.mem.readInt(u32, &code, .little));
}
