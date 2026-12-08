//! Target-specific 128-bit integer SIMD machine-code emitters for `MachIR`
//! on AArch64 (NEON / Armv8) and System V x86-64 (SSE2 v1 baseline and AVX2/SSSE3/SSE4).
//!
//! Every emitter operates over already-allocated physical registers (`RegAlloc.Plan`)
//! and uses a tiny spill-free temporary pool backed by the ISA's reserved scratch
//! registers first, overflowing to a fixed 64-byte scratch slot in the procedure
//! frame only when an instruction requires more temporaries than scratch regs.

const std = @import("std");
const builtins = @import("builtins");
const MachIR = @import("MachIR.zig");
const a64_enc = @import("isa/aarch64/generated/encode.zig");
const x64_enc = @import("isa/x86_64/generated/encode.zig");

const Allocator = std.mem.Allocator;
const SimdKind = builtins.simd.Kind;

/// 96-byte aligned scratch region size reserved in frames of SIMD procedures
/// (up to 5 temporary 128-bit vector saves + 2 temporary 64-bit GPR saves at offsets 80 and 88).
pub const simd_frame_scratch_bytes: u32 = 96;

fn emit32(buf: *std.ArrayList(u8), allocator: Allocator, inst: u32) Allocator.Error!void {
    const bytes: [4]u8 = @bitCast(inst);
    try buf.appendSlice(allocator, &bytes);
}

fn pushX64(buf: *std.ArrayList(u8), allocator: Allocator, enc: x64_enc.EncodedBytes) Allocator.Error!void {
    try buf.appendSlice(allocator, enc.slice());
}

fn a64Const64(buf: *std.ArrayList(u8), allocator: Allocator, rd: u5, value: i64) Allocator.Error!void {
    const u: u64 = @bitCast(value);
    const h0: u16 = @truncate(u);
    const h1: u16 = @truncate(u >> 16);
    const h2: u16 = @truncate(u >> 32);
    const h3: u16 = @truncate(u >> 48);
    try emit32(buf, allocator, a64_enc.movz(1, 0, h0, rd));
    if (h1 != 0) try emit32(buf, allocator, a64_enc.movk(1, 1, h1, rd));
    if (h2 != 0) try emit32(buf, allocator, a64_enc.movk(1, 2, h2, rd));
    if (h3 != 0) try emit32(buf, allocator, a64_enc.movk(1, 3, h3, rd));
}

fn neonSizeBits(kind: SimdKind) u32 {
    return switch (kind) {
        .u8x16, .i8x16 => 0,
        .u16x8, .i16x8 => 1 << 22,
        .u32x4, .i32x4, .f32x4 => 2 << 22,
        .u64x2, .i64x2, .f64x2 => 3 << 22,
    };
}

fn neonFloatSizeBit(kind: SimdKind) u32 {
    return switch (kind) {
        .f32x4 => 0,
        .f64x2 => 1 << 22,
        .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => unreachable, // NEON float ops require f32x4 or f64x2
    };
}

/// Emit `DUP Vd.<4S|2D>, Vn.<S|D>[0]` on AArch64 (splatting an FPR scalar into all vector lanes).
pub fn a64VSplatFloat(buf: *std.ArrayList(u8), allocator: Allocator, dst: u5, fpr_src: u5, kind: SimdKind) Allocator.Error!void {
    const opcode: u32 = switch (kind) {
        .f32x4 => 0x4E040400,
        .f64x2 => 0x4E080400,
        .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => unreachable, // float splat requires f32x4 or f64x2
    };
    try a64Simd2(buf, allocator, opcode, dst, fpr_src);
}

/// Emit `ZIP1 Vd.2D, Vlo.2D, Vhi.2D` on AArch64 (packing two `f64` scalars `(lo, hi)` into `f64x2`).
pub fn a64VPackF64x2(buf: *std.ArrayList(u8), allocator: Allocator, dst: u5, lo: u5, hi: u5) Allocator.Error!void {
    try a64Simd3(buf, allocator, 0x4EC03800, dst, lo, hi);
}

/// Emit scalar float lane extraction `FMOV`/`DUP` from `.vec128` `src` into `.fpr` `dst` on AArch64.
pub fn a64VExtractLaneFloat(buf: *std.ArrayList(u8), allocator: Allocator, dst: u5, src: u5, kind: SimdKind, lane: u4) Allocator.Error!void {
    if (lane == 0) {
        if (dst == src) return;
        const fmov_op: u32 = switch (kind) {
            .f32x4 => 0x1E204000, // FMOV Sd, Sn
            .f64x2 => 0x1E604000, // FMOV Dd, Dn
            .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => unreachable, // float extract requires f32x4 or f64x2
        };
        try a64Simd2(buf, allocator, fmov_op, dst, src);
        return;
    }
    const imm5: u5 = switch (kind) {
        .f32x4 => (@as(u5, lane) << 3) | 4,
        .f64x2 => (@as(u5, lane) << 4) | 8,
        .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => unreachable, // float extract requires f32x4 or f64x2
    };
    try emit32(buf, allocator, 0x5E000400 | (@as(u32, imm5) << 16) | (@as(u32, src) << 5) | dst); // DUP Sd/Dd, Vn.S/D[lane]
}

fn a64Simd3(buf: *std.ArrayList(u8), allocator: Allocator, opcode: u32, dst: u5, lhs: u5, rhs: u5) Allocator.Error!void {
    std.debug.assert((opcode & 0x001F03FF) == 0);
    try emit32(buf, allocator, opcode | (@as(u32, rhs) << 16) | (@as(u32, lhs) << 5) | dst);
}

fn a64Simd2(buf: *std.ArrayList(u8), allocator: Allocator, opcode: u32, dst: u5, src: u5) Allocator.Error!void {
    std.debug.assert((opcode & 0x000003FF) == 0);
    try emit32(buf, allocator, opcode | (@as(u32, src) << 5) | dst);
}

fn a64ElementImm5(lane_bits: u7, index: u4) u5 {
    return switch (lane_bits) {
        8 => (@as(u5, index) << 1) | 1,
        16 => (@as(u5, index) << 2) | 2,
        32 => (@as(u5, index) << 3) | 4,
        64 => (@as(u5, index) << 4) | 8,
        else => unreachable, // SIMD lane width is always 8, 16, 32, or 64
    };
}

/// Emit `ORR Vd.16B, Vn.16B, Vn.16B` (`dst = src`) on AArch64.
pub fn a64VMov(buf: *std.ArrayList(u8), allocator: Allocator, dst: u5, src: u5) Allocator.Error!void {
    if (dst == src) return;
    try a64Simd3(buf, allocator, 0x4EA01C00, dst, src, src);
}

/// Emit an unaligned 128-bit load `LDR Qt, [base + offset_bytes]` on AArch64.
pub fn a64VLoad(buf: *std.ArrayList(u8), allocator: Allocator, dst: u5, base: u5, offset_bytes: i32, addr_scratch: u5) Allocator.Error!void {
    if (offset_bytes >= 0) {
        const uoff: u32 = @intCast(offset_bytes);
        if ((uoff & 15) == 0 and uoff / 16 <= 4095) {
            const imm12: u12 = @intCast(uoff / 16);
            try emit32(buf, allocator, 0x3DC00000 | (@as(u32, imm12) << 10) | (@as(u32, base) << 5) | dst);
            return;
        }
    }
    if (offset_bytes >= -256 and offset_bytes <= 255) {
        const imm9: u9 = @bitCast(@as(i9, @intCast(offset_bytes)));
        try emit32(buf, allocator, 0x3CC00000 | (@as(u32, imm9) << 12) | (@as(u32, base) << 5) | dst);
        return;
    }
    try a64Const64(buf, allocator, addr_scratch, offset_bytes);
    try emit32(buf, allocator, a64_enc.addExtReg(1, addr_scratch, base, addr_scratch));
    try emit32(buf, allocator, 0x3DC00000 | (@as(u32, addr_scratch) << 5) | dst);
}

/// Emit an unaligned 128-bit store `STR Qt, [base + offset_bytes]` on AArch64.
pub fn a64VStore(buf: *std.ArrayList(u8), allocator: Allocator, base: u5, offset_bytes: i32, src: u5, addr_scratch: u5) Allocator.Error!void {
    if (offset_bytes >= 0) {
        const uoff: u32 = @intCast(offset_bytes);
        if ((uoff & 15) == 0 and uoff / 16 <= 4095) {
            const imm12: u12 = @intCast(uoff / 16);
            try emit32(buf, allocator, 0x3D800000 | (@as(u32, imm12) << 10) | (@as(u32, base) << 5) | src);
            return;
        }
    }
    if (offset_bytes >= -256 and offset_bytes <= 255) {
        const imm9: u9 = @bitCast(@as(i9, @intCast(offset_bytes)));
        try emit32(buf, allocator, 0x3C800000 | (@as(u32, imm9) << 12) | (@as(u32, base) << 5) | src);
        return;
    }
    try a64Const64(buf, allocator, addr_scratch, offset_bytes);
    try emit32(buf, allocator, a64_enc.addExtReg(1, addr_scratch, base, addr_scratch));
    try emit32(buf, allocator, 0x3D800000 | (@as(u32, addr_scratch) << 5) | src);
}

/// Emit `DUP Vd.<T>, Xn` on AArch64.
pub fn a64VSplat(buf: *std.ArrayList(u8), allocator: Allocator, dst: u5, gpr_src: u5, kind: SimdKind) Allocator.Error!void {
    const opcode: u32 = switch (kind.laneBits()) {
        8 => 0x4E010C00,
        16 => 0x4E020C00,
        32 => 0x4E040C00,
        64 => 0x4E080C00,
        else => unreachable, // SIMD lane width is always 8, 16, 32, or 64
    };
    try emit32(buf, allocator, opcode | (@as(u32, gpr_src) << 5) | dst);
}

fn a64InsertLane(buf: *std.ArrayList(u8), allocator: Allocator, dst: u5, gpr_src: u5, lane_bits: u7, index: u4) Allocator.Error!void {
    const imm5 = a64ElementImm5(lane_bits, index);
    try emit32(buf, allocator, 0x4E001C00 | (@as(u32, imm5) << 16) | (@as(u32, gpr_src) << 5) | dst);
}

/// Emit `UMOV dst, Vn.<T>[lane]` on AArch64.
pub fn a64VExtractLane(buf: *std.ArrayList(u8), allocator: Allocator, dst: u5, src: u5, kind: SimdKind, lane: u4) Allocator.Error!void {
    const lane_bits = kind.laneBits();
    const imm5 = a64ElementImm5(lane_bits, lane);
    const opcode: u32 = if (lane_bits == 64) 0x4E003C00 else 0x0E003C00;
    try emit32(buf, allocator, opcode | (@as(u32, imm5) << 16) | (@as(u32, src) << 5) | dst);
}

/// Emit `vconst(dst, lo, hi)` on AArch64 using `gpr_scratch`.
pub fn a64VConst(buf: *std.ArrayList(u8), allocator: Allocator, dst: u5, lo: u64, hi: u64, gpr_scratch: u5) Allocator.Error!void {
    if (lo == 0 and hi == 0) {
        try a64Simd3(buf, allocator, 0x6E201C00, dst, dst, dst);
        return;
    }
    try a64Const64(buf, allocator, gpr_scratch, @bitCast(lo));
    try a64VSplat(buf, allocator, dst, gpr_scratch, .u64x2);
    if (hi != lo) {
        try a64Const64(buf, allocator, gpr_scratch, @bitCast(hi));
        try a64InsertLane(buf, allocator, dst, gpr_scratch, 64, 1);
    }
}

/// Emit `vfrom_u128(dst, lo, hi)` on AArch64.
pub fn a64VFromU128(buf: *std.ArrayList(u8), allocator: Allocator, dst: u5, lo: u5, hi: u5) Allocator.Error!void {
    try a64VSplat(buf, allocator, dst, lo, .u64x2);
    try a64InsertLane(buf, allocator, dst, hi, 64, 1);
}

/// Emit `vto_u128(dst_lo, dst_hi, src)` on AArch64.
pub fn a64VToU128(buf: *std.ArrayList(u8), allocator: Allocator, dst_lo: u5, dst_hi: u5, src: u5) Allocator.Error!void {
    try a64VExtractLane(buf, allocator, dst_lo, src, .u64x2, 0);
    try a64VExtractLane(buf, allocator, dst_hi, src, .u64x2, 1);
}

/// Helper managing up to 3 temporary 128-bit vector registers on AArch64 without
/// clobbering any live register (uses unused scratch `V16`/`V17` first, then
/// saves/restores non-conflicting low vector regs to `[SP + scratch_base]`).
pub const A64TempVecs = struct {
    buf: *std.ArrayList(u8),
    allocator: Allocator,
    scratch_base: u32,
    addr_scratch: u5,
    protected_mask: u32,
    saved_regs: [5]u5 = @splat(0),
    saved_count: u8 = 0,

    /// Acquire a temporary vector register disjoint from `protected_mask`.
    pub fn alloc(self: *A64TempVecs) Allocator.Error!u5 {
        for ([_]u5{ 16, 17 }) |sr| {
            const bit = @as(u32, 1) << sr;
            if ((self.protected_mask & bit) == 0) {
                self.protected_mask |= bit;
                return sr;
            }
        }
        var cand: u5 = 0;
        while (cand < 16) : (cand += 1) {
            const bit = @as(u32, 1) << cand;
            if ((self.protected_mask & bit) == 0) {
                const slot_off: i32 = @intCast(self.scratch_base + @as(u32, self.saved_count) * 16);
                try a64VStore(self.buf, self.allocator, 31, slot_off, cand, self.addr_scratch);
                self.saved_regs[self.saved_count] = cand;
                self.saved_count += 1;
                self.protected_mask |= bit;
                return cand;
            }
        }
        unreachable; // at most 6 registers are simultaneously protected out of 18 candidates
    }

    /// Restore any saved non-scratch registers in reverse order.
    pub fn releaseAll(self: *A64TempVecs) Allocator.Error!void {
        var i: u8 = self.saved_count;
        while (i > 0) {
            i -= 1;
            const slot_off: i32 = @intCast(self.scratch_base + @as(u32, i) * 16);
            try a64VLoad(self.buf, self.allocator, self.saved_regs[i], 31, slot_off, self.addr_scratch);
        }
        self.saved_count = 0;
    }
};

fn a64Widen(buf: *std.ArrayList(u8), allocator: Allocator, dst: u5, src: u5, kind: SimdKind, high: bool) Allocator.Error!void {
    const size_op: u32 = switch (kind.laneBits()) {
        8 => 0x00080000,
        16 => 0x00100000,
        32 => 0x00200000,
        else => unreachable, // widen sources have at most 32-bit lanes
    };
    const base: u32 = if (kind.isSigned()) 0x0F00A400 else 0x2F00A400;
    try a64Simd2(buf, allocator, base | size_op | (if (high) @as(u32, 0x40000000) else 0), dst, src);
}

/// Emit `vunop` on AArch64 (`dst` is early-clobber, disjoint from `src`).
pub fn a64VUnop(buf: *std.ArrayList(u8), allocator: Allocator, op: MachIR.SimdUnaryOp, dst: u5, src: u5, kind: SimdKind) Allocator.Error!void {
    const size = neonSizeBits(kind);
    switch (op) {
        .neg_wrap => try a64Simd2(buf, allocator, 0x6E20B800 | size, dst, src),
        .abs_wrap => try a64Simd2(buf, allocator, 0x4E20B800 | size, dst, src),
        .not => try a64Simd2(buf, allocator, 0x6E205800, dst, src),
        .reverse_lanes => {
            if (kind.laneBits() == 64) {
                try a64Simd3(buf, allocator, 0x6E004000, dst, src, src);
            } else {
                try a64Simd2(buf, allocator, 0x4E200800 | size, dst, src);
                try a64Simd3(buf, allocator, 0x6E004000, dst, dst, dst);
            }
        },
        .widen_lo => try a64Widen(buf, allocator, dst, src, kind, false),
        .widen_hi => try a64Widen(buf, allocator, dst, src, kind, true),
        .pairwise_add_widen => {
            const base: u32 = if (kind.isSigned()) 0x4E202800 else 0x6E202800;
            try a64Simd2(buf, allocator, base | size, dst, src);
        },
        .fneg => try a64Simd2(buf, allocator, 0x6EA0F800 | neonFloatSizeBit(kind), dst, src),
        .fabs => try a64Simd2(buf, allocator, 0x4EA0F800 | neonFloatSizeBit(kind), dst, src),
        .fsqrt => try a64Simd2(buf, allocator, 0x6EA1F800 | neonFloatSizeBit(kind), dst, src),
    }
}

/// Software 64x64->128 carryless multiply for Armv8.0-A baseline (`arm64v1`, no `PMULL`).
/// Computes `dst = clmul(lhs.2d[lane], rhs.2d[lane])` using only baseline NEON + `ip0`/`ip1`.
fn a64ClmulSoft(
    buf: *std.ArrayList(u8),
    allocator: Allocator,
    dst: u5,
    lhs: u5,
    rhs: u5,
    lane: u4,
    temps: *A64TempVecs,
    ip0: u5,
    ip1: u5,
) Allocator.Error!void {
    const shift_a = try temps.alloc();
    const tmp = try temps.alloc();
    const zero = try temps.alloc();
    try a64VExtractLane(buf, allocator, ip1, lhs, .u64x2, lane); // ip1 = a
    try a64VExtractLane(buf, allocator, ip0, rhs, .u64x2, lane); // ip0 = b
    try a64Simd3(buf, allocator, 0x6E201C00, dst, dst, dst); // dst = 0
    try a64Simd3(buf, allocator, 0x6E201C00, zero, zero, zero); // zero = 0
    try a64Simd3(buf, allocator, 0x6E201C00, shift_a, shift_a, shift_a);
    try a64InsertLane(buf, allocator, shift_a, ip1, 64, 0); // shift_a = { a, 0 }
    // If b == 0, skip the 8-instruction loop body (+9 instructions ahead).
    try emit32(buf, allocator, a64_enc.cbz(1, @bitCast(@as(i19, 9)), ip0));
    // 0: tbz ip0, #0, +2 (skip EOR when lowest bit of b is 0)
    try emit32(buf, allocator, 0x36000000 | (@as(u32, 2) << 5) | ip0);
    // 1: dst ^= shift_a
    try a64Simd3(buf, allocator, 0x6E201C00, dst, dst, shift_a);
    // 2..5: shift_a <<= 1 (128-bit)
    try a64Simd2(buf, allocator, 0x6F000400 | (@as(u32, 65) << 16), tmp, shift_a); // ushr tmp.2d, shift_a.2d, #63
    try a64VExtImm(buf, allocator, tmp, zero, tmp, 8); // tmp = { 0, shift_a.lo >> 63 }
    try a64Simd2(buf, allocator, 0x4F005400 | (@as(u32, 65) << 16), shift_a, shift_a); // shl shift_a.2d, shift_a.2d, #1
    try a64Simd3(buf, allocator, 0x4EA01C00, shift_a, shift_a, tmp); // orr shift_a, shift_a, tmp
    // 6: ip0 >>= 1
    try emit32(buf, allocator, a64_enc.ubfm(1, 1, 1, 63, ip0, ip0));
    // 7: cbnz ip0, -7 (loop back to tbz)
    try emit32(buf, allocator, a64_enc.cbnz(1, @bitCast(@as(i19, -7)), ip0));
}

/// Emit `vbinop` on AArch64 (multi-instruction ops have early-clobber `dst`; single-op variants allow `dst` to alias `lhs`/`rhs`).
pub fn a64VBinop(
    buf: *std.ArrayList(u8),
    allocator: Allocator,
    is_v1: bool,
    op: MachIR.SimdBinaryOp,
    dst: u5,
    lhs: u5,
    rhs: u5,
    kind: SimdKind,
    dst_kind: SimdKind,
    temps: *A64TempVecs,
    ip0: u5,
    ip1: u5,
) Allocator.Error!void {
    const size = neonSizeBits(kind);
    switch (op) {
        .add_wrap => try a64Simd3(buf, allocator, 0x4E208400 | size, dst, lhs, rhs),
        .sub_wrap => try a64Simd3(buf, allocator, 0x6E208400 | size, dst, lhs, rhs),
        .add_sat => try a64Simd3(buf, allocator, (if (kind.isSigned()) @as(u32, 0x4E200C00) else 0x6E200C00) | size, dst, lhs, rhs),
        .sub_sat => try a64Simd3(buf, allocator, (if (kind.isSigned()) @as(u32, 0x4E202C00) else 0x6E202C00) | size, dst, lhs, rhs),
        .min => try a64Simd3(buf, allocator, (if (kind.isSigned()) @as(u32, 0x4E206C00) else 0x6E206C00) | size, dst, lhs, rhs),
        .max => try a64Simd3(buf, allocator, (if (kind.isSigned()) @as(u32, 0x4E206400) else 0x6E206400) | size, dst, lhs, rhs),
        .abs_diff => try a64Simd3(buf, allocator, 0x6E207400 | size, dst, lhs, rhs),
        .avg_rounded => try a64Simd3(buf, allocator, 0x6E201400 | size, dst, lhs, rhs),
        .and_ => try a64Simd3(buf, allocator, 0x4E201C00, dst, lhs, rhs),
        .or_ => try a64Simd3(buf, allocator, 0x4EA01C00, dst, lhs, rhs),
        .xor_ => try a64Simd3(buf, allocator, 0x6E201C00, dst, lhs, rhs),
        .eq_lanes => try a64Simd3(buf, allocator, 0x6E208C00 | size, dst, lhs, rhs),
        .gt_lanes => try a64Simd3(buf, allocator, (if (kind.isSigned()) @as(u32, 0x4E203400) else 0x6E203400) | size, dst, lhs, rhs),
        .gte_lanes => try a64Simd3(buf, allocator, (if (kind.isSigned()) @as(u32, 0x4E203C00) else 0x6E203C00) | size, dst, lhs, rhs),
        .interleave_lo => try a64Simd3(buf, allocator, 0x4E003800 | size, dst, lhs, rhs),
        .interleave_hi => try a64Simd3(buf, allocator, 0x4E007800 | size, dst, lhs, rhs),
        .even_lanes => try a64Simd3(buf, allocator, 0x4E001800 | size, dst, lhs, rhs),
        .odd_lanes => try a64Simd3(buf, allocator, 0x4E005800 | size, dst, lhs, rhs),
        .mul_wrap => try a64Simd3(buf, allocator, 0x4E209C00 | size, dst, lhs, rhs),
        .mul_q15_sat => try a64Simd3(buf, allocator, 0x6E20B400 | size, dst, lhs, rhs),
        .mul_wide_lo, .mul_wide_hi => {
            const base: u32 = if (kind.isSigned()) 0x0E20C000 else 0x2E20C000;
            try a64Simd3(buf, allocator, base | size | (if (op == .mul_wide_hi) @as(u32, 0x40000000) else 0), dst, lhs, rhs);
        },
        .mul_high => {
            const low_p = try temps.alloc();
            const base: u32 = if (kind.isSigned()) 0x0E20C000 else 0x2E20C000;
            try a64Simd3(buf, allocator, base | size, low_p, lhs, rhs);
            try a64Simd3(buf, allocator, base | size | 0x40000000, dst, lhs, rhs);
            try a64Simd3(buf, allocator, 0x4E005800 | size, dst, low_p, dst);
        },
        .dot_pairs => {
            const low = try temps.alloc();
            try a64Simd3(buf, allocator, 0x0E60C000, low, lhs, rhs);
            try a64Simd3(buf, allocator, 0x4E60C000, dst, lhs, rhs);
            try a64Simd3(buf, allocator, 0x4E20BC00 | neonSizeBits(.i32x4), dst, low, dst);
        },
        .dot_pairs_sat => {
            const a = try temps.alloc();
            const b = try temps.alloc();
            try a64Widen(buf, allocator, a, lhs, .u8x16, false);
            try a64Widen(buf, allocator, b, rhs, .i8x16, false);
            try a64Simd3(buf, allocator, 0x4E209C00 | neonSizeBits(.i16x8), a, a, b);
            try a64Simd2(buf, allocator, 0x4E202800 | neonSizeBits(.i16x8), dst, a);

            try a64Widen(buf, allocator, a, lhs, .u8x16, true);
            try a64Widen(buf, allocator, b, rhs, .i8x16, true);
            try a64Simd3(buf, allocator, 0x4E209C00 | neonSizeBits(.i16x8), a, a, b);
            try a64Simd2(buf, allocator, 0x4E202800 | neonSizeBits(.i16x8), a, a);
            try a64Simd2(buf, allocator, 0x0E214800 | neonSizeBits(.i16x8), dst, dst);
            try a64Simd2(buf, allocator, 0x4E214800 | neonSizeBits(.i16x8), dst, a);
        },
        .sad => {
            const low = try temps.alloc();
            try a64Simd3(buf, allocator, 0x2E207000, low, lhs, rhs);
            try a64Simd3(buf, allocator, 0x6E207000, dst, lhs, rhs);
            try a64Simd2(buf, allocator, 0x6E303800 | neonSizeBits(.u16x8), low, low);
            try a64Simd2(buf, allocator, 0x6E303800 | neonSizeBits(.u16x8), dst, dst);
            try a64VExtractLane(buf, allocator, ip0, low, .u32x4, 0);
            try a64VExtractLane(buf, allocator, ip1, dst, .u32x4, 0);
            try a64VSplat(buf, allocator, dst, ip0, .u64x2);
            try a64InsertLane(buf, allocator, dst, ip1, 64, 1);
        },
        .narrow_wrap => {
            const dsize = neonSizeBits(dst_kind);
            try a64Simd2(buf, allocator, 0x0E212800 | dsize, dst, lhs);
            try a64Simd2(buf, allocator, 0x4E212800 | dsize, dst, rhs);
        },
        .narrow_sat => {
            const dsize = neonSizeBits(dst_kind);
            const low_base: u32 = if (dst_kind.isSigned())
                0x0E214800
            else if (kind.isSigned())
                0x2E212800
            else
                0x2E214800;
            try a64Simd2(buf, allocator, low_base | dsize, dst, lhs);
            try a64Simd2(buf, allocator, (low_base | 0x40000000) | dsize, dst, rhs);
        },
        .table_lookup => try a64Simd3(buf, allocator, 0x4E000000, dst, lhs, rhs),
        .clmul_lo => if (is_v1)
            try a64ClmulSoft(buf, allocator, dst, lhs, rhs, 0, temps, ip0, ip1)
        else
            try a64Simd3(buf, allocator, 0x0EE0E000, dst, lhs, rhs),
        .clmul_hi => if (is_v1)
            try a64ClmulSoft(buf, allocator, dst, lhs, rhs, 1, temps, ip0, ip1)
        else
            try a64Simd3(buf, allocator, 0x4EE0E000, dst, lhs, rhs),
        .fadd => try a64Simd3(buf, allocator, 0x4E20D400 | neonFloatSizeBit(kind), dst, lhs, rhs),
        .fsub => try a64Simd3(buf, allocator, 0x4EA0D400 | neonFloatSizeBit(kind), dst, lhs, rhs),
        .fmul => try a64Simd3(buf, allocator, 0x6E20DC00 | neonFloatSizeBit(kind), dst, lhs, rhs),
        .fdiv => try a64Simd3(buf, allocator, 0x6E20FC00 | neonFloatSizeBit(kind), dst, lhs, rhs),
    }
}

/// Emit `vbit_select(dst, mask, on_true, on_false)` (`BSL`) on AArch64.
pub fn a64VBitSelect(buf: *std.ArrayList(u8), allocator: Allocator, dst: u5, mask: u5, on_true: u5, on_false: u5) Allocator.Error!void {
    try a64VMov(buf, allocator, dst, mask);
    try a64Simd3(buf, allocator, 0x6E601C00, dst, on_true, on_false);
}

/// Emit `EXT Vd.16B, Vn.16B, Vm.16B, #shift` on AArch64 (`1 <= shift <= 15`).
pub fn a64VExtImm(buf: *std.ArrayList(u8), allocator: Allocator, dst: u5, lhs: u5, rhs: u5, shift: u4) Allocator.Error!void {
    try a64Simd3(buf, allocator, 0x6E000000 | (@as(u32, shift) << 11), dst, lhs, rhs);
}

/// Emit `vshift(op, dst, vec, count_gpr, kind)` on AArch64 (`SSHL`/`USHL`).
pub fn a64VShift(
    buf: *std.ArrayList(u8),
    allocator: Allocator,
    op: MachIR.SimdShiftOp,
    dst: u5,
    vec: u5,
    count_gpr: u5,
    kind: SimdKind,
    temps: *A64TempVecs,
    ip0: u5,
) Allocator.Error!void {
    const mask_imm: u64 = kind.laneBits() - 1;
    try a64Const64(buf, allocator, ip0, @bitCast(mask_imm));
    try emit32(buf, allocator, a64_enc.andReg(1, ip0, count_gpr, ip0));
    if (op != .shl_wrap) {
        try emit32(buf, allocator, a64_enc.subReg(1, ip0, 31, ip0)); // NEG ip0, ip0
    }
    const counts = try temps.alloc();
    try a64VSplat(buf, allocator, counts, ip0, kind);
    const opcode: u32 = (if (op == .shr_wrap and kind.isSigned()) @as(u32, 0x4E204400) else 0x6E204400) | neonSizeBits(kind);
    try a64Simd3(buf, allocator, opcode, dst, vec, counts);
}

/// Emit `vbitmask(dst_gpr, src_vec, kind)` on AArch64.
pub fn a64VBitmask(
    buf: *std.ArrayList(u8),
    allocator: Allocator,
    dst: u5,
    src: u5,
    kind: SimdKind,
    temps: *A64TempVecs,
    ip0: u5,
) Allocator.Error!void {
    const t0 = try temps.alloc();
    switch (kind.laneBits()) {
        64 => {
            // USHR t0.2d, src.2d, #63 (encoded_imm = 128 - 63 = 65 = 0x41)
            try a64Simd2(buf, allocator, 0x6F000400 | (@as(u32, 65) << 16), t0, src);
            try a64VExtractLane(buf, allocator, dst, t0, .u64x2, 0);
            try a64VExtractLane(buf, allocator, ip0, t0, .u64x2, 1);
            try emit32(buf, allocator, a64_enc.ubfm(1, 1, 63, 62, ip0, ip0)); // LSL ip0, ip0, #1
            try emit32(buf, allocator, a64_enc.orrReg(1, ip0, dst, dst));
        },
        8 => {
            // SSHR t0.16b, src.16b, #7; AND with byte bit-weights; 3x ADDP.16b; UMOV .H[0]
            const t1 = try temps.alloc();
            try a64Simd2(buf, allocator, 0x4F000400 | (@as(u32, 9) << 16), t0, src);
            try a64VConst(buf, allocator, t1, 0x8040_2010_0804_0201, 0x8040_2010_0804_0201, ip0);
            try a64Simd3(buf, allocator, 0x4E201C00, t0, t0, t1);
            try a64Simd3(buf, allocator, 0x4E20BC00, t0, t0, t0);
            try a64Simd3(buf, allocator, 0x4E20BC00, t0, t0, t0);
            try a64Simd3(buf, allocator, 0x4E20BC00, t0, t0, t0);
            try a64VExtractLane(buf, allocator, dst, t0, .u16x8, 0);
        },
        16 => {
            const t1 = try temps.alloc();
            try a64Simd2(buf, allocator, 0x4F000400 | (@as(u32, 17) << 16), t0, src);
            try a64VConst(buf, allocator, t1, 0x0008_0004_0002_0001, 0x0080_0040_0020_0010, ip0);
            try a64Simd3(buf, allocator, 0x4E201C00, t0, t0, t1);
            try a64Simd2(buf, allocator, 0x6E303800 | neonSizeBits(.u16x8), t0, t0);
            try a64VExtractLane(buf, allocator, dst, t0, .u32x4, 0);
        },
        32 => {
            const t1 = try temps.alloc();
            try a64Simd2(buf, allocator, 0x4F000400 | (@as(u32, 33) << 16), t0, src);
            try a64VConst(buf, allocator, t1, 0x0000_0002_0000_0001, 0x0000_0008_0000_0004, ip0);
            try a64Simd3(buf, allocator, 0x4E201C00, t0, t0, t1);
            try a64Simd2(buf, allocator, 0x6E303800 | neonSizeBits(.u32x4), t0, t0);
            try a64VExtractLane(buf, allocator, dst, t0, .u64x2, 0);
        },
        else => unreachable, // SIMD lane width is always 8, 16, 32, or 64
    }
}

/// Emit `vsum_lanes(dst_gpr, src_vec, kind)` on AArch64.
pub fn a64VSumLanes(
    buf: *std.ArrayList(u8),
    allocator: Allocator,
    dst: u5,
    src: u5,
    kind: SimdKind,
    temps: *A64TempVecs,
    ip0: u5,
) Allocator.Error!void {
    if (kind.laneBits() == 64) {
        try a64VExtractLane(buf, allocator, dst, src, .u64x2, 0);
        try a64VExtractLane(buf, allocator, ip0, src, .u64x2, 1);
        try emit32(buf, allocator, a64_enc.addReg(1, ip0, dst, dst));
        return;
    }
    const t0 = try temps.alloc();
    const opcode: u32 = (if (kind.isSigned()) @as(u32, 0x4E303800) else 0x6E303800) | neonSizeBits(kind);
    try a64Simd2(buf, allocator, opcode, t0, src);
    const out_bits: u7 = kind.laneBits() * 2;
    const extract_kind: SimdKind = switch (out_bits) {
        16 => .u16x8,
        32 => .u32x4,
        64 => .u64x2,
        else => unreachable, // 2 * laneBits for 8/16/32 is 16/32/64
    };
    try a64VExtractLane(buf, allocator, dst, t0, extract_kind, 0);
    if (kind.isSigned() and out_bits < 32) {
        try emit32(buf, allocator, a64_enc.sbfm(1, 1, 0, 15, dst, dst)); // SXTH Xd, Wn
    }
}

// System V x86-64 (SSE2 v1 baseline + AVX2/SSSE3/SSE4/PCLMULQDQ default)

const VexMap = enum(u5) {
    map_0f = 1,
    map_0f38 = 2,
    map_0f3a = 3,
};

const VexPrefix = enum(u2) {
    none = 0,
    p66 = 1,
    pf3 = 2,
    pf2 = 3,
};

fn rexByte(w: u1, r: u1, x: u1, b: u1) u8 {
    return 0x40 | (@as(u8, w) << 3) | (@as(u8, r) << 2) | (@as(u8, x) << 1) | b;
}

fn modRm(mod: u2, reg: u4, rm: u4) u8 {
    return (@as(u8, mod) << 6) | (@as(u8, @as(u3, @truncate(reg))) << 3) | @as(u8, @as(u3, @truncate(rm)));
}

fn emitModRmDispX64(buf: *std.ArrayList(u8), allocator: Allocator, reg: u4, base: u4, disp: i32) Allocator.Error!void {
    const low_b: u3 = @truncate(base);
    if (disp == 0 and low_b != 5) {
        try buf.append(allocator, modRm(0b00, reg, base));
        if (low_b == 4) try buf.append(allocator, 0x24);
    } else if (disp >= -128 and disp <= 127) {
        try buf.append(allocator, modRm(0b01, reg, base));
        if (low_b == 4) try buf.append(allocator, 0x24);
        try buf.append(allocator, @bitCast(@as(i8, @intCast(disp))));
    } else {
        try buf.append(allocator, modRm(0b10, reg, base));
        if (low_b == 4) try buf.append(allocator, 0x24);
        const bytes: [4]u8 = @bitCast(disp);
        try buf.appendSlice(allocator, &bytes);
    }
}

/// Emit `MOVDQA dst, src` on x86-64.
pub fn x64VMov(buf: *std.ArrayList(u8), allocator: Allocator, dst: u4, src: u4) Allocator.Error!void {
    if (dst == src) return;
    try buf.append(allocator, 0x66);
    const r: u1 = @truncate(dst >> 3);
    const b: u1 = @truncate(src >> 3);
    if (r != 0 or b != 0) try buf.append(allocator, rexByte(0, r, 0, b));
    try buf.appendSlice(allocator, &.{ 0x0F, 0x6F, modRm(0b11, dst, src) });
}

/// Emit `MOVDQU dst, [base + disp]` on x86-64.
pub fn x64VLoad(buf: *std.ArrayList(u8), allocator: Allocator, dst: u4, base: u4, disp: i32) Allocator.Error!void {
    try buf.append(allocator, 0xF3);
    const r: u1 = @truncate(dst >> 3);
    const b: u1 = @truncate(base >> 3);
    if (r != 0 or b != 0) try buf.append(allocator, rexByte(0, r, 0, b));
    try buf.appendSlice(allocator, &.{ 0x0F, 0x6F });
    try emitModRmDispX64(buf, allocator, dst, base, disp);
}

/// Emit `MOVDQU [base + disp], src` on x86-64.
pub fn x64VStore(buf: *std.ArrayList(u8), allocator: Allocator, base: u4, disp: i32, src: u4) Allocator.Error!void {
    try buf.append(allocator, 0xF3);
    const r: u1 = @truncate(src >> 3);
    const b: u1 = @truncate(base >> 3);
    if (r != 0 or b != 0) try buf.append(allocator, rexByte(0, r, 0, b));
    try buf.appendSlice(allocator, &.{ 0x0F, 0x7F });
    try emitModRmDispX64(buf, allocator, src, base, disp);
}

/// Emit `MOVDQU dst, [base + idx + disp8]` on x86-64 (`idx` must not be RSP/4).
pub fn x64VLoadIdx8(buf: *std.ArrayList(u8), allocator: Allocator, dst: u4, base: u4, idx: u4, disp8: i8) Allocator.Error!void {
    std.debug.assert((idx & 7) != 4);
    try buf.append(allocator, 0xF3);
    const r: u1 = @truncate(dst >> 3);
    const x: u1 = @truncate(idx >> 3);
    const b: u1 = @truncate(base >> 3);
    if (r != 0 or x != 0 or b != 0) try buf.append(allocator, rexByte(0, r, x, b));
    const sib: u8 = (@as(u8, idx & 7) << 3) | @as(u8, base & 7);
    try buf.appendSlice(allocator, &.{ 0x0F, 0x6F, modRm(0b01, dst, 0b100), sib, @bitCast(disp8) });
}

/// Emit `MOVDQU [base + idx + disp8], src` on x86-64 (`idx` must not be RSP/4).
pub fn x64VStoreIdx8(buf: *std.ArrayList(u8), allocator: Allocator, base: u4, idx: u4, disp8: i8, src: u4) Allocator.Error!void {
    std.debug.assert((idx & 7) != 4);
    try buf.append(allocator, 0xF3);
    const r: u1 = @truncate(src >> 3);
    const x: u1 = @truncate(idx >> 3);
    const b: u1 = @truncate(base >> 3);
    if (r != 0 or x != 0 or b != 0) try buf.append(allocator, rexByte(0, r, x, b));
    const sib: u8 = (@as(u8, idx & 7) << 3) | @as(u8, base & 7);
    try buf.appendSlice(allocator, &.{ 0x0F, 0x7F, modRm(0b01, src, 0b100), sib, @bitCast(disp8) });
}

fn x64SsePrefix(buf: *std.ArrayList(u8), allocator: Allocator, map: VexMap, prefix: VexPrefix, reg: u4, rm: u4) Allocator.Error!void {
    switch (prefix) {
        .none => {},
        .p66 => try buf.append(allocator, 0x66),
        .pf3 => try buf.append(allocator, 0xF3),
        .pf2 => try buf.append(allocator, 0xF2),
    }
    const r: u1 = @truncate(reg >> 3);
    const b: u1 = @truncate(rm >> 3);
    if (r != 0 or b != 0) try buf.append(allocator, rexByte(0, r, 0, b));
    try buf.append(allocator, 0x0F);
    switch (map) {
        .map_0f => {},
        .map_0f38 => try buf.append(allocator, 0x38),
        .map_0f3a => try buf.append(allocator, 0x3A),
    }
}

fn x64SseRR(buf: *std.ArrayList(u8), allocator: Allocator, map: VexMap, prefix: VexPrefix, opcode: u8, dst: u4, src: u4) Allocator.Error!void {
    try x64SsePrefix(buf, allocator, map, prefix, dst, src);
    try buf.appendSlice(allocator, &.{ opcode, modRm(0b11, dst, src) });
}

fn x64SseRRI(buf: *std.ArrayList(u8), allocator: Allocator, map: VexMap, prefix: VexPrefix, opcode: u8, dst: u4, src: u4, imm: u8) Allocator.Error!void {
    try x64SseRR(buf, allocator, map, prefix, opcode, dst, src);
    try buf.append(allocator, imm);
}

fn x64Vex3Prefix(buf: *std.ArrayList(u8), allocator: Allocator, map: VexMap, prefix: VexPrefix, w: bool, dst: u4, src1: ?u4, src2: u4) Allocator.Error!void {
    const inv_r: u1 = 1 - @as(u1, @truncate(dst >> 3));
    const inv_b: u1 = 1 - @as(u1, @truncate(src2 >> 3));
    const byte2: u8 = (@as(u8, inv_r) << 7) | 0x40 | (@as(u8, inv_b) << 5) | @backingInt(map);
    const vvvv: u4 = if (src1) |s| ~s else 0b1111;
    const byte3: u8 = (@as(u8, @intFromBool(w)) << 7) | (@as(u8, vvvv) << 3) | @backingInt(prefix);
    try buf.appendSlice(allocator, &.{ 0xC4, byte2, byte3 });
}

fn x64VexRRR(buf: *std.ArrayList(u8), allocator: Allocator, map: VexMap, prefix: VexPrefix, opcode: u8, dst: u4, src1: u4, src2: u4) Allocator.Error!void {
    try x64Vex3Prefix(buf, allocator, map, prefix, false, dst, src1, src2);
    try buf.appendSlice(allocator, &.{ opcode, modRm(0b11, dst, src2) });
}

fn x64VexRRRI(buf: *std.ArrayList(u8), allocator: Allocator, map: VexMap, prefix: VexPrefix, opcode: u8, dst: u4, src1: u4, src2: u4, imm: u8) Allocator.Error!void {
    try x64VexRRR(buf, allocator, map, prefix, opcode, dst, src1, src2);
    try buf.append(allocator, imm);
}

fn x64VexRR(buf: *std.ArrayList(u8), allocator: Allocator, map: VexMap, prefix: VexPrefix, opcode: u8, dst: u4, src: u4) Allocator.Error!void {
    try x64Vex3Prefix(buf, allocator, map, prefix, false, dst, null, src);
    try buf.appendSlice(allocator, &.{ opcode, modRm(0b11, dst, src) });
}

fn x64VexRRI(buf: *std.ArrayList(u8), allocator: Allocator, map: VexMap, prefix: VexPrefix, opcode: u8, dst: u4, src: u4, imm: u8) Allocator.Error!void {
    try x64VexRR(buf, allocator, map, prefix, opcode, dst, src);
    try buf.append(allocator, imm);
}

fn x64MovVecFromGpr(buf: *std.ArrayList(u8), allocator: Allocator, dst: u4, src: u4, qword: bool) Allocator.Error!void {
    try buf.append(allocator, 0x66);
    const w: u1 = @intFromBool(qword);
    const r: u1 = @truncate(dst >> 3);
    const b: u1 = @truncate(src >> 3);
    if (w != 0 or r != 0 or b != 0) try buf.append(allocator, rexByte(w, r, 0, b));
    try buf.appendSlice(allocator, &.{ 0x0F, 0x6E, modRm(0b11, dst, src) });
}

fn x64MovGprFromVec(buf: *std.ArrayList(u8), allocator: Allocator, dst: u4, src: u4, qword: bool) Allocator.Error!void {
    try buf.append(allocator, 0x66);
    const w: u1 = @intFromBool(qword);
    const r: u1 = @truncate(src >> 3);
    const b: u1 = @truncate(dst >> 3);
    if (w != 0 or r != 0 or b != 0) try buf.append(allocator, rexByte(w, r, 0, b));
    try buf.appendSlice(allocator, &.{ 0x0F, 0x7E, modRm(0b11, src, dst) });
}

fn x64ExtractQword(buf: *std.ArrayList(u8), allocator: Allocator, dst: u4, src: u4, index: u1) Allocator.Error!void {
    try buf.append(allocator, 0x66);
    try buf.append(allocator, rexByte(1, @truncate(src >> 3), 0, @truncate(dst >> 3)));
    try buf.appendSlice(allocator, &.{ 0x0F, 0x3A, 0x16, modRm(0b11, src, dst), index });
}

fn x64PackedMoveMask(buf: *std.ArrayList(u8), allocator: Allocator, dst: u4, src: u4, lane_bits: u7) Allocator.Error!void {
    if (lane_bits <= 16 or lane_bits == 64) try buf.append(allocator, 0x66);
    const r: u1 = @truncate(dst >> 3);
    const b: u1 = @truncate(src >> 3);
    if (r != 0 or b != 0) try buf.append(allocator, rexByte(0, r, 0, b));
    try buf.appendSlice(allocator, &.{ 0x0F, if (lane_bits <= 16) 0xD7 else 0x50, modRm(0b11, dst, src) });
}

fn x64Pext(buf: *std.ArrayList(u8), allocator: Allocator, dst: u4, val: u4, mask: u4) Allocator.Error!void {
    const inv_r: u1 = 1 - @as(u1, @truncate(dst >> 3));
    const inv_b: u1 = 1 - @as(u1, @truncate(mask >> 3));
    const byte2: u8 = (@as(u8, inv_r) << 7) | 0x40 | (@as(u8, inv_b) << 5) | 2;
    const byte3: u8 = 0x80 | (@as(u8, ~val) << 3) | 2;
    try buf.appendSlice(allocator, &.{ 0xC4, byte2, byte3, 0xF5, modRm(0b11, dst, mask) });
}

fn x64PackedOpcode(kind: SimdKind, b: u8, h: u8, s: u8, d: u8) u8 {
    return switch (kind) {
        .u8x16, .i8x16 => b,
        .u16x8, .i16x8 => h,
        .u32x4, .i32x4, .f32x4 => s,
        .u64x2, .i64x2, .f64x2 => d,
    };
}

fn x64FloatPrefix(kind: SimdKind) VexPrefix {
    return switch (kind) {
        .f32x4 => .none,
        .f64x2 => .p66,
        .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => unreachable, // x86-64 packed float ops require f32x4 or f64x2
    };
}

/// Emit float scalar broadcast (`f32x4` or `f64x2`) from an XMM FPR on x86-64.
pub fn x64VSplatFloat(buf: *std.ArrayList(u8), allocator: Allocator, is_v1: bool, dst: u4, fpr_src: u4, kind: SimdKind) Allocator.Error!void {
    switch (kind) {
        .f32x4 => {
            if (is_v1) {
                if (dst != fpr_src) try x64VMov(buf, allocator, dst, fpr_src);
                try x64SseRRI(buf, allocator, .map_0f, .none, 0xC6, dst, dst, 0x00); // SHUFPS dst, dst, 0
            } else {
                try x64VexRR(buf, allocator, .map_0f38, .p66, 0x18, dst, fpr_src); // VBROADCASTSS dst, src
            }
        },
        .f64x2 => {
            if (is_v1) {
                if (dst != fpr_src) try x64VMov(buf, allocator, dst, fpr_src);
                try x64SseRR(buf, allocator, .map_0f, .p66, 0x14, dst, dst); // UNPCKLPD dst, dst
            } else {
                try x64VexRR(buf, allocator, .map_0f, .pf2, 0x12, dst, fpr_src); // VMOVDDUP dst, src
            }
        },
        .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => unreachable, // float splat requires f32x4 or f64x2
    }
}

/// Emit `UNPCKLPD` / `VUNPCKLPD` on x86-64 (packing two `f64` XMM scalars `(lo, hi)` into `f64x2`).
pub fn x64VPackF64x2(buf: *std.ArrayList(u8), allocator: Allocator, is_v1: bool, dst: u4, lo: u4, hi: u4, temps: *X64TempVecs) Allocator.Error!void {
    if (!is_v1) {
        try x64VexRRR(buf, allocator, .map_0f, .p66, 0x14, dst, lo, hi); // VUNPCKLPD dst, lo, hi
        return;
    }
    if (dst == hi and dst != lo) {
        const tmp = try temps.alloc();
        try x64VMov(buf, allocator, tmp, hi);
        try x64VMov(buf, allocator, dst, lo);
        try x64SseRR(buf, allocator, .map_0f, .p66, 0x14, dst, tmp); // UNPCKLPD dst, tmp
    } else {
        if (dst != lo) try x64VMov(buf, allocator, dst, lo);
        try x64SseRR(buf, allocator, .map_0f, .p66, 0x14, dst, hi); // UNPCKLPD dst, hi
    }
}

/// Emit float lane extraction from XMM vector `src` into XMM FPR `dst` on x86-64.
pub fn x64VExtractLaneFloat(buf: *std.ArrayList(u8), allocator: Allocator, is_v1: bool, dst: u4, src: u4, kind: SimdKind, lane: u4) Allocator.Error!void {
    if (lane == 0) {
        if (dst != src) try x64VMov(buf, allocator, dst, src);
        return;
    }
    switch (kind) {
        .f64x2 => {
            if (is_v1) {
                if (dst != src) try x64VMov(buf, allocator, dst, src);
                try x64SseRR(buf, allocator, .map_0f, .p66, 0x15, dst, dst); // UNPCKHPD dst, dst
            } else {
                try x64VexRRR(buf, allocator, .map_0f, .p66, 0x15, dst, src, src); // VUNPCKHPD dst, src, src
            }
        },
        .f32x4 => {
            const imm: u8 = @intCast(lane);
            if (is_v1) {
                if (dst != src) try x64VMov(buf, allocator, dst, src);
                try x64SseRRI(buf, allocator, .map_0f, .none, 0xC6, dst, dst, imm); // SHUFPS dst, dst, lane
            } else {
                try x64VexRRRI(buf, allocator, .map_0f, .none, 0xC6, dst, src, src, imm); // VSHUFPS dst, src, src, lane
            }
        },
        .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => unreachable, // float extract requires f32x4 or f64x2
    }
}

/// Helper managing up to 3 temporary 128-bit XMM registers on x86-64 without
/// clobbering any live register (uses unused `XMM14`/`XMM15` first, then
/// saves/restores non-conflicting `XMM0..XMM13` to `[RBP + scratch_disp]`).
pub const X64TempVecs = struct {
    buf: *std.ArrayList(u8),
    allocator: Allocator,
    scratch_disp: i32,
    protected_mask: u32,
    /// ABI-volatile FP scratch registers (`{ 14, 15 }` on SysV, `{ 4, 5 }` on Windows x64).
    scratch_regs: [2]u4 = .{ 14, 15 },
    saved_regs: [5]u4 = @splat(0),
    saved_count: u8 = 0,

    /// Acquire a temporary XMM register disjoint from `protected_mask`.
    pub fn alloc(self: *X64TempVecs) Allocator.Error!u4 {
        for (self.scratch_regs) |sr| {
            const bit = @as(u32, 1) << sr;
            if ((self.protected_mask & bit) == 0) {
                self.protected_mask |= bit;
                return sr;
            }
        }
        var cand: u4 = 0;
        while (true) : (cand += 1) {
            if (cand != self.scratch_regs[0] and cand != self.scratch_regs[1]) {
                const bit = @as(u32, 1) << cand;
                if ((self.protected_mask & bit) == 0) {
                    const slot_disp = self.scratch_disp + @as(i32, self.saved_count) * 16;
                    try x64VStore(self.buf, self.allocator, 5, slot_disp, cand);
                    self.saved_regs[self.saved_count] = cand;
                    self.saved_count += 1;
                    self.protected_mask |= bit;
                    return cand;
                }
            }
            if (cand == 15) break;
        }
        unreachable; // at most 6 registers are simultaneously protected out of 16 XMMs
    }

    /// Restore any saved non-scratch XMM registers in reverse order.
    pub fn releaseAll(self: *X64TempVecs) Allocator.Error!void {
        var i: u8 = self.saved_count;
        while (i > 0) {
            i -= 1;
            const slot_disp = self.scratch_disp + @as(i32, i) * 16;
            try x64VLoad(self.buf, self.allocator, self.saved_regs[i], 5, slot_disp);
        }
        self.saved_count = 0;
    }
};

fn x64PackedBinPrefix(
    buf: *std.ArrayList(u8),
    allocator: Allocator,
    is_v1: bool,
    map: VexMap,
    prefix: VexPrefix,
    opcode: u8,
    dst: u4,
    lhs: u4,
    rhs: u4,
    temps: *X64TempVecs,
) Allocator.Error!void {
    if (is_v1) {
        std.debug.assert(map == .map_0f);
        if (dst == rhs and dst != lhs) {
            const staged = try temps.alloc();
            try x64VMov(buf, allocator, staged, rhs);
            try x64VMov(buf, allocator, dst, lhs);
            try x64SseRR(buf, allocator, map, prefix, opcode, dst, staged);
            return;
        }
        if (dst != lhs) try x64VMov(buf, allocator, dst, lhs);
        try x64SseRR(buf, allocator, map, prefix, opcode, dst, rhs);
        return;
    }
    try x64VexRRR(buf, allocator, map, prefix, opcode, dst, lhs, rhs);
}

fn x64PackedBin(
    buf: *std.ArrayList(u8),
    allocator: Allocator,
    is_v1: bool,
    map: VexMap,
    opcode: u8,
    dst: u4,
    lhs: u4,
    rhs: u4,
    temps: *X64TempVecs,
) Allocator.Error!void {
    try x64PackedBinPrefix(buf, allocator, is_v1, map, .p66, opcode, dst, lhs, rhs, temps);
}

fn x64Shuffle(
    buf: *std.ArrayList(u8),
    allocator: Allocator,
    is_v1: bool,
    comptime lanes: enum { dwords, low_words, high_words },
    dst: u4,
    src: u4,
    selector: u8,
) Allocator.Error!void {
    const prefix: VexPrefix = switch (lanes) {
        .dwords => .p66,
        .low_words => .pf2,
        .high_words => .pf3,
    };
    if (is_v1) {
        try x64SseRRI(buf, allocator, .map_0f, prefix, 0x70, dst, src, selector);
    } else {
        try x64VexRRI(buf, allocator, .map_0f, prefix, 0x70, dst, src, selector);
    }
}

const X64ShiftImmOp = enum { shl, shr, sar, shl_bytes, shr_bytes };

fn x64ShiftImm(
    buf: *std.ArrayList(u8),
    allocator: Allocator,
    is_v1: bool,
    comptime op: X64ShiftImmOp,
    lane_bits: u7,
    dst: u4,
    src: u4,
    amount: u8,
) Allocator.Error!void {
    const opcode: u8 = switch (op) {
        .shl_bytes, .shr_bytes => 0x73,
        .shl, .shr, .sar => switch (lane_bits) {
            16 => 0x71,
            32 => 0x72,
            64 => 0x73,
            else => unreachable, // x86 has no byte-lane immediate shift
        },
    };
    const digit: u3 = switch (op) {
        .shl => 6,
        .shr => 2,
        .sar => 4,
        .shl_bytes => 7,
        .shr_bytes => 3,
    };
    if (is_v1) {
        if (dst != src) try x64VMov(buf, allocator, dst, src);
        try buf.append(allocator, 0x66);
        const b: u1 = @truncate(dst >> 3);
        if (b != 0) try buf.append(allocator, rexByte(0, 0, 0, b));
        try buf.appendSlice(allocator, &.{ 0x0F, opcode, modRm(0b11, digit, dst), amount });
        return;
    }
    const inv_b: u1 = 1 - @as(u1, @truncate(src >> 3));
    const byte2: u8 = 0xC0 | (@as(u8, inv_b) << 5) | @backingInt(VexMap.map_0f);
    const byte3: u8 = (@as(u8, ~dst) << 3) | @backingInt(VexPrefix.p66);
    try buf.appendSlice(allocator, &.{ 0xC4, byte2, byte3, opcode, modRm(0b11, digit, src), amount });
}

/// Emit `vfrom_u128(dst, lo, hi)` on x86-64 (SSE2-safe).
pub fn x64VFromU128(buf: *std.ArrayList(u8), allocator: Allocator, dst: u4, lo: u4, hi: u4, temps: *X64TempVecs) Allocator.Error!void {
    const hi_v = try temps.alloc();
    try x64MovVecFromGpr(buf, allocator, dst, lo, true);
    try x64MovVecFromGpr(buf, allocator, hi_v, hi, true);
    try x64SseRR(buf, allocator, .map_0f, .p66, 0x6C, dst, hi_v); // PUNPCKLQDQ
}

/// Emit `vto_u128(dst_lo, dst_hi, src)` on x86-64 (SSE2-safe).
pub fn x64VToU128(buf: *std.ArrayList(u8), allocator: Allocator, is_v1: bool, dst_lo: u4, dst_hi: u4, src: u4, temps: *X64TempVecs) Allocator.Error!void {
    try x64MovGprFromVec(buf, allocator, dst_lo, src, true);
    if (is_v1) {
        const hi_v = try temps.alloc();
        try x64Shuffle(buf, allocator, true, .dwords, hi_v, src, 0x4E);
        try x64MovGprFromVec(buf, allocator, dst_hi, hi_v, true);
    } else {
        try x64ExtractQword(buf, allocator, dst_hi, src, 1);
    }
}

/// Emit `vconst(dst, lo, hi)` on x86-64 using `gpr_scratch`.
pub fn x64VConst(buf: *std.ArrayList(u8), allocator: Allocator, is_v1: bool, dst: u4, lo: u64, hi: u64, gpr_scratch: u4, temps: *X64TempVecs) Allocator.Error!void {
    if (lo == 0 and hi == 0) {
        try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xEF, dst, dst, dst, temps);
        return;
    }
    try pushX64(buf, allocator, x64_enc.movImm64(gpr_scratch, @bitCast(lo)));
    try x64MovVecFromGpr(buf, allocator, dst, gpr_scratch, true);
    if (hi == lo) {
        try x64PackedBin(buf, allocator, is_v1, .map_0f, 0x6C, dst, dst, dst, temps);
    } else {
        const hi_v = try temps.alloc();
        try pushX64(buf, allocator, x64_enc.movImm64(gpr_scratch, @bitCast(hi)));
        try x64MovVecFromGpr(buf, allocator, hi_v, gpr_scratch, true);
        try x64PackedBin(buf, allocator, is_v1, .map_0f, 0x6C, dst, dst, hi_v, temps);
    }
}

/// Emit `vsplat(dst, gpr_src, kind)` on x86-64.
pub fn x64VSplat(buf: *std.ArrayList(u8), allocator: Allocator, is_v1: bool, dst: u4, gpr_src: u4, kind: SimdKind) Allocator.Error!void {
    try x64MovVecFromGpr(buf, allocator, dst, gpr_src, kind.laneBits() == 64);
    if (is_v1) {
        switch (kind.laneBits()) {
            8 => {
                try x64SseRR(buf, allocator, .map_0f, .p66, 0x60, dst, dst);
                try x64SseRR(buf, allocator, .map_0f, .p66, 0x61, dst, dst);
                try x64SseRRI(buf, allocator, .map_0f, .p66, 0x70, dst, dst, 0x00);
            },
            16 => {
                try x64SseRR(buf, allocator, .map_0f, .p66, 0x61, dst, dst);
                try x64SseRRI(buf, allocator, .map_0f, .p66, 0x70, dst, dst, 0x00);
            },
            32 => try x64SseRRI(buf, allocator, .map_0f, .p66, 0x70, dst, dst, 0x00),
            64 => try x64SseRR(buf, allocator, .map_0f, .p66, 0x6C, dst, dst),
            else => unreachable, // SIMD lane width is always 8, 16, 32, or 64
        }
        return;
    }
    try x64VexRR(buf, allocator, .map_0f38, .p66, x64PackedOpcode(kind, 0x78, 0x79, 0x58, 0x59), dst, dst);
}

/// Emit `vextract_lane(dst_gpr, src_vec, kind, lane)` on x86-64 (SSE2-safe).
pub fn x64VExtractLane(buf: *std.ArrayList(u8), allocator: Allocator, is_v1: bool, dst: u4, src: u4, kind: SimdKind, lane: u4, temps: *X64TempVecs) Allocator.Error!void {
    const lane_bytes: u8 = @intCast(kind.laneBits() / 8);
    const byte_off: u8 = @as(u8, lane) * lane_bytes;
    var v = src;
    if (byte_off > 0) {
        const tmp = try temps.alloc();
        try x64ShiftImm(buf, allocator, is_v1, .shr_bytes, 0, tmp, src, byte_off);
        v = tmp;
    }
    try x64MovGprFromVec(buf, allocator, dst, v, kind.laneBits() == 64);
    if (kind.laneBits() == 8) {
        try pushX64(buf, allocator, x64_enc.movzx8To64(dst, dst));
    } else if (kind.laneBits() == 16) {
        try pushX64(buf, allocator, x64_enc.movzx16To64(dst, dst));
    }
}

fn x64SignMask(buf: *std.ArrayList(u8), allocator: Allocator, is_v1: bool, dst: u4, src: u4, lane_bits: u7, temps: *X64TempVecs) Allocator.Error!void {
    switch (lane_bits) {
        8 => {
            try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xEF, dst, dst, dst, temps);
            try x64PackedBin(buf, allocator, is_v1, .map_0f, 0x64, dst, dst, src, temps);
        },
        16 => try x64ShiftImm(buf, allocator, is_v1, .sar, 16, dst, src, 15),
        32 => try x64ShiftImm(buf, allocator, is_v1, .sar, 32, dst, src, 31),
        64 => if (is_v1) {
            try x64ShiftImm(buf, allocator, true, .sar, 32, dst, src, 31);
            try x64Shuffle(buf, allocator, true, .dwords, dst, dst, 0xF5);
        } else {
            try x64PackedBin(buf, allocator, false, .map_0f, 0xEF, dst, dst, dst, temps);
            try x64PackedBin(buf, allocator, false, .map_0f38, 0x37, dst, dst, src, temps);
        },
        else => unreachable, // SIMD lane width is always 8, 16, 32, or 64
    }
}

fn x64Widen(buf: *std.ArrayList(u8), allocator: Allocator, is_v1: bool, dst: u4, src: u4, kind: SimdKind, high: bool, temps: *X64TempVecs) Allocator.Error!void {
    if (is_v1) {
        const ext = try temps.alloc();
        if (kind.isSigned()) {
            try x64SignMask(buf, allocator, true, ext, src, kind.laneBits(), temps);
        } else {
            try x64PackedBin(buf, allocator, true, .map_0f, 0xEF, ext, ext, ext, temps);
        }
        const op: u8 = if (high)
            x64PackedOpcode(kind, 0x68, 0x69, 0x6A, 0)
        else
            x64PackedOpcode(kind, 0x60, 0x61, 0x62, 0);
        try x64PackedBin(buf, allocator, true, .map_0f, op, dst, src, ext, temps);
        return;
    }
    var wsrc = src;
    if (high) {
        const shifted = try temps.alloc();
        try x64ShiftImm(buf, allocator, false, .shr_bytes, 0, shifted, src, 8);
        wsrc = shifted;
    }
    const op: u8 = switch (kind) {
        .u8x16 => 0x30,
        .i8x16 => 0x20,
        .u16x8 => 0x33,
        .i16x8 => 0x23,
        .u32x4 => 0x35,
        .i32x4 => 0x25,
        .u64x2, .i64x2, .f32x4, .f64x2 => unreachable, // widen sources have at most 32-bit integer lanes
    };
    try x64VexRR(buf, allocator, .map_0f38, .p66, op, dst, wsrc);
}

fn simdReverseByteIndices(kind: SimdKind) u128 {
    const lane_bytes: usize = @intCast(kind.laneBits() / 8);
    const lanes: usize = @intCast(kind.laneCount());
    var bytes: [16]u8 = @splat(0);
    for (0..lanes) |lane| {
        const src_lane = lanes - 1 - lane;
        for (0..lane_bytes) |b| {
            bytes[lane * lane_bytes + b] = @intCast(src_lane * lane_bytes + b);
        }
    }
    return @bitCast(bytes);
}

fn simdParityByteIndices(kind: SimdKind, odd: bool, high_half: bool) u128 {
    const lane_bytes: usize = @intCast(kind.laneBits() / 8);
    const half_lanes: usize = @intCast(kind.laneCount() / 2);
    var bytes: [16]u8 = @splat(0x80);
    for (0..half_lanes) |out_in_half| {
        const out_lane = (if (high_half) half_lanes else 0) + out_in_half;
        const in_lane = 2 * out_in_half + @intFromBool(odd);
        for (0..lane_bytes) |b| {
            bytes[out_lane * lane_bytes + b] = @intCast(in_lane * lane_bytes + b);
        }
    }
    return @bitCast(bytes);
}

fn simdNarrowByteIndices(src_kind: SimdKind, dst_kind: SimdKind, high_half: bool) u128 {
    const src_bytes: usize = @intCast(src_kind.laneBits() / 8);
    const dst_bytes: usize = @intCast(dst_kind.laneBits() / 8);
    const src_lanes: usize = @intCast(src_kind.laneCount());
    var bytes: [16]u8 = @splat(0x80);
    for (0..src_lanes) |lane| {
        const out_lane = (if (high_half) src_lanes else 0) + lane;
        for (0..dst_bytes) |b| {
            bytes[out_lane * dst_bytes + b] = @intCast(lane * src_bytes + b);
        }
    }
    return @bitCast(bytes);
}

fn simdSplatBits(kind: SimdKind, value: u64) u128 {
    var bits: u128 = 0;
    for (0..kind.laneCount()) |lane| {
        bits = builtins.simd.withLane(bits, kind, @intCast(lane), value);
    }
    return bits;
}

fn x64VConstU128(buf: *std.ArrayList(u8), allocator: Allocator, is_v1: bool, dst: u4, bits: u128, gpr_scratch: u4, temps: *X64TempVecs) Allocator.Error!void {
    const lo: u64 = @truncate(bits);
    const hi: u64 = @truncate(bits >> 64);
    try x64VConst(buf, allocator, is_v1, dst, lo, hi, gpr_scratch, temps);
}

fn x64NarrowWrapBaseline(buf: *std.ArrayList(u8), allocator: Allocator, dst: u4, low: u4, high: u4, src_kind: SimdKind, gpr_scratch: u4, temps: *X64TempVecs) Allocator.Error!void {
    const nh = try temps.alloc();
    switch (src_kind.laneBits()) {
        16 => {
            const mask = try temps.alloc();
            try x64VConstU128(buf, allocator, true, mask, simdSplatBits(.u16x8, 0xFF), gpr_scratch, temps);
            try x64PackedBin(buf, allocator, true, .map_0f, 0xDB, dst, low, mask, temps);
            try x64PackedBin(buf, allocator, true, .map_0f, 0xDB, nh, high, mask, temps);
            try x64PackedBin(buf, allocator, true, .map_0f, 0x67, dst, dst, nh, temps);
        },
        32 => {
            try x64ShiftImm(buf, allocator, true, .shl, 32, dst, low, 16);
            try x64ShiftImm(buf, allocator, true, .sar, 32, dst, dst, 16);
            try x64ShiftImm(buf, allocator, true, .shl, 32, nh, high, 16);
            try x64ShiftImm(buf, allocator, true, .sar, 32, nh, nh, 16);
            try x64PackedBin(buf, allocator, true, .map_0f, 0x6B, dst, dst, nh, temps);
        },
        64 => {
            try x64Shuffle(buf, allocator, true, .dwords, dst, low, 0x08);
            try x64Shuffle(buf, allocator, true, .dwords, nh, high, 0x08);
            try x64PackedBin(buf, allocator, true, .map_0f, 0x6C, dst, dst, nh, temps);
        },
        else => unreachable, // narrowing sources have 16-, 32-, or 64-bit lanes
    }
}

/// Emit `vunop` on x86-64 (`dst` is early-clobber, disjoint from `src`).
pub fn x64VUnop(
    buf: *std.ArrayList(u8),
    allocator: Allocator,
    is_v1: bool,
    op: MachIR.SimdUnaryOp,
    dst: u4,
    src: u4,
    kind: SimdKind,
    dst_kind: SimdKind,
    gpr_scratch: u4,
    temps: *X64TempVecs,
) Allocator.Error!void {
    switch (op) {
        .neg_wrap => {
            try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xEF, dst, dst, dst, temps);
            try x64PackedBin(buf, allocator, is_v1, .map_0f, x64PackedOpcode(kind, 0xF8, 0xF9, 0xFA, 0xFB), dst, dst, src, temps);
        },
        .abs_wrap => if (is_v1) {
            const sign = try temps.alloc();
            try x64SignMask(buf, allocator, true, sign, src, kind.laneBits(), temps);
            try x64PackedBin(buf, allocator, true, .map_0f, 0xEF, dst, src, sign, temps);
            try x64PackedBin(buf, allocator, true, .map_0f, x64PackedOpcode(kind, 0xF8, 0xF9, 0xFA, 0xFB), dst, dst, sign, temps);
        } else {
            try x64VexRR(buf, allocator, .map_0f38, .p66, x64PackedOpcode(kind, 0x1C, 0x1D, 0x1E, 0), dst, src);
        },
        .not => {
            try x64PackedBin(buf, allocator, is_v1, .map_0f, 0x76, dst, src, src, temps);
            try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xEF, dst, dst, src, temps);
        },
        .reverse_lanes => if (is_v1) switch (kind.laneBits()) {
            64 => try x64Shuffle(buf, allocator, true, .dwords, dst, src, 0x4E),
            32 => try x64Shuffle(buf, allocator, true, .dwords, dst, src, 0x1B),
            16, 8 => {
                try x64Shuffle(buf, allocator, true, .low_words, dst, src, 0x1B);
                try x64Shuffle(buf, allocator, true, .high_words, dst, dst, 0x1B);
                try x64Shuffle(buf, allocator, true, .dwords, dst, dst, 0x4E);
                if (kind.laneBits() == 8) {
                    const hi = try temps.alloc();
                    try x64ShiftImm(buf, allocator, true, .shl, 16, hi, dst, 8);
                    try x64ShiftImm(buf, allocator, true, .shr, 16, dst, dst, 8);
                    try x64PackedBin(buf, allocator, true, .map_0f, 0xEB, dst, dst, hi, temps);
                }
            },
            else => unreachable, // SIMD lane width is always 8, 16, 32, or 64
        } else {
            const ctrl = try temps.alloc();
            try x64VConstU128(buf, allocator, false, ctrl, simdReverseByteIndices(kind), gpr_scratch, temps);
            try x64VexRRR(buf, allocator, .map_0f38, .p66, 0x00, dst, src, ctrl);
        },
        .widen_lo => try x64Widen(buf, allocator, is_v1, dst, src, kind, false, temps),
        .widen_hi => try x64Widen(buf, allocator, is_v1, dst, src, kind, true, temps),
        .pairwise_add_widen => if (is_v1) {
            const lane_bits = kind.laneBits();
            const container_bits = lane_bits * 2;
            const odd = try temps.alloc();
            try x64ShiftImm(buf, allocator, true, .shl, container_bits, dst, src, lane_bits);
            if (kind.isSigned()) {
                try x64ShiftImm(buf, allocator, true, .sar, container_bits, dst, dst, lane_bits);
                try x64ShiftImm(buf, allocator, true, .sar, container_bits, odd, src, lane_bits);
            } else {
                try x64ShiftImm(buf, allocator, true, .shr, container_bits, dst, dst, lane_bits);
                try x64ShiftImm(buf, allocator, true, .shr, container_bits, odd, src, lane_bits);
            }
            try x64PackedBin(buf, allocator, true, .map_0f, x64PackedOpcode(dst_kind, 0, 0xFD, 0xFE, 0), dst, dst, odd, temps);
        } else {
            const hi = try temps.alloc();
            try x64Widen(buf, allocator, false, dst, src, kind, false, temps);
            try x64Widen(buf, allocator, false, hi, src, kind, true, temps);
            try x64VexRRR(buf, allocator, .map_0f38, .p66, if (dst_kind.laneBits() == 16) 0x01 else 0x02, dst, dst, hi);
        },
        .fneg => {
            const mask = try temps.alloc();
            const sign_bits: u64 = if (kind == .f64x2) 0x8000_0000_0000_0000 else 0x8000_0000;
            try x64VConstU128(buf, allocator, is_v1, mask, simdSplatBits(kind, sign_bits), gpr_scratch, temps);
            try x64PackedBinPrefix(buf, allocator, is_v1, .map_0f, x64FloatPrefix(kind), 0x57, dst, src, mask, temps);
        },
        .fabs => {
            const mask = try temps.alloc();
            const abs_bits: u64 = if (kind == .f64x2) 0x7fff_ffff_ffff_ffff else 0x7fff_ffff;
            try x64VConstU128(buf, allocator, is_v1, mask, simdSplatBits(kind, abs_bits), gpr_scratch, temps);
            try x64PackedBinPrefix(buf, allocator, is_v1, .map_0f, x64FloatPrefix(kind), 0x54, dst, src, mask, temps);
        },
        .fsqrt => {
            const pfx = x64FloatPrefix(kind);
            if (is_v1) {
                try x64SseRR(buf, allocator, .map_0f, pfx, 0x51, dst, src);
            } else {
                try x64VexRR(buf, allocator, .map_0f, pfx, 0x51, dst, src);
            }
        },
    }
}

/// Emit `vbit_select(dst, mask, on_true, on_false)` on x86-64.
pub fn x64VBitSelect(buf: *std.ArrayList(u8), allocator: Allocator, is_v1: bool, dst: u4, mask: u4, on_true: u4, on_false: u4, temps: *X64TempVecs) Allocator.Error!void {
    const tmp = try temps.alloc();
    try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xDB, dst, mask, on_true, temps);
    try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xDF, tmp, mask, on_false, temps);
    try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xEB, dst, dst, tmp, temps);
}

fn x64GtLanes(buf: *std.ArrayList(u8), allocator: Allocator, is_v1: bool, dst: u4, lhs: u4, rhs: u4, kind: SimdKind, gpr_scratch: u4, temps: *X64TempVecs) Allocator.Error!void {
    if (is_v1 and kind.laneBits() == 64) {
        const partial = try temps.alloc();
        try x64PackedBin(buf, allocator, true, .map_0f, 0x76, dst, lhs, rhs, temps);
        try x64PackedBin(buf, allocator, true, .map_0f, 0xFB, partial, rhs, lhs, temps);
        try x64PackedBin(buf, allocator, true, .map_0f, 0xDB, dst, dst, partial, temps);
        if (kind.isSigned()) {
            try x64PackedBin(buf, allocator, true, .map_0f, 0x66, partial, lhs, rhs, temps);
        } else {
            const bias = try temps.alloc();
            try x64VConstU128(buf, allocator, true, bias, simdSplatBits(.u64x2, @as(u64, 1) << 63), gpr_scratch, temps);
            try x64PackedBin(buf, allocator, true, .map_0f, 0xEF, partial, lhs, bias, temps);
            try x64PackedBin(buf, allocator, true, .map_0f, 0xEF, bias, bias, rhs, temps);
            try x64PackedBin(buf, allocator, true, .map_0f, 0x66, partial, partial, bias, temps);
        }
        try x64PackedBin(buf, allocator, true, .map_0f, 0xEB, dst, dst, partial, temps);
        try x64Shuffle(buf, allocator, true, .dwords, dst, dst, 0xF5);
        return;
    }
    const cmap: VexMap = if (kind.laneBits() == 64) .map_0f38 else .map_0f;
    if (kind.isSigned()) {
        try x64PackedBin(buf, allocator, is_v1, cmap, x64PackedOpcode(kind, 0x64, 0x65, 0x66, 0x37), dst, lhs, rhs, temps);
    } else {
        const sign = try temps.alloc();
        const biased_rhs = try temps.alloc();
        try x64PackedBin(buf, allocator, is_v1, .map_0f, 0x76, sign, lhs, lhs, temps);
        if (kind.laneBits() == 8) {
            inline for (0..7) |_| {
                try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xFC, sign, sign, sign, temps);
            }
        } else {
            try x64ShiftImm(buf, allocator, is_v1, .shl, kind.laneBits(), sign, sign, @intCast(kind.laneBits() - 1));
        }
        try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xEF, dst, lhs, sign, temps);
        try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xEF, biased_rhs, rhs, sign, temps);
        try x64PackedBin(buf, allocator, is_v1, cmap, x64PackedOpcode(kind, 0x64, 0x65, 0x66, 0x37), dst, dst, biased_rhs, temps);
    }
}

/// Emit `vbinop` on x86-64 (multi-instruction ops have early-clobber `dst`; `x64PackedBin`-lowered variants allow `dst` to alias `lhs`/`rhs`).
pub fn x64VBinop(
    buf: *std.ArrayList(u8),
    allocator: Allocator,
    is_v1: bool,
    op: MachIR.SimdBinaryOp,
    dst: u4,
    lhs: u4,
    rhs: u4,
    kind: SimdKind,
    dst_kind: SimdKind,
    gpr_scratch: u4,
    temps: *X64TempVecs,
) Allocator.Error!void {
    switch (op) {
        .add_wrap => try x64PackedBin(buf, allocator, is_v1, .map_0f, x64PackedOpcode(kind, 0xFC, 0xFD, 0xFE, 0xD4), dst, lhs, rhs, temps),
        .sub_wrap => try x64PackedBin(buf, allocator, is_v1, .map_0f, x64PackedOpcode(kind, 0xF8, 0xF9, 0xFA, 0xFB), dst, lhs, rhs, temps),
        .add_sat => try x64PackedBin(buf, allocator, is_v1, .map_0f, if (kind.isSigned()) x64PackedOpcode(kind, 0xEC, 0xED, 0, 0) else x64PackedOpcode(kind, 0xDC, 0xDD, 0, 0), dst, lhs, rhs, temps),
        .sub_sat => try x64PackedBin(buf, allocator, is_v1, .map_0f, if (kind.isSigned()) x64PackedOpcode(kind, 0xE8, 0xE9, 0, 0) else x64PackedOpcode(kind, 0xD8, 0xD9, 0, 0), dst, lhs, rhs, temps),
        .min, .max => {
            const is_max = op == .max;
            if (is_v1 and kind != .u8x16 and kind != .i16x8) {
                switch (kind) {
                    .u16x8 => {
                        const excess = try temps.alloc();
                        try x64PackedBin(buf, allocator, true, .map_0f, 0xD9, excess, lhs, rhs, temps);
                        try x64PackedBin(buf, allocator, true, .map_0f, if (is_max) 0xFD else 0xF9, dst, if (is_max) rhs else lhs, excess, temps);
                    },
                    .i8x16 => {
                        const bias = try temps.alloc();
                        const brhs = try temps.alloc();
                        try x64VConstU128(buf, allocator, true, bias, simdSplatBits(.u8x16, 0x80), gpr_scratch, temps);
                        try x64PackedBin(buf, allocator, true, .map_0f, 0xEF, dst, lhs, bias, temps);
                        try x64PackedBin(buf, allocator, true, .map_0f, 0xEF, brhs, rhs, bias, temps);
                        try x64PackedBin(buf, allocator, true, .map_0f, if (is_max) 0xDE else 0xDA, dst, dst, brhs, temps);
                        try x64PackedBin(buf, allocator, true, .map_0f, 0xEF, dst, dst, bias, temps);
                    },
                    .u32x4, .i32x4, .u64x2, .i64x2 => {
                        const greater = try temps.alloc();
                        try x64GtLanes(buf, allocator, true, greater, lhs, rhs, kind, gpr_scratch, temps);
                        try x64VBitSelect(buf, allocator, true, dst, greater, if (is_max) lhs else rhs, if (is_max) rhs else lhs, temps);
                    },
                    .u8x16, .i16x8 => unreachable, // handled by direct SSE2 path below
                    .f32x4, .f64x2 => unreachable, // integer min/max is not invoked on float SIMD kinds
                }
            } else {
                const map: VexMap = switch (kind) {
                    .u8x16, .i16x8 => .map_0f,
                    .i8x16, .u16x8, .u32x4, .i32x4, .u64x2, .i64x2 => .map_0f38,
                    .f32x4, .f64x2 => unreachable, // integer min/max is not invoked on float SIMD kinds
                };
                const opcode: u8 = switch (kind) {
                    .u8x16 => if (is_max) 0xDE else 0xDA,
                    .i8x16 => if (is_max) 0x3C else 0x38,
                    .u16x8 => if (is_max) 0x3E else 0x3A,
                    .i16x8 => if (is_max) 0xEE else 0xEA,
                    .u32x4 => if (is_max) 0x3F else 0x3B,
                    .i32x4 => if (is_max) 0x3D else 0x39,
                    .u64x2, .i64x2 => unreachable, // 64-bit min/max decomposed in LirToMach
                    .f32x4, .f64x2 => unreachable, // integer min/max is not invoked on float SIMD kinds
                };
                try x64PackedBin(buf, allocator, is_v1, map, opcode, dst, lhs, rhs, temps);
            }
        },
        .abs_diff => {
            const tmp = try temps.alloc();
            const opcode = x64PackedOpcode(kind, 0xD8, 0xD9, 0, 0);
            try x64PackedBin(buf, allocator, is_v1, .map_0f, opcode, dst, lhs, rhs, temps);
            try x64PackedBin(buf, allocator, is_v1, .map_0f, opcode, tmp, rhs, lhs, temps);
            try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xEB, dst, dst, tmp, temps);
        },
        .avg_rounded => try x64PackedBin(buf, allocator, is_v1, .map_0f, x64PackedOpcode(kind, 0xE0, 0xE3, 0, 0), dst, lhs, rhs, temps),
        .and_ => try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xDB, dst, lhs, rhs, temps),
        .or_ => try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xEB, dst, lhs, rhs, temps),
        .xor_ => try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xEF, dst, lhs, rhs, temps),
        .eq_lanes => if (is_v1 and kind.laneBits() == 64) {
            const swapped = try temps.alloc();
            try x64PackedBin(buf, allocator, true, .map_0f, 0x76, dst, lhs, rhs, temps);
            try x64Shuffle(buf, allocator, true, .dwords, swapped, dst, 0xB1);
            try x64PackedBin(buf, allocator, true, .map_0f, 0xDB, dst, dst, swapped, temps);
        } else {
            const cmap: VexMap = if (kind.laneBits() == 64) .map_0f38 else .map_0f;
            try x64PackedBin(buf, allocator, is_v1, cmap, x64PackedOpcode(kind, 0x74, 0x75, 0x76, 0x29), dst, lhs, rhs, temps);
        },
        .gt_lanes => try x64GtLanes(buf, allocator, is_v1, dst, lhs, rhs, kind, gpr_scratch, temps),
        .gte_lanes => {
            try x64GtLanes(buf, allocator, is_v1, dst, rhs, lhs, kind, gpr_scratch, temps);
            const ones = try temps.alloc();
            try x64PackedBin(buf, allocator, is_v1, .map_0f, 0x76, ones, dst, dst, temps);
            try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xEF, dst, dst, ones, temps);
        },
        .interleave_lo => try x64PackedBin(buf, allocator, is_v1, .map_0f, x64PackedOpcode(kind, 0x60, 0x61, 0x62, 0x6C), dst, lhs, rhs, temps),
        .interleave_hi => try x64PackedBin(buf, allocator, is_v1, .map_0f, x64PackedOpcode(kind, 0x68, 0x69, 0x6A, 0x6D), dst, lhs, rhs, temps),
        .even_lanes, .odd_lanes => {
            const odd = op == .odd_lanes;
            if (is_v1) {
                switch (kind.laneBits()) {
                    64 => try x64PackedBin(buf, allocator, true, .map_0f, if (odd) 0x6D else 0x6C, dst, lhs, rhs, temps),
                    32 => {
                        const rlanes = try temps.alloc();
                        const sel: u8 = if (odd) 0x0D else 0x08;
                        try x64Shuffle(buf, allocator, true, .dwords, dst, lhs, sel);
                        try x64Shuffle(buf, allocator, true, .dwords, rlanes, rhs, sel);
                        try x64PackedBin(buf, allocator, true, .map_0f, 0x6C, dst, dst, rlanes, temps);
                    },
                    16, 8 => {
                        const rlanes = try temps.alloc();
                        const lb = kind.laneBits();
                        const cb = lb * 2;
                        if (odd) {
                            try x64ShiftImm(buf, allocator, true, .sar, cb, dst, lhs, lb);
                            try x64ShiftImm(buf, allocator, true, .sar, cb, rlanes, rhs, lb);
                        } else {
                            try x64ShiftImm(buf, allocator, true, .shl, cb, dst, lhs, lb);
                            try x64ShiftImm(buf, allocator, true, .sar, cb, dst, dst, lb);
                            try x64ShiftImm(buf, allocator, true, .shl, cb, rlanes, rhs, lb);
                            try x64ShiftImm(buf, allocator, true, .sar, cb, rlanes, rlanes, lb);
                        }
                        try x64PackedBin(buf, allocator, true, .map_0f, if (lb == 8) 0x63 else 0x6B, dst, dst, rlanes, temps);
                    },
                    else => unreachable, // SIMD lane width is always 8, 16, 32, or 64
                }
            } else {
                const ctrl = try temps.alloc();
                const tmp = try temps.alloc();
                try x64VConstU128(buf, allocator, false, ctrl, simdParityByteIndices(kind, odd, false), gpr_scratch, temps);
                try x64VexRRR(buf, allocator, .map_0f38, .p66, 0x00, dst, lhs, ctrl);
                try x64VConstU128(buf, allocator, false, ctrl, simdParityByteIndices(kind, odd, true), gpr_scratch, temps);
                try x64VexRRR(buf, allocator, .map_0f38, .p66, 0x00, tmp, rhs, ctrl);
                try x64PackedBin(buf, allocator, false, .map_0f, 0xEB, dst, dst, tmp, temps);
            }
        },
        .mul_wrap => if (is_v1 and kind.laneBits() == 32) {
            const ol = try temps.alloc();
            const or_ = try temps.alloc();
            try x64PackedBin(buf, allocator, true, .map_0f, 0xF4, dst, lhs, rhs, temps);
            try x64ShiftImm(buf, allocator, true, .shr, 64, ol, lhs, 32);
            try x64ShiftImm(buf, allocator, true, .shr, 64, or_, rhs, 32);
            try x64PackedBin(buf, allocator, true, .map_0f, 0xF4, ol, ol, or_, temps);
            try x64Shuffle(buf, allocator, true, .dwords, dst, dst, 0x08);
            try x64Shuffle(buf, allocator, true, .dwords, ol, ol, 0x08);
            try x64PackedBin(buf, allocator, true, .map_0f, 0x62, dst, dst, ol, temps);
        } else {
            const map: VexMap = if (kind.laneBits() == 32) .map_0f38 else .map_0f;
            try x64PackedBin(buf, allocator, is_v1, map, x64PackedOpcode(kind, 0, 0xD5, 0x40, 0), dst, lhs, rhs, temps);
        },
        .mul_high => try x64PackedBin(buf, allocator, is_v1, .map_0f, if (kind.isSigned()) 0xE5 else 0xE4, dst, lhs, rhs, temps),
        .mul_q15_sat => if (is_v1) {
            const upper = try temps.alloc();
            const hi_h = try temps.alloc();
            try x64PackedBin(buf, allocator, true, .map_0f, 0xE5, hi_h, lhs, rhs, temps);
            try x64PackedBin(buf, allocator, true, .map_0f, 0xD5, dst, lhs, rhs, temps);
            try x64PackedBin(buf, allocator, true, .map_0f, 0x69, upper, dst, hi_h, temps);
            try x64PackedBin(buf, allocator, true, .map_0f, 0x61, dst, dst, hi_h, temps);
            try x64VConstU128(buf, allocator, true, hi_h, simdSplatBits(.i32x4, 0x4000), gpr_scratch, temps);
            try x64PackedBin(buf, allocator, true, .map_0f, 0xFE, dst, dst, hi_h, temps);
            try x64PackedBin(buf, allocator, true, .map_0f, 0xFE, upper, upper, hi_h, temps);
            try x64ShiftImm(buf, allocator, true, .sar, 32, dst, dst, 15);
            try x64ShiftImm(buf, allocator, true, .sar, 32, upper, upper, 15);
            try x64PackedBin(buf, allocator, true, .map_0f, 0x6B, dst, dst, upper, temps);
        } else {
            try x64VexRRR(buf, allocator, .map_0f38, .p66, 0x0B, dst, lhs, rhs);
            const min_v = try temps.alloc();
            const corner = try temps.alloc();
            try x64PackedBin(buf, allocator, false, .map_0f, 0x75, min_v, lhs, lhs, temps);
            try x64ShiftImm(buf, allocator, false, .shl, 16, min_v, min_v, 15);
            try x64PackedBin(buf, allocator, false, .map_0f, 0x75, corner, lhs, min_v, temps);
            try x64PackedBin(buf, allocator, false, .map_0f, 0x75, min_v, rhs, min_v, temps);
            try x64PackedBin(buf, allocator, false, .map_0f, 0xDB, corner, corner, min_v, temps);
            try x64PackedBin(buf, allocator, false, .map_0f, 0xFD, dst, dst, corner, temps);
        },
        .mul_wide_lo, .mul_wide_hi => {
            const high = op == .mul_wide_hi;
            if (kind.laneBits() == 32) {
                if (is_v1) {
                    const sel: u8 = if (high) 0xFA else 0x50;
                    const srhs = try temps.alloc();
                    if (!kind.isSigned()) {
                        try x64Shuffle(buf, allocator, true, .dwords, dst, lhs, sel);
                        try x64Shuffle(buf, allocator, true, .dwords, srhs, rhs, sel);
                        try x64PackedBin(buf, allocator, true, .map_0f, 0xF4, dst, dst, srhs, temps);
                    } else {
                        const corr = try temps.alloc();
                        try x64SignMask(buf, allocator, true, corr, lhs, 32, temps);
                        try x64PackedBin(buf, allocator, true, .map_0f, 0xDB, corr, corr, rhs, temps);
                        try x64SignMask(buf, allocator, true, srhs, rhs, 32, temps);
                        try x64PackedBin(buf, allocator, true, .map_0f, 0xDB, srhs, srhs, lhs, temps);
                        try x64PackedBin(buf, allocator, true, .map_0f, 0xFE, corr, corr, srhs, temps);
                        try x64Shuffle(buf, allocator, true, .dwords, dst, lhs, sel);
                        try x64Shuffle(buf, allocator, true, .dwords, srhs, rhs, sel);
                        try x64PackedBin(buf, allocator, true, .map_0f, 0xF4, dst, dst, srhs, temps);
                        try x64Shuffle(buf, allocator, true, .dwords, corr, corr, sel);
                        try x64ShiftImm(buf, allocator, true, .shl, 64, corr, corr, 32);
                        try x64PackedBin(buf, allocator, true, .map_0f, 0xFB, dst, dst, corr, temps);
                    }
                } else {
                    const ol = try temps.alloc();
                    const or_ = try temps.alloc();
                    try x64VexRRI(buf, allocator, .map_0f, .p66, 0x70, ol, lhs, 0xF5);
                    try x64VexRRI(buf, allocator, .map_0f, .p66, 0x70, or_, rhs, 0xF5);
                    if (kind.isSigned()) {
                        try x64VexRRR(buf, allocator, .map_0f38, .p66, 0x28, dst, lhs, rhs);
                        try x64VexRRR(buf, allocator, .map_0f38, .p66, 0x28, ol, ol, or_);
                    } else {
                        try x64PackedBin(buf, allocator, false, .map_0f, 0xF4, dst, lhs, rhs, temps);
                        try x64PackedBin(buf, allocator, false, .map_0f, 0xF4, ol, ol, or_, temps);
                    }
                    try x64PackedBin(buf, allocator, false, .map_0f, if (high) 0x6D else 0x6C, dst, dst, ol, temps);
                }
            } else if (is_v1 and kind.laneBits() == 16) {
                const hi_h = try temps.alloc();
                try x64PackedBin(buf, allocator, true, .map_0f, if (kind.isSigned()) 0xE5 else 0xE4, hi_h, lhs, rhs, temps);
                try x64PackedBin(buf, allocator, true, .map_0f, 0xD5, dst, lhs, rhs, temps);
                try x64PackedBin(buf, allocator, true, .map_0f, if (high) 0x69 else 0x61, dst, dst, hi_h, temps);
            } else {
                const wrhs = try temps.alloc();
                try x64Widen(buf, allocator, is_v1, dst, lhs, kind, high, temps);
                try x64Widen(buf, allocator, is_v1, wrhs, rhs, kind, high, temps);
                const map: VexMap = if (dst_kind.laneBits() == 32) .map_0f38 else .map_0f;
                try x64PackedBin(buf, allocator, is_v1, map, x64PackedOpcode(dst_kind, 0, 0xD5, 0x40, 0), dst, dst, wrhs, temps);
            }
        },
        .dot_pairs => try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xF5, dst, lhs, rhs, temps),
        .dot_pairs_sat => if (is_v1) {
            const ol = try temps.alloc();
            const rb = try temps.alloc();
            try x64VConstU128(buf, allocator, true, rb, simdSplatBits(.u16x8, 0xFF), gpr_scratch, temps);
            try x64PackedBin(buf, allocator, true, .map_0f, 0xDB, dst, lhs, rb, temps);
            try x64ShiftImm(buf, allocator, true, .shr, 16, ol, lhs, 8);
            try x64ShiftImm(buf, allocator, true, .shl, 16, rb, rhs, 8);
            try x64ShiftImm(buf, allocator, true, .sar, 16, rb, rb, 8);
            try x64PackedBin(buf, allocator, true, .map_0f, 0xD5, dst, dst, rb, temps);
            try x64ShiftImm(buf, allocator, true, .sar, 16, rb, rhs, 8);
            try x64PackedBin(buf, allocator, true, .map_0f, 0xD5, ol, ol, rb, temps);
            try x64PackedBin(buf, allocator, true, .map_0f, 0xED, dst, dst, ol, temps);
        } else {
            try x64PackedBin(buf, allocator, false, .map_0f38, 0x04, dst, lhs, rhs, temps);
        },
        .sad => try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xF6, dst, lhs, rhs, temps),
        .narrow_wrap => if (is_v1) {
            try x64NarrowWrapBaseline(buf, allocator, dst, lhs, rhs, kind, gpr_scratch, temps);
        } else {
            const ctrl = try temps.alloc();
            const hi = try temps.alloc();
            try x64VConstU128(buf, allocator, false, ctrl, simdNarrowByteIndices(kind, dst_kind, false), gpr_scratch, temps);
            try x64VexRRR(buf, allocator, .map_0f38, .p66, 0x00, dst, lhs, ctrl);
            try x64VConstU128(buf, allocator, false, ctrl, simdNarrowByteIndices(kind, dst_kind, true), gpr_scratch, temps);
            try x64VexRRR(buf, allocator, .map_0f38, .p66, 0x00, hi, rhs, ctrl);
            try x64PackedBin(buf, allocator, false, .map_0f, 0xEB, dst, dst, hi, temps);
        },
        .narrow_sat => if (is_v1 and !(kind.isSigned() and (dst_kind.isSigned() or dst_kind.laneBits() == 8))) {
            const crhs = try temps.alloc();
            const tmp = try temps.alloc();
            const zero_r = try temps.alloc();
            try x64PackedBin(buf, allocator, true, .map_0f, 0xEF, zero_r, zero_r, zero_r, temps);
            const max_bits: u7 = dst_kind.laneBits() - @intFromBool(dst_kind.isSigned());
            // Clamp lhs -> dst, rhs -> crhs
            inline for (.{ .{ dst, lhs }, .{ crhs, rhs } }) |pair| {
                const out_r = pair[0];
                const in_r = pair[1];
                var v_r = in_r;
                if (kind.isSigned()) {
                    try x64SignMask(buf, allocator, true, out_r, in_r, kind.laneBits(), temps);
                    try x64PackedBin(buf, allocator, true, .map_0f, 0xDF, out_r, out_r, in_r, temps);
                    v_r = out_r;
                }
                try x64ShiftImm(buf, allocator, true, .shr, kind.laneBits(), tmp, v_r, max_bits);
                try x64PackedBin(buf, allocator, true, .map_0f, x64PackedOpcode(kind, 0, 0x65, 0x66, 0), tmp, tmp, zero_r, temps);
                try x64PackedBin(buf, allocator, true, .map_0f, 0xEB, out_r, v_r, tmp, temps);
                if (dst_kind.isSigned()) {
                    try x64VConstU128(buf, allocator, true, tmp, simdSplatBits(kind, (@as(u64, 1) << @intCast(max_bits)) - 1), gpr_scratch, temps);
                    try x64PackedBin(buf, allocator, true, .map_0f, 0xDB, out_r, out_r, tmp, temps);
                }
            }
            try x64NarrowWrapBaseline(buf, allocator, dst, dst, crhs, kind, gpr_scratch, temps);
        } else {
            var plhs = lhs;
            var prhs = rhs;
            if (!kind.isSigned()) {
                const max_v = try temps.alloc();
                const clhs = try temps.alloc();
                const crhs = try temps.alloc();
                const max_val: i64 = if (dst_kind.laneBits() == 8) 0xFF else 0xFFFF;
                try pushX64(buf, allocator, x64_enc.movImm64(gpr_scratch, @bitCast(max_val)));
                try x64VSplat(buf, allocator, is_v1, max_v, gpr_scratch, kind);
                const min_op: u8 = if (kind.laneBits() == 16) 0x3A else 0x3B;
                try x64PackedBin(buf, allocator, is_v1, .map_0f38, min_op, clhs, lhs, max_v, temps);
                try x64PackedBin(buf, allocator, is_v1, .map_0f38, min_op, crhs, rhs, max_v, temps);
                plhs = clhs;
                prhs = crhs;
            }
            const map: VexMap = if (kind.laneBits() == 32 and !dst_kind.isSigned()) .map_0f38 else .map_0f;
            const opcode: u8 = if (dst_kind.isSigned())
                (if (dst_kind.laneBits() == 8) 0x63 else 0x6B)
            else if (dst_kind.laneBits() == 8)
                0x67
            else
                0x2B;
            try x64PackedBin(buf, allocator, is_v1, map, opcode, dst, plhs, prhs, temps);
        },
        .table_lookup => {
            std.debug.assert(!is_v1); // v1 table_lookup lowered via memory gather in LirToMach
            const fixup = try temps.alloc();
            try pushX64(buf, allocator, x64_enc.movImm64(gpr_scratch, 0x70));
            try x64VSplat(buf, allocator, false, fixup, gpr_scratch, .u8x16);
            try x64PackedBin(buf, allocator, false, .map_0f, 0xDC, fixup, rhs, fixup, temps);
            try x64VexRRR(buf, allocator, .map_0f38, .p66, 0x00, dst, lhs, fixup);
        },
        .clmul_lo, .clmul_hi => {
            std.debug.assert(!is_v1); // v1 clmul lowered via scalar loop in LirToMach
            try x64VexRRRI(buf, allocator, .map_0f3a, .p66, 0x44, dst, lhs, rhs, if (op == .clmul_hi) 0x11 else 0x00);
        },
        .fadd => try x64PackedBinPrefix(buf, allocator, is_v1, .map_0f, x64FloatPrefix(kind), 0x58, dst, lhs, rhs, temps),
        .fsub => try x64PackedBinPrefix(buf, allocator, is_v1, .map_0f, x64FloatPrefix(kind), 0x5C, dst, lhs, rhs, temps),
        .fmul => try x64PackedBinPrefix(buf, allocator, is_v1, .map_0f, x64FloatPrefix(kind), 0x59, dst, lhs, rhs, temps),
        .fdiv => try x64PackedBinPrefix(buf, allocator, is_v1, .map_0f, x64FloatPrefix(kind), 0x5E, dst, lhs, rhs, temps),
    }
}

/// Emit `vext_imm(dst, lhs, rhs, shift)` on x86-64 (`VPALIGNR` or SSE2 shift+OR).
pub fn x64VExtImm(buf: *std.ArrayList(u8), allocator: Allocator, is_v1: bool, dst: u4, lhs: u4, rhs: u4, shift: u4, temps: *X64TempVecs) Allocator.Error!void {
    if (is_v1) {
        const hi = try temps.alloc();
        try x64ShiftImm(buf, allocator, true, .shr_bytes, 0, dst, lhs, shift);
        try x64ShiftImm(buf, allocator, true, .shl_bytes, 0, hi, rhs, 16 - @as(u8, shift));
        try x64PackedBin(buf, allocator, true, .map_0f, 0xEB, dst, dst, hi, temps);
    } else {
        try x64VexRRRI(buf, allocator, .map_0f3a, .p66, 0x0F, dst, rhs, lhs, shift);
    }
}

/// Emit `vshift(op, dst, vec, count_gpr, kind)` on x86-64.
pub fn x64VShift(
    buf: *std.ArrayList(u8),
    allocator: Allocator,
    is_v1: bool,
    op: MachIR.SimdShiftOp,
    dst: u4,
    vec: u4,
    count_gpr: u4,
    kind: SimdKind,
    gpr_scratch: u4,
    temps: *X64TempVecs,
) Allocator.Error!void {
    try pushX64(buf, allocator, x64_enc.movImm64(gpr_scratch, @intCast(kind.laneBits() - 1)));
    try pushX64(buf, allocator, x64_enc.andRR(gpr_scratch, count_gpr));
    const counts = try temps.alloc();
    try x64MovVecFromGpr(buf, allocator, counts, gpr_scratch, true);

    if (kind.laneBits() == 8) {
        if (op == .shr_wrap and kind.isSigned()) {
            const lo = try temps.alloc();
            const hi = try temps.alloc();
            try x64Widen(buf, allocator, is_v1, lo, vec, .i8x16, false, temps);
            try x64Widen(buf, allocator, is_v1, hi, vec, .i8x16, true, temps);
            try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xE1, lo, lo, counts, temps);
            try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xE1, hi, hi, counts, temps);
            try x64PackedBin(buf, allocator, is_v1, .map_0f, 0x63, dst, lo, hi, temps);
        } else {
            try x64PackedBin(buf, allocator, is_v1, .map_0f, if (op == .shl_wrap) 0xF1 else 0xD1, dst, vec, counts, temps);
            // Build per-byte mask `0xFF << count` or `0xFF >> count` using `vsplat` + shift via counts in XMM
            const mask_v = try temps.alloc();
            try x64VConstU128(buf, allocator, is_v1, mask_v, simdSplatBits(.u16x8, 0x00FF), gpr_scratch, temps);
            try x64PackedBin(buf, allocator, is_v1, .map_0f, if (op == .shl_wrap) 0xF1 else 0xD1, mask_v, mask_v, counts, temps);
            // Duplicate low byte of each u16 lane into both bytes (`low | (low << 8)`):
            const hi_m = try temps.alloc();
            try x64VConstU128(buf, allocator, is_v1, hi_m, simdSplatBits(.u16x8, 0x00FF), gpr_scratch, temps);
            try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xDB, mask_v, mask_v, hi_m, temps);
            try x64ShiftImm(buf, allocator, is_v1, .shl, 16, hi_m, mask_v, 8);
            try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xEB, mask_v, mask_v, hi_m, temps);
            try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xDB, dst, dst, mask_v, temps);
        }
    } else if (op == .shr_wrap and kind.isSigned() and kind.laneBits() == 64) {
        const sign = try temps.alloc();
        try x64SignMask(buf, allocator, is_v1, sign, vec, 64, temps);
        try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xD3, dst, vec, counts, temps);
        // `inv = 64 - count_masked`: negate gpr_scratch and add 64
        try pushX64(buf, allocator, x64_enc.negR(gpr_scratch));
        try pushX64(buf, allocator, x64_enc.addImm32(gpr_scratch, 64));
        try x64MovVecFromGpr(buf, allocator, counts, gpr_scratch, true);
        try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xF3, sign, sign, counts, temps);
        try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xEB, dst, dst, sign, temps);
    } else {
        const opcode = if (op == .shl_wrap)
            x64PackedOpcode(kind, 0, 0xF1, 0xF2, 0xF3)
        else if (op == .shr_wrap and kind.isSigned())
            x64PackedOpcode(kind, 0, 0xE1, 0xE2, 0)
        else
            x64PackedOpcode(kind, 0, 0xD1, 0xD2, 0xD3);
        try x64PackedBin(buf, allocator, is_v1, .map_0f, opcode, dst, vec, counts, temps);
    }
}

/// Emit `vbitmask(dst_gpr, src_vec, kind)` on x86-64.
pub fn x64VBitmask(
    buf: *std.ArrayList(u8),
    allocator: Allocator,
    is_v1: bool,
    dst: u4,
    src: u4,
    kind: SimdKind,
    gpr_scratch: u4,
    temps: *X64TempVecs,
) Allocator.Error!void {
    if (kind.laneBits() == 16 and is_v1) {
        const packed_w = try temps.alloc();
        try x64PackedBin(buf, allocator, true, .map_0f, 0x63, packed_w, src, src, temps);
        try x64PackedMoveMask(buf, allocator, dst, packed_w, 8);
        try pushX64(buf, allocator, x64_enc.movImm64(gpr_scratch, 0xFF));
        try pushX64(buf, allocator, x64_enc.andRR(dst, gpr_scratch));
        return;
    }
    try x64PackedMoveMask(buf, allocator, dst, src, kind.laneBits());
    if (kind.laneBits() == 16) {
        try pushX64(buf, allocator, x64_enc.movImm64(gpr_scratch, 0xAAAA));
        try x64Pext(buf, allocator, dst, dst, gpr_scratch);
    }
}

/// Emit `vsum_lanes(dst_gpr, src_vec, kind)` on x86-64.
pub fn x64VSumLanes(
    buf: *std.ArrayList(u8),
    allocator: Allocator,
    is_v1: bool,
    dst: u4,
    src: u4,
    kind: SimdKind,
    gpr_scratch: u4,
    temps: *X64TempVecs,
) Allocator.Error!void {
    if (kind.laneBits() <= 16 and is_v1) {
        const sums = try temps.alloc();
        const other = try temps.alloc();
        switch (kind) {
            .u8x16, .i8x16 => {
                try x64PackedBin(buf, allocator, true, .map_0f, 0xEF, other, other, other, temps);
                if (kind == .i8x16) {
                    const bias = try temps.alloc();
                    try x64VConstU128(buf, allocator, true, bias, simdSplatBits(.u8x16, 0x80), gpr_scratch, temps);
                    try x64PackedBin(buf, allocator, true, .map_0f, 0xEF, sums, src, bias, temps);
                    try x64PackedBin(buf, allocator, true, .map_0f, 0xF6, sums, sums, other, temps);
                } else {
                    try x64PackedBin(buf, allocator, true, .map_0f, 0xF6, sums, src, other, temps);
                }
                try x64Shuffle(buf, allocator, true, .dwords, other, sums, 0x4E);
                try x64PackedBin(buf, allocator, true, .map_0f, 0xD4, sums, sums, other, temps);
                try x64MovGprFromVec(buf, allocator, dst, sums, true);
                if (kind == .i8x16) try pushX64(buf, allocator, x64_enc.subImm32(dst, 16 * 128));
                return;
            },
            .u16x8 => {
                try x64Widen(buf, allocator, true, sums, src, .u16x8, false, temps);
                try x64Widen(buf, allocator, true, other, src, .u16x8, true, temps);
                try x64PackedBin(buf, allocator, true, .map_0f, 0xFE, sums, sums, other, temps);
            },
            .i16x8 => {
                try x64VConstU128(buf, allocator, true, other, simdSplatBits(.i16x8, 1), gpr_scratch, temps);
                try x64PackedBin(buf, allocator, true, .map_0f, 0xF5, sums, src, other, temps);
            },
            .u32x4, .i32x4, .u64x2, .i64x2, .f32x4, .f64x2 => unreachable, // branch requires integer laneBits <= 16
        }
        try x64Shuffle(buf, allocator, true, .dwords, other, sums, 0x4E);
        try x64PackedBin(buf, allocator, true, .map_0f, 0xFE, sums, sums, other, temps);
        try x64Shuffle(buf, allocator, true, .dwords, other, sums, 0xB1);
        try x64PackedBin(buf, allocator, true, .map_0f, 0xFE, sums, sums, other, temps);
        try x64MovGprFromVec(buf, allocator, dst, sums, false);
        return;
    }
    if (kind.laneBits() <= 16) {
        const pairs = try temps.alloc();
        const hi = try temps.alloc();
        try x64Widen(buf, allocator, false, pairs, src, kind, false, temps);
        try x64Widen(buf, allocator, false, hi, src, kind, true, temps);
        const hop: u8 = if (kind.laneBits() == 8) 0x01 else 0x02;
        try x64VexRRR(buf, allocator, .map_0f38, .p66, hop, pairs, pairs, hi);
        try x64VexRRR(buf, allocator, .map_0f38, .p66, hop, pairs, pairs, pairs);
        try x64VexRRR(buf, allocator, .map_0f38, .p66, hop, pairs, pairs, pairs);
        if (kind.laneBits() == 8) {
            try x64VexRRR(buf, allocator, .map_0f38, .p66, hop, pairs, pairs, pairs);
        }
        try x64MovGprFromVec(buf, allocator, dst, pairs, false);
        if (kind == .i8x16) {
            try pushX64(buf, allocator, x64_enc.movsx16To64(dst, dst));
        } else if (kind == .u8x16) {
            try pushX64(buf, allocator, x64_enc.movImm64(gpr_scratch, 0xFFFF));
            try pushX64(buf, allocator, x64_enc.andRR(dst, gpr_scratch));
        }
    } else if (kind.laneBits() == 32) {
        const lo = try temps.alloc();
        const hi = try temps.alloc();
        try x64Widen(buf, allocator, is_v1, lo, src, kind, false, temps);
        try x64Widen(buf, allocator, is_v1, hi, src, kind, true, temps);
        try x64PackedBin(buf, allocator, is_v1, .map_0f, 0xD4, lo, lo, hi, temps);
        try x64VToU128(buf, allocator, is_v1, dst, gpr_scratch, lo, temps);
        try pushX64(buf, allocator, x64_enc.addRR(dst, gpr_scratch));
    } else {
        try x64VToU128(buf, allocator, is_v1, dst, gpr_scratch, src, temps);
        try pushX64(buf, allocator, x64_enc.addRR(dst, gpr_scratch));
    }
}
