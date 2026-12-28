//! aarch64 (ARM64) instruction encoding.
//!
//! This module provides low-level aarch64 instruction encoding for the dev backend.
//! It generates machine code bytes that can be executed directly on aarch64 processors.
//!
//! Note: All aarch64 instructions are 32 bits (4 bytes) and must be 4-byte aligned.
//!
//! The Emit function is parameterized by the dev-backend `Abi` it emits code for.

const std = @import("std");
const invariant = @import("base").invariant;
const Allocator = std.mem.Allocator;
const Abi = @import("../isa.zig").Abi;
const Registers = @import("Registers.zig");
const RegisterWidth = Registers.RegisterWidth;
const Call = @import("Call.zig");

const Relocation = @import("../Relocation.zig").Relocation;

/// The encoding of `BTI c` (`HINT #34`).
pub const bti_c_instruction: u32 = 0xd503245f;

/// aarch64 instruction emitter for generating machine code.
/// Parameterized by the ABI of the code it emits.
pub fn Emit(comptime machine_abi: Abi) type {
    if (machine_abi.isa() != .aarch64) {
        @compileError("aarch64.Emit requires an aarch64 ABI");
    }

    return struct {
        const Self = @This();

        // Re-export register types so CallBuilder can access them via EmitType
        pub const GeneralReg = Registers.GeneralReg;
        pub const FloatReg = Registers.FloatReg;

        /// The ABI this Emit was instantiated for
        pub const code_abi = machine_abi;

        /// Calling convention constants derived from target (AAPCS64)
        /// Note: aarch64 uses AAPCS64 for all targets, including Windows.
        pub const CC = struct {
            pub const PARAM_REGS = Call.GENERAL_PARAM_REGS;

            pub const FLOAT_PARAM_REGS = Call.FLOAT_PARAM_REGS;

            pub const RETURN_REGS = [_]Registers.GeneralReg{ .X0, .X1 };

            pub const SHADOW_SPACE: u8 = 0; // AAPCS64 has no shadow space

            pub const SCRATCH_REG = Registers.GeneralReg.X9;
            pub const BASE_PTR = Registers.GeneralReg.FP;
            pub const STACK_PTR = Registers.GeneralReg.ZRSP;
            pub const STACK_ALIGNMENT: u32 = 16;

            /// Roc-internal return registers, in order, for results of
            /// compiled-proc calls; a result of several words fills them from
            /// the first.
            pub const ROC_RET_REGS = [_]Registers.GeneralReg{ .X0, .X1, .X2, .X3, .X4, .X5, .X6, .X7, .XR, .X9, .X10, .X11, .X12, .X13, .X14, .X15 };
            /// Callee-saved register that internal procs receiving stack
            /// arguments set to the caller's stack-argument base: deferred
            /// prologues put FP at the bottom of the frame, so incoming
            /// arguments are not at a fixed FP offset.
            pub const CALLER_STACK_ARG_BASE_REG = Registers.GeneralReg.X28;
            /// Offset of the first incoming stack argument from
            /// `CALLER_STACK_ARG_BASE_REG`.
            pub const INCOMING_STACK_ARG_BASE_OFFSET: i32 = 0;
            /// Callee-saved register that holds an entrypoint's result pointer.
            pub const RESULT_PTR_SAVE_REG = Registers.GeneralReg.X19;
            /// Callee-saved register that holds the RocOps pointer.
            pub const ROC_OPS_SAVE_REG = Registers.GeneralReg.X20;
            /// Register that holds an immediate result while it is stored
            /// through the hidden return pointer, which `SCRATCH_REG` holds.
            pub const RET_PTR_COPY_REG = Registers.GeneralReg.X10;

            /// Align a stack size to the platform's required alignment.
            pub fn alignStackSize(size: u32) u32 {
                return (size + STACK_ALIGNMENT - 1) & ~(STACK_ALIGNMENT - 1);
            }
        };

        allocator: std.mem.Allocator,
        buf: std.ArrayList(u8),
        relocs: std.ArrayList(Relocation),

        pub fn init(allocator: std.mem.Allocator) Self {
            return .{
                .allocator = allocator,
                .buf = .empty,
                .relocs = .empty,
            };
        }

        pub fn deinit(self: *Self) void {
            self.buf.deinit(self.allocator);
            self.relocs.deinit(self.allocator);
        }

        /// Emit a 32-bit instruction (little-endian)
        pub fn emit32(self: *Self, inst: u32) Allocator.Error!void {
            try self.buf.appendSlice(self.allocator, &@as([4]u8, @bitCast(inst)));
        }

        // Movement instructions

        /// MOV reg, reg (register to register)
        /// For normal registers: ORR Xd, XZR, Xm
        /// For SP as source: ADD Xd, SP, #0 (since ORR treats reg 31 as XZR, not SP)
        pub fn movRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg) Allocator.Error!void {
            // Special case: when source is SP, use ADD Xd, SP, #0
            // because ORR treats register 31 as XZR, not SP
            if (src == .ZRSP) {
                // ADD <Xd>, SP, #0
                // ARM encoding: sf 0 0 1 0 0 0 1 shift(2) imm12(12) Rn(5) Rd(5)
                // For ADD immediate with SP, Rn=31 is interpreted as SP
                const sf = width.sf();
                const inst: u32 = (@as(u32, sf) << 31) |
                    (0b0010001 << 24) | // ADD immediate opcode
                    (0b00 << 22) | // shift = 0
                    (0 << 10) | // imm12 = 0
                    (@as(u32, src.enc()) << 5) | // Rn = SP (31)
                    dst.enc(); // Rd
                try self.emit32(inst);
            } else {
                // ORR <Xd>, XZR, <Xm>
                // 31 30 29 28 27 26 25 24 23 22 21 20    16 15      10 9    5 4    0
                // sf  0  1  0  1  0  1  0  0  0  0  Rm[4:0]  0  0  0  0  0  0  Rn[4:0]  Rd[4:0]
                const sf = width.sf();
                const inst: u32 = (@as(u32, sf) << 31) |
                    (0b0101010 << 24) |
                    (0b000 << 21) |
                    (@as(u32, src.enc()) << 16) |
                    (0b000000 << 10) |
                    (@as(u32, GeneralReg.ZRSP.enc()) << 5) | // XZR as Rn
                    dst.enc();
                try self.emit32(inst);
            }
        }

        /// MOVZ - Move with zero (load immediate, clearing other bits)
        /// Used for loading 16-bit immediates at specified position
        pub fn movz(self: *Self, width: RegisterWidth, dst: GeneralReg, imm: u16, shift: u6) Allocator.Error!void {
            // MOVZ <Xd>, #<imm16>, LSL #<shift>
            // 31 30 29 28 27 26 25 24 23 22 21 20               5 4    0
            // sf  1  0  1  0  0  1  0  1  hw[1:0]  imm16[15:0]  Rd[4:0]
            const sf = width.sf();
            const hw: u2 = @truncate(shift >> 4); // shift / 16
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b10100101 << 23) |
                (@as(u32, hw) << 21) |
                (@as(u32, imm) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// MOVK - Move with keep (load immediate, keeping other bits)
        /// Used for loading 16-bit immediates into specific position
        pub fn movk(self: *Self, width: RegisterWidth, dst: GeneralReg, imm: u16, shift: u6) Allocator.Error!void {
            // MOVK <Xd>, #<imm16>, LSL #<shift>
            // 31 30 29 28 27 26 25 24 23 22 21 20               5 4    0
            // sf  1  1  1  0  0  1  0  1  hw[1:0]  imm16[15:0]  Rd[4:0]
            const sf = width.sf();
            const hw: u2 = @truncate(shift >> 4);
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b11100101 << 23) |
                (@as(u32, hw) << 21) |
                (@as(u32, imm) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// Load a 64-bit immediate into a register
        /// Uses MOVZ + MOVK sequence as needed
        pub fn movRegImm64(self: *Self, dst: GeneralReg, imm: u64) Allocator.Error!void {
            // For 64-bit immediates, we need up to 4 MOVZ/MOVK instructions
            const imm16_0: u16 = @truncate(imm);
            const imm16_1: u16 = @truncate(imm >> 16);
            const imm16_2: u16 = @truncate(imm >> 32);
            const imm16_3: u16 = @truncate(imm >> 48);

            // Find first non-zero chunk for MOVZ
            if (imm16_0 != 0 or (imm16_1 == 0 and imm16_2 == 0 and imm16_3 == 0)) {
                try self.movz(.w64, dst, imm16_0, 0);
                if (imm16_1 != 0) try self.movk(.w64, dst, imm16_1, 16);
                if (imm16_2 != 0) try self.movk(.w64, dst, imm16_2, 32);
                if (imm16_3 != 0) try self.movk(.w64, dst, imm16_3, 48);
            } else if (imm16_1 != 0) {
                try self.movz(.w64, dst, imm16_1, 16);
                if (imm16_2 != 0) try self.movk(.w64, dst, imm16_2, 32);
                if (imm16_3 != 0) try self.movk(.w64, dst, imm16_3, 48);
            } else if (imm16_2 != 0) {
                try self.movz(.w64, dst, imm16_2, 32);
                if (imm16_3 != 0) try self.movk(.w64, dst, imm16_3, 48);
            } else {
                try self.movz(.w64, dst, imm16_3, 48);
            }
        }

        /// Load a 32-bit (or smaller) signed immediate into a register
        /// Uses MOVZ + MOVK sequence, treating the value as a bit pattern
        pub fn movRegImm32(self: *Self, width: RegisterWidth, dst: GeneralReg, imm: i32) Allocator.Error!void {
            // Treat as unsigned bit pattern (matches Rust implementation style)
            const val: u32 = @bitCast(imm);
            const low16: u16 = @truncate(val);
            const high16: u16 = @truncate(val >> 16);

            try self.movz(width, dst, low16, 0);
            if (high16 != 0) try self.movk(width, dst, high16, 16);
        }

        // Arithmetic instructions

        /// ADD reg, reg, reg
        pub fn addRegRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src1: GeneralReg, src2: GeneralReg) Allocator.Error!void {
            // When dst or src1 is SP, must use extended register encoding
            // (shifted register encoding treats reg 31 as XZR, not SP)
            if (dst == .ZRSP or src1 == .ZRSP) {
                // ADD (extended register): sf 0 0 01011 00 1 Rm option imm3 Rn Rd
                // option=011 (UXTX for 64-bit), imm3=000
                const sf = width.sf();
                const inst: u32 = (@as(u32, sf) << 31) |
                    (0b0001011 << 24) |
                    (0b00 << 22) |
                    (1 << 21) | // extended register flag
                    (@as(u32, src2.enc()) << 16) |
                    (0b011 << 13) | // option = UXTX
                    (0b000 << 10) | // imm3 = 0
                    (@as(u32, src1.enc()) << 5) |
                    dst.enc();
                try self.emit32(inst);
            } else {
                // ADD (shifted register): sf 0 0 01011 shift 0 Rm imm6 Rn Rd
                const sf = width.sf();
                const inst: u32 = (@as(u32, sf) << 31) |
                    (0b0001011 << 24) |
                    (0b00 << 22) | // shift = LSL
                    (0 << 21) |
                    (@as(u32, src2.enc()) << 16) |
                    (0b000000 << 10) | // imm6 = 0
                    (@as(u32, src1.enc()) << 5) |
                    dst.enc();
                try self.emit32(inst);
            }
        }

        /// SUB reg, reg, reg
        pub fn subRegRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src1: GeneralReg, src2: GeneralReg) Allocator.Error!void {
            // When dst or src1 is SP, must use extended register encoding
            // (shifted register encoding treats reg 31 as XZR, not SP)
            if (dst == .ZRSP or src1 == .ZRSP) {
                // SUB (extended register): sf 1 0 01011 00 1 Rm option imm3 Rn Rd
                const sf = width.sf();
                const inst: u32 = (@as(u32, sf) << 31) |
                    (0b1001011 << 24) |
                    (0b00 << 22) |
                    (1 << 21) | // extended register flag
                    (@as(u32, src2.enc()) << 16) |
                    (0b011 << 13) | // option = UXTX
                    (0b000 << 10) | // imm3 = 0
                    (@as(u32, src1.enc()) << 5) |
                    dst.enc();
                try self.emit32(inst);
            } else {
                // SUB (shifted register): sf 1 0 01011 shift 0 Rm imm6 Rn Rd
                const sf = width.sf();
                const inst: u32 = (@as(u32, sf) << 31) |
                    (0b1001011 << 24) |
                    (0b00 << 22) |
                    (0 << 21) |
                    (@as(u32, src2.enc()) << 16) |
                    (0b000000 << 10) |
                    (@as(u32, src1.enc()) << 5) |
                    dst.enc();
                try self.emit32(inst);
            }
        }

        /// ADDS reg, reg, reg (add and set flags)
        pub fn addsRegRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src1: GeneralReg, src2: GeneralReg) Allocator.Error!void {
            // ADDS <Xd>, <Xn>, <Xm> - same as ADD but with S bit set
            const sf = width.sf();
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b0101011 << 24) | // ADD with S bit (bit 29)
                (0b00 << 22) |
                (0 << 21) |
                (@as(u32, src2.enc()) << 16) |
                (0b000000 << 10) |
                (@as(u32, src1.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// ADCS reg, reg, reg (add with carry, sets flags)
        pub fn adcsRegRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src1: GeneralReg, src2: GeneralReg) Allocator.Error!void {
            // ADCS <Xd>, <Xn>, <Xm> - same as ADC but with S bit set
            const sf = width.sf();
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b0111010000 << 21) |
                (@as(u32, src2.enc()) << 16) |
                (0b000000 << 10) |
                (@as(u32, src1.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// SUBS reg, reg, reg (subtract and set flags)
        pub fn subsRegRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src1: GeneralReg, src2: GeneralReg) Allocator.Error!void {
            // SUBS <Xd>, <Xn>, <Xm> - same as SUB but with S bit set
            const sf = width.sf();
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b1101011 << 24) | // SUB with S bit (bit 29)
                (0b00 << 22) |
                (0 << 21) |
                (@as(u32, src2.enc()) << 16) |
                (0b000000 << 10) |
                (@as(u32, src1.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// CMP reg, reg (compare two registers by subtracting and setting flags)
        /// This is an alias for SUBS with destination XZR (discard result)
        pub fn cmp(self: *Self, width: RegisterWidth, src1: GeneralReg, src2: GeneralReg) Allocator.Error!void {
            try self.subsRegRegReg(width, .ZRSP, src1, src2);
        }

        /// SBC reg, reg, reg (subtract with carry/borrow, no flag update)
        pub fn sbcRegRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src1: GeneralReg, src2: GeneralReg) Allocator.Error!void {
            // SBC <Xd>, <Xn>, <Xm>
            const sf = width.sf();
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b1011010000 << 21) |
                (@as(u32, src2.enc()) << 16) |
                (0b000000 << 10) |
                (@as(u32, src1.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// SBCS reg, reg, reg (subtract with carry/borrow, sets flags)
        pub fn sbcsRegRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src1: GeneralReg, src2: GeneralReg) Allocator.Error!void {
            // SBCS <Xd>, <Xn>, <Xm>—same as SBC but with S bit (bit 29) set
            const sf = width.sf();
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b1111010000 << 21) |
                (@as(u32, src2.enc()) << 16) |
                (0b000000 << 10) |
                (@as(u32, src1.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// MUL reg, reg, reg (alias for MADD with XZR as addend)
        pub fn mulRegRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src1: GeneralReg, src2: GeneralReg) Allocator.Error!void {
            // MADD <Xd>, <Xn>, <Xm>, XZR
            // 31 30 29 28 27 26 25 24 23 21 20    16 15 14    10 9    5 4    0
            // sf  0  0  1  1  0  1  1  0  0  0  Rm[4:0]  0  Ra[4:0]  Rn[4:0]  Rd[4:0]
            const sf = width.sf();
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b0011011000 << 21) |
                (@as(u32, src2.enc()) << 16) |
                (0 << 15) |
                (@as(u32, GeneralReg.ZRSP.enc()) << 10) | // XZR as Ra
                (@as(u32, src1.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// UMULH reg, reg, reg (unsigned multiply high - gives high 64 bits of 64x64->128 multiply)
        pub fn umulhRegRegReg(self: *Self, dst: GeneralReg, src1: GeneralReg, src2: GeneralReg) Allocator.Error!void {
            // UMULH <Xd>, <Xn>, <Xm>
            // 1 0 0 1 1 0 1 1 1 1 0 Rm 0 1 1 1 1 1 Rn Rd
            const inst: u32 = (0b10011011110 << 21) |
                (@as(u32, src2.enc()) << 16) |
                (0b011111 << 10) |
                (@as(u32, src1.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// SMULH reg, reg, reg (signed multiply high - gives high 64 bits of 64x64->128 signed multiply)
        pub fn smulhRegRegReg(self: *Self, dst: GeneralReg, src1: GeneralReg, src2: GeneralReg) Allocator.Error!void {
            // SMULH <Xd>, <Xn>, <Xm>
            // 1 0 0 1 1 0 1 1 0 1 0 Rm 0 1 1 1 1 1 Rn Rd
            const inst: u32 = (0b10011011010 << 21) |
                (@as(u32, src2.enc()) << 16) |
                (0b011111 << 10) |
                (@as(u32, src1.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// SDIV reg, reg, reg (signed divide)
        pub fn sdivRegRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src1: GeneralReg, src2: GeneralReg) Allocator.Error!void {
            // SDIV <Xd>, <Xn>, <Xm>
            // sf 0 0 1 1 0 1 0 1 1 0 Rm 0 0 0 0 1 1 Rn Rd
            const sf = width.sf();
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b0011010110 << 21) |
                (@as(u32, src2.enc()) << 16) |
                (0b000011 << 10) |
                (@as(u32, src1.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// UDIV reg, reg, reg (unsigned divide)
        pub fn udivRegRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src1: GeneralReg, src2: GeneralReg) Allocator.Error!void {
            // UDIV <Xd>, <Xn>, <Xm>
            // sf 0 0 1 1 0 1 0 1 1 0 Rm 0 0 0 0 1 0 Rn Rd
            const sf = width.sf();
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b0011010110 << 21) |
                (@as(u32, src2.enc()) << 16) |
                (0b000010 << 10) |
                (@as(u32, src1.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// MSUB reg, reg, reg, reg (multiply-subtract: dst = ra - rn * rm)
        pub fn msubRegRegRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, rn: GeneralReg, rm: GeneralReg, ra: GeneralReg) Allocator.Error!void {
            // MSUB <Xd>, <Xn>, <Xm>, <Xa>
            // sf 0 0 1 1 0 1 1 0 0 0 Rm 1 Ra Rn Rd
            // Result: Xa - Xn * Xm
            const sf = width.sf();
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b0011011000 << 21) |
                (@as(u32, rm.enc()) << 16) |
                (1 << 15) | // o0=1 for MSUB (vs o0=0 for MADD)
                (@as(u32, ra.enc()) << 10) |
                (@as(u32, rn.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// ADD reg, reg, imm12 (add immediate)
        pub fn addRegRegImm12(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg, imm: u12) Allocator.Error!void {
            try self.addRegRegImm12Shifted(width, dst, src, imm, false);
        }

        /// ADD reg, reg, imm12 (add immediate, with optional LSL #12)
        pub fn addRegRegImm12Shifted(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg, imm: u12, lsl_12: bool) Allocator.Error!void {
            // ADD <Xd>, <Xn>, #<imm>{, <shift>}
            // sf 0 0 1 0 0 0 1 sh imm12 Rn Rd
            const sf = width.sf();
            const sh: u32 = if (lsl_12) 1 else 0;
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b0010001 << 24) |
                (sh << 22) |
                (@as(u32, imm) << 10) |
                (@as(u32, src.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// SUB reg, reg, imm12 (subtract immediate)
        pub fn subRegRegImm12(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg, imm: u12) Allocator.Error!void {
            try self.subRegRegImm12Shifted(width, dst, src, imm, false);
        }

        /// SUB reg, reg, imm12 (subtract immediate, with optional LSL #12)
        pub fn subRegRegImm12Shifted(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg, imm: u12, lsl_12: bool) Allocator.Error!void {
            // SUB <Xd>, <Xn>, #<imm>{, <shift>}
            // sf 1 0 1 0 0 0 1 sh imm12 Rn Rd
            const sf = width.sf();
            const sh: u32 = if (lsl_12) 1 else 0;
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b1010001 << 24) |
                (sh << 22) |
                (@as(u32, imm) << 10) |
                (@as(u32, src.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// NEG reg, reg (negate - alias for SUB from XZR)
        pub fn negRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg) Allocator.Error!void {
            // NEG is SUB Xd, XZR, Xm (shifted register encoding).
            // Must NOT use subRegRegReg here because its SP detection would
            // emit extended register encoding, interpreting reg 31 as SP
            // instead of XZR. NEG needs the shifted register form where
            // reg 31 in Rn means XZR.
            const sf = width.sf();
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b1001011 << 24) |
                (0b00 << 22) |
                (0 << 21) |
                (@as(u32, src.enc()) << 16) |
                (0b000000 << 10) |
                (@as(u32, GeneralReg.ZRSP.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// CLZ reg, reg (count leading zeros). Data-processing (1 source):
        /// `sf 1 0 11010110 00000 000100 Rn Rd` (base 0xDAC01000).
        pub fn clzRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg) Allocator.Error!void {
            const sf = width.sf();
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b1 << 30) |
                (0b0 << 29) |
                (0b11010110 << 21) |
                (0b00000 << 16) |
                (0b000100 << 10) |
                (@as(u32, src.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// RBIT reg, reg (reverse bits). Data-processing (1 source):
        /// `sf 1 0 11010110 00000 000000 Rn Rd` (base 0xDAC00000). Count
        /// trailing zeros is composed as RBIT followed by CLZ.
        pub fn rbitRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg) Allocator.Error!void {
            const sf = width.sf();
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b1 << 30) |
                (0b0 << 29) |
                (0b11010110 << 21) |
                (0b00000 << 16) |
                (0b000000 << 10) |
                (@as(u32, src.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// CMP reg, reg (compare - alias for SUBS with XZR destination)
        pub fn cmpRegReg(self: *Self, width: RegisterWidth, lhs: GeneralReg, rhs: GeneralReg) Allocator.Error!void {
            // SUBS XZR, Xn, Xm
            const sf = width.sf();
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b1101011 << 24) |
                (0b00 << 22) |
                (0 << 21) |
                (@as(u32, rhs.enc()) << 16) |
                (0b000000 << 10) |
                (@as(u32, lhs.enc()) << 5) |
                GeneralReg.ZRSP.enc();
            try self.emit32(inst);
        }

        /// CMP reg, imm12 (compare immediate - alias for SUBS with XZR destination)
        pub fn cmpRegImm12(self: *Self, width: RegisterWidth, reg: GeneralReg, imm: u12) Allocator.Error!void {
            // SUBS XZR, Xn, #imm
            const sf = width.sf();
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b1110001 << 24) |
                (0 << 22) |
                (@as(u32, imm) << 10) |
                (@as(u32, reg.enc()) << 5) |
                GeneralReg.ZRSP.enc();
            try self.emit32(inst);
        }

        /// AND reg, reg, reg
        pub fn andRegRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src1: GeneralReg, src2: GeneralReg) Allocator.Error!void {
            // AND <Xd>, <Xn>, <Xm>
            const sf = width.sf();
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b0001010 << 24) |
                (0b00 << 22) |
                (0 << 21) |
                (@as(u32, src2.enc()) << 16) |
                (0b000000 << 10) |
                (@as(u32, src1.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// ORR reg, reg, reg
        pub fn orrRegRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src1: GeneralReg, src2: GeneralReg) Allocator.Error!void {
            // ORR <Xd>, <Xn>, <Xm>
            const sf = width.sf();
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b0101010 << 24) |
                (0b00 << 22) |
                (0 << 21) |
                (@as(u32, src2.enc()) << 16) |
                (0b000000 << 10) |
                (@as(u32, src1.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// ORN reg, reg, reg (OR NOT: dst = src1 | ~src2)
        /// With src1 = XZR this computes dst = ~src2 (the MVN alias).
        pub fn ornRegRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src1: GeneralReg, src2: GeneralReg) Allocator.Error!void {
            // ORN <Xd>, <Xn>, <Xm>—same as ORR but with the N (negate) bit set.
            const sf = width.sf();
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b0101010 << 24) |
                (0b00 << 22) |
                (1 << 21) |
                (@as(u32, src2.enc()) << 16) |
                (0b000000 << 10) |
                (@as(u32, src1.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// EOR reg, reg, reg (exclusive OR)
        pub fn eorRegRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src1: GeneralReg, src2: GeneralReg) Allocator.Error!void {
            // EOR <Xd>, <Xn>, <Xm>
            const sf = width.sf();
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b1001010 << 24) |
                (0b00 << 22) |
                (0 << 21) |
                (@as(u32, src2.enc()) << 16) |
                (0b000000 << 10) |
                (@as(u32, src1.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// EOR reg, reg, imm (exclusive OR with immediate)
        /// Uses IP0 as scratch register for the immediate
        pub fn eorRegRegImm(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg, imm: u64) Allocator.Error!void {
            // Load immediate into IP0, then EOR
            try self.movRegImm64(.IP0, imm);
            try self.eorRegRegReg(width, dst, src, .IP0);
        }

        /// LSL reg, reg, imm (logical shift left by immediate)
        pub fn lslRegRegImm(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg, shift: u6) Allocator.Error!void {
            // UBFM with special encoding for LSL
            // LSL <Xd>, <Xn>, #shift is UBFM <Xd>, <Xn>, #(-shift MOD 64), #(63-shift)
            const sf = width.sf();
            const reg_size: u6 = if (width == .w64) 63 else 31;
            const immr: u6 = @truncate((@as(u7, reg_size) + 1 - shift) & reg_size);
            const imms: u6 = reg_size - shift;
            const n: u1 = sf;
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b10 << 29) |
                (0b100110 << 23) |
                (@as(u32, n) << 22) |
                (@as(u32, immr) << 16) |
                (@as(u32, imms) << 10) |
                (@as(u32, src.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// LSR reg, reg, imm (logical shift right by immediate)
        pub fn lsrRegRegImm(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg, shift: u6) Allocator.Error!void {
            // UBFM <Xd>, <Xn>, #shift, #63 (or #31 for 32-bit)
            const sf = width.sf();
            const reg_size: u6 = if (width == .w64) 63 else 31;
            const n: u1 = sf;
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b10 << 29) |
                (0b100110 << 23) |
                (@as(u32, n) << 22) |
                (@as(u32, shift) << 16) |
                (@as(u32, reg_size) << 10) |
                (@as(u32, src.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// ASR reg, reg, imm (arithmetic shift right by immediate)
        pub fn asrRegRegImm(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg, shift: u6) Allocator.Error!void {
            // SBFM <Xd>, <Xn>, #shift, #63 (or #31 for 32-bit)
            const sf = width.sf();
            const reg_size: u6 = if (width == .w64) 63 else 31;
            const n: u1 = sf;
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b00 << 29) |
                (0b100110 << 23) |
                (@as(u32, n) << 22) |
                (@as(u32, shift) << 16) |
                (@as(u32, reg_size) << 10) |
                (@as(u32, src.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// LSLV dst, src, amount (shift left by register)
        pub fn lslRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg, amount: GeneralReg) Allocator.Error!void {
            // LSLV <Xd>, <Xn>, <Xm>: sf=1 | 0b0011010110 | Rm | 0b001000 | Rn | Rd
            const sf = width.sf();
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b0011010110 << 21) |
                (@as(u32, amount.enc()) << 16) |
                (0b001000 << 10) |
                (@as(u32, src.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// LSRV dst, src, amount (logical shift right by register)
        pub fn lsrRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg, amount: GeneralReg) Allocator.Error!void {
            // LSRV <Xd>, <Xn>, <Xm>: sf=1 | 0b0011010110 | Rm | 0b001001 | Rn | Rd
            const sf = width.sf();
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b0011010110 << 21) |
                (@as(u32, amount.enc()) << 16) |
                (0b001001 << 10) |
                (@as(u32, src.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// ASRV dst, src, amount (arithmetic shift right by register)
        pub fn asrRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg, amount: GeneralReg) Allocator.Error!void {
            // ASRV <Xd>, <Xn>, <Xm>: sf=1 | 0b0011010110 | Rm | 0b001010 | Rn | Rd
            const sf = width.sf();
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b0011010110 << 21) |
                (@as(u32, amount.enc()) << 16) |
                (0b001010 << 10) |
                (@as(u32, src.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        // Control flow instructions

        /// RET (return to address in LR)
        pub fn ret(self: *Self) Allocator.Error!void {
            // RET {<Xn>} defaults to X30 (LR)
            // 1101011 0010 11111 000000 Rn[4:0] 00000
            const inst: u32 = (0b1101011 << 25) |
                (0b0010 << 21) |
                (0b11111 << 16) |
                (0b000000 << 10) |
                (@as(u32, GeneralReg.LR.enc()) << 5) |
                0b00000;
            try self.emit32(inst);
        }

        pub fn adrp(self: *Self, rd: GeneralReg) Allocator.Error!void {
            const inst: u32 = 0x90000000 | @as(u32, rd.enc());
            try self.emit32(inst);
        }

        /// The 4-instruction PC-relative address sequence used to materialize
        /// internal code addresses: ADR Xd, #0—MOVZ Xs, #lo16—MOVK Xs,
        /// #hi16, LSL #16—ADD/SUB Xd, Xd, Xs.
        ///
        /// The sequence encodes a pure byte delta from the ADR's own address, so
        /// it is correct wherever the code lands: linked sections load at
        /// arbitrary in-page offsets, and page-based sequences (ADRP) would be
        /// wrong there by the section's load bias. The MOVZ/MOVK pair gives the
        /// delta 32 bits of range.
        ///
        /// These encoders are the single source of truth for the sequence's
        /// words: `pcRelAddrSequence` emits them, and the address patcher
        /// rewrites already-emitted sequences with them, so the two can never
        /// drift.
        pub fn encodeAdrZero(rd: GeneralReg) u32 {
            return (0b10000 << 24) | @as(u32, rd.enc());
        }

        pub fn encodeMovz64(rd: GeneralReg, imm16: u16, hw: u2) u32 {
            return (1 << 31) |
                (0b10100101 << 23) |
                (@as(u32, hw) << 21) |
                (@as(u32, imm16) << 5) |
                rd.enc();
        }

        pub fn encodeMovk64(rd: GeneralReg, imm16: u16, hw: u2) u32 {
            return (1 << 31) |
                (0b11100101 << 23) |
                (@as(u32, hw) << 21) |
                (@as(u32, imm16) << 5) |
                rd.enc();
        }

        /// ADD/SUB Xd, Xn, Xm (shifted-register form, LSL #0). The sequence's
        /// registers are always ordinary temporaries, never SP, so the
        /// shifted-register form is always the right encoding.
        pub fn encodeAddSubRegRegReg64(rd: GeneralReg, rn: GeneralReg, rm: GeneralReg, subtract: bool) u32 {
            std.debug.assert(rd != .ZRSP and rn != .ZRSP);
            const op: u32 = if (subtract) 0b1001011 else 0b0001011;
            return (1 << 31) |
                (op << 24) |
                (@as(u32, rm.enc()) << 16) |
                (@as(u32, rn.enc()) << 5) |
                rd.enc();
        }

        /// Emit the full PC-relative address sequence. `lo16`/`hi16` hold the
        /// absolute byte delta, `subtract` its sign; all-zero immediates with
        /// `subtract = false` reserve a sequence for later patching.
        pub fn pcRelAddrSequence(self: *Self, dst: GeneralReg, scratch: GeneralReg, lo16: u16, hi16: u16, subtract: bool) Allocator.Error!void {
            try self.emit32(encodeAdrZero(dst));
            try self.emit32(encodeMovz64(scratch, lo16, 0));
            try self.emit32(encodeMovk64(scratch, hi16, 1));
            try self.emit32(encodeAddSubRegRegReg64(dst, dst, scratch, subtract));
        }

        /// The encoding of `BR Xn`.
        pub fn encodeBr(rn: GeneralReg) u32 {
            return 0xD61F0000 | (@as(u32, rn.enc()) << 5);
        }

        /// The encoding of `RET Xn`: a branch to the address in a register
        /// that Branch Target Identification never checks, so it may land
        /// where there is no landing pad.
        pub fn encodeRetReg(rn: GeneralReg) u32 {
            return 0xD65F0000 | (@as(u32, rn.enc()) << 5);
        }

        /// BR Xn (branch to the address in a register)
        pub fn brReg(self: *Self, reg: GeneralReg) Allocator.Error!void {
            // BR <Xn>
            // 1101011 0000 11111 000000 Rn[4:0] 00000
            const inst: u32 = (0b1101011 << 25) |
                (0b0000 << 21) |
                (0b11111 << 16) |
                (0b000000 << 10) |
                (@as(u32, reg.enc()) << 5) |
                0b00000;
            try self.emit32(inst);
        }

        /// BTI c: the landing pad an indirect call (BLR, or BR through X16
        /// or X17) may enter a BTI-guarded page at. It sits in the hint
        /// space, so a CPU without BTI runs it as a NOP.
        pub fn btiC(self: *Self) Allocator.Error!void {
            try self.emit32(bti_c_instruction);
        }

        /// BLR Xn (branch with link to register - call to address in register)
        pub fn blrReg(self: *Self, reg: GeneralReg) Allocator.Error!void {
            // BLR <Xn>
            // 1101011 0001 11111 000000 Rn[4:0] 00000
            const inst: u32 = (0b1101011 << 25) |
                (0b0001 << 21) |
                (0b11111 << 16) |
                (0b000000 << 10) |
                (@as(u32, reg.enc()) << 5) |
                0b00000;
            try self.emit32(inst);
        }

        /// BL (branch with link - function call)
        pub fn bl(self: *Self, offset_bytes: i32) Allocator.Error!void {
            // BL <label>
            // 1 00101 imm26
            // Note: offset must be multiple of 4 for valid instruction alignment
            // All ARM64 instructions are 4 bytes, so offsets should always be aligned
            std.debug.assert(@mod(offset_bytes, 4) == 0);
            const offset_words: i26 = @intCast(@divExact(offset_bytes, 4));
            const imm26: u26 = @bitCast(offset_words);
            const inst: u32 = (@as(u32, 0b100101) << 26) | imm26;
            try self.emit32(inst);
        }

        /// LDR (literal), 64-bit: load the word `offset_bytes` from this
        /// instruction, which must be word aligned.
        pub fn ldrLiteral64(self: *Self, dst: GeneralReg, offset_bytes: i32) Allocator.Error!void {
            // LDR <Xt>, <label>
            // 01 011 0 00 imm19 Rt
            const offset_words: i19 = @intCast(@divExact(offset_bytes, 4));
            const imm19: u19 = @bitCast(offset_words);
            const inst: u32 = (0b01011000 << 24) | (@as(u32, imm19) << 5) | dst.enc();
            try self.emit32(inst);
        }

        /// An 8-byte literal in the instruction stream, which code skips.
        pub fn literal64(self: *Self, value: u64) Allocator.Error!void {
            try self.buf.appendSlice(self.allocator, &@as([8]u8, @bitCast(value)));
        }

        /// B (unconditional branch)
        pub fn b(self: *Self, offset_bytes: i32) Allocator.Error!void {
            // B <label>
            // 0 00101 imm26
            const offset_words = @divExact(offset_bytes, 4);
            const imm26: u26 = @bitCast(@as(i26, @truncate(offset_words)));
            const inst: u32 = (@as(u32, 0b000101) << 26) | imm26;
            try self.emit32(inst);
        }

        /// Condition codes for conditional branches
        pub const Condition = enum(u4) {
            eq = 0b0000, // Equal (Z=1)
            ne = 0b0001, // Not equal (Z=0)
            cs = 0b0010, // Carry set / unsigned >= (C=1)
            cc = 0b0011, // Carry clear / unsigned < (C=0)
            mi = 0b0100, // Minus / negative (N=1)
            pl = 0b0101, // Plus / positive or zero (N=0)
            vs = 0b0110, // Overflow (V=1)
            vc = 0b0111, // No overflow (V=0)
            hi = 0b1000, // Unsigned > (C=1 and Z=0)
            ls = 0b1001, // Unsigned <= (C=0 or Z=1)
            ge = 0b1010, // Signed >= (N=V)
            lt = 0b1011, // Signed < (N!=V)
            gt = 0b1100, // Signed > (Z=0 and N=V)
            le = 0b1101, // Signed <= (Z=1 or N!=V)
            al = 0b1110, // Always
            nv = 0b1111, // Never (reserved)

            pub fn invert(self: Condition) Condition {
                return @fromBackingInt(@intCast(@backingInt(self) ^ 1));
            }
        };

        /// B.cond (conditional branch)
        pub fn bcond(self: *Self, cond: Condition, offset_bytes: i32) Allocator.Error!void {
            // B.cond <label>
            // 0101010 0 imm19 0 cond
            const offset_words = @divExact(offset_bytes, 4);
            const imm19: u19 = @bitCast(@as(i19, @truncate(offset_words)));
            const inst: u32 = (0b01010100 << 24) |
                (@as(u32, imm19) << 5) |
                (0 << 4) |
                @backingInt(cond);
            try self.emit32(inst);
        }

        /// CSEL (conditional select)
        pub fn csel(self: *Self, width: RegisterWidth, dst: GeneralReg, src1: GeneralReg, src2: GeneralReg, cond: Condition) Allocator.Error!void {
            // CSEL <Xd>, <Xn>, <Xm>, <cond>
            // sf 0 0 11010100 Rm cond 0 0 Rn Rd
            const sf = width.sf();
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b0011010100 << 21) |
                (@as(u32, src2.enc()) << 16) |
                (@as(u32, @backingInt(cond)) << 12) |
                (0b00 << 10) |
                (@as(u32, src1.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// CSINC (conditional select increment - used for CSET)
        pub fn csinc(self: *Self, width: RegisterWidth, dst: GeneralReg, src1: GeneralReg, src2: GeneralReg, cond: Condition) Allocator.Error!void {
            // CSINC <Xd>, <Xn>, <Xm>, <cond>
            // sf 0 0 11010100 Rm cond 0 1 Rn Rd
            const sf = width.sf();
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b0011010100 << 21) |
                (@as(u32, src2.enc()) << 16) |
                (@as(u32, @backingInt(cond)) << 12) |
                (0b01 << 10) |
                (@as(u32, src1.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// CSET (conditional set - alias for CSINC with XZR)
        pub fn cset(self: *Self, width: RegisterWidth, dst: GeneralReg, cond: Condition) Allocator.Error!void {
            // CSET <Xd>, <cond> is CSINC <Xd>, XZR, XZR, invert(cond)
            try self.csinc(width, dst, .ZRSP, .ZRSP, cond.invert());
        }

        /// BRK #1 - Breakpoint instruction (generates SIGTRAP, used as trap)
        pub fn brk(self: *Self) Allocator.Error!void {
            // BRK #imm16: 1101_0100_001 imm16 00000
            // Using imm16=1 as a conventional trap value
            try self.emit32(0xD4200020);
        }

        // Memory instructions

        fn addressScratchReg(base: GeneralReg, preserved: ?GeneralReg) GeneralReg {
            if (base != .IP0 and preserved != .IP0) return .IP0;
            if (base != .IP1 and preserved != .IP1) return .IP1;

            invariant(
                "aarch64 memory emitter needs an address scratch register, but base {s} and preserved register {s} occupy both IP0 and IP1",
                .{ base.name64(), preserved.?.name64() },
            );
        }

        fn emitAddressOffset(self: *Self, dst: GeneralReg, base: GeneralReg, offset: i32) Allocator.Error!void {
            std.debug.assert(dst != base);
            try self.movRegImm64(dst, @bitCast(@as(i64, offset)));
            try self.addRegRegReg(.w64, dst, base, dst);
        }

        /// LDXR Xt, [Xn]: 64-bit load-exclusive with no ordering semantics.
        pub fn ldxr(self: *Self, dst: GeneralReg, base: GeneralReg) Allocator.Error!void {
            try self.emitLoadOrdered(0xC85F7C00, dst, base);
        }

        /// LDAXR Xt, [Xn]: 64-bit load-acquire exclusive.
        pub fn ldaxr(self: *Self, dst: GeneralReg, base: GeneralReg) Allocator.Error!void {
            try self.emitLoadOrdered(0xC85FFC00, dst, base);
        }

        /// STXR Ws, Xt, [Xn]: 64-bit store-exclusive with no ordering
        /// semantics. `status` receives 0 on success and 1 when the exclusive
        /// monitor was lost; it must differ from `src` and `base`.
        pub fn stxr(self: *Self, status: GeneralReg, src: GeneralReg, base: GeneralReg) Allocator.Error!void {
            try self.emitStoreExclusive(0xC8007C00, status, src, base);
        }

        /// STLXR Ws, Xt, [Xn]: 64-bit store-release exclusive. `status` is
        /// as for `stxr`.
        pub fn stlxr(self: *Self, status: GeneralReg, src: GeneralReg, base: GeneralReg) Allocator.Error!void {
            try self.emitStoreExclusive(0xC800FC00, status, src, base);
        }

        fn emitLoadOrdered(self: *Self, opcode: u32, dst: GeneralReg, base: GeneralReg) Allocator.Error!void {
            try self.emit32(opcode | (@as(u32, base.enc()) << 5) | dst.enc());
        }

        fn emitStoreExclusive(self: *Self, opcode: u32, status: GeneralReg, src: GeneralReg, base: GeneralReg) Allocator.Error!void {
            std.debug.assert(status != src and status != base);
            try self.emit32(opcode |
                (@as(u32, status.enc()) << 16) |
                (@as(u32, base.enc()) << 5) |
                src.enc());
        }

        /// LDR (load register) with unsigned offset
        pub fn ldrRegMemUoff(self: *Self, width: RegisterWidth, dst: GeneralReg, base: GeneralReg, uoffset: u12) Allocator.Error!void {
            // LDR <Xt>, [<Xn|SP>, #<pimm>]
            // 1x 111 0 01 01 imm12 Rn Rt (64-bit)
            // 0x 111 0 01 01 imm12 Rn Rt (32-bit)
            const size: u2 = if (width == .w64) 0b11 else 0b10;
            const inst: u32 = (@as(u32, size) << 30) |
                (0b111001 << 24) |
                (0b01 << 22) |
                (@as(u32, uoffset) << 10) |
                (@as(u32, base.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// STR (store register) with unsigned offset
        pub fn strRegMemUoff(self: *Self, width: RegisterWidth, src: GeneralReg, base: GeneralReg, uoffset: u12) Allocator.Error!void {
            // STR <Xt>, [<Xn|SP>, #<pimm>]
            // 1x 111 0 01 00 imm12 Rn Rt
            const size: u2 = if (width == .w64) 0b11 else 0b10;
            const inst: u32 = (@as(u32, size) << 30) |
                (0b111001 << 24) |
                (0b00 << 22) |
                (@as(u32, uoffset) << 10) |
                (@as(u32, base.enc()) << 5) |
                src.enc();
            try self.emit32(inst);
        }

        /// LDUR (load register unscaled) with signed offset
        pub fn ldurRegMem(self: *Self, width: RegisterWidth, dst: GeneralReg, base: GeneralReg, offset: i9) Allocator.Error!void {
            // LDUR <Xt>, [<Xn|SP>, #<simm>]
            // 1x 111 0 00 01 0 imm9 00 Rn Rt
            const size: u2 = if (width == .w64) 0b11 else 0b10;
            const imm9: u9 = @bitCast(offset);
            const inst: u32 = (@as(u32, size) << 30) |
                (0b111000 << 24) |
                (0b01 << 22) |
                (0 << 21) |
                (@as(u32, imm9) << 12) |
                (0b00 << 10) |
                (@as(u32, base.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// STUR (store register unscaled) with signed offset
        pub fn sturRegMem(self: *Self, width: RegisterWidth, src: GeneralReg, base: GeneralReg, offset: i9) Allocator.Error!void {
            // STUR <Xt>, [<Xn|SP>, #<simm>]
            // 1x 111 0 00 00 0 imm9 00 Rn Rt
            const size: u2 = if (width == .w64) 0b11 else 0b10;
            const imm9: u9 = @bitCast(offset);
            const inst: u32 = (@as(u32, size) << 30) |
                (0b111000 << 24) |
                (0b00 << 22) |
                (0 << 21) |
                (@as(u32, imm9) << 12) |
                (0b00 << 10) |
                (@as(u32, base.enc()) << 5) |
                src.enc();
            try self.emit32(inst);
        }

        /// STURB (store register byte unscaled) with signed offset
        pub fn sturbRegMem(self: *Self, src: GeneralReg, base: GeneralReg, offset: i9) Allocator.Error!void {
            // STURB <Wt>, [<Xn|SP>, #<simm>]
            // 00 111 0 00 00 0 imm9 00 Rn Rt
            const imm9: u9 = @bitCast(offset);
            const inst: u32 = (0b00 << 30) | // size = 00 for byte
                (0b111000 << 24) |
                (0b00 << 22) |
                (0 << 21) |
                (@as(u32, imm9) << 12) |
                (0b00 << 10) |
                (@as(u32, base.enc()) << 5) |
                src.enc();
            try self.emit32(inst);
        }

        /// STURH (store register halfword unscaled) with signed offset
        pub fn sturhRegMem(self: *Self, src: GeneralReg, base: GeneralReg, offset: i9) Allocator.Error!void {
            // STURH <Wt>, [<Xn|SP>, #<simm>]
            // 01 111 0 00 00 0 imm9 00 Rn Rt
            const imm9: u9 = @bitCast(offset);
            const inst: u32 = (0b01 << 30) | // size = 01 for halfword
                (0b111000 << 24) |
                (0b00 << 22) |
                (0 << 21) |
                (@as(u32, imm9) << 12) |
                (0b00 << 10) |
                (@as(u32, base.enc()) << 5) |
                src.enc();
            try self.emit32(inst);
        }

        /// LDURB (load register byte unscaled, zero-extend) with signed offset
        pub fn ldurbRegMem(self: *Self, dst: GeneralReg, base: GeneralReg, offset: i9) Allocator.Error!void {
            // LDURB <Wt>, [<Xn|SP>, #<simm>]
            // 00 111 0 00 01 0 imm9 00 Rn Rt
            const imm9: u9 = @bitCast(offset);
            const inst: u32 = (0b00 << 30) | // size = 00 for byte
                (0b111000 << 24) |
                (0b01 << 22) | // opc = 01 for load
                (0 << 21) |
                (@as(u32, imm9) << 12) |
                (0b00 << 10) |
                (@as(u32, base.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// LDURH (load register halfword unscaled, zero-extend) with signed offset
        pub fn ldurhRegMem(self: *Self, dst: GeneralReg, base: GeneralReg, offset: i9) Allocator.Error!void {
            // LDURH <Wt>, [<Xn|SP>, #<simm>]
            // 01 111 0 00 01 0 imm9 00 Rn Rt
            const imm9: u9 = @bitCast(offset);
            const inst: u32 = (0b01 << 30) | // size = 01 for halfword
                (0b111000 << 24) |
                (0b01 << 22) | // opc = 01 for load
                (0 << 21) |
                (@as(u32, imm9) << 12) |
                (0b00 << 10) |
                (@as(u32, base.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// LDURSB (load register byte unscaled, sign-extend) with signed offset
        pub fn ldursbRegMem(self: *Self, dst: GeneralReg, base: GeneralReg, offset: i9) Allocator.Error!void {
            // LDURSB <Wt>, [<Xn|SP>, #<simm>]
            // 00 111 0 00 11 0 imm9 00 Rn Rt
            const imm9: u9 = @bitCast(offset);
            const inst: u32 = (0b00 << 30) | // size = 00 for byte
                (0b111000 << 24) |
                (0b11 << 22) | // opc = 11 for sign-extending load into Wt
                (0 << 21) |
                (@as(u32, imm9) << 12) |
                (0b00 << 10) |
                (@as(u32, base.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// LDRSB (load register byte, sign-extend) with unsigned offset
        pub fn ldrsbRegMem(self: *Self, dst: GeneralReg, base: GeneralReg, uoffset: u12) Allocator.Error!void {
            // LDRSB <Wt>, [<Xn|SP>, #<pimm>]
            // 00 111 0 01 11 imm12 Rn Rt
            const inst: u32 = (0b00 << 30) |
                (0b111001 << 24) |
                (0b11 << 22) |
                (@as(u32, uoffset) << 10) |
                (@as(u32, base.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// LDURSH (load register halfword unscaled, sign-extend) with signed offset
        pub fn ldurshRegMem(self: *Self, dst: GeneralReg, base: GeneralReg, offset: i9) Allocator.Error!void {
            // LDURSH <Wt>, [<Xn|SP>, #<simm>]
            // 01 111 0 00 11 0 imm9 00 Rn Rt
            const imm9: u9 = @bitCast(offset);
            const inst: u32 = (0b01 << 30) | // size = 01 for halfword
                (0b111000 << 24) |
                (0b11 << 22) | // opc = 11 for sign-extending load into Wt
                (0 << 21) |
                (@as(u32, imm9) << 12) |
                (0b00 << 10) |
                (@as(u32, base.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// LDRSH (load register halfword, sign-extend) with unsigned offset
        pub fn ldrshRegMem(self: *Self, dst: GeneralReg, base: GeneralReg, uoffset: u12) Allocator.Error!void {
            // LDRSH <Wt>, [<Xn|SP>, #<pimm>]
            // 01 111 0 01 11 imm12 Rn Rt
            // Note: uoffset is scaled by 2 (halfword), caller must divide offset by 2
            const inst: u32 = (0b01 << 30) |
                (0b111001 << 24) |
                (0b11 << 22) |
                (@as(u32, uoffset) << 10) |
                (@as(u32, base.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// LDRH (load register halfword, zero-extend) with unsigned offset
        pub fn ldrhRegMem(self: *Self, dst: GeneralReg, base: GeneralReg, uoffset: u12) Allocator.Error!void {
            // LDRH <Wt>, [<Xn|SP>, #<pimm>]
            // 01 111 0 01 01 imm12 Rn Rt
            const inst: u32 = (0b01 << 30) |
                (0b111001 << 24) |
                (0b01 << 22) |
                (@as(u32, uoffset) << 10) |
                (@as(u32, base.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// LDR with signed offset (i32)
        /// Handles arbitrary signed offsets by choosing appropriate encoding:
        /// - Small offsets (-256 to 255): use LDUR (unscaled)
        /// - Positive aligned offsets (0 to 32760 for 64-bit): use LDR with unsigned offset
        /// - Other offsets: compute address in an IP scratch register, then load with zero offset
        pub fn ldrRegMemSoff(self: *Self, width: RegisterWidth, dst: GeneralReg, base: GeneralReg, offset: i32) Allocator.Error!void {
            // Try LDUR for small signed offsets
            if (offset >= -256 and offset <= 255) {
                try self.ldurRegMem(width, dst, base, @intCast(offset));
                return;
            }

            // Try unsigned offset for positive, aligned offsets
            if (offset >= 0) {
                const scale: u5 = if (width == .w64) 3 else 2; // 8 or 4 bytes
                const uoff: u32 = @intCast(offset);
                if ((uoff & ((@as(u32, 1) << scale) - 1)) == 0) { // Check alignment
                    const scaled = uoff >> scale;
                    if (scaled <= 4095) {
                        try self.ldrRegMemUoff(width, dst, base, @intCast(scaled));
                        return;
                    }
                }
            }

            const scratch = addressScratchReg(base, null);
            try self.emitAddressOffset(scratch, base, offset);
            try self.ldurRegMem(width, dst, scratch, 0);
        }

        /// LDAR <Xt|Wt>, [<Xn|SP>]: load with acquire ordering. Takes no
        /// offset, so `base` holds the exact address.
        pub fn ldarRegMem(self: *Self, width: RegisterWidth, dst: GeneralReg, base: GeneralReg) Allocator.Error!void {
            // size 001000 1 1 0 11111 1 11111 Rn Rt
            const size: u32 = if (width == .w64) 0b11 else 0b10;
            const inst: u32 = (size << 30) | 0x08DFFC00 | (@as(u32, base.enc()) << 5) | dst.enc();
            try self.emit32(inst);
        }

        /// STR with signed offset (i32)
        /// Handles arbitrary signed offsets by choosing appropriate encoding
        pub fn strRegMemSoff(self: *Self, width: RegisterWidth, src: GeneralReg, base: GeneralReg, offset: i32) Allocator.Error!void {
            // Try STUR for small signed offsets
            if (offset >= -256 and offset <= 255) {
                try self.sturRegMem(width, src, base, @intCast(offset));
                return;
            }

            // Try unsigned offset for positive, aligned offsets
            if (offset >= 0) {
                const scale: u5 = if (width == .w64) 3 else 2; // 8 or 4 bytes
                const uoff: u32 = @intCast(offset);
                if ((uoff & ((@as(u32, 1) << scale) - 1)) == 0) { // Check alignment
                    const scaled = uoff >> scale;
                    if (scaled <= 4095) {
                        try self.strRegMemUoff(width, src, base, @intCast(scaled));
                        return;
                    }
                }
            }

            const scratch = addressScratchReg(base, src);
            try self.emitAddressOffset(scratch, base, offset);
            try self.sturRegMem(width, src, scratch, 0);
        }

        /// LDRB (load register byte, zero-extend)
        pub fn ldrbRegMem(self: *Self, dst: GeneralReg, base: GeneralReg, uoffset: u12) Allocator.Error!void {
            // LDRB <Wt>, [<Xn|SP>, #<pimm>]
            // 00 111 0 01 01 imm12 Rn Rt
            const inst: u32 = (0b00 << 30) |
                (0b111001 << 24) |
                (0b01 << 22) |
                (@as(u32, uoffset) << 10) |
                (@as(u32, base.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// STRB (store register byte)
        pub fn strbRegMem(self: *Self, src: GeneralReg, base: GeneralReg, uoffset: u12) Allocator.Error!void {
            // STRB <Wt>, [<Xn|SP>, #<pimm>]
            // 00 111 0 01 00 imm12 Rn Rt
            const inst: u32 = (0b00 << 30) |
                (0b111001 << 24) |
                (0b00 << 22) |
                (@as(u32, uoffset) << 10) |
                (@as(u32, base.enc()) << 5) |
                src.enc();
            try self.emit32(inst);
        }

        /// STRH (store register halfword)
        pub fn strhRegMem(self: *Self, src: GeneralReg, base: GeneralReg, uoffset: u12) Allocator.Error!void {
            // STRH <Wt>, [<Xn|SP>, #<pimm>]
            // 01 111 0 01 00 imm12 Rn Rt
            // Note: uoffset is scaled by 2 (halfword), caller must divide offset by 2
            const inst: u32 = (0b01 << 30) |
                (0b111001 << 24) |
                (0b00 << 22) |
                (@as(u32, uoffset) << 10) |
                (@as(u32, base.enc()) << 5) |
                src.enc();
            try self.emit32(inst);
        }

        /// LDRB with signed offset (i32).
        /// Handles arbitrary signed offsets by choosing the shortest exact encoding.
        pub fn ldrbRegMemSoff(self: *Self, dst: GeneralReg, base: GeneralReg, offset: i32) Allocator.Error!void {
            if (offset >= -256 and offset <= 255) {
                try self.ldurbRegMem(dst, base, @intCast(offset));
                return;
            }

            if (offset >= 0 and offset <= 4095) {
                try self.ldrbRegMem(dst, base, @intCast(@as(u32, @intCast(offset))));
                return;
            }

            const scratch = addressScratchReg(base, null);
            try self.emitAddressOffset(scratch, base, offset);
            try self.ldurbRegMem(dst, scratch, 0);
        }

        /// LDRSB with signed offset (i32).
        /// Handles arbitrary signed offsets by choosing the shortest exact encoding.
        pub fn ldrsbRegMemSoff(self: *Self, dst: GeneralReg, base: GeneralReg, offset: i32) Allocator.Error!void {
            if (offset >= -256 and offset <= 255) {
                try self.ldursbRegMem(dst, base, @intCast(offset));
                return;
            }

            if (offset >= 0 and offset <= 4095) {
                try self.ldrsbRegMem(dst, base, @intCast(@as(u32, @intCast(offset))));
                return;
            }

            const scratch = addressScratchReg(base, null);
            try self.emitAddressOffset(scratch, base, offset);
            try self.ldursbRegMem(dst, scratch, 0);
        }

        /// STRB with signed offset (i32).
        /// Handles arbitrary signed offsets by choosing the shortest exact encoding.
        pub fn strbRegMemSoff(self: *Self, src: GeneralReg, base: GeneralReg, offset: i32) Allocator.Error!void {
            if (offset >= -256 and offset <= 255) {
                try self.sturbRegMem(src, base, @intCast(offset));
                return;
            }

            if (offset >= 0 and offset <= 4095) {
                try self.strbRegMem(src, base, @intCast(@as(u32, @intCast(offset))));
                return;
            }

            const scratch = addressScratchReg(base, src);
            try self.emitAddressOffset(scratch, base, offset);
            try self.sturbRegMem(src, scratch, 0);
        }

        /// LDRH with signed offset (i32).
        /// Handles arbitrary signed offsets by choosing the shortest exact encoding.
        pub fn ldrhRegMemSoff(self: *Self, dst: GeneralReg, base: GeneralReg, offset: i32) Allocator.Error!void {
            if (offset >= -256 and offset <= 255) {
                try self.ldurhRegMem(dst, base, @intCast(offset));
                return;
            }

            if (offset >= 0) {
                const uoff: u32 = @intCast(offset);
                if ((uoff & 1) == 0) {
                    const scaled = uoff >> 1;
                    if (scaled <= 4095) {
                        try self.ldrhRegMem(dst, base, @intCast(scaled));
                        return;
                    }
                }
            }

            const scratch = addressScratchReg(base, null);
            try self.emitAddressOffset(scratch, base, offset);
            try self.ldurhRegMem(dst, scratch, 0);
        }

        /// LDRSH with signed offset (i32).
        /// Handles arbitrary signed offsets by choosing the shortest exact encoding.
        pub fn ldrshRegMemSoff(self: *Self, dst: GeneralReg, base: GeneralReg, offset: i32) Allocator.Error!void {
            if (offset >= -256 and offset <= 255) {
                try self.ldurshRegMem(dst, base, @intCast(offset));
                return;
            }

            if (offset >= 0) {
                const uoff: u32 = @intCast(offset);
                if ((uoff & 1) == 0) {
                    const scaled = uoff >> 1;
                    if (scaled <= 4095) {
                        try self.ldrshRegMem(dst, base, @intCast(scaled));
                        return;
                    }
                }
            }

            const scratch = addressScratchReg(base, null);
            try self.emitAddressOffset(scratch, base, offset);
            try self.ldurshRegMem(dst, scratch, 0);
        }

        /// STRH with signed offset (i32).
        /// Handles arbitrary signed offsets by choosing the shortest exact encoding.
        pub fn strhRegMemSoff(self: *Self, src: GeneralReg, base: GeneralReg, offset: i32) Allocator.Error!void {
            if (offset >= -256 and offset <= 255) {
                try self.sturhRegMem(src, base, @intCast(offset));
                return;
            }

            if (offset >= 0) {
                const uoff: u32 = @intCast(offset);
                if ((uoff & 1) == 0) {
                    const scaled = uoff >> 1;
                    if (scaled <= 4095) {
                        try self.strhRegMem(src, base, @intCast(scaled));
                        return;
                    }
                }
            }

            const scratch = addressScratchReg(base, src);
            try self.emitAddressOffset(scratch, base, offset);
            try self.sturhRegMem(src, scratch, 0);
        }

        // Stack instructions

        /// STP (store pair) - commonly used for pushing to stack
        pub fn stpPreIndex(self: *Self, width: RegisterWidth, reg1: GeneralReg, reg2: GeneralReg, base: GeneralReg, imm_offset: i7) Allocator.Error!void {
            // STP <Xt1>, <Xt2>, [<Xn|SP>, #<imm>]!
            // ARM encoding: opc 101 V 0110 imm7 Rt2 Rn Rt
            // bits 31-30: opc (10 for 64-bit, 00 for 32-bit)
            // bits 29-27: 101
            // bit 26: V (0 for scalar)
            // bits 25-22: 0110 (pre-index marker)
            // bits 21-15: imm7 (signed, scaled by register size)
            // bits 14-10: Rt2
            // bits 9-5: Rn (base register)
            // bits 4-0: Rt
            const opc: u2 = if (width == .w64) 0b10 else 0b00;
            const imm7: u7 = @bitCast(imm_offset);
            const inst: u32 = (@as(u32, opc) << 30) |
                (0b101 << 27) |
                (0b0 << 26) |
                (0b0110 << 22) | // Pre-index: bits 25-22 = 0110
                (@as(u32, imm7) << 15) |
                (@as(u32, reg2.enc()) << 10) |
                (@as(u32, base.enc()) << 5) |
                reg1.enc();
            try self.emit32(inst);
        }

        /// LDP (load pair) - commonly used for popping from stack
        pub fn ldpPostIndex(self: *Self, width: RegisterWidth, reg1: GeneralReg, reg2: GeneralReg, base: GeneralReg, imm_offset: i7) Allocator.Error!void {
            // LDP <Xt1>, <Xt2>, [<Xn|SP>], #<imm>
            // ARM encoding: opc 101 V opc2 L imm7 Rt2 Rn Rt
            // bits 31-30: opc (10 for 64-bit, 00 for 32-bit)
            // bits 29-27: 101
            // bit 26: V (0 for scalar)
            // bits 25-23: 001 (post-index addressing mode)
            // bit 22: L (1 for load LDP, 0 for store STP)
            // bits 21-15: imm7 (signed, scaled by register size)
            // bits 14-10: Rt2
            // bits 9-5: Rn (base register)
            // bits 4-0: Rt
            const opc: u2 = if (width == .w64) 0b10 else 0b00;
            const imm7: u7 = @bitCast(imm_offset);
            const inst: u32 = (@as(u32, opc) << 30) |
                (0b101 << 27) |
                (0b0 << 26) |
                (0b001 << 23) | // Post-index mode: bits 25-23 = 001
                (0b1 << 22) | // L=1 for LDP (load)
                (@as(u32, imm7) << 15) |
                (@as(u32, reg2.enc()) << 10) |
                (@as(u32, base.enc()) << 5) |
                reg1.enc();
            try self.emit32(inst);
        }

        /// STP (store pair) with signed offset - no writeback
        /// Used for saving registers to pre-allocated frame slots
        pub fn stpSignedOffset(self: *Self, width: RegisterWidth, reg1: GeneralReg, reg2: GeneralReg, base: GeneralReg, imm_offset: i7) Allocator.Error!void {
            // STP <Xt1>, <Xt2>, [<Xn|SP>, #<imm>]
            // ARM encoding: opc 101 V 010 L imm7 Rt2 Rn Rt
            // bits 31-30: opc (10 for 64-bit, 00 for 32-bit)
            // bits 29-27: 101
            // bit 26: V (0 for scalar)
            // bits 25-23: 010 (signed offset, no writeback)
            // bit 22: L (0 for store STP)
            // bits 21-15: imm7 (signed, scaled by register size)
            // bits 14-10: Rt2
            // bits 9-5: Rn (base register)
            // bits 4-0: Rt
            const opc: u2 = if (width == .w64) 0b10 else 0b00;
            const imm7: u7 = @bitCast(imm_offset);
            const inst: u32 = (@as(u32, opc) << 30) |
                (0b101 << 27) |
                (0b0 << 26) |
                (0b010 << 23) | // Signed offset mode: bits 25-23 = 010
                (0b0 << 22) | // L=0 for STP (store)
                (@as(u32, imm7) << 15) |
                (@as(u32, reg2.enc()) << 10) |
                (@as(u32, base.enc()) << 5) |
                reg1.enc();
            try self.emit32(inst);
        }

        /// LDP (load pair) with signed offset - no writeback
        /// Used for restoring registers from pre-allocated frame slots
        pub fn ldpSignedOffset(self: *Self, width: RegisterWidth, reg1: GeneralReg, reg2: GeneralReg, base: GeneralReg, imm_offset: i7) Allocator.Error!void {
            // LDP <Xt1>, <Xt2>, [<Xn|SP>, #<imm>]
            // ARM encoding: opc 101 V 010 L imm7 Rt2 Rn Rt
            // bits 31-30: opc (10 for 64-bit, 00 for 32-bit)
            // bits 29-27: 101
            // bit 26: V (0 for scalar)
            // bits 25-23: 010 (signed offset, no writeback)
            // bit 22: L (1 for load LDP)
            // bits 21-15: imm7 (signed, scaled by register size)
            // bits 14-10: Rt2
            // bits 9-5: Rn (base register)
            // bits 4-0: Rt
            const opc: u2 = if (width == .w64) 0b10 else 0b00;
            const imm7: u7 = @bitCast(imm_offset);
            const inst: u32 = (@as(u32, opc) << 30) |
                (0b101 << 27) |
                (0b0 << 26) |
                (0b010 << 23) | // Signed offset mode: bits 25-23 = 010
                (0b1 << 22) | // L=1 for LDP (load)
                (@as(u32, imm7) << 15) |
                (@as(u32, reg2.enc()) << 10) |
                (@as(u32, base.enc()) << 5) |
                reg1.enc();
            try self.emit32(inst);
        }

        // Floating-point instructions

        /// Float type for instruction encoding
        pub const FloatType = enum(u1) {
            single = 0, // 32-bit float (S registers)
            double = 1, // 64-bit float (D registers)
        };

        /// FMOV (floating-point move register)
        pub fn fmovRegReg(self: *Self, ftype: FloatType, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            // FMOV <Sd>, <Sn> or FMOV <Dd>, <Dn>
            // 0 0 0 11110 ftype 1 0000 00 10000 Rn Rd
            try self.emitFloatUnary(ftype, 0b00, dst, src);
        }

        /// MOV Vd.16B, Vn.16B (alias of ORR Vd.16B, Vn.16B, Vn.16B).
        pub fn movVectorRegReg(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            const inst: u32 = 0x4EA01C00 |
                (@as(u32, src.enc()) << 16) |
                (@as(u32, src.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// Emit a register-only Advanced SIMD instruction whose opcode bits
        /// are supplied without Rm, Rn, or Rd.
        pub fn simdThreeReg(
            self: *Self,
            opcode: u32,
            dst: FloatReg,
            lhs: FloatReg,
            rhs: FloatReg,
        ) Allocator.Error!void {
            std.debug.assert((opcode & 0x001F03FF) == 0);
            try self.emit32(opcode |
                (@as(u32, rhs.enc()) << 16) |
                (@as(u32, lhs.enc()) << 5) |
                dst.enc());
        }

        /// Emit a register-only Advanced SIMD instruction whose opcode bits
        /// are supplied without Rn or Rd.
        pub fn simdTwoReg(
            self: *Self,
            opcode: u32,
            dst: FloatReg,
            src: FloatReg,
        ) Allocator.Error!void {
            std.debug.assert((opcode & 0x000003FF) == 0);
            try self.emit32(opcode |
                (@as(u32, src.enc()) << 5) |
                dst.enc());
        }

        fn simdElementImm5(lane_bits: u7, index: u4) u5 {
            return switch (lane_bits) {
                8 => (@as(u5, index) << 1) | 1,
                16 => (@as(u5, index) << 2) | 2,
                32 => (@as(u5, index) << 3) | 4,
                64 => (@as(u5, index) << 4) | 8,
                else => invariant("AArch64 emit invariant violated: SIMD lane width {d} is not 8, 16, 32, or 64", .{lane_bits}),
            };
        }

        pub fn duplicateGeneralToVector(
            self: *Self,
            dst: FloatReg,
            src: GeneralReg,
            lane_bits: u7,
        ) Allocator.Error!void {
            const opcode: u32 = switch (lane_bits) {
                8 => 0x4E010C00,
                16 => 0x4E020C00,
                32 => 0x4E040C00,
                64 => 0x4E080C00,
                else => invariant("AArch64 emit invariant violated: SIMD lane width {d} is not 8, 16, 32, or 64", .{lane_bits}),
            };
            try self.emit32(opcode | (@as(u32, src.enc()) << 5) | dst.enc());
        }

        pub fn insertGeneralVectorLane(
            self: *Self,
            dst: FloatReg,
            src: GeneralReg,
            lane_bits: u7,
            index: u4,
        ) Allocator.Error!void {
            const imm5 = simdElementImm5(lane_bits, index);
            try self.emit32(0x4E001C00 |
                (@as(u32, imm5) << 16) |
                (@as(u32, src.enc()) << 5) |
                dst.enc());
        }

        pub fn extractVectorLaneUnsigned(
            self: *Self,
            dst: GeneralReg,
            src: FloatReg,
            lane_bits: u7,
            index: u4,
        ) Allocator.Error!void {
            const imm5 = simdElementImm5(lane_bits, index);
            const opcode: u32 = if (lane_bits == 64) 0x4E003C00 else 0x0E003C00;
            try self.emit32(opcode |
                (@as(u32, imm5) << 16) |
                (@as(u32, src.enc()) << 5) |
                dst.enc());
        }

        /// FMOV from general register to float register
        pub fn fmovFloatFromGen(self: *Self, ftype: FloatType, dst: FloatReg, src: GeneralReg) Allocator.Error!void {
            // FMOV <Sd>, <Wn> (single) or FMOV <Dd>, <Xn> (double)
            const sf: u1 = @backingInt(ftype);
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b00 << 29) |
                (0b11110 << 24) |
                (@as(u32, @backingInt(ftype)) << 22) |
                (0b1 << 21) |
                (0b00 << 19) |
                (0b111 << 16) |
                (0b000000 << 10) |
                (@as(u32, src.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// FMOV from float register to general register
        pub fn fmovGenFromFloat(self: *Self, ftype: FloatType, dst: GeneralReg, src: FloatReg) Allocator.Error!void {
            // FMOV <Wd>, <Sn> (single) or FMOV <Xd>, <Dn> (double)
            const sf: u1 = @backingInt(ftype);
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b00 << 29) |
                (0b11110 << 24) |
                (@as(u32, @backingInt(ftype)) << 22) |
                (0b1 << 21) |
                (0b00 << 19) |
                (0b110 << 16) |
                (0b000000 << 10) |
                (@as(u32, src.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// Emit a scalar floating-point data-processing instruction with two sources:
        /// 0 0 0 11110 ftype 1 Rm opcode 10 Rn Rd
        fn emitFloatBinary(self: *Self, ftype: FloatType, opcode: u4, dst: FloatReg, src1: FloatReg, src2: FloatReg) Allocator.Error!void {
            const inst: u32 = (0b000 << 29) |
                (0b11110 << 24) |
                (@as(u32, @backingInt(ftype)) << 22) |
                (0b1 << 21) |
                (@as(u32, src2.enc()) << 16) |
                (@as(u32, opcode) << 12) |
                (0b10 << 10) |
                (@as(u32, src1.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// Emit a scalar floating-point data-processing instruction with one source:
        /// 0 0 0 11110 ftype 1 0000 opcode 10000 Rn Rd
        fn emitFloatUnary(self: *Self, ftype: FloatType, opcode: u2, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            const inst: u32 = (0b000 << 29) |
                (0b11110 << 24) |
                (@as(u32, @backingInt(ftype)) << 22) |
                (0b1 << 21) |
                (0b0000 << 17) |
                (@as(u32, opcode) << 15) |
                (0b10000 << 10) |
                (@as(u32, src.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// FADD (floating-point add)
        pub fn faddRegRegReg(self: *Self, ftype: FloatType, dst: FloatReg, src1: FloatReg, src2: FloatReg) Allocator.Error!void {
            // FADD <Sd>, <Sn>, <Sm> or FADD <Dd>, <Dn>, <Dm>
            // 0 0 0 11110 ftype 1 Rm 0010 10 Rn Rd
            try self.emitFloatBinary(ftype, 0b0010, dst, src1, src2);
        }

        /// FSUB (floating-point subtract)
        pub fn fsubRegRegReg(self: *Self, ftype: FloatType, dst: FloatReg, src1: FloatReg, src2: FloatReg) Allocator.Error!void {
            // FSUB <Sd>, <Sn>, <Sm> or FSUB <Dd>, <Dn>, <Dm>
            // 0 0 0 11110 ftype 1 Rm 0011 10 Rn Rd
            try self.emitFloatBinary(ftype, 0b0011, dst, src1, src2);
        }

        /// FMUL (floating-point multiply)
        pub fn fmulRegRegReg(self: *Self, ftype: FloatType, dst: FloatReg, src1: FloatReg, src2: FloatReg) Allocator.Error!void {
            // FMUL <Sd>, <Sn>, <Sm> or FMUL <Dd>, <Dn>, <Dm>
            // 0 0 0 11110 ftype 1 Rm 0000 10 Rn Rd
            try self.emitFloatBinary(ftype, 0b0000, dst, src1, src2);
        }

        /// FDIV (floating-point divide)
        pub fn fdivRegRegReg(self: *Self, ftype: FloatType, dst: FloatReg, src1: FloatReg, src2: FloatReg) Allocator.Error!void {
            // FDIV <Sd>, <Sn>, <Sm> or FDIV <Dd>, <Dn>, <Dm>
            // 0 0 0 11110 ftype 1 Rm 0001 10 Rn Rd
            try self.emitFloatBinary(ftype, 0b0001, dst, src1, src2);
        }

        /// FSQRT (floating-point square root)
        pub fn fsqrtRegReg(self: *Self, ftype: FloatType, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            // FSQRT <Sd>, <Sn> or FSQRT <Dd>, <Dn>
            // 0 0 0 11110 ftype 1 0000 11 10000 Rn Rd
            try self.emitFloatUnary(ftype, 0b11, dst, src);
        }

        /// FNEG (floating-point negate)
        pub fn fnegRegReg(self: *Self, ftype: FloatType, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            // FNEG <Sd>, <Sn> or FNEG <Dd>, <Dn>
            // 0 0 0 11110 ftype 1 0000 10 10000 Rn Rd
            try self.emitFloatUnary(ftype, 0b10, dst, src);
        }

        /// FABS (floating-point absolute value)
        pub fn fabsRegReg(self: *Self, ftype: FloatType, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            // FABS <Sd>, <Sn> or FABS <Dd>, <Dn>
            // 0 0 0 11110 ftype 1 0000 01 10000 Rn Rd
            try self.emitFloatUnary(ftype, 0b01, dst, src);
        }

        /// FCMP (floating-point compare)
        pub fn fcmpRegReg(self: *Self, ftype: FloatType, lhs: FloatReg, rhs: FloatReg) Allocator.Error!void {
            // FCMP <Sn>, <Sm> or FCMP <Dn>, <Dm>
            // 0 0 0 11110 ftype 1 Rm 00 1000 Rn 0 0 000
            const inst: u32 = (0b000 << 29) |
                (0b11110 << 24) |
                (@as(u32, @backingInt(ftype)) << 22) |
                (0b1 << 21) |
                (@as(u32, rhs.enc()) << 16) |
                (0b00 << 14) |
                (0b1000 << 10) |
                (@as(u32, lhs.enc()) << 5) |
                (0b00000 << 0);
            try self.emit32(inst);
        }

        /// SCVTF (signed integer to float)
        pub fn scvtfFloatFromGen(self: *Self, ftype: FloatType, dst: FloatReg, src: GeneralReg, src_width: RegisterWidth) Allocator.Error!void {
            // SCVTF <Sd>, <Wn> or SCVTF <Dd>, <Xn> etc.
            const sf = src_width.sf();
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b00 << 29) |
                (0b11110 << 24) |
                (@as(u32, @backingInt(ftype)) << 22) |
                (0b1 << 21) |
                (0b00 << 19) |
                (0b010 << 16) |
                (0b000000 << 10) |
                (@as(u32, src.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// UCVTF (unsigned integer to float)
        pub fn ucvtfFloatFromGen(self: *Self, ftype: FloatType, dst: FloatReg, src: GeneralReg, src_width: RegisterWidth) Allocator.Error!void {
            // UCVTF <Sd>, <Wn> or UCVTF <Dd>, <Xn> etc.
            // Same as SCVTF but opcode = 011 instead of 010
            const sf = src_width.sf();
            const inst: u32 = (@as(u32, sf) << 31) |
                (0b00 << 29) |
                (0b11110 << 24) |
                (@as(u32, @backingInt(ftype)) << 22) |
                (0b1 << 21) |
                (0b00 << 19) |
                (0b011 << 16) |
                (0b000000 << 10) |
                (@as(u32, src.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// FCVT (float to float conversion)
        pub fn fcvtFloatFloat(self: *Self, dst_type: FloatType, dst: FloatReg, src_type: FloatType, src: FloatReg) Allocator.Error!void {
            // FCVT <Sd>, <Dn> or FCVT <Dd>, <Sn>
            // 0 0 0 11110 src_type 1 0001 dst_type 10000 Rn Rd
            const opc: u2 = @backingInt(dst_type);
            const inst: u32 = (0b000 << 29) |
                (0b11110 << 24) |
                (@as(u32, @backingInt(src_type)) << 22) |
                (0b1 << 21) |
                (0b0001 << 17) |
                (@as(u32, opc) << 15) |
                (0b10000 << 10) |
                (@as(u32, src.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// LDR (load float register) with unsigned offset
        pub fn fldrRegMemUoff(self: *Self, ftype: FloatType, dst: FloatReg, base: GeneralReg, uoffset: u12) Allocator.Error!void {
            // LDR <St>, [<Xn|SP>, #<pimm>] (single) or LDR <Dt>, [<Xn|SP>, #<pimm>] (double)
            // size 111 1 01 01 imm12 Rn Rt
            const size: u2 = if (ftype == .double) 0b11 else 0b10;
            const inst: u32 = (@as(u32, size) << 30) |
                (0b111101 << 24) |
                (0b01 << 22) |
                (@as(u32, uoffset) << 10) |
                (@as(u32, base.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// STR (store float register) with unsigned offset
        pub fn fstrRegMemUoff(self: *Self, ftype: FloatType, src: FloatReg, base: GeneralReg, uoffset: u12) Allocator.Error!void {
            // STR <St>, [<Xn|SP>, #<pimm>] (single) or STR <Dt>, [<Xn|SP>, #<pimm>] (double)
            // size 111 1 01 00 imm12 Rn Rt
            const size: u2 = if (ftype == .double) 0b11 else 0b10;
            const inst: u32 = (@as(u32, size) << 30) |
                (0b111101 << 24) |
                (0b00 << 22) |
                (@as(u32, uoffset) << 10) |
                (@as(u32, base.enc()) << 5) |
                src.enc();
            try self.emit32(inst);
        }

        /// LDR floating-point register with signed offset (i32).
        /// Handles arbitrary signed offsets by choosing the shortest exact encoding.
        pub fn fldrRegMemSoff(self: *Self, ftype: FloatType, dst: FloatReg, base: GeneralReg, offset: i32) Allocator.Error!void {
            if (offset >= 0) {
                const scale: u5 = if (ftype == .double) 3 else 2;
                const uoff: u32 = @intCast(offset);
                if ((uoff & ((@as(u32, 1) << scale) - 1)) == 0) {
                    const scaled = uoff >> scale;
                    if (scaled <= 4095) {
                        try self.fldrRegMemUoff(ftype, dst, base, @intCast(scaled));
                        return;
                    }
                }
            }

            const scratch = addressScratchReg(base, null);
            try self.emitAddressOffset(scratch, base, offset);
            try self.fldrRegMemUoff(ftype, dst, scratch, 0);
        }

        /// STR floating-point register with signed offset (i32).
        /// Handles arbitrary signed offsets by choosing the shortest exact encoding.
        pub fn fstrRegMemSoff(self: *Self, ftype: FloatType, src: FloatReg, base: GeneralReg, offset: i32) Allocator.Error!void {
            if (offset >= 0) {
                const scale: u5 = if (ftype == .double) 3 else 2;
                const uoff: u32 = @intCast(offset);
                if ((uoff & ((@as(u32, 1) << scale) - 1)) == 0) {
                    const scaled = uoff >> scale;
                    if (scaled <= 4095) {
                        try self.fstrRegMemUoff(ftype, src, base, @intCast(scaled));
                        return;
                    }
                }
            }

            const scratch = addressScratchReg(base, null);
            try self.emitAddressOffset(scratch, base, offset);
            try self.fstrRegMemUoff(ftype, src, scratch, 0);
        }

        /// LDR <Qt>, [<Xn|SP>, #<pimm>] (128-bit SIMD register).
        pub fn ldrQRegMemUoff(self: *Self, dst: FloatReg, base: GeneralReg, uoffset: u12) Allocator.Error!void {
            const inst: u32 = 0x3dc00000 |
                (@as(u32, uoffset) << 10) |
                (@as(u32, base.enc()) << 5) |
                dst.enc();
            try self.emit32(inst);
        }

        /// STR <Qt>, [<Xn|SP>, #<pimm>] (128-bit SIMD register).
        pub fn strQRegMemUoff(self: *Self, src: FloatReg, base: GeneralReg, uoffset: u12) Allocator.Error!void {
            const inst: u32 = 0x3d800000 |
                (@as(u32, uoffset) << 10) |
                (@as(u32, base.enc()) << 5) |
                src.enc();
            try self.emit32(inst);
        }

        pub fn ldrQRegMemSoff(self: *Self, dst: FloatReg, base: GeneralReg, offset: i32) Allocator.Error!void {
            if (offset >= 0) {
                const uoff: u32 = @intCast(offset);
                if ((uoff & 15) == 0 and uoff / 16 <= 4095) {
                    try self.ldrQRegMemUoff(dst, base, @intCast(uoff / 16));
                    return;
                }
            }
            const scratch = addressScratchReg(base, null);
            try self.emitAddressOffset(scratch, base, offset);
            try self.ldrQRegMemUoff(dst, scratch, 0);
        }

        pub fn strQRegMemSoff(self: *Self, src: FloatReg, base: GeneralReg, offset: i32) Allocator.Error!void {
            if (offset >= 0) {
                const uoff: u32 = @intCast(offset);
                if ((uoff & 15) == 0 and uoff / 16 <= 4095) {
                    try self.strQRegMemUoff(src, base, @intCast(uoff / 16));
                    return;
                }
            }
            const scratch = addressScratchReg(base, null);
            try self.emitAddressOffset(scratch, base, offset);
            try self.strQRegMemUoff(src, scratch, 0);
        }
    }; // end of struct returned by Emit
}

// Target-specific Emit types for cross-platform testing
const LinuxEmit = Emit(.aarch64_aapcs);
const WinEmit = Emit(.aarch64_windows);
const MacEmit = Emit(.aarch64_apple);

fn testReadInst(buf: []const u8, inst_index: usize) u32 {
    const byte_index = inst_index * 4;
    return @as(u32, buf[byte_index]) |
        (@as(u32, buf[byte_index + 1]) << 8) |
        (@as(u32, buf[byte_index + 2]) << 16) |
        (@as(u32, buf[byte_index + 3]) << 24);
}

fn testInstBaseReg(inst: u32) u32 {
    return (inst >> 5) & 0x1F;
}

// Tests

test "mov reg, reg" {
    var asm_buf = LinuxEmit.init(std.testing.allocator);
    defer asm_buf.deinit();

    // mov x0, x1 should be encoded as: ORR X0, XZR, X1
    try asm_buf.movRegReg(.w64, .X0, .X1);
    // Expected: sf=1, opc=01, shift=00, N=0, Rm=1, imm6=0, Rn=31, Rd=0
    // 1 01 01010 00 0 00001 000000 11111 00000
    // = 0xAA0103E0
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xE0, 0x03, 0x01, 0xAA }, asm_buf.buf.items);
}

test "exclusive loads and stores encode 64-bit accesses" {
    var asm_buf = LinuxEmit.init(std.testing.allocator);
    defer asm_buf.deinit();

    // ldxr x1, [x2] = 0xC85F7C41
    try asm_buf.ldxr(.X1, .X2);
    // stxr w3, x1, [x2] = 0xC8037C41
    try asm_buf.stxr(.X3, .X1, .X2);
    // ldaxr x1, [x2] = 0xC85FFC41
    try asm_buf.ldaxr(.X1, .X2);
    // stlxr w3, x1, [x2] = 0xC803FC41
    try asm_buf.stlxr(.X3, .X1, .X2);
    try std.testing.expectEqualSlices(u8, &[_]u8{
        0x41, 0x7C, 0x5F, 0xC8,
        0x41, 0x7C, 0x03, 0xC8,
        0x41, 0xFC, 0x5F, 0xC8,
        0x41, 0xFC, 0x03, 0xC8,
    }, asm_buf.buf.items);
}

test "movz" {
    var asm_buf = LinuxEmit.init(std.testing.allocator);
    defer asm_buf.deinit();

    // movz x0, #0x1234
    try asm_buf.movz(.w64, .X0, 0x1234, 0);
    // Expected: sf=1, opc=10, hw=00, imm16=0x1234, Rd=0
    // = 0xD2824680
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x80, 0x46, 0x82, 0xD2 }, asm_buf.buf.items);
}

test "ret" {
    var asm_buf = LinuxEmit.init(std.testing.allocator);
    defer asm_buf.deinit();

    try asm_buf.ret();
    // RET (return to LR) = 0xD65F03C0
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xC0, 0x03, 0x5F, 0xD6 }, asm_buf.buf.items);
}

test "add reg, reg, imm12" {
    var asm_buf = LinuxEmit.init(std.testing.allocator);
    defer asm_buf.deinit();

    // add x0, x1, #0x10 (0x91004020)
    try asm_buf.addRegRegImm12(.w64, .X0, .X1, 0x10);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x20, 0x40, 0x00, 0x91 }, asm_buf.buf.items);
}

test "cmp reg, reg" {
    var asm_buf = LinuxEmit.init(std.testing.allocator);
    defer asm_buf.deinit();

    // cmp x0, x1 is subs xzr, x0, x1 (0xEB01001F)
    try asm_buf.cmpRegReg(.w64, .X0, .X1);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x1F, 0x00, 0x01, 0xEB }, asm_buf.buf.items);
}

test "conditional branch" {
    var asm_buf = LinuxEmit.init(std.testing.allocator);
    defer asm_buf.deinit();

    // b.eq +8 (0x54000040)
    try asm_buf.bcond(.eq, 8);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x40, 0x00, 0x00, 0x54 }, asm_buf.buf.items);
}

test "fadd" {
    var asm_buf = LinuxEmit.init(std.testing.allocator);
    defer asm_buf.deinit();

    // fadd d0, d1, d2 (0x1E622820)
    try asm_buf.faddRegRegReg(.double, .V0, .V1, .V2);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x20, 0x28, 0x62, 0x1E }, asm_buf.buf.items);
}

test "packed integer vector encodings" {
    var asm_buf = LinuxEmit.init(std.testing.allocator);
    defer asm_buf.deinit();

    // mov v3.16b, v7.16b
    try asm_buf.movVectorRegReg(.V3, .V7);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xE3, 0x1C, 0xA7, 0x4E }, asm_buf.buf.items);

    asm_buf.buf.clearRetainingCapacity();
    // add v3.16b, v7.16b, v12.16b
    try asm_buf.simdThreeReg(0x4E208400, .V3, .V7, .V12);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xE3, 0x84, 0x2C, 0x4E }, asm_buf.buf.items);
}

test "packed integer scalar lane bridges" {
    var asm_buf = LinuxEmit.init(std.testing.allocator);
    defer asm_buf.deinit();

    // dup v9.4s, w10
    try asm_buf.duplicateGeneralToVector(.V9, .X10, 32);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x49, 0x0D, 0x04, 0x4E }, asm_buf.buf.items);

    asm_buf.buf.clearRetainingCapacity();
    // ins v9.s[3], w10
    try asm_buf.insertGeneralVectorLane(.V9, .X10, 32, 3);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x49, 0x1D, 0x1C, 0x4E }, asm_buf.buf.items);

    asm_buf.buf.clearRetainingCapacity();
    // umov w10, v9.h[5]
    try asm_buf.extractVectorLaneUnsigned(.X10, .V9, 16, 5);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x2A, 0x3D, 0x16, 0x0E }, asm_buf.buf.items);
}

test "mul and umulh encode the low and high halves of a 64-bit product" {
    var asm_buf = LinuxEmit.init(std.testing.allocator);
    defer asm_buf.deinit();

    // mul x3, x4, x5 = 0x9B057C83; umulh x0, x1, x2 = 0x9BC27C20;
    // umulh x26, x27, x28 = 0x9BDC7F7A
    try asm_buf.mulRegRegReg(.w64, .X3, .X4, .X5);
    try asm_buf.umulhRegRegReg(.X0, .X1, .X2);
    try asm_buf.umulhRegRegReg(.X26, .X27, .X28);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x83, 0x7C, 0x05, 0x9B, 0x20, 0x7C, 0xC2, 0x9B, 0x7A, 0x7F, 0xDC, 0x9B }, asm_buf.buf.items);
}

test "ldar encodes acquire loads" {
    var asm_buf = LinuxEmit.init(std.testing.allocator);
    defer asm_buf.deinit();

    // ldar x0, [x1] = 0xC8DFFC20; ldar w2, [x3] = 0x88DFFC62
    try asm_buf.ldarRegMem(.w64, .X0, .X1);
    try asm_buf.ldarRegMem(.w32, .X2, .X3);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x20, 0xFC, 0xDF, 0xC8, 0x62, 0xFC, 0xDF, 0x88 }, asm_buf.buf.items);
}

test "signed-offset memory helpers use exact byte offsets" {
    var asm_buf = LinuxEmit.init(std.testing.allocator);
    defer asm_buf.deinit();

    try asm_buf.ldrRegMemSoff(.w64, .X0, .FP, 260);
    try std.testing.expectEqual(@as(usize, 12), asm_buf.buf.items.len);
    try std.testing.expectEqual(@as(u32, @backingInt(Registers.GeneralReg.IP0)), testInstBaseReg(testReadInst(asm_buf.buf.items, 2)));

    asm_buf.buf.clearRetainingCapacity();
    try asm_buf.fldrRegMemSoff(.double, .V0, .FP, 260);
    try std.testing.expectEqual(@as(usize, 12), asm_buf.buf.items.len);
    try std.testing.expectEqual(@as(u32, @backingInt(Registers.GeneralReg.IP0)), testInstBaseReg(testReadInst(asm_buf.buf.items, 2)));

    asm_buf.buf.clearRetainingCapacity();
    try asm_buf.strhRegMemSoff(.IP0, .FP, 257);
    try std.testing.expectEqual(@as(usize, 12), asm_buf.buf.items.len);
    try std.testing.expectEqual(@as(u32, @backingInt(Registers.GeneralReg.IP1)), testInstBaseReg(testReadInst(asm_buf.buf.items, 2)));

    asm_buf.buf.clearRetainingCapacity();
    try asm_buf.ldrbRegMemSoff(.X0, .IP0, 5000);
    try std.testing.expectEqual(@as(usize, 12), asm_buf.buf.items.len);
    try std.testing.expectEqual(@as(u32, @backingInt(Registers.GeneralReg.IP1)), testInstBaseReg(testReadInst(asm_buf.buf.items, 2)));
}

test "condition invert" {
    try std.testing.expectEqual(LinuxEmit.Condition.ne, LinuxEmit.Condition.eq.invert());
    try std.testing.expectEqual(LinuxEmit.Condition.eq, LinuxEmit.Condition.ne.invert());
    try std.testing.expectEqual(LinuxEmit.Condition.lt, LinuxEmit.Condition.ge.invert());
    try std.testing.expectEqual(LinuxEmit.Condition.ge, LinuxEmit.Condition.lt.invert());
}

// Multi-target calling convention tests - verify AAPCS64 is uniform across all aarch64 targets

test "CC constants identical across all aarch64 targets" {
    // All aarch64 targets use AAPCS64 - 8 param regs
    try std.testing.expectEqual(@as(usize, 8), LinuxEmit.CC.PARAM_REGS.len);
    try std.testing.expectEqual(@as(usize, 8), WinEmit.CC.PARAM_REGS.len);
    try std.testing.expectEqual(@as(usize, 8), MacEmit.CC.PARAM_REGS.len);

    // 8 float param regs
    try std.testing.expectEqual(@as(usize, 8), LinuxEmit.CC.FLOAT_PARAM_REGS.len);
    try std.testing.expectEqual(@as(usize, 8), WinEmit.CC.FLOAT_PARAM_REGS.len);
    try std.testing.expectEqual(@as(usize, 8), MacEmit.CC.FLOAT_PARAM_REGS.len);

    // 2 return regs (X0, X1)
    try std.testing.expectEqual(@as(usize, 2), LinuxEmit.CC.RETURN_REGS.len);
    try std.testing.expectEqual(@as(usize, 2), WinEmit.CC.RETURN_REGS.len);
    try std.testing.expectEqual(@as(usize, 2), MacEmit.CC.RETURN_REGS.len);

    // No shadow space on any aarch64 target
    try std.testing.expectEqual(@as(u8, 0), LinuxEmit.CC.SHADOW_SPACE);
    try std.testing.expectEqual(@as(u8, 0), WinEmit.CC.SHADOW_SPACE);
    try std.testing.expectEqual(@as(u8, 0), MacEmit.CC.SHADOW_SPACE);
}

/// What the PC-relative address sequence actually computes at run time, given
/// where the sequence sits in memory. Mirrors the hardware so the test below
/// checks the resulting address rather than just the bits.
fn evalPcRelSequence(base: u64, instr_offset: u64, words: [4]u32) u64 {
    // ADR Xd, #imm—anchor. The test emits it with imm 0, so Xd = PC.
    const adr = words[0];
    std.debug.assert((adr >> 24) & 0x1F == 0b10000 and adr >> 31 == 0);
    const anchor = base + instr_offset;
    // MOVZ Xs, #lo16 then MOVK Xs, #hi16, LSL #16.
    const lo16: u64 = (words[1] >> 5) & 0xFFFF;
    const hi16: u64 = (words[2] >> 5) & 0xFFFF;
    const magnitude = (hi16 << 16) | lo16;
    // ADD or SUB Xd, Xd, Xs.
    const subtract = (words[3] >> 30) & 1 == 1;
    return if (subtract) anchor - magnitude else anchor + magnitude;
}

test "pc-relative address sequence reaches targets past ADR's range" {
    // A pair of 12-bit immediates could only express 16 MiB, and a page-based
    // ADRP form is wrong by the load bias whenever the code does not land
    // page-aligned. These cases cover both failure shapes: distances past
    // 16 MiB, and bases at arbitrary in-page offsets.
    const cases = [_]struct { instr: u64, target: u64 }{
        .{ .instr = 0, .target = 0 },
        .{ .instr = 0x1000, .target = 0 },
        .{ .instr = 0, .target = 0xFFF },
        .{ .instr = 0x40, .target = 0x1_000_000 },
        .{ .instr = 0x1_000_000, .target = 0x40 },
        .{ .instr = 0x100, .target = 0x22E_4B2C },
        .{ .instr = 0x22E_4B2C, .target = 0x100 },
        .{ .instr = 0, .target = 0x7FFF_F000 },
    };

    for (cases) |case| {
        // Bases deliberately not page-aligned: linked sections land mid-page.
        for ([_]u64{ 0x1_0000_0000, 0x4000, 0x1_0000_2830 }) |base| {
            var asm_buf = LinuxEmit.init(std.testing.allocator);
            defer asm_buf.deinit();

            const rel: i64 = @as(i64, @intCast(case.target)) - @as(i64, @intCast(case.instr));
            const subtract = rel < 0;
            const abs_rel: u64 = if (subtract) @intCast(-rel) else @intCast(rel);
            try asm_buf.pcRelAddrSequence(
                .X3,
                .X9,
                @truncate(abs_rel),
                @truncate(abs_rel >> 16),
                subtract,
            );

            var words: [4]u32 = undefined;
            for (0..4) |i| {
                words[i] = @bitCast(asm_buf.buf.items[i * 4 ..][0..4].*);
            }
            try std.testing.expectEqual(
                base + case.target,
                evalPcRelSequence(base, case.instr, words),
            );
        }
    }
}
