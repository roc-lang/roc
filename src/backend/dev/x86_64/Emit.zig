//! x86_64 instruction encoding.
//!
//! This module provides low-level x86_64 instruction encoding for the dev backend.
//! It generates machine code bytes that can be executed directly on x86_64 processors.
//!
//! The Emit function is parameterized by the dev-backend `Abi`, which selects
//! the calling convention at comptime.

const std = @import("std");
const Allocator = std.mem.Allocator;
const Abi = @import("../isa.zig").Abi;
const Registers = @import("Registers.zig");
const RegisterWidth = Registers.RegisterWidth;
const SystemV = @import("SystemV.zig");
const WindowsFastcall = @import("WindowsFastcall.zig");

const Relocation = @import("../Relocation.zig").IndexedRelocation;

/// x86_64 instruction emitter for generating machine code.
/// Parameterized by the calling convention of the code it emits.
pub fn Emit(comptime machine_abi: Abi) type {
    if (machine_abi.isa() != .x86_64) {
        @compileError("x86_64.Emit requires an x86_64 ABI");
    }

    return struct {
        const Self = @This();

        // Re-export register types so CallBuilder can access them via EmitType
        pub const GeneralReg = Registers.GeneralReg;
        pub const FloatReg = Registers.FloatReg;

        /// The ABI this Emit was instantiated for
        pub const code_abi = machine_abi;

        /// Calling convention constants derived from target
        pub const CC = struct {
            pub const PARAM_REGS = if (machine_abi.isWindows())
                WindowsFastcall.GENERAL_PARAM_REGS
            else
                SystemV.GENERAL_PARAM_REGS;

            pub const FLOAT_PARAM_REGS = if (machine_abi.isWindows())
                WindowsFastcall.FLOAT_PARAM_REGS
            else
                SystemV.FLOAT_PARAM_REGS;

            pub const RETURN_REGS = if (machine_abi.isWindows())
                [_]Registers.GeneralReg{.RAX}
            else
                [_]Registers.GeneralReg{ .RAX, .RDX };

            pub const SHADOW_SPACE: u8 = if (machine_abi.isWindows()) 32 else 0;
            pub const SCRATCH_REG = Registers.GeneralReg.R11;
            pub const BASE_PTR = Registers.GeneralReg.RBP;
            pub const STACK_PTR = Registers.GeneralReg.RSP;
            pub const STACK_ALIGNMENT: u32 = 16;

            /// Roc-internal return registers, in order, for results of
            /// compiled-proc calls; a result of several words fills them from
            /// the first.
            pub const ROC_RET_REGS = [_]Registers.GeneralReg{ .RAX, .RDX, .RCX, .R8, .R9, .R10, .R11, .RDI, .RSI };
            /// Register that addresses the caller's stack arguments in
            /// internal procs that receive them. The frame pointer does, since
            /// incoming arguments sit at a fixed offset above it.
            pub const CALLER_STACK_ARG_BASE_REG = BASE_PTR;
            /// Offset of the first incoming stack argument from
            /// `CALLER_STACK_ARG_BASE_REG`: the saved frame pointer and the
            /// return address, then the shadow space.
            pub const INCOMING_STACK_ARG_BASE_OFFSET: i32 = 16 + @as(i32, SHADOW_SPACE);
            /// Register a frame-replacing call hands to the frame teardown:
            /// the callee's address. It carries no argument, is not
            /// callee-saved, and is not used by address materialization.
            pub const TAIL_CALL_TARGET_REG = Registers.GeneralReg.R11;
            /// The stack-pointer distance to the callee's frame. x86_64's
            /// tail calls do not use it; R10 is free for it like R11.
            pub const TAIL_CALL_DELTA_REG = Registers.GeneralReg.R10;
            /// Callee-saved register that holds an entrypoint's result pointer.
            pub const RESULT_PTR_SAVE_REG = Registers.GeneralReg.RBX;
            /// Callee-saved register that holds the RocOps pointer.
            pub const ROC_OPS_SAVE_REG = Registers.GeneralReg.R12;
            /// Register that holds an immediate result while it is stored
            /// through the hidden return pointer, which `SCRATCH_REG` holds.
            pub const RET_PTR_COPY_REG = Registers.GeneralReg.RAX;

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

        /// Get the current code offset
        pub fn offset(self: *const Self) u64 {
            return @intCast(self.buf.items.len);
        }

        // REX prefix helpers

        /// REX prefix byte layout: 0100WRXB
        const REX_BASE: u8 = 0b0100_0000;

        /// Build a REX prefix byte
        fn rex(w: u1, r: u1, x: u1, b: u1) u8 {
            return REX_BASE | (@as(u8, w) << 3) | (@as(u8, r) << 2) | (@as(u8, x) << 1) | b;
        }

        /// Emit REX prefix if needed for 64-bit operation or extended registers
        fn emitRex(self: *Self, width: RegisterWidth, reg: ?GeneralReg, rm: ?GeneralReg) Allocator.Error!void {
            const w: u1 = if (width.requiresRexW()) 1 else 0;
            const r: u1 = if (reg) |r_reg| r_reg.rexR() else 0;
            const b: u1 = if (rm) |rm_reg| rm_reg.rexB() else 0;

            // Always emit REX for 64-bit ops or extended registers
            if (w == 1 or r == 1 or b == 1) {
                try self.buf.append(self.allocator, rex(w, r, 0, b));
            }
        }

        fn emitRexForByteMem(self: *Self, reg: GeneralReg, rm: GeneralReg) Allocator.Error!void {
            const r: u1 = reg.rexR();
            const b: u1 = rm.rexB();
            if (r == 1 or b == 1 or reg.requiresRexForByteOp()) {
                try self.buf.append(self.allocator, rex(0, r, 0, b));
            }
        }

        // ModR/M byte helpers

        /// Build a ModR/M byte
        fn modRM(mod: u2, reg: u3, rm: u3) u8 {
            return (@as(u8, mod) << 6) | (@as(u8, reg) << 3) | rm;
        }

        // Movement instructions

        /// MOV reg, reg (64-bit)
        pub fn movRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg) Allocator.Error!void {
            if (width.requiresSizeOverride()) {
                try self.buf.append(self.allocator, 0x66); // Operand size override
            }
            try self.emitRex(width, src, dst);
            try self.buf.append(self.allocator, 0x89); // MOV r/m, r
            try self.buf.append(self.allocator, modRM(0b11, src.enc(), dst.enc()));
        }

        /// XCHG reg, reg (exchange two registers)
        pub fn xchgRegReg(self: *Self, width: RegisterWidth, a: GeneralReg, b: GeneralReg) Allocator.Error!void {
            if (width.requiresSizeOverride()) {
                try self.buf.append(self.allocator, 0x66);
            }
            try self.emitRex(width, a, b);
            try self.buf.append(self.allocator, 0x87); // XCHG r/m, r
            try self.buf.append(self.allocator, modRM(0b11, a.enc(), b.enc()));
        }

        /// MOV reg, imm64 (movabs)
        pub fn movRegImm64(self: *Self, dst: GeneralReg, imm: i64) Allocator.Error!void {
            try self.emitRex(.w64, null, dst);
            try self.buf.append(self.allocator, 0xB8 + @as(u8, dst.enc())); // MOV r64, imm64
            try self.buf.appendSlice(self.allocator, &@as([8]u8, @bitCast(imm)));
        }

        /// MOV reg, imm32 (sign-extended to 64-bit): always `REX.W C7 /0
        /// imm32`, seven bytes with the immediate three bytes in.
        pub fn movRegImm32(self: *Self, dst: GeneralReg, imm: i32) Allocator.Error!void {
            try self.emitRex(.w64, null, dst);
            try self.buf.append(self.allocator, 0xC7); // MOV r/m64, imm32
            try self.buf.append(self.allocator, modRM(0b11, 0, dst.enc()));
            try self.buf.appendSlice(self.allocator, &@as([4]u8, @bitCast(imm)));
        }

        /// MOV r32, imm32 (`B8+rd`), which zero-extends into the full
        /// 64-bit register.
        pub fn movRegImm32ZeroExtend(self: *Self, dst: GeneralReg, imm: u32) Allocator.Error!void {
            try self.emitRex(.w32, null, dst);
            try self.buf.append(self.allocator, 0xB8 + @as(u8, dst.enc()));
            try self.buf.appendSlice(self.allocator, &@as([4]u8, @bitCast(imm)));
        }

        /// Load `value` into `dst` with the shortest move that produces it:
        /// the zero-extending 32-bit move for a value in `0..2^32`, the
        /// sign-extending one for another `i32`, and `movabs` otherwise.
        pub fn movRegImm(self: *Self, dst: GeneralReg, value: i64) Allocator.Error!void {
            if (std.math.cast(u32, value)) |imm| return self.movRegImm32ZeroExtend(dst, imm);
            if (std.math.cast(i32, value)) |imm| return self.movRegImm32(dst, imm);
            try self.movRegImm64(dst, value);
        }

        // Arithmetic instructions

        /// ADD reg, reg
        pub fn addRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg) Allocator.Error!void {
            try self.emitRex(width, src, dst);
            try self.buf.append(self.allocator, 0x01); // ADD r/m, r
            try self.buf.append(self.allocator, modRM(0b11, src.enc(), dst.enc()));
        }

        /// SUB reg, reg
        pub fn subRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg) Allocator.Error!void {
            try self.emitRex(width, src, dst);
            try self.buf.append(self.allocator, 0x29); // SUB r/m, r
            try self.buf.append(self.allocator, modRM(0b11, src.enc(), dst.enc()));
        }

        /// ADC reg, reg (add with carry)
        pub fn adcRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg) Allocator.Error!void {
            try self.emitRex(width, src, dst);
            try self.buf.append(self.allocator, 0x11); // ADC r/m, r
            try self.buf.append(self.allocator, modRM(0b11, src.enc(), dst.enc()));
        }

        /// SBB reg, reg (subtract with borrow)
        pub fn sbbRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg) Allocator.Error!void {
            try self.emitRex(width, src, dst);
            try self.buf.append(self.allocator, 0x19); // SBB r/m, r
            try self.buf.append(self.allocator, modRM(0b11, src.enc(), dst.enc()));
        }

        /// IMUL reg, reg (signed multiply, result in first reg)
        pub fn imulRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg) Allocator.Error!void {
            try self.emitRex(width, dst, src);
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0xAF); // IMUL r, r/m
            try self.buf.append(self.allocator, modRM(0b11, dst.enc(), src.enc()));
        }

        /// POPCNT dst, src (population count)—`F3 0F B8 /r`. dst is ModRM.reg.
        pub fn popcntRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg) Allocator.Error!void {
            try self.buf.append(self.allocator, 0xF3); // mandatory prefix
            try self.emitRex(width, dst, src);
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0xB8);
            try self.buf.append(self.allocator, modRM(0b11, dst.enc(), src.enc()));
        }

        /// BSR dst, src (index of highest set bit)—`0F BD /r`. dst is ModRM.reg.
        ///
        /// Sets ZF when src is zero and leaves dst architecturally undefined,
        /// so callers must select the zero result themselves. This is the
        /// x86-64 baseline's bit scan; LZCNT is the same opcode behind an `F3`
        /// prefix, which older CPUs ignore, decoding LZCNT as BSR and silently
        /// answering `63 - n` where LZCNT would answer `n`.
        pub fn bsrRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg) Allocator.Error!void {
            try self.emitRex(width, dst, src);
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0xBD);
            try self.buf.append(self.allocator, modRM(0b11, dst.enc(), src.enc()));
        }

        /// BSF dst, src (index of lowest set bit)—`0F BC /r`. dst is ModRM.reg.
        ///
        /// Sets ZF when src is zero and leaves dst architecturally undefined.
        /// See `bsrRegReg` for how this relates to TZCNT.
        pub fn bsfRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg) Allocator.Error!void {
            try self.emitRex(width, dst, src);
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0xBC);
            try self.buf.append(self.allocator, modRM(0b11, dst.enc(), src.enc()));
        }

        /// LZCNT dst, src (count leading zeros)—`F3 0F BD /r`. dst is ModRM.reg.
        pub fn lzcntRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg) Allocator.Error!void {
            try self.buf.append(self.allocator, 0xF3); // mandatory prefix
            try self.emitRex(width, dst, src);
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0xBD);
            try self.buf.append(self.allocator, modRM(0b11, dst.enc(), src.enc()));
        }

        /// TZCNT dst, src (count trailing zeros)—`F3 0F BC /r`. dst is ModRM.reg.
        pub fn tzcntRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg) Allocator.Error!void {
            try self.buf.append(self.allocator, 0xF3); // mandatory prefix
            try self.emitRex(width, dst, src);
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0xBC);
            try self.buf.append(self.allocator, modRM(0b11, dst.enc(), src.enc()));
        }

        /// MUL r64 - unsigned widening multiply: RDX:RAX = RAX * src
        /// Result: low 64 bits in RAX, high 64 bits in RDX
        pub fn mulReg(self: *Self, width: RegisterWidth, src: GeneralReg) Allocator.Error!void {
            try self.emitRex(width, null, src);
            try self.buf.append(self.allocator, 0xF7); // MUL r/m
            try self.buf.append(self.allocator, modRM(0b11, 4, src.enc())); // /4 = MUL
        }

        /// ADD reg, imm (sign-extended): the imm8 form when `imm` fits a
        /// signed byte.
        pub fn addRegImm32(self: *Self, width: RegisterWidth, dst: GeneralReg, imm: i32) Allocator.Error!void {
            try self.emitAluRegImm(width, 0, 0x05, dst, imm);
        }

        /// ADD reg, imm (convenience wrapper using 64-bit width)
        pub fn addImm(self: *Self, dst: GeneralReg, imm: i32) Allocator.Error!void {
            try self.addRegImm32(.w64, dst, imm);
        }

        /// SUB reg, imm (sign-extended): the imm8 form when `imm` fits a
        /// signed byte.
        pub fn subRegImm32(self: *Self, width: RegisterWidth, dst: GeneralReg, imm: i32) Allocator.Error!void {
            try self.emitAluRegImm(width, 5, 0x2D, dst, imm);
        }

        /// A group-1 ALU operation (`/digit`) of `reg` with a sign-extended
        /// immediate: `83 /digit ib` when `imm` fits a signed byte, else the
        /// one-byte RAX form `rax_opcode imm32` or `81 /digit imm32`. Both
        /// immediate forms sign-extend, so they compute the same result.
        fn emitAluRegImm(self: *Self, width: RegisterWidth, digit: u3, rax_opcode: u8, reg: GeneralReg, imm: i32) Allocator.Error!void {
            std.debug.assert(width == .w32 or width == .w64);
            try self.emitRex(width, null, reg);
            if (std.math.cast(i8, imm)) |imm8| {
                try self.buf.appendSlice(self.allocator, &.{ 0x83, modRM(0b11, digit, reg.enc()), @bitCast(imm8) });
                return;
            }
            if (reg == .RAX) {
                try self.buf.append(self.allocator, rax_opcode);
            } else {
                try self.buf.appendSlice(self.allocator, &.{ 0x81, modRM(0b11, digit, reg.enc()) });
            }
            try self.buf.appendSlice(self.allocator, &@as([4]u8, @bitCast(imm)));
        }

        /// CMP reg, reg
        pub fn cmpRegReg(self: *Self, width: RegisterWidth, a: GeneralReg, b: GeneralReg) Allocator.Error!void {
            if (width.requiresSizeOverride()) {
                try self.buf.append(self.allocator, 0x66);
            }
            try self.emitRex(width, b, a);
            try self.buf.append(self.allocator, 0x39); // CMP r/m, r
            try self.buf.append(self.allocator, modRM(0b11, b.enc(), a.enc()));
        }

        /// CMP reg, imm (sign-extended): the imm8 form when `imm` fits a
        /// signed byte.
        pub fn cmpRegImm32(self: *Self, width: RegisterWidth, reg: GeneralReg, imm: i32) Allocator.Error!void {
            try self.emitAluRegImm(width, 7, 0x3D, reg, imm);
        }

        /// TEST reg, reg (AND without storing result, sets flags)
        pub fn testRegReg(self: *Self, width: RegisterWidth, a: GeneralReg, b: GeneralReg) Allocator.Error!void {
            if (width.requiresSizeOverride()) {
                try self.buf.append(self.allocator, 0x66);
            }
            try self.emitRex(width, b, a);
            try self.buf.append(self.allocator, 0x85); // TEST r/m, r
            try self.buf.append(self.allocator, modRM(0b11, b.enc(), a.enc()));
        }

        /// NEG reg (two's complement negation)
        pub fn negReg(self: *Self, width: RegisterWidth, reg: GeneralReg) Allocator.Error!void {
            if (width.requiresSizeOverride()) {
                try self.buf.append(self.allocator, 0x66);
            }
            try self.emitRex(width, null, reg);
            try self.buf.append(self.allocator, 0xF7);
            try self.buf.append(self.allocator, modRM(0b11, 3, reg.enc()));
        }

        /// NOT reg (one's complement)
        pub fn notReg(self: *Self, width: RegisterWidth, reg: GeneralReg) Allocator.Error!void {
            if (width.requiresSizeOverride()) {
                try self.buf.append(self.allocator, 0x66);
            }
            try self.emitRex(width, null, reg);
            try self.buf.append(self.allocator, 0xF7);
            try self.buf.append(self.allocator, modRM(0b11, 2, reg.enc()));
        }

        /// IDIV reg (signed divide RDX:RAX by reg, quotient in RAX, remainder in RDX)
        pub fn idivReg(self: *Self, width: RegisterWidth, reg: GeneralReg) Allocator.Error!void {
            if (width.requiresSizeOverride()) {
                try self.buf.append(self.allocator, 0x66);
            }
            try self.emitRex(width, null, reg);
            try self.buf.append(self.allocator, 0xF7);
            try self.buf.append(self.allocator, modRM(0b11, 7, reg.enc())); // /7 = IDIV
        }

        /// DIV reg (unsigned divide RDX:RAX by reg, quotient in RAX, remainder in RDX)
        pub fn divReg(self: *Self, width: RegisterWidth, reg: GeneralReg) Allocator.Error!void {
            if (width.requiresSizeOverride()) {
                try self.buf.append(self.allocator, 0x66);
            }
            try self.emitRex(width, null, reg);
            try self.buf.append(self.allocator, 0xF7);
            try self.buf.append(self.allocator, modRM(0b11, 6, reg.enc())); // /6 = DIV
        }

        /// CQO (sign-extend RAX into RDX:RAX for 64-bit division)
        pub fn cqo(self: *Self) Allocator.Error!void {
            try self.buf.append(self.allocator, 0x48); // REX.W
            try self.buf.append(self.allocator, 0x99); // CQO
        }

        /// CDQ (sign-extend EAX into EDX:EAX for 32-bit division)
        pub fn cdq(self: *Self) Allocator.Error!void {
            try self.buf.append(self.allocator, 0x99); // CDQ
        }

        /// AND reg, reg
        pub fn andRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg) Allocator.Error!void {
            if (width.requiresSizeOverride()) {
                try self.buf.append(self.allocator, 0x66);
            }
            try self.emitRex(width, src, dst);
            try self.buf.append(self.allocator, 0x21); // AND r/m, r
            try self.buf.append(self.allocator, modRM(0b11, src.enc(), dst.enc()));
        }

        /// AND r64, imm8 - AND register with sign-extended immediate byte
        /// Used after SETCC to mask the result to just the lowest bit.
        pub fn andRegImm8(self: *Self, dst: GeneralReg, imm: i8) Allocator.Error!void {
            // REX.W prefix (0x48) + REX.B if dst is R8-R15
            try self.buf.append(self.allocator, rex(1, 0, 0, dst.rexB()));
            try self.buf.append(self.allocator, 0x83); // AND r/m64, imm8
            // ModRM: mod=11 (register), reg=4 (/4 for AND), rm=dst
            try self.buf.append(self.allocator, modRM(0b11, 4, dst.enc()));
            try self.buf.append(self.allocator, @bitCast(imm));
        }

        /// AND r64, imm32 - AND register with 32-bit immediate
        pub fn andRegImm32(self: *Self, dst: GeneralReg, imm: i32) Allocator.Error!void {
            // REX.W prefix (0x48) + REX.B if dst is R8-R15
            try self.buf.append(self.allocator, rex(1, 0, 0, dst.rexB()));
            try self.buf.append(self.allocator, 0x81); // AND r/m64, imm32
            // ModRM: mod=11 (register), reg=4 (/4 for AND), rm=dst
            try self.buf.append(self.allocator, modRM(0b11, 4, dst.enc()));
            try self.buf.appendSlice(self.allocator, &@as([4]u8, @bitCast(imm)));
        }

        /// OR reg, reg
        pub fn orRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg) Allocator.Error!void {
            if (width.requiresSizeOverride()) {
                try self.buf.append(self.allocator, 0x66);
            }
            try self.emitRex(width, src, dst);
            try self.buf.append(self.allocator, 0x09); // OR r/m, r
            try self.buf.append(self.allocator, modRM(0b11, src.enc(), dst.enc()));
        }

        /// XOR reg, reg
        pub fn xorRegReg(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg) Allocator.Error!void {
            if (width.requiresSizeOverride()) {
                try self.buf.append(self.allocator, 0x66);
            }
            try self.emitRex(width, src, dst);
            try self.buf.append(self.allocator, 0x31); // XOR r/m, r
            try self.buf.append(self.allocator, modRM(0b11, src.enc(), dst.enc()));
        }

        /// XOR reg, imm8 (XOR with sign-extended 8-bit immediate)
        pub fn xorRegImm8(self: *Self, width: RegisterWidth, reg: GeneralReg, imm: i8) Allocator.Error!void {
            if (width.requiresSizeOverride()) {
                try self.buf.append(self.allocator, 0x66);
            }
            try self.emitRex(width, null, reg);
            try self.buf.append(self.allocator, 0x83); // XOR r/m, imm8
            try self.buf.append(self.allocator, modRM(0b11, 6, reg.enc())); // /6 = XOR
            try self.buf.append(self.allocator, @bitCast(imm));
        }

        /// SHL reg, imm8 (shift left)
        pub fn shlRegImm8(self: *Self, width: RegisterWidth, reg: GeneralReg, imm: u8) Allocator.Error!void {
            if (width.requiresSizeOverride()) {
                try self.buf.append(self.allocator, 0x66);
            }
            try self.emitRex(width, null, reg);
            if (imm == 1) {
                try self.buf.append(self.allocator, 0xD1);
                try self.buf.append(self.allocator, modRM(0b11, 4, reg.enc()));
            } else {
                try self.buf.append(self.allocator, 0xC1);
                try self.buf.append(self.allocator, modRM(0b11, 4, reg.enc()));
                try self.buf.append(self.allocator, imm);
            }
        }

        /// SHR reg, imm8 (logical shift right)
        pub fn shrRegImm8(self: *Self, width: RegisterWidth, reg: GeneralReg, imm: u8) Allocator.Error!void {
            if (width.requiresSizeOverride()) {
                try self.buf.append(self.allocator, 0x66);
            }
            try self.emitRex(width, null, reg);
            if (imm == 1) {
                try self.buf.append(self.allocator, 0xD1);
                try self.buf.append(self.allocator, modRM(0b11, 5, reg.enc()));
            } else {
                try self.buf.append(self.allocator, 0xC1);
                try self.buf.append(self.allocator, modRM(0b11, 5, reg.enc()));
                try self.buf.append(self.allocator, imm);
            }
        }

        /// SAR reg, imm8 (arithmetic shift right)
        pub fn sarRegImm8(self: *Self, width: RegisterWidth, reg: GeneralReg, imm: u8) Allocator.Error!void {
            if (width.requiresSizeOverride()) {
                try self.buf.append(self.allocator, 0x66);
            }
            try self.emitRex(width, null, reg);
            if (imm == 1) {
                try self.buf.append(self.allocator, 0xD1);
                try self.buf.append(self.allocator, modRM(0b11, 7, reg.enc()));
            } else {
                try self.buf.append(self.allocator, 0xC1);
                try self.buf.append(self.allocator, modRM(0b11, 7, reg.enc()));
                try self.buf.append(self.allocator, imm);
            }
        }

        /// SHL reg, CL (shift left by CL register)
        pub fn shlRegCl(self: *Self, width: RegisterWidth, reg: GeneralReg) Allocator.Error!void {
            if (width.requiresSizeOverride()) {
                try self.buf.append(self.allocator, 0x66);
            }
            try self.emitRex(width, null, reg);
            try self.buf.append(self.allocator, 0xD3);
            try self.buf.append(self.allocator, modRM(0b11, 4, reg.enc()));
        }

        /// SHR reg, CL (logical shift right by CL register)
        pub fn shrRegCl(self: *Self, width: RegisterWidth, reg: GeneralReg) Allocator.Error!void {
            if (width.requiresSizeOverride()) {
                try self.buf.append(self.allocator, 0x66);
            }
            try self.emitRex(width, null, reg);
            try self.buf.append(self.allocator, 0xD3);
            try self.buf.append(self.allocator, modRM(0b11, 5, reg.enc()));
        }

        /// SAR reg, CL (arithmetic shift right by CL register)
        pub fn sarRegCl(self: *Self, width: RegisterWidth, reg: GeneralReg) Allocator.Error!void {
            if (width.requiresSizeOverride()) {
                try self.buf.append(self.allocator, 0x66);
            }
            try self.emitRex(width, null, reg);
            try self.buf.append(self.allocator, 0xD3);
            try self.buf.append(self.allocator, modRM(0b11, 7, reg.enc()));
        }

        // Control flow instructions

        /// RET (return from procedure)
        pub fn ret(self: *Self) Allocator.Error!void {
            try self.buf.append(self.allocator, 0xC3);
        }

        /// RET imm16 (return and pop imm16 bytes of arguments)
        pub fn retImm16(self: *Self, bytes: u16) Allocator.Error!void {
            try self.buf.append(self.allocator, 0xC2);
            try self.buf.appendSlice(self.allocator, &@as([2]u8, @bitCast(bytes)));
        }

        /// JMP r64 (jump to address in register)
        pub fn jmpReg(self: *Self, reg: GeneralReg) Allocator.Error!void {
            // JMP r64: FF /4
            if (reg.requiresRex()) {
                try self.buf.append(self.allocator, 0x41); // REX.B
            }
            try self.buf.append(self.allocator, 0xFF);
            try self.buf.append(self.allocator, modRM(0b11, 4, reg.enc())); // /4 = JMP
        }

        /// PUSH r64 (push register onto stack)
        pub fn push(self: *Self, reg: GeneralReg) Allocator.Error!void {
            // PUSH r64: 50+rd (or REX.B 50+rd for R8-R15)
            if (reg.requiresRex()) {
                try self.buf.append(self.allocator, 0x41); // REX.B
            }
            try self.buf.append(self.allocator, 0x50 + @as(u8, reg.enc()));
        }

        /// POP r64 (pop register from stack)
        pub fn pop(self: *Self, reg: GeneralReg) Allocator.Error!void {
            // POP r64: 58+rd (or REX.B 58+rd for R8-R15)
            if (reg.requiresRex()) {
                try self.buf.append(self.allocator, 0x41); // REX.B
            }
            try self.buf.append(self.allocator, 0x58 + @as(u8, reg.enc()));
        }

        /// JMP rel32 (unconditional jump with 32-bit offset)
        /// This is an alias for jmpRel32 for code compatibility
        pub fn jmp(self: *Self, rel: i32) Allocator.Error!void {
            try self.jmpRel32(rel);
        }

        /// CALL rel32 (relative call)
        pub fn callRel32(self: *Self, rel: i32) Allocator.Error!void {
            try self.buf.append(self.allocator, 0xE8);
            try self.buf.appendSlice(self.allocator, &@as([4]u8, @bitCast(rel)));
        }

        /// CALL r64 (call to address in register)
        pub fn callReg(self: *Self, reg: GeneralReg) Allocator.Error!void {
            // CALL r64: FF /2
            // REX prefix needed for R8-R15
            if (reg.requiresRex()) {
                try self.buf.append(self.allocator, 0x41); // REX.B
            }
            try self.buf.append(self.allocator, 0xFF);
            try self.buf.append(self.allocator, modRM(0b11, 2, reg.enc())); // /2 = CALL
        }

        /// CALL rel32 (relative call)
        pub fn call(self: *Self, rel: i32) Allocator.Error!void {
            try self.callRel32(rel);
        }

        /// JMP rel32 (relative jump)
        pub fn jmpRel32(self: *Self, rel: i32) Allocator.Error!void {
            try self.buf.append(self.allocator, 0xE9);
            try self.buf.appendSlice(self.allocator, &@as([4]u8, @bitCast(rel)));
        }

        /// Condition codes for conditional jumps and moves
        pub const Condition = enum(u4) {
            overflow = 0x0, // O
            not_overflow = 0x1, // NO
            below = 0x2, // B, NAE, C (unsigned <)
            above_or_equal = 0x3, // AE, NB, NC (unsigned >=)
            equal = 0x4, // E, Z
            not_equal = 0x5, // NE, NZ
            below_or_equal = 0x6, // BE, NA (unsigned <=)
            above = 0x7, // A, NBE (unsigned >)
            sign = 0x8, // S (negative)
            not_sign = 0x9, // NS (non-negative)
            parity_even = 0xA, // P, PE
            parity_odd = 0xB, // NP, PO
            less = 0xC, // L, NGE (signed <)
            greater_or_equal = 0xD, // GE, NL (signed >=)
            less_or_equal = 0xE, // LE, NG (signed <=)
            greater = 0xF, // G, NLE (signed >)

            pub fn invert(self: Condition) Condition {
                return @fromBackingInt(@intCast(@backingInt(self) ^ 1));
            }
        };

        /// Jcc rel32 (conditional jump near)
        pub fn jccRel32(self: *Self, cond: Condition, rel: i32) Allocator.Error!void {
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0x80 + @as(u8, @backingInt(cond)));
            try self.buf.appendSlice(self.allocator, &@as([4]u8, @bitCast(rel)));
        }

        /// JNE rel32 (jump if not equal)
        pub fn jne(self: *Self, rel: i32) Allocator.Error!void {
            try self.jccRel32(.not_equal, rel);
        }

        /// CMOVcc reg, reg (conditional move)
        pub fn cmovcc(self: *Self, cond: Condition, width: RegisterWidth, dst: GeneralReg, src: GeneralReg) Allocator.Error!void {
            if (width.requiresSizeOverride()) {
                try self.buf.append(self.allocator, 0x66);
            }
            try self.emitRex(width, dst, src);
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0x40 + @as(u8, @backingInt(cond)));
            try self.buf.append(self.allocator, modRM(0b11, dst.enc(), src.enc()));
        }

        /// SETcc reg (set byte based on condition)
        pub fn setcc(self: *Self, cond: Condition, reg: GeneralReg) Allocator.Error!void {
            // Byte operations need REX for registers RSP/RBP/RSI/RDI (enc 4-7)
            // to access SPL/BPL/SIL/DIL instead of legacy AH/CH/DH/BH.
            if (reg.requiresRexForByteOp()) {
                try self.buf.append(self.allocator, rex(0, 0, 0, reg.rexB()));
            }
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0x90 + @as(u8, @backingInt(cond)));
            try self.buf.append(self.allocator, modRM(0b11, 0, reg.enc()));
        }

        /// UD2 - Undefined instruction (generates SIGILL, used as trap)
        pub fn ud2(self: *Self) Allocator.Error!void {
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0x0B);
        }

        // Memory instructions

        /// MOV reg, [base + disp] (load from memory)
        pub fn movRegMem(self: *Self, width: RegisterWidth, dst: GeneralReg, base: GeneralReg, disp: i32) Allocator.Error!void {
            if (width.requiresSizeOverride()) {
                try self.buf.append(self.allocator, 0x66);
            }
            if (width == .w8) {
                try self.emitRexForByteMem(dst, base);
                try self.buf.append(self.allocator, 0x8A); // MOV r8, r/m8
            } else {
                try self.emitRex(width, dst, base);
                try self.buf.append(self.allocator, 0x8B); // MOV r, r/m
            }

            // Handle special cases for RSP/R12 (need SIB byte) and RBP/R13 (need disp)
            try self.emitModRmDisp(dst.enc(), base, disp);
        }

        /// MOV [base + disp], reg (store to memory)
        pub fn movMemReg(self: *Self, width: RegisterWidth, base: GeneralReg, disp: i32, src: GeneralReg) Allocator.Error!void {
            if (width.requiresSizeOverride()) {
                try self.buf.append(self.allocator, 0x66);
            }
            if (width == .w8) {
                try self.emitRexForByteMem(src, base);
                try self.buf.append(self.allocator, 0x88); // MOV r/m8, r8
            } else {
                try self.emitRex(width, src, base);
                try self.buf.append(self.allocator, 0x89); // MOV r/m, r
            }
            try self.emitModRmDisp(src.enc(), base, disp);
        }

        /// LOCK ADD QWORD [base + disp], src: an atomic read-modify-write add.
        pub fn lockAddMemReg(self: *Self, base: GeneralReg, disp: i32, src: GeneralReg) Allocator.Error!void {
            try self.buf.append(self.allocator, 0xF0); // LOCK
            try self.emitRex(.w64, src, base);
            try self.buf.append(self.allocator, 0x01); // ADD r/m64, r64
            try self.emitModRmDisp(src.enc(), base, disp);
        }

        /// LOCK XADD QWORD [base + disp], reg: atomically adds `reg` to the
        /// memory operand and leaves the memory operand's previous value in
        /// `reg`. A locked instruction is a full barrier.
        pub fn lockXaddMemReg(self: *Self, base: GeneralReg, disp: i32, reg: GeneralReg) Allocator.Error!void {
            try self.buf.append(self.allocator, 0xF0); // LOCK
            try self.emitRex(.w64, reg, base);
            try self.buf.appendSlice(self.allocator, &.{ 0x0F, 0xC1 }); // XADD r/m64, r64
            try self.emitModRmDisp(reg.enc(), base, disp);
        }

        /// MOVZX r32, BYTE [base + disp] (zero-extend byte to 64 bits)
        /// 32-bit result auto-zero-extends to 64 bits on x86_64; no REX.W needed.
        pub fn movzxBRegMem(self: *Self, dst: GeneralReg, base: GeneralReg, disp: i32) Allocator.Error!void {
            // REX prefix only for extended registers (R8-R15), never REX.W
            const r: u1 = dst.rexR();
            const b: u1 = base.rexB();
            if (r == 1 or b == 1) {
                try self.buf.append(self.allocator, rex(0, r, 0, b));
            }
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0xB6); // MOVZX r32, r/m8
            try self.emitModRmDisp(dst.enc(), base, disp);
        }

        /// MOVZX r32, WORD [base + disp] (zero-extend word to 64 bits)
        /// 32-bit result auto-zero-extends to 64 bits on x86_64; no REX.W needed.
        pub fn movzxWRegMem(self: *Self, dst: GeneralReg, base: GeneralReg, disp: i32) Allocator.Error!void {
            // REX prefix only for extended registers (R8-R15), never REX.W
            const r: u1 = dst.rexR();
            const b: u1 = base.rexB();
            if (r == 1 or b == 1) {
                try self.buf.append(self.allocator, rex(0, r, 0, b));
            }
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0xB7); // MOVZX r32, r/m16
            try self.emitModRmDisp(dst.enc(), base, disp);
        }

        /// MOVSX r32, BYTE [base + disp] (sign-extend byte to 32 bits)
        /// 32-bit result auto-zero-extends to 64 bits on x86_64; no REX.W needed.
        pub fn movsxBRegMem(self: *Self, dst: GeneralReg, base: GeneralReg, disp: i32) Allocator.Error!void {
            // REX prefix only for extended registers (R8-R15), never REX.W
            const r: u1 = dst.rexR();
            const b: u1 = base.rexB();
            if (r == 1 or b == 1) {
                try self.buf.append(self.allocator, rex(0, r, 0, b));
            }
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0xBE); // MOVSX r32, r/m8
            try self.emitModRmDisp(dst.enc(), base, disp);
        }

        /// MOVSX r32, WORD [base + disp] (sign-extend word to 32 bits)
        /// 32-bit result auto-zero-extends to 64 bits on x86_64; no REX.W needed.
        pub fn movsxWRegMem(self: *Self, dst: GeneralReg, base: GeneralReg, disp: i32) Allocator.Error!void {
            // REX prefix only for extended registers (R8-R15), never REX.W
            const r: u1 = dst.rexR();
            const b: u1 = base.rexB();
            if (r == 1 or b == 1) {
                try self.buf.append(self.allocator, rex(0, r, 0, b));
            }
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0xBF); // MOVSX r32, r/m16
            try self.emitModRmDisp(dst.enc(), base, disp);
        }

        /// LEA reg, [base + disp] (load effective address)
        /// LEA reg, [RIP + disp32]—compute PC-relative address
        /// disp is relative to the end of this instruction (7 bytes total).
        pub fn leaRegRipRel(self: *Self, dst: GeneralReg, disp: i32) Allocator.Error!void {
            try self.emitRex(.w64, dst, .RBP); // REX.W prefix (RBP enc = 5, doesn't matter for mod=00 rm=101)
            try self.buf.append(self.allocator, 0x8D); // LEA
            // ModRM: mod=00, reg=dst, rm=101 (RIP-relative)
            try self.buf.append(self.allocator, modRM(0b00, dst.enc(), 0b101));
            try self.buf.appendSlice(self.allocator, &@as([4]u8, @bitCast(disp)));
        }

        pub fn leaRegMem(self: *Self, dst: GeneralReg, base: GeneralReg, disp: i32) Allocator.Error!void {
            try self.emitRex(.w64, dst, base);
            try self.buf.append(self.allocator, 0x8D); // LEA
            try self.emitModRmDisp(dst.enc(), base, disp);
        }

        // Stack instructions

        /// PUSH reg
        pub fn pushReg(self: *Self, reg: GeneralReg) Allocator.Error!void {
            if (reg.requiresRex()) {
                try self.buf.append(self.allocator, rex(0, 0, 0, reg.rexB()));
            }
            try self.buf.append(self.allocator, 0x50 + @as(u8, reg.enc()));
        }

        /// POP reg
        pub fn popReg(self: *Self, reg: GeneralReg) Allocator.Error!void {
            if (reg.requiresRex()) {
                try self.buf.append(self.allocator, rex(0, 0, 0, reg.rexB()));
            }
            try self.buf.append(self.allocator, 0x58 + @as(u8, reg.enc()));
        }

        /// Emit ModRM (and the SIB byte RSP/R12 bases require) for `[base +
        /// disp]`, then the displacement: one signed byte when it fits, else
        /// four. Every base takes a displacement, so RBP and R13 never need
        /// the displacement-free form that would mean RIP-relative.
        fn emitModRmDisp(self: *Self, reg: u3, base: GeneralReg, disp: i32) Allocator.Error!void {
            const disp8 = std.math.cast(i8, disp);
            const mod: u2 = if (disp8 != null) 0b01 else 0b10;
            const base_enc = base.enc();
            if (base_enc == 4) {
                try self.buf.appendSlice(self.allocator, &.{ modRM(mod, reg, 0b100), 0x24 });
            } else {
                try self.buf.append(self.allocator, modRM(mod, reg, base_enc));
            }
            if (disp8) |byte| {
                try self.buf.append(self.allocator, @bitCast(byte));
            } else {
                try self.buf.appendSlice(self.allocator, &@as([4]u8, @bitCast(disp)));
            }
        }

        // Floating-point instructions (SSE/SSE2)

        /// Emit REX prefix for floating-point operations
        fn emitFloatRex(self: *Self, reg: ?FloatReg, rm: ?FloatReg) Allocator.Error!void {
            const r: u1 = if (reg) |r_reg| r_reg.rexB() else 0;
            const b: u1 = if (rm) |rm_reg| rm_reg.rexB() else 0;
            if (r == 1 or b == 1) {
                try self.buf.append(self.allocator, rex(0, r, 0, b));
            }
        }

        /// Emit `prefix [REX] 0F opcode /r` with both operands in XMM registers.
        fn emitPrefixedSseRegReg(self: *Self, prefix: u8, opcode: u8, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.buf.append(self.allocator, prefix);
            try self.emitFloatRex(dst, src);
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, opcode);
            try self.buf.append(self.allocator, modRM(0b11, dst.enc(), src.enc()));
        }

        pub const VexMap = enum(u5) {
            map_0f = 1,
            map_0f38 = 2,
            map_0f3a = 3,
        };

        pub const VexPrefix = enum(u2) {
            none = 0,
            p66 = 1,
            pf3 = 2,
            pf2 = 3,
        };

        fn emitVex3Prefix(
            self: *Self,
            map: VexMap,
            prefix: VexPrefix,
            w: bool,
            dst: FloatReg,
            src1: ?FloatReg,
            rm_high: u1,
        ) Allocator.Error!void {
            const inv_r: u1 = 1 - dst.rexB();
            const inv_b: u1 = 1 - rm_high;
            const byte2: u8 = (@as(u8, inv_r) << 7) |
                (@as(u8, 1) << 6) | // no index register: inverted X = 1
                (@as(u8, inv_b) << 5) |
                @backingInt(map);
            const encoded_vvvv: u4 = if (src1) |reg|
                @truncate(~@as(u4, @intCast(@backingInt(reg))))
            else
                0xF;
            const byte3: u8 = (@as(u8, @intFromBool(w)) << 7) |
                (@as(u8, encoded_vvvv) << 3) |
                @backingInt(prefix); // L=0: 128-bit operation
            try self.buf.appendSlice(self.allocator, &.{ 0xC4, byte2, byte3 });
        }

        /// Emit the legacy (non-VEX) prefixes for a two-operand SSE instruction.
        fn emitSseLegacyPrefix(
            self: *Self,
            map: VexMap,
            prefix: VexPrefix,
            dst: FloatReg,
            rm_high: u1,
        ) Allocator.Error!void {
            switch (prefix) {
                .none => {},
                .p66 => try self.buf.append(self.allocator, 0x66),
                .pf3 => try self.buf.append(self.allocator, 0xF3),
                .pf2 => try self.buf.append(self.allocator, 0xF2),
            }
            if (dst.rexB() == 1 or rm_high == 1) {
                try self.buf.append(self.allocator, rex(0, dst.rexB(), 0, rm_high));
            }
            try self.buf.append(self.allocator, 0x0F);
            switch (map) {
                .map_0f => {},
                .map_0f38 => try self.buf.append(self.allocator, 0x38),
                .map_0f3a => try self.buf.append(self.allocator, 0x3A),
            }
        }

        /// Two-register 128-bit SSE instruction in the legacy encoding.
        ///
        /// The x86-64 baseline predates VEX, so baseline targets encode the
        /// same opcodes this way. Legacy SSE is destructive: `dst` is also the
        /// first source, which is why callers move the left operand into `dst`
        /// before emitting.
        pub fn sseRegReg(
            self: *Self,
            map: VexMap,
            prefix: VexPrefix,
            opcode: u8,
            dst: FloatReg,
            src: FloatReg,
        ) Allocator.Error!void {
            try self.emitSseLegacyPrefix(map, prefix, dst, src.rexB());
            try self.buf.append(self.allocator, opcode);
            try self.buf.append(self.allocator, modRM(0b11, dst.enc(), src.enc()));
        }

        /// Two-register 128-bit SSE instruction with an immediate, legacy encoding.
        pub fn sseRegRegImm8(
            self: *Self,
            map: VexMap,
            prefix: VexPrefix,
            opcode: u8,
            dst: FloatReg,
            src: FloatReg,
            imm: u8,
        ) Allocator.Error!void {
            try self.sseRegReg(map, prefix, opcode, dst, src);
            try self.buf.append(self.allocator, imm);
        }

        /// Generic three-register 128-bit VEX instruction.
        pub fn vexRegRegReg(
            self: *Self,
            map: VexMap,
            prefix: VexPrefix,
            w: bool,
            opcode: u8,
            dst: FloatReg,
            src1: FloatReg,
            src2: FloatReg,
        ) Allocator.Error!void {
            try self.emitVex3Prefix(map, prefix, w, dst, src1, src2.rexB());
            try self.buf.append(self.allocator, opcode);
            try self.buf.append(self.allocator, modRM(0b11, dst.enc(), src2.enc()));
        }

        /// Generic three-register 128-bit VEX instruction with an immediate.
        pub fn vexRegRegRegImm8(
            self: *Self,
            map: VexMap,
            prefix: VexPrefix,
            w: bool,
            opcode: u8,
            dst: FloatReg,
            src1: FloatReg,
            src2: FloatReg,
            imm: u8,
        ) Allocator.Error!void {
            try self.vexRegRegReg(map, prefix, w, opcode, dst, src1, src2);
            try self.buf.append(self.allocator, imm);
        }

        /// Generic unary 128-bit VEX instruction (VEX.vvvv is reserved).
        pub fn vexRegReg(
            self: *Self,
            map: VexMap,
            prefix: VexPrefix,
            w: bool,
            opcode: u8,
            dst: FloatReg,
            src: FloatReg,
        ) Allocator.Error!void {
            try self.emitVex3Prefix(map, prefix, w, dst, null, src.rexB());
            try self.buf.append(self.allocator, opcode);
            try self.buf.append(self.allocator, modRM(0b11, dst.enc(), src.enc()));
        }

        pub fn vexRegRegImm8(
            self: *Self,
            map: VexMap,
            prefix: VexPrefix,
            w: bool,
            opcode: u8,
            dst: FloatReg,
            src: FloatReg,
            imm: u8,
        ) Allocator.Error!void {
            try self.vexRegReg(map, prefix, w, opcode, dst, src);
            try self.buf.append(self.allocator, imm);
        }

        /// VEX packed shift by immediate. These encodings place the
        /// destination in VEX.vvvv and the source in ModR/M.r/m; ModR/M.reg
        /// selects the shift operation.
        pub fn vexPackedShiftImm8(
            self: *Self,
            opcode: u8,
            digit: u3,
            dst: FloatReg,
            src: FloatReg,
            imm: u8,
        ) Allocator.Error!void {
            const inv_b: u1 = 1 - src.rexB();
            const byte2: u8 = 0xC0 | (@as(u8, inv_b) << 5) | @backingInt(VexMap.map_0f);
            const encoded_vvvv: u4 = @truncate(~@as(u4, @intCast(@backingInt(dst))));
            const byte3: u8 = (@as(u8, encoded_vvvv) << 3) | @backingInt(VexPrefix.p66);
            try self.buf.appendSlice(self.allocator, &.{
                0xC4,
                byte2,
                byte3,
                opcode,
                modRM(0b11, digit, src.enc()),
                imm,
            });
        }

        /// Packed shift by immediate in the legacy SSE encoding. ModR/M.reg
        /// selects the shift operation, and `dst` is both the shifted source
        /// and the destination.
        pub fn ssePackedShiftImm8(
            self: *Self,
            opcode: u8,
            digit: u3,
            dst: FloatReg,
            imm: u8,
        ) Allocator.Error!void {
            try self.buf.append(self.allocator, 0x66);
            if (dst.rexB() == 1) try self.buf.append(self.allocator, rex(0, 0, 0, 1));
            try self.buf.appendSlice(self.allocator, &.{
                0x0F,
                opcode,
                modRM(0b11, digit, dst.enc()),
                imm,
            });
        }

        pub fn movVectorFromGeneral(self: *Self, dst: FloatReg, src: GeneralReg, qword: bool) Allocator.Error!void {
            try self.buf.append(self.allocator, 0x66);
            const w: u1 = @intFromBool(qword);
            const r: u1 = dst.rexB();
            const b: u1 = src.rexB();
            if (w != 0 or r != 0 or b != 0) try self.buf.append(self.allocator, rex(w, r, 0, b));
            try self.buf.appendSlice(self.allocator, &.{ 0x0F, 0x6E, modRM(0b11, dst.enc(), src.enc()) });
        }

        pub fn movGeneralFromVector(self: *Self, dst: GeneralReg, src: FloatReg, qword: bool) Allocator.Error!void {
            try self.buf.append(self.allocator, 0x66);
            const w: u1 = @intFromBool(qword);
            const r: u1 = src.rexB();
            const b: u1 = dst.rexB();
            if (w != 0 or r != 0 or b != 0) try self.buf.append(self.allocator, rex(w, r, 0, b));
            try self.buf.appendSlice(self.allocator, &.{ 0x0F, 0x7E, modRM(0b11, src.enc(), dst.enc()) });
        }

        pub fn insertQword(self: *Self, dst: FloatReg, src: GeneralReg, index: u1) Allocator.Error!void {
            try self.buf.append(self.allocator, 0x66);
            try self.buf.append(self.allocator, rex(1, dst.rexB(), 0, src.rexB()));
            try self.buf.appendSlice(self.allocator, &.{
                0x0F,
                0x3A,
                0x22,
                modRM(0b11, dst.enc(), src.enc()),
                index,
            });
        }

        pub fn extractQword(self: *Self, dst: GeneralReg, src: FloatReg, index: u1) Allocator.Error!void {
            try self.buf.append(self.allocator, 0x66);
            try self.buf.append(self.allocator, rex(1, src.rexB(), 0, dst.rexB()));
            try self.buf.appendSlice(self.allocator, &.{
                0x0F,
                0x3A,
                0x16,
                modRM(0b11, src.enc(), dst.enc()),
                index,
            });
        }

        pub fn packedMoveMask(self: *Self, dst: GeneralReg, src: FloatReg, lane_bits: u7) Allocator.Error!void {
            if (lane_bits <= 16 or lane_bits == 64) try self.buf.append(self.allocator, 0x66);
            const r: u1 = dst.rexB();
            const b: u1 = src.rexB();
            if (r != 0 or b != 0) try self.buf.append(self.allocator, rex(0, r, 0, b));
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, if (lane_bits <= 16) 0xD7 else 0x50);
            try self.buf.append(self.allocator, modRM(0b11, dst.enc(), src.enc()));
        }

        pub fn pext(self: *Self, dst: GeneralReg, value: GeneralReg, mask: GeneralReg) Allocator.Error!void {
            const inv_r: u1 = 1 - dst.rexR();
            const inv_b: u1 = 1 - mask.rexB();
            const byte2: u8 = (@as(u8, inv_r) << 7) | 0x40 | (@as(u8, inv_b) << 5) | 2;
            const encoded_vvvv: u4 = @truncate(~@as(u4, @intCast(@backingInt(value))));
            const byte3: u8 = 0x80 | (@as(u8, encoded_vvvv) << 3) | 2;
            try self.buf.appendSlice(self.allocator, &.{
                0xC4,
                byte2,
                byte3,
                0xF5,
                modRM(0b11, dst.enc(), mask.enc()),
            });
        }

        /// MOVSD xmm, xmm (move scalar double)
        pub fn movsdRegReg(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emitPrefixedSseRegReg(0xF2, 0x10, dst, src);
        }

        /// MOVSS xmm, xmm (move scalar single)
        pub fn movssRegReg(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emitPrefixedSseRegReg(0xF3, 0x10, dst, src);
        }

        /// MOVDQA xmm, xmm (move an entire 128-bit register)
        pub fn movdqaRegReg(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emitPrefixedSseRegReg(0x66, 0x6F, dst, src);
        }

        /// MOVSD xmm, [base + disp] (load scalar double from memory)
        pub fn movsdRegMem(self: *Self, dst: FloatReg, base: GeneralReg, disp: i32) Allocator.Error!void {
            try self.buf.append(self.allocator, 0xF2);
            const r: u1 = dst.rexB();
            const b: u1 = base.rexB();
            if (r == 1 or b == 1) {
                try self.buf.append(self.allocator, rex(0, r, 0, b));
            }
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0x10);
            try self.emitModRmDisp(dst.enc(), base, disp);
        }

        /// MOVSS xmm, [base + disp] (load scalar single from memory)
        pub fn movssRegMem(self: *Self, dst: FloatReg, base: GeneralReg, disp: i32) Allocator.Error!void {
            try self.buf.append(self.allocator, 0xF3);
            const r: u1 = dst.rexB();
            const b: u1 = base.rexB();
            if (r == 1 or b == 1) {
                try self.buf.append(self.allocator, rex(0, r, 0, b));
            }
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0x10);
            try self.emitModRmDisp(dst.enc(), base, disp);
        }

        /// MOVDQU xmm, [base + disp] (load 128-bit unaligned from memory)
        pub fn movdquRegMem(self: *Self, dst: FloatReg, base: GeneralReg, disp: i32) Allocator.Error!void {
            try self.buf.append(self.allocator, 0xF3);
            const r: u1 = dst.rexB();
            const b: u1 = base.rexB();
            if (r == 1 or b == 1) {
                try self.buf.append(self.allocator, rex(0, r, 0, b));
            }
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0x6F); // MOVDQU xmm, m128
            try self.emitModRmDisp(dst.enc(), base, disp);
        }

        /// MOVSD [base + disp], xmm (store scalar double to memory)
        pub fn movsdMemReg(self: *Self, base: GeneralReg, disp: i32, src: FloatReg) Allocator.Error!void {
            try self.buf.append(self.allocator, 0xF2);
            const r: u1 = src.rexB();
            const b: u1 = base.rexB();
            if (r == 1 or b == 1) {
                try self.buf.append(self.allocator, rex(0, r, 0, b));
            }
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0x11); // MOVSD m64, xmm
            try self.emitModRmDisp(src.enc(), base, disp);
        }

        /// MOVSS [base + disp], xmm (store scalar single to memory)
        pub fn movssMemReg(self: *Self, base: GeneralReg, disp: i32, src: FloatReg) Allocator.Error!void {
            try self.buf.append(self.allocator, 0xF3);
            const r: u1 = src.rexB();
            const b: u1 = base.rexB();
            if (r == 1 or b == 1) {
                try self.buf.append(self.allocator, rex(0, r, 0, b));
            }
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0x11); // MOVSS m32, xmm
            try self.emitModRmDisp(src.enc(), base, disp);
        }

        /// MOVDQU [base + disp], xmm (store 128-bit unaligned from XMM to memory)
        /// Used for storing i128 return values from XMM0
        /// IMPORTANT: Uses F3 prefix (MOVDQU) not 66 prefix (MOVDQA) to avoid alignment faults
        pub fn movdquMemReg(self: *Self, base: GeneralReg, disp: i32, src: FloatReg) Allocator.Error!void {
            try self.buf.append(self.allocator, 0xF3); // F3 prefix for MOVDQU (unaligned)
            const r: u1 = src.rexB();
            const b: u1 = base.rexB();
            if (r == 1 or b == 1) {
                try self.buf.append(self.allocator, rex(0, r, 0, b));
            }
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0x7F); // MOVDQU m128, xmm
            try self.emitModRmDisp(src.enc(), base, disp);
        }

        /// ADDSD xmm, xmm (add scalar double)
        pub fn addsdRegReg(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emitPrefixedSseRegReg(0xF2, 0x58, dst, src);
        }

        /// ADDSS xmm, xmm (add scalar single)
        pub fn addssRegReg(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emitPrefixedSseRegReg(0xF3, 0x58, dst, src);
        }

        /// SUBSD xmm, xmm (subtract scalar double)
        pub fn subsdRegReg(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emitPrefixedSseRegReg(0xF2, 0x5C, dst, src);
        }

        /// SUBSS xmm, xmm (subtract scalar single)
        pub fn subssRegReg(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emitPrefixedSseRegReg(0xF3, 0x5C, dst, src);
        }

        /// MULSD xmm, xmm (multiply scalar double)
        pub fn mulsdRegReg(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emitPrefixedSseRegReg(0xF2, 0x59, dst, src);
        }

        /// MULSS xmm, xmm (multiply scalar single)
        pub fn mulssRegReg(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emitPrefixedSseRegReg(0xF3, 0x59, dst, src);
        }

        /// DIVSD xmm, xmm (divide scalar double)
        pub fn divsdRegReg(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emitPrefixedSseRegReg(0xF2, 0x5E, dst, src);
        }

        /// DIVSS xmm, xmm (divide scalar single)
        pub fn divssRegReg(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emitPrefixedSseRegReg(0xF3, 0x5E, dst, src);
        }

        /// SQRTSD xmm, xmm (square root scalar double)
        pub fn sqrtsdRegReg(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emitPrefixedSseRegReg(0xF2, 0x51, dst, src);
        }

        /// SQRTSS xmm, xmm (square root scalar single)
        pub fn sqrtssRegReg(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emitPrefixedSseRegReg(0xF3, 0x51, dst, src);
        }

        /// UCOMISD xmm, xmm (unordered compare scalar double)
        pub fn ucomisdRegReg(self: *Self, a: FloatReg, b: FloatReg) Allocator.Error!void {
            try self.buf.append(self.allocator, 0x66); // Operand size prefix
            try self.emitFloatRex(a, b);
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0x2E);
            try self.buf.append(self.allocator, modRM(0b11, a.enc(), b.enc()));
        }

        /// UCOMISS xmm, xmm (unordered compare scalar single)
        pub fn ucomissRegReg(self: *Self, a: FloatReg, b: FloatReg) Allocator.Error!void {
            try self.emitFloatRex(a, b);
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0x2E);
            try self.buf.append(self.allocator, modRM(0b11, a.enc(), b.enc()));
        }

        /// ANDPD xmm, xmm (AND packed double - used for clearing sign bit / abs)
        pub fn andpdRegReg(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emitPrefixedSseRegReg(0x66, 0x54, dst, src);
        }

        /// PCMPEQD xmm, xmm (compare packed dwords for equality)
        pub fn pcmpeqdRegReg(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emitPrefixedSseRegReg(0x66, 0x76, dst, src);
        }

        /// PSLLD xmm, imm8 (shift packed dwords left)
        pub fn pslldRegImm8(self: *Self, dst: FloatReg, imm: u8) Allocator.Error!void {
            try self.buf.append(self.allocator, 0x66);
            if (dst.rexB() == 1) {
                try self.buf.append(self.allocator, rex(0, 0, 0, 1));
            }
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0x72);
            try self.buf.append(self.allocator, modRM(0b11, 0b110, dst.enc()));
            try self.buf.append(self.allocator, imm);
        }

        /// PSLLQ xmm, imm8 (shift packed qwords left)
        pub fn psllqRegImm8(self: *Self, dst: FloatReg, imm: u8) Allocator.Error!void {
            try self.buf.append(self.allocator, 0x66);
            if (dst.rexB() == 1) {
                try self.buf.append(self.allocator, rex(0, 0, 0, 1));
            }
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0x73);
            try self.buf.append(self.allocator, modRM(0b11, 0b110, dst.enc()));
            try self.buf.append(self.allocator, imm);
        }

        /// PSRLQ xmm, imm8 (shift packed qwords right)
        pub fn psrlqRegImm8(self: *Self, dst: FloatReg, imm: u8) Allocator.Error!void {
            try self.buf.append(self.allocator, 0x66);
            if (dst.rexB() == 1) {
                try self.buf.append(self.allocator, rex(0, 0, 0, 1));
            }
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0x73);
            try self.buf.append(self.allocator, modRM(0b11, 0b010, dst.enc()));
            try self.buf.append(self.allocator, imm);
        }

        /// XORPD xmm, xmm (XOR packed double - used for zeroing)
        pub fn xorpdRegReg(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emitPrefixedSseRegReg(0x66, 0x57, dst, src);
        }

        /// XORPS xmm, xmm (XOR packed single - used for zeroing)
        pub fn xorpsRegReg(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emitFloatRex(dst, src);
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0x57);
            try self.buf.append(self.allocator, modRM(0b11, dst.enc(), src.enc()));
        }

        /// CVTSI2SD xmm, reg (convert integer to scalar double)
        pub fn cvtsi2sdRegReg(self: *Self, width: RegisterWidth, dst: FloatReg, src: GeneralReg) Allocator.Error!void {
            try self.buf.append(self.allocator, 0xF2);
            const w: u1 = if (width.requiresRexW()) 1 else 0;
            const r: u1 = dst.rexB();
            const b: u1 = src.rexB();
            if (w == 1 or r == 1 or b == 1) {
                try self.buf.append(self.allocator, rex(w, r, 0, b));
            }
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0x2A);
            try self.buf.append(self.allocator, modRM(0b11, dst.enc(), src.enc()));
        }

        /// CVTSI2SS xmm, reg (convert integer to scalar single)
        pub fn cvtsi2ssRegReg(self: *Self, width: RegisterWidth, dst: FloatReg, src: GeneralReg) Allocator.Error!void {
            try self.buf.append(self.allocator, 0xF3);
            const w: u1 = if (width.requiresRexW()) 1 else 0;
            const r: u1 = dst.rexB();
            const b: u1 = src.rexB();
            if (w == 1 or r == 1 or b == 1) {
                try self.buf.append(self.allocator, rex(w, r, 0, b));
            }
            try self.buf.append(self.allocator, 0x0F);
            try self.buf.append(self.allocator, 0x2A);
            try self.buf.append(self.allocator, modRM(0b11, dst.enc(), src.enc()));
        }

        /// CVTSS2SD xmm, xmm (convert scalar single to scalar double)
        pub fn cvtss2sdRegReg(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emitPrefixedSseRegReg(0xF3, 0x5A, dst, src);
        }

        /// CVTSD2SS xmm, xmm (convert scalar double to scalar single)
        pub fn cvtsd2ssRegReg(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emitPrefixedSseRegReg(0xF2, 0x5A, dst, src);
        }
    }; // end of struct returned by Emit
}

// Target-specific Emit types for cross-platform testing
const LinuxEmit = Emit(.x86_64_sysv);

// Tests

test "mov reg, reg" {
    var asm_buf = LinuxEmit.init(std.testing.allocator);
    defer asm_buf.deinit();

    // mov rax, rbx (48 89 D8)
    try asm_buf.movRegReg(.w64, .RAX, .RBX);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x48, 0x89, 0xD8 }, asm_buf.buf.items);
}

test "mov r8, r9" {
    var asm_buf = LinuxEmit.init(std.testing.allocator);
    defer asm_buf.deinit();

    // mov r8, r9 (4D 89 C8)
    try asm_buf.movRegReg(.w64, .R8, .R9);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x4D, 0x89, 0xC8 }, asm_buf.buf.items);
}

test "mov rax, imm64" {
    var asm_buf = LinuxEmit.init(std.testing.allocator);
    defer asm_buf.deinit();

    // movabs rax, 0x123456789ABCDEF0
    try asm_buf.movRegImm64(.RAX, 0x123456789ABCDEF0);
    try std.testing.expectEqualSlices(u8, &[_]u8{
        0x48, 0xB8, // REX.W + MOV rax, imm64
        0xF0, 0xDE, 0xBC, 0x9A, 0x78, 0x56, 0x34, 0x12, // Little-endian immediate
    }, asm_buf.buf.items);
}

test "ret" {
    var asm_buf = LinuxEmit.init(std.testing.allocator);
    defer asm_buf.deinit();

    try asm_buf.ret();
    try std.testing.expectEqualSlices(u8, &[_]u8{0xC3}, asm_buf.buf.items);
}

test "push and pop" {
    var asm_buf = LinuxEmit.init(std.testing.allocator);
    defer asm_buf.deinit();

    try asm_buf.pushReg(.RBP);
    try asm_buf.pushReg(.R12);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x55, 0x41, 0x54 }, asm_buf.buf.items);
}

test "add reg, imm32" {
    var asm_buf = LinuxEmit.init(std.testing.allocator);
    defer asm_buf.deinit();

    // add rax, 0x12345678 (special short form: 48 05 + imm32)
    try asm_buf.addRegImm32(.w64, .RAX, 0x12345678);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x48, 0x05, 0x78, 0x56, 0x34, 0x12 }, asm_buf.buf.items);
}

test "cmp reg, reg" {
    var asm_buf = LinuxEmit.init(std.testing.allocator);
    defer asm_buf.deinit();

    // cmp rax, rbx (48 39 D8)
    try asm_buf.cmpRegReg(.w64, .RAX, .RBX);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x48, 0x39, 0xD8 }, asm_buf.buf.items);
}

test "addsd xmm, xmm" {
    var asm_buf = LinuxEmit.init(std.testing.allocator);
    defer asm_buf.deinit();

    // addsd xmm0, xmm1 (F2 0F 58 C1)
    try asm_buf.addsdRegReg(.XMM0, .XMM1);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xF2, 0x0F, 0x58, 0xC1 }, asm_buf.buf.items);
}

test "condition invert" {
    try std.testing.expectEqual(LinuxEmit.Condition.not_equal, LinuxEmit.Condition.equal.invert());
    try std.testing.expectEqual(LinuxEmit.Condition.equal, LinuxEmit.Condition.not_equal.invert());
    try std.testing.expectEqual(LinuxEmit.Condition.greater_or_equal, LinuxEmit.Condition.less.invert());
    try std.testing.expectEqual(LinuxEmit.Condition.less, LinuxEmit.Condition.greater_or_equal.invert());
}

const ALL_GENERAL_REGS = [_]LinuxEmit.GeneralReg{
    .RAX, .RCX, .RDX, .RBX, .RSP, .RBP, .RSI, .RDI,
    .R8,  .R9,  .R10, .R11, .R12, .R13, .R14, .R15,
};

const SAFE_GENERAL_REGS = [_]LinuxEmit.GeneralReg{
    .RAX, .RCX, .RDX, .RBX, .RSI, .RDI,
    .R8,  .R9,  .R10, .R11, .R12, .R13,
    .R14, .R15,
};

const ALL_FLOAT_REGS = [_]LinuxEmit.FloatReg{
    .XMM0, .XMM1, .XMM2,  .XMM3,  .XMM4,  .XMM5,  .XMM6,  .XMM7,
    .XMM8, .XMM9, .XMM10, .XMM11, .XMM12, .XMM13, .XMM14, .XMM15,
};

test "mov reg64, reg64 - all register combinations" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    for (ALL_GENERAL_REGS) |dst| {
        for (ALL_GENERAL_REGS) |src| {
            emit.buf.clearRetainingCapacity();
            try emit.movRegReg(.w64, dst, src);
            try std.testing.expect(emit.buf.items.len >= 2);
        }
    }
}

test "add reg64, reg64 - all combinations" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    for (SAFE_GENERAL_REGS) |dst| {
        for (SAFE_GENERAL_REGS) |src| {
            emit.buf.clearRetainingCapacity();
            try emit.addRegReg(.w64, dst, src);
            const opcode_idx: usize = if (emit.buf.items[0] >= 0x40 and emit.buf.items[0] <= 0x4F) 1 else 0;
            try std.testing.expectEqual(@as(u8, 0x01), emit.buf.items[opcode_idx]);
        }
    }
}

test "sub reg64, reg64 - all combinations" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    for (SAFE_GENERAL_REGS) |dst| {
        for (SAFE_GENERAL_REGS) |src| {
            emit.buf.clearRetainingCapacity();
            try emit.subRegReg(.w64, dst, src);
            const opcode_idx: usize = if (emit.buf.items[0] >= 0x40 and emit.buf.items[0] <= 0x4F) 1 else 0;
            try std.testing.expectEqual(@as(u8, 0x29), emit.buf.items[opcode_idx]);
        }
    }
}

test "imul reg64, reg64 - all combinations" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    for (SAFE_GENERAL_REGS) |dst| {
        for (SAFE_GENERAL_REGS) |src| {
            emit.buf.clearRetainingCapacity();
            try emit.imulRegReg(.w64, dst, src);
            var found_0f = false;
            for (emit.buf.items, 0..) |byte, i| {
                if (byte == 0x0F and i + 1 < emit.buf.items.len) {
                    try std.testing.expectEqual(@as(u8, 0xAF), emit.buf.items[i + 1]);
                    found_0f = true;
                    break;
                }
            }
            try std.testing.expect(found_0f);
        }
    }
}

test "mul r64 encodes the widening unsigned multiply" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // mul rcx = 48 F7 E1; mul r9 = 49 F7 E1; mul rsi = 48 F7 E6
    try emit.mulReg(.w64, .RCX);
    try emit.mulReg(.w64, .R9);
    try emit.mulReg(.w64, .RSI);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x48, 0xF7, 0xE1, 0x49, 0xF7, 0xE1, 0x48, 0xF7, 0xE6 }, emit.buf.items);
}

test "cmp reg64, reg64 - all combinations" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    for (SAFE_GENERAL_REGS) |a| {
        for (SAFE_GENERAL_REGS) |b| {
            emit.buf.clearRetainingCapacity();
            try emit.cmpRegReg(.w64, a, b);
            const opcode_idx: usize = if (emit.buf.items[0] >= 0x40 and emit.buf.items[0] <= 0x4F) 1 else 0;
            try std.testing.expectEqual(@as(u8, 0x39), emit.buf.items[opcode_idx]);
        }
    }
}

test "movabs reg64, imm64 - all registers" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    const test_imm: i64 = 0x123456789ABCDEF0;
    for (ALL_GENERAL_REGS) |reg| {
        emit.buf.clearRetainingCapacity();
        try emit.movRegImm64(reg, test_imm);
        try std.testing.expectEqual(@as(usize, 10), emit.buf.items.len);
    }
}

test "push/pop - all registers" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    for (ALL_GENERAL_REGS) |reg| {
        emit.buf.clearRetainingCapacity();
        try emit.pushReg(reg);
        if (reg.requiresRex()) {
            try std.testing.expect(emit.buf.items.len == 2);
        } else {
            try std.testing.expect(emit.buf.items.len == 1);
        }
    }

    for (ALL_GENERAL_REGS) |reg| {
        emit.buf.clearRetainingCapacity();
        try emit.popReg(reg);
        if (reg.requiresRex()) {
            try std.testing.expect(emit.buf.items.len == 2);
        } else {
            try std.testing.expect(emit.buf.items.len == 1);
        }
    }
}

test "jcc rel32 - all conditions" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    const conditions = [_]LinuxEmit.Condition{
        .overflow, .not_overflow,     .below,          .above_or_equal,
        .equal,    .not_equal,        .below_or_equal, .above,
        .sign,     .not_sign,         .parity_even,    .parity_odd,
        .less,     .greater_or_equal, .less_or_equal,  .greater,
    };

    for (conditions, 0..) |cond, i| {
        emit.buf.clearRetainingCapacity();
        try emit.jccRel32(cond, 0x12345678);
        try std.testing.expectEqual(@as(u8, 0x0F), emit.buf.items[0]);
        try std.testing.expectEqual(@as(u8, 0x80 + @as(u8, @intCast(i))), emit.buf.items[1]);
    }
}

test "movsd xmm, xmm - all combinations" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    for (ALL_FLOAT_REGS) |dst| {
        for (ALL_FLOAT_REGS) |src| {
            emit.buf.clearRetainingCapacity();
            try emit.movsdRegReg(dst, src);
            try std.testing.expectEqual(@as(u8, 0xF2), emit.buf.items[0]);
        }
    }
}

test "movdqu load and store unaligned 128-bit values" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    try emit.movdquRegMem(.XMM0, .RBP, -16);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xF3, 0x0F, 0x6F, 0x45, 0xF0 }, emit.buf.items);

    emit.buf.clearRetainingCapacity();
    try emit.movdquMemReg(.RBP, -16, .XMM0);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xF3, 0x0F, 0x7F, 0x45, 0xF0 }, emit.buf.items);

    emit.buf.clearRetainingCapacity();
    try emit.movdquMemReg(.RBP, -256, .XMM0);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xF3, 0x0F, 0x7F, 0x85, 0x00, 0xFF, 0xFF, 0xFF }, emit.buf.items);
}

test "packed integer VEX encodings" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // vpaddb xmm3, xmm12, xmm7. The generic emitter deliberately uses the
    // always-valid three-byte VEX form, including when a two-byte form exists.
    try emit.vexRegRegReg(.map_0f, .p66, false, 0xFC, .XMM3, .XMM12, .XMM7);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xC4, 0xE1, 0x19, 0xFC, 0xDF }, emit.buf.items);

    emit.buf.clearRetainingCapacity();
    // vpshufb xmm9, xmm2, xmm15
    try emit.vexRegRegReg(.map_0f38, .p66, false, 0x00, .XMM9, .XMM2, .XMM15);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xC4, 0x42, 0x69, 0x00, 0xCF }, emit.buf.items);

    emit.buf.clearRetainingCapacity();
    // vpclmulqdq xmm10, xmm11, xmm13, 0x11
    try emit.vexRegRegRegImm8(.map_0f3a, .p66, false, 0x44, .XMM10, .XMM11, .XMM13, 0x11);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xC4, 0x43, 0x21, 0x44, 0xD5, 0x11 }, emit.buf.items);
}

test "packed integer scalar bridges and masks" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    try emit.movVectorFromGeneral(.XMM9, .R10, true);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x66, 0x4D, 0x0F, 0x6E, 0xCA }, emit.buf.items);

    emit.buf.clearRetainingCapacity();
    try emit.movGeneralFromVector(.R10, .XMM9, true);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x66, 0x4D, 0x0F, 0x7E, 0xCA }, emit.buf.items);

    emit.buf.clearRetainingCapacity();
    // PMOVMSKB's mandatory 0x66 prefix is part of the integer encoding.
    try emit.packedMoveMask(.R10, .XMM14, 16);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x66, 0x45, 0x0F, 0xD7, 0xD6 }, emit.buf.items);

    emit.buf.clearRetainingCapacity();
    try emit.pext(.R9, .R10, .R11);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xC4, 0x42, 0xAA, 0xF5, 0xCB }, emit.buf.items);
}

test "addsd xmm, xmm - all combinations" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    for (ALL_FLOAT_REGS) |dst| {
        for (ALL_FLOAT_REGS) |src| {
            emit.buf.clearRetainingCapacity();
            try emit.addsdRegReg(dst, src);
            try std.testing.expectEqual(@as(u8, 0xF2), emit.buf.items[0]);
        }
    }
}

test "subsd/mulsd/divsd xmm, xmm encoding" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    try emit.subsdRegReg(.XMM0, .XMM1);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xF2, 0x0F, 0x5C, 0xC1 }, emit.buf.items);

    emit.buf.clearRetainingCapacity();
    try emit.mulsdRegReg(.XMM0, .XMM1);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xF2, 0x0F, 0x59, 0xC1 }, emit.buf.items);

    emit.buf.clearRetainingCapacity();
    try emit.divsdRegReg(.XMM0, .XMM1);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xF2, 0x0F, 0x5E, 0xC1 }, emit.buf.items);
}

test "bitwise ops - and/or/xor" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    try emit.andRegReg(.w64, .RAX, .RBX);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x48, 0x21, 0xD8 }, emit.buf.items);

    emit.buf.clearRetainingCapacity();
    try emit.orRegReg(.w64, .RAX, .RBX);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x48, 0x09, 0xD8 }, emit.buf.items);

    emit.buf.clearRetainingCapacity();
    try emit.xorRegReg(.w64, .RAX, .RBX);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x48, 0x31, 0xD8 }, emit.buf.items);
}

test "shift ops - shl/shr/sar" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    try emit.shlRegImm8(.w64, .RAX, 1);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x48, 0xD1, 0xE0 }, emit.buf.items);

    emit.buf.clearRetainingCapacity();
    try emit.shlRegImm8(.w64, .RAX, 4);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x48, 0xC1, 0xE0, 0x04 }, emit.buf.items);

    emit.buf.clearRetainingCapacity();
    try emit.shrRegImm8(.w64, .RAX, 4);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x48, 0xC1, 0xE8, 0x04 }, emit.buf.items);

    emit.buf.clearRetainingCapacity();
    try emit.sarRegImm8(.w64, .RAX, 4);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x48, 0xC1, 0xF8, 0x04 }, emit.buf.items);
}

test "neg and not" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    try emit.negReg(.w64, .RAX);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x48, 0xF7, 0xD8 }, emit.buf.items);

    emit.buf.clearRetainingCapacity();
    try emit.notReg(.w64, .RAX);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x48, 0xF7, 0xD0 }, emit.buf.items);
}

test "xor zeroing idiom" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    try emit.xorRegReg(.w32, .RAX, .RAX);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x31, 0xC0 }, emit.buf.items);
}

test "extended registers require REX" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    const extended_regs = [_]LinuxEmit.GeneralReg{ .R8, .R9, .R10, .R11, .R12, .R13, .R14, .R15 };
    for (extended_regs) |reg| {
        emit.buf.clearRetainingCapacity();
        try emit.movRegReg(.w64, reg, .RAX);
        try std.testing.expect(emit.buf.items[0] >= 0x40 and emit.buf.items[0] <= 0x4F);
    }
}

test "float conversion ops" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    try emit.cvtss2sdRegReg(.XMM0, .XMM1);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xF3, 0x0F, 0x5A, 0xC1 }, emit.buf.items);

    emit.buf.clearRetainingCapacity();
    try emit.cvtsd2ssRegReg(.XMM0, .XMM1);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xF2, 0x0F, 0x5A, 0xC1 }, emit.buf.items);
}

test "ucomisd comparison" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    try emit.ucomisdRegReg(.XMM0, .XMM1);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x66, 0x0F, 0x2E, 0xC1 }, emit.buf.items);
}

test "xorpd zeroing" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    try emit.xorpdRegReg(.XMM0, .XMM0);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x66, 0x0F, 0x57, 0xC0 }, emit.buf.items);
}

test "sse2 packed mask ops" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    try emit.pcmpeqdRegReg(.XMM0, .XMM0);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x66, 0x0F, 0x76, 0xC0 }, emit.buf.items);

    emit.buf.clearRetainingCapacity();
    try emit.psllqRegImm8(.XMM0, 63);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x66, 0x0F, 0x73, 0xF0, 63 }, emit.buf.items);

    emit.buf.clearRetainingCapacity();
    try emit.psrlqRegImm8(.XMM0, 1);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x66, 0x0F, 0x73, 0xD0, 1 }, emit.buf.items);

    emit.buf.clearRetainingCapacity();
    try emit.pslldRegImm8(.XMM0, 31);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x66, 0x0F, 0x72, 0xF0, 31 }, emit.buf.items);
}

test "legacy SSE2 shuffles and immediate packed shifts" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // psrldq xmm9, 8
    try emit.ssePackedShiftImm8(0x73, 3, .XMM9, 8);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x66, 0x41, 0x0F, 0x73, 0xD9, 8 }, emit.buf.items);

    emit.buf.clearRetainingCapacity();
    // psraw xmm2, 15
    try emit.ssePackedShiftImm8(0x71, 4, .XMM2, 15);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x66, 0x0F, 0x71, 0xE2, 15 }, emit.buf.items);

    emit.buf.clearRetainingCapacity();
    // pshuflw xmm1, xmm10, 0x1b: the mandatory prefix precedes REX.
    try emit.sseRegRegImm8(.map_0f, .pf2, 0x70, .XMM1, .XMM10, 0x1B);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xF2, 0x41, 0x0F, 0x70, 0xCA, 0x1B }, emit.buf.items);
}

test "function prologue sequence" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    try emit.pushReg(.RBP);
    try emit.movRegReg(.w64, .RBP, .RSP);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x55, 0x48, 0x89, 0xE5 }, emit.buf.items);
}

test "movRegMem - load from [rbp-144]" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // mov rax, [rbp-144]
    // REX.W (48) + opcode (8B) + ModRM (85 = mod:10 reg:000 rm:101) + disp32 (-144 = 0xFFFFFF70)
    try emit.movRegMem(.w64, .RAX, .RBP, -144);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x48, 0x8B, 0x85, 0x70, 0xFF, 0xFF, 0xFF }, emit.buf.items);
}

test "memory operands take a one-byte displacement exactly when it fits" {
    const cases = [_]struct { disp: i32, bytes: []const u8 }{
        // mov rax, [rbp+disp]: ModRM 45 (mod:01) + disp8, or 85 (mod:10) + disp32.
        .{ .disp = 127, .bytes = &.{ 0x48, 0x8B, 0x45, 0x7F } },
        .{ .disp = -128, .bytes = &.{ 0x48, 0x8B, 0x45, 0x80 } },
        .{ .disp = 0, .bytes = &.{ 0x48, 0x8B, 0x45, 0x00 } },
        .{ .disp = 128, .bytes = &.{ 0x48, 0x8B, 0x85, 0x80, 0x00, 0x00, 0x00 } },
        .{ .disp = -129, .bytes = &.{ 0x48, 0x8B, 0x85, 0x7F, 0xFF, 0xFF, 0xFF } },
    };
    for (cases) |case| {
        var emit = LinuxEmit.init(std.testing.allocator);
        defer emit.deinit();
        try emit.movRegMem(.w64, .RAX, .RBP, case.disp);
        try std.testing.expectEqualSlices(u8, case.bytes, emit.buf.items);
    }
    // [r13+0] keeps its displacement byte: mod 00 with r/m 101 is RIP-relative.
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();
    try emit.movMemReg(.w64, .R13, 0, .RAX);
    try std.testing.expectEqualSlices(u8, &.{ 0x49, 0x89, 0x45, 0x00 }, emit.buf.items);
}

test "group-1 immediates take the imm8 form exactly when it fits" {
    const cases = [_]struct { imm: i32, bytes: []const u8 }{
        // cmp rcx, imm: 83 /7 ib, or 81 /7 id.
        .{ .imm = 127, .bytes = &.{ 0x48, 0x83, 0xF9, 0x7F } },
        .{ .imm = -128, .bytes = &.{ 0x48, 0x83, 0xF9, 0x80 } },
        .{ .imm = 128, .bytes = &.{ 0x48, 0x81, 0xF9, 0x80, 0x00, 0x00, 0x00 } },
        .{ .imm = -129, .bytes = &.{ 0x48, 0x81, 0xF9, 0x7F, 0xFF, 0xFF, 0xFF } },
    };
    for (cases) |case| {
        var emit = LinuxEmit.init(std.testing.allocator);
        defer emit.deinit();
        try emit.cmpRegImm32(.w64, .RCX, case.imm);
        try std.testing.expectEqualSlices(u8, case.bytes, emit.buf.items);
    }
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();
    // cmp rax, 1 prefers imm8 to RAX's 3D imm32 form; sub r9d, 4096 needs imm32.
    try emit.cmpRegImm32(.w64, .RAX, 1);
    try emit.subRegImm32(.w32, .R9, 4096);
    try std.testing.expectEqualSlices(u8, &.{ 0x48, 0x83, 0xF8, 0x01, 0x41, 0x81, 0xE9, 0x00, 0x10, 0x00, 0x00 }, emit.buf.items);
}

test "movRegImm picks the shortest move producing the value" {
    const cases = [_]struct { reg: Registers.GeneralReg, value: i64, bytes: []const u8 }{
        // mov r32, imm32 (B8+rd) zero-extends.
        .{ .reg = .RAX, .value = 0, .bytes = &.{ 0xB8, 0x00, 0x00, 0x00, 0x00 } },
        .{ .reg = .R9, .value = 0xFFFF_FFFF, .bytes = &.{ 0x41, 0xB9, 0xFF, 0xFF, 0xFF, 0xFF } },
        // A negative i32 sign-extends with REX.W C7 /0.
        .{ .reg = .RCX, .value = -1, .bytes = &.{ 0x48, 0xC7, 0xC1, 0xFF, 0xFF, 0xFF, 0xFF } },
        // Anything wider needs movabs.
        .{ .reg = .RDX, .value = 0x1_0000_0000, .bytes = &.{ 0x48, 0xBA, 0x00, 0x00, 0x00, 0x00, 0x01, 0x00, 0x00, 0x00 } },
        .{ .reg = .RDX, .value = -0x8000_0001, .bytes = &.{ 0x48, 0xBA, 0xFF, 0xFF, 0xFF, 0x7F, 0xFF, 0xFF, 0xFF, 0xFF } },
    };
    for (cases) |case| {
        var emit = LinuxEmit.init(std.testing.allocator);
        defer emit.deinit();
        try emit.movRegImm(case.reg, case.value);
        try std.testing.expectEqualSlices(u8, case.bytes, emit.buf.items);
    }
}

test "movRegMem - load from [rsp+32] requires SIB byte" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // mov rcx, [rsp+32]
    // RSP as base requires SIB byte (0x24 = scale:00 index:100 base:100)
    // REX.W (48) + opcode (8B) + ModRM (4C = mod:01 reg:001 rm:100) + SIB (24) + disp8 (32)
    try emit.movRegMem(.w64, .RCX, .RSP, 32);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x48, 0x8B, 0x4C, 0x24, 0x20 }, emit.buf.items);
}

test "movRegMem - load from [r12+offset] requires SIB byte" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // mov rax, [r12+16]
    // R12 has same encoding as RSP (100), needs SIB byte
    // REX.WB (49) + opcode (8B) + ModRM (44 = mod:01 reg:000 rm:100) + SIB (24) + disp8 (16)
    try emit.movRegMem(.w64, .RAX, .R12, 16);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x49, 0x8B, 0x44, 0x24, 0x10 }, emit.buf.items);
}

test "movMemReg - store to [rbp-8]" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // mov [rbp-8], rax
    // REX.W (48) + opcode (89) + ModRM (45 = mod:01 reg:000 rm:101) + disp8 (-8)
    try emit.movMemReg(.w64, .RBP, -8, .RAX);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x48, 0x89, 0x45, 0xF8 }, emit.buf.items);
}

test "movMemReg - store to [rsp+32] requires SIB byte" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // mov [rsp+32], r11
    // REX.WR (4C) + opcode (89) + ModRM (5C = mod:01 reg:011 rm:100) + SIB (24) + disp8 (32)
    try emit.movMemReg(.w64, .RSP, 32, .R11);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x4C, 0x89, 0x5C, 0x24, 0x20 }, emit.buf.items);
}

test "leaRegMem - lea rax, [rbp-32]" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // lea rax, [rbp-32]
    // REX.W (48) + opcode (8D) + ModRM (45 = mod:01 reg:000 rm:101) + disp8 (-32)
    try emit.leaRegMem(.RAX, .RBP, -32);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x48, 0x8D, 0x45, 0xE0 }, emit.buf.items);
}

test "leaRegMem - lea rcx, [rsp+64] requires SIB" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // lea rcx, [rsp+64]
    // REX.W (48) + opcode (8D) + ModRM (4C = mod:01 reg:001 rm:100) + SIB (24) + disp8 (64)
    try emit.leaRegMem(.RCX, .RSP, 64);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x48, 0x8D, 0x4C, 0x24, 0x40 }, emit.buf.items);
}

test "subRegImm32 - sub rsp, 80 (stack allocation)" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // sub rsp, 80
    // REX.W (48) + opcode (83) + ModRM (EC = mod:11 reg:101 rm:100) + imm8 (80)
    try emit.subRegImm32(.w64, .RSP, 80);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x48, 0x83, 0xEC, 0x50 }, emit.buf.items);
}

test "addRegImm32 - add rsp, 80 (stack deallocation)" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // add rsp, 80
    // REX.W (48) + opcode (83) + ModRM (C4 = mod:11 reg:000 rm:100) + imm8 (80)
    try emit.addRegImm32(.w64, .RSP, 80);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x48, 0x83, 0xC4, 0x50 }, emit.buf.items);
}

test "callReg - call r11" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // call r11
    // REX.B (41) + opcode (FF) + ModRM (D3 = mod:11 reg:010 rm:011)
    try emit.callReg(.R11);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x41, 0xFF, 0xD3 }, emit.buf.items);
}

test "callReg - call rax (no REX needed)" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // call rax
    // opcode (FF) + ModRM (D0 = mod:11 reg:010 rm:000)
    try emit.callReg(.RAX);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xFF, 0xD0 }, emit.buf.items);
}

test "pushReg - push r12" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // push r12
    // REX.B (41) + opcode (54 = 50 + 4)
    try emit.pushReg(.R12);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x41, 0x54 }, emit.buf.items);
}

test "popReg - pop r12" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // pop r12
    // REX.B (41) + opcode (5C = 58 + 4)
    try emit.popReg(.R12);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x41, 0x5C }, emit.buf.items);
}

test "movRegImm64 - movabs r11, address" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // movabs r11, 0x00007FFF12345678
    // REX.WB (49) + opcode (BB = B8 + 3) + imm64
    try emit.movRegImm64(.R11, 0x00007FFF12345678);
    try std.testing.expectEqualSlices(u8, &[_]u8{
        0x49, 0xBB, // REX.WB + MOV r11, imm64
        0x78, 0x56, 0x34, 0x12, 0xFF, 0x7F, 0x00, 0x00, // Little-endian immediate
    }, emit.buf.items);
}

test "Windows x64 call sequence - shadow space + call" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // Typical Windows x64 call setup:
    // sub rsp, 32      ; allocate shadow space
    // mov rcx, rdi     ; first arg (example)
    // call r11
    // add rsp, 32      ; deallocate shadow space

    try emit.subRegImm32(.w64, .RSP, 32);
    try emit.movRegReg(.w64, .RCX, .RDI);
    try emit.callReg(.R11);
    try emit.addRegImm32(.w64, .RSP, 32);

    // Verify total sequence length
    // sub rsp, 32: 4 bytes
    // mov rcx, rdi: 3 bytes
    // call r11: 3 bytes
    // add rsp, 32: 4 bytes
    // Total: 14 bytes
    try std.testing.expectEqual(@as(usize, 14), emit.buf.items.len);
}

test "movMemReg 32-bit width" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // mov [rbp-16], eax (32-bit store, no REX.W)
    try emit.movMemReg(.w32, .RBP, -16, .RAX);
    // opcode (89) + ModRM (45) + disp8 (-16)
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x89, 0x45, 0xF0 }, emit.buf.items);
}

test "lockAddMemReg encodes LOCK ADD r/m64, r64" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // lock add [rax-8], rcx
    try emit.lockAddMemReg(.RAX, -8, .RCX);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xF0, 0x48, 0x01, 0x48, 0xF8 }, emit.buf.items);

    emit.buf.clearRetainingCapacity();
    // lock add [r12-8], r9 needs REX.R, REX.B, and a SIB byte
    try emit.lockAddMemReg(.R12, -8, .R9);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xF0, 0x4D, 0x01, 0x4C, 0x24, 0xF8 }, emit.buf.items);

    emit.buf.clearRetainingCapacity();
    // lock add [rax+0x100], rcx takes a 32-bit displacement
    try emit.lockAddMemReg(.RAX, 0x100, .RCX);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xF0, 0x48, 0x01, 0x88, 0x00, 0x01, 0x00, 0x00 }, emit.buf.items);
}

test "lockXaddMemReg encodes LOCK XADD r/m64, r64" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // lock xadd [rdx-8], rsi
    try emit.lockXaddMemReg(.RDX, -8, .RSI);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xF0, 0x48, 0x0F, 0xC1, 0x72, 0xF8 }, emit.buf.items);

    emit.buf.clearRetainingCapacity();
    // lock xadd [r13+0], r10: R13 as a base takes an explicit displacement, not RIP-relative
    try emit.lockXaddMemReg(.R13, 0, .R10);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xF0, 0x4D, 0x0F, 0xC1, 0x55, 0x00 }, emit.buf.items);
}

test "movMemReg 8-bit width" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // mov [rbp-16], al
    try emit.movMemReg(.w8, .RBP, -16, .RAX);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x88, 0x45, 0xF0 }, emit.buf.items);
}

test "movMemReg 8-bit width requires REX for sil" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // mov [rbp-16], sil
    try emit.movMemReg(.w8, .RBP, -16, .RSI);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x40, 0x88, 0x75, 0xF0 }, emit.buf.items);
}

test "movRegMem 32-bit width" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // mov eax, [rbp-16] (32-bit load, no REX.W)
    try emit.movRegMem(.w32, .RAX, .RBP, -16);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x8B, 0x45, 0xF0 }, emit.buf.items);
}

test "movRegMem 8-bit width requires REX for sil" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // mov sil, [rbp-16]
    try emit.movRegMem(.w8, .RSI, .RBP, -16);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x40, 0x8A, 0x75, 0xF0 }, emit.buf.items);
}

test "jmpRel32 encoding" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // jmp +0x12345678
    try emit.jmpRel32(0x12345678);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xE9, 0x78, 0x56, 0x34, 0x12 }, emit.buf.items);
}

test "callRel32 encoding" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // call +0x100
    try emit.callRel32(0x100);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0xE8, 0x00, 0x01, 0x00, 0x00 }, emit.buf.items);
}

// Multi-target calling convention tests

test "movzxBRegMem - zero-extend byte from [rbp-8]" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // movzx eax, BYTE [rbp-8]
    // No REX prefix (no extended regs, no .W)
    // 0F B6 45 F8
    try emit.movzxBRegMem(.RAX, .RBP, -8);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x0F, 0xB6, 0x45, 0xF8 }, emit.buf.items);
}

test "movzxWRegMem - zero-extend word from [rbp-16]" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // movzx eax, WORD [rbp-16]
    // 0F B7 45 F0
    try emit.movzxWRegMem(.RAX, .RBP, -16);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x0F, 0xB7, 0x45, 0xF0 }, emit.buf.items);
}

test "movzxBRegMem - [rsp+offset] requires SIB" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // movzx ecx, BYTE [rsp+32]
    // No REX (RCX and RSP are not extended)
    // 0F B6 4C 24 20
    try emit.movzxBRegMem(.RCX, .RSP, 32);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x0F, 0xB6, 0x4C, 0x24, 0x20 }, emit.buf.items);
}

test "movzxBRegMem - extended register R8 from [rbp-4]" {
    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // movzx r8d, BYTE [rbp-4]
    // REX.R (44) + 0F B6 45 FC
    try emit.movzxBRegMem(.R8, .RBP, -4);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0x44, 0x0F, 0xB6, 0x45, 0xFC }, emit.buf.items);
}
