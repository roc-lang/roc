//! arm32 (A32) code generation: the per-instruction-set `CodeGen` that the
//! shared driver calls for register allocation, stack slots, frames, and the
//! instructions it asks for by name, with the same names and signatures as the
//! x86_64 and aarch64 code generators.
//!
//! Register pools: general temporaries are r0-r3 (caller-saved), then r4-r10
//! (callee-saved, recorded for the prologue); r11 is the frame pointer and r12
//! the scratch register, never allocated. Float temporaries are the even D
//! registers d0, d2, d4 and d6: each is also a Q register (q0-q3) and has S
//! views, so an allocated `FloatReg` can hold an f32, an f64 or a 128-bit
//! vector. Vectors also have q8-q15 (the even D registers d16-d30), which have
//! no S view and so are handed out only by `allocVector`.
//!
//! Every memory access honours its form's offset range (`fitsImmediate`); out
//! of range, the address is formed in LR first (`Call.ADDRESS_SCRATCH_REG`),
//! so r12 can be the base or the data register of any access. LR also holds a
//! constant that does not fit an instruction.

const std = @import("std");
const invariant = @import("base").invariant;
const dev_diagnostics = @import("base").dev_diagnostics;
const Allocator = std.mem.Allocator;
const Abi = @import("../isa.zig").Abi;

const EmitMod = @import("Emit.zig");
const Registers = @import("Registers.zig");
const Call = @import("Call.zig");
const relocation_mod = @import("../Relocation.zig");
const Relocation = relocation_mod.IndexedRelocation;
const SymbolTable = @import("../SymbolTable.zig");
const FrameBuilderMod = @import("../FrameBuilder.zig");
const RegisterPool = @import("../RegisterPool.zig");
const BranchIslands = @import("../BranchIslands.zig");

const GeneralReg = Registers.GeneralReg;
const FloatReg = Registers.FloatReg;
const SReg = Registers.SReg;
const RegisterWidth = Registers.RegisterWidth;
const Condition = EmitMod.Condition;
const ModImm = EmitMod.ModImm;
const ShiftKind = EmitMod.ShiftKind;
const MemForm = EmitMod.MemForm;

/// Parameterized arm32 code generator. Every arm32 ABI is AAPCS32 with the
/// VFP variant.
pub fn CodeGen(comptime machine_abi: Abi) type {
    if (machine_abi.isa() != .arm32) {
        @compileError("arm32.CodeGen requires an arm32 ABI");
    }

    const Emit = EmitMod.Emit(machine_abi);
    const address_scratch = Call.ADDRESS_SCRATCH_REG;
    const fp = Call.BASE_PTR_REG;

    return struct {
        const Self = @This();

        /// The ABI this CodeGen was instantiated for
        pub const code_abi = machine_abi;

        /// Number of general-purpose registers
        pub const NUM_GENERAL_REGS = 16;
        /// Number of float registers (D view)
        pub const NUM_FLOAT_REGS = 32;

        /// Caller-saved general registers available as temporaries: r0-r3.
        pub const INITIAL_FREE_GENERAL: u32 = Call.CALLER_SAVED_GENERAL_MASK;

        /// Float temporaries with S views: d0, d2, d4, d6 (q0-q3). The odd D
        /// registers are the high halves of those Q registers and are never
        /// allocated alone.
        pub const SCALAR_FLOAT_MASK: u32 = floatBit(.d0) | floatBit(.d2) | floatBit(.d4) | floatBit(.d6);

        /// Vector-only temporaries: d16, d18, ..., d30 (q8-q15). They have no
        /// S view, so an f32 never lives there.
        pub const VECTOR_ONLY_FLOAT_MASK: u32 = floatBit(.d16) | floatBit(.d18) | floatBit(.d20) | floatBit(.d22) |
            floatBit(.d24) | floatBit(.d26) | floatBit(.d28) | floatBit(.d30);

        /// Every float temporary.
        pub const INITIAL_FREE_FLOAT: u32 = SCALAR_FLOAT_MASK | VECTOR_ONLY_FLOAT_MASK;

        /// Callee-saved general registers available after r0-r3: r4-r10.
        pub const CALLEE_SAVED_GENERAL_MASK: u32 = Call.CALLEE_SAVED_GENERAL_MASK;

        /// Size of the callee-saved area below fp; the driver starts local
        /// slots below it.
        pub const CALLEE_SAVED_AREA_SIZE: i32 = DeferredFrameBuilder.CALLEE_SAVED_AREA_SIZE;

        emit: Emit,
        allocator: Allocator,
        stack_offset: i32,
        relocations: std.ArrayList(Relocation),
        symbols: SymbolTable.Table = .{},
        free_general: u32,
        free_float: u32,
        /// Callee-saved general registers used, as an r0-r15 bit mask.
        callee_saved_used: u32,
        /// Remaining callee-saved registers available (used after caller-saved exhausted)
        callee_saved_available: u32,

        /// Every call emitted so far, and its veneer (see "Control flow").
        branches: BranchIslands.State(Condition),

        pub fn init(allocator: Allocator) Self {
            return .{
                .emit = Emit.init(allocator),
                .allocator = allocator,
                .stack_offset = 0,
                .relocations = .empty,
                .free_general = INITIAL_FREE_GENERAL,
                .free_float = INITIAL_FREE_FLOAT,
                .callee_saved_used = 0,
                .callee_saved_available = CALLEE_SAVED_GENERAL_MASK,
                .branches = .init(branchReachLimit()),
            };
        }

        pub fn deinit(self: *Self) void {
            self.emit.deinit();
            self.relocations.deinit(self.allocator);
            self.symbols.deinit(self.allocator);
            self.branches.deinit(self.allocator);
        }

        pub fn reset(self: *Self) void {
            self.emit.buf.clearRetainingCapacity();
            self.relocations.clearRetainingCapacity();
            self.symbols.clearRetainingCapacity();
            self.stack_offset = 0;
            self.free_general = INITIAL_FREE_GENERAL;
            self.free_float = INITIAL_FREE_FLOAT;
            self.callee_saved_used = 0;
            self.callee_saved_available = CALLEE_SAVED_GENERAL_MASK;
            self.branches.reset();
        }

        // Register allocation. The shared pool hands out general registers;
        // float registers are arm32's own, since only some of them have the S
        // views an f32 needs.

        const Pool = RegisterPool.Methods(Self, GeneralReg, FloatReg, CALLEE_SAVED_GENERAL_MASK);
        pub const getCode = Pool.getCode;
        pub const currentOffset = Pool.currentOffset;
        pub const allocGeneral = Pool.allocGeneral;
        pub const freeGeneral = Pool.freeGeneral;
        pub const markRegisterInUse = Pool.markRegisterInUse;

        /// A float register for an f32 or f64: one with S views.
        pub fn allocFloat(self: *Self) ?FloatReg {
            return self.takeFloat(SCALAR_FLOAT_MASK);
        }

        /// A float register for a 128-bit vector: q8-q15 first, keeping
        /// q0-q3 for scalars.
        pub fn allocVector(self: *Self) ?FloatReg {
            return self.takeFloat(VECTOR_ONLY_FLOAT_MASK) orelse self.takeFloat(SCALAR_FLOAT_MASK);
        }

        fn takeFloat(self: *Self, pool: u32) ?FloatReg {
            const available = self.free_float & pool;
            if (available == 0) return null;
            const bit: u5 = @intCast(@ctz(available));
            self.free_float &= ~(@as(u32, 1) << bit);
            return @fromBackingInt(bit);
        }

        pub fn freeFloat(self: *Self, reg: FloatReg) void {
            std.debug.assert(INITIAL_FREE_FLOAT & floatBit(reg) != 0);
            self.free_float |= floatBit(reg);
        }

        fn floatBit(reg: FloatReg) u32 {
            return @as(u32, 1) << reg.enc();
        }

        // Stack management

        pub fn allocStack(self: *Self, size: u32) i32 {
            // 16-byte alignment for vectors and 128-bit values, 8 otherwise
            // (doubleword and VFP accesses).
            const alignment: u32 = if (size > 8) 16 else 8;
            const aligned_size = (size + alignment - 1) & ~(alignment - 1);
            self.stack_offset -= @intCast(aligned_size);
            self.stack_offset &= ~@as(i32, @intCast(alignment - 1));
            return self.stack_offset;
        }

        /// Alias for allocStack - allocate a stack slot of the given size
        pub fn allocStackSlot(self: *Self, size: u32) i32 {
            return self.allocStack(size);
        }

        pub fn getStackSize(self: *Self) u32 {
            const size: u32 = @intCast(-self.stack_offset);
            return Emit.CC.alignStackSize(size);
        }

        // Function prologue/epilogue

        /// Deferred frame builder type for this architecture (mask-based, body generated first)
        pub const DeferredFrameBuilder = FrameBuilderMod.DeferredFrameBuilder(Emit);

        /// Emit the function prologue, with `stack_size` bytes of locals
        pub fn emitPrologueWithAlloc(self: *Self, stack_size: u32) Allocator.Error!void {
            _ = try self.emitPrologueWithAllocAndStackProbe(stack_size, false, null);
        }

        /// Emit the function prologue, probing each page of a frame of a page
        /// or more, and recording its frame states in `marks` when given.
        /// Returns the frame's size below fp.
        pub fn emitPrologueWithAllocAndStackProbe(self: *Self, stack_size: u32, stack_probe_required: bool, marks: ?*FrameBuilderMod.FrameMarks) Allocator.Error!u32 {
            var builder = DeferredFrameBuilder.init();
            builder.setCalleeSavedMask(self.callee_saved_used);
            builder.setStackSize(stack_size);
            builder.setStackProbeRequired(stack_probe_required);
            if (marks) |list| builder.setMarks(list, self.allocator);
            _ = try builder.emitPrologue(&self.emit);
            return builder.actual_stack_alloc;
        }

        /// Emit function epilogue and return
        pub fn emitEpilogue(self: *Self) Allocator.Error!void {
            var builder = DeferredFrameBuilder.init();
            builder.setCalleeSavedMask(self.callee_saved_used);
            try builder.emitEpilogue(&self.emit);
        }

        // Immediates

        /// Load a constant that fits a word, as a signed or an unsigned 32-bit
        /// value, into `dst`, with the shortest move that produces it.
        pub fn emitLoadImm(self: *Self, dst: GeneralReg, value: i64) Allocator.Error!void {
            try self.emit.movRegImm32(dst, wordBits(value));
        }

        /// The 32-bit pattern of an immediate that fits a word. A 64-bit value
        /// reaches a register pair, never one register.
        fn wordBits(value: i64) u32 {
            if (value < std.math.minInt(i32) or value > std.math.maxInt(u32)) {
                invariant("arm32 invariant violated: immediate {d} does not fit a 32-bit register", .{value});
            }
            return @truncate(@as(u64, @bitCast(value)));
        }

        // Integer operations. Every operand is one word, so `width` is
        // always `.w32`.

        /// Emit integer addition: dst = a + b
        pub fn emitAdd(self: *Self, _: RegisterWidth, dst: GeneralReg, a: GeneralReg, b: GeneralReg) Allocator.Error!void {
            try self.emit.addRegRegReg(dst, a, b);
        }

        /// Emit integer subtraction: dst = a - b
        pub fn emitSub(self: *Self, _: RegisterWidth, dst: GeneralReg, a: GeneralReg, b: GeneralReg) Allocator.Error!void {
            try self.emit.subRegRegReg(dst, a, b);
        }

        /// Emit integer multiplication: dst = a * b (the low word)
        pub fn emitMul(self: *Self, _: RegisterWidth, dst: GeneralReg, a: GeneralReg, b: GeneralReg) Allocator.Error!void {
            try self.emit.mulRegRegReg(dst, a, b);
        }

        /// Emit integer negation: dst = 0 - src
        pub fn emitNeg(self: *Self, _: RegisterWidth, dst: GeneralReg, src: GeneralReg) Allocator.Error!void {
            try self.emit.rsbRegRegModImm(dst, src, ModImm.of(0));
        }

        /// Emit bitwise AND: dst = a & b
        pub fn emitAnd(self: *Self, _: RegisterWidth, dst: GeneralReg, a: GeneralReg, b: GeneralReg) Allocator.Error!void {
            try self.emit.andRegRegReg(dst, a, b);
        }

        /// Emit bitwise OR: dst = a | b
        pub fn emitOr(self: *Self, _: RegisterWidth, dst: GeneralReg, a: GeneralReg, b: GeneralReg) Allocator.Error!void {
            try self.emit.orrRegRegReg(dst, a, b);
        }

        /// Emit bitwise XOR: dst = a ^ b
        pub fn emitXor(self: *Self, _: RegisterWidth, dst: GeneralReg, a: GeneralReg, b: GeneralReg) Allocator.Error!void {
            try self.emit.eorRegRegReg(dst, a, b);
        }

        /// Emit bitwise NOT: dst = ~src
        pub fn emitNot(self: *Self, _: RegisterWidth, dst: GeneralReg, src: GeneralReg) Allocator.Error!void {
            try self.emit.mvnRegReg(dst, src);
        }

        /// Emit dst = src + imm, for any `imm`. `dst` may be `src`, and either
        /// may be SP; `src` must not be LR when `imm` is not a modified
        /// immediate.
        pub fn emitAddImm(self: *Self, dst: GeneralReg, src: GeneralReg, imm: i32) Allocator.Error!void {
            try EmitMod.emitAddImm(&self.emit, dst, src, imm);
        }

        /// Emit dst = src shifted by `amount`. Callers pass a count already
        /// below 32: the shared driver narrows it to the operand's width.
        pub fn emitShiftReg(self: *Self, comptime kind: ShiftKind, dst: GeneralReg, src: GeneralReg, amount: GeneralReg) Allocator.Error!void {
            switch (kind) {
                .lsl => try self.emit.lslRegRegReg(dst, src, amount),
                .lsr => try self.emit.lsrRegRegReg(dst, src, amount),
                .asr => try self.emit.asrRegRegReg(dst, src, amount),
                .ror => @compileError("the driver shifts left, right or arithmetic right only"),
            }
        }

        // Comparison operations

        /// Emit comparison and set condition: dst = (a op b) ? 1 : 0
        pub fn emitCmp(self: *Self, _: RegisterWidth, dst: GeneralReg, a: GeneralReg, b: GeneralReg, cond: Condition) Allocator.Error!void {
            try self.emit.cmpRegReg(a, b);
            try self.emitSetCond(dst, cond);
        }

        /// Compare `reg` with a constant that fits a word, as a signed or an
        /// unsigned 32-bit value. `reg` must not be LR when the constant
        /// fits neither CMP nor CMN.
        pub fn emitCmpImm(self: *Self, reg: GeneralReg, value: i64) Allocator.Error!void {
            const bits = wordBits(value);
            if (ModImm.encode(bits)) |imm| {
                try self.emit.cmpRegModImm(reg, imm);
            } else if (ModImm.encode(0 -% bits)) |imm| {
                // CMN sets the flags CMP would with the negated constant,
                // except for 0 and the minimum i32, which CMP encodes.
                try self.emit.cmnRegModImm(reg, imm);
            } else {
                std.debug.assert(reg != address_scratch);
                try self.emit.movRegImm32(address_scratch, bits);
                try self.emit.cmpRegReg(reg, address_scratch);
            }
        }

        /// dst = cond ? 1 : 0, from the current flags
        pub fn emitSetCond(self: *Self, dst: GeneralReg, cond: Condition) Allocator.Error!void {
            try self.emit.movRegModImm(dst, ModImm.of(0));
            try self.emit.movRegModImmCond(cond, dst, ModImm.of(1));
        }

        /// Emit float64 compare and set: dst = (a cond b) ? 1 : 0
        pub fn emitCmpF64(self: *Self, dst: GeneralReg, a: FloatReg, b: FloatReg, cond: Condition) Allocator.Error!void {
            try self.emit.vcmpF64(a, b);
            try self.emit.vmrsApsrNzcv();
            try self.emitSetCond(dst, cond);
        }

        /// Emit float32 compare and set: dst = (a cond b) ? 1 : 0
        pub fn emitCmpF32(self: *Self, dst: GeneralReg, a: FloatReg, b: FloatReg, cond: Condition) Allocator.Error!void {
            try self.emit.vcmpF32(a.sLow(), b.sLow());
            try self.emit.vmrsApsrNzcv();
            try self.emitSetCond(dst, cond);
        }

        // Floating-point operations. An f32 lives in the low S half of its
        // D register.

        /// Emit float64 addition: dst = a + b
        pub fn emitAddF64(self: *Self, dst: FloatReg, a: FloatReg, b: FloatReg) Allocator.Error!void {
            try self.emit.vaddF64(dst, a, b);
        }

        /// Emit float64 subtraction: dst = a - b
        pub fn emitSubF64(self: *Self, dst: FloatReg, a: FloatReg, b: FloatReg) Allocator.Error!void {
            try self.emit.vsubF64(dst, a, b);
        }

        /// Emit float64 multiplication: dst = a * b
        pub fn emitMulF64(self: *Self, dst: FloatReg, a: FloatReg, b: FloatReg) Allocator.Error!void {
            try self.emit.vmulF64(dst, a, b);
        }

        /// Emit float64 division: dst = a / b
        pub fn emitDivF64(self: *Self, dst: FloatReg, a: FloatReg, b: FloatReg) Allocator.Error!void {
            try self.emit.vdivF64(dst, a, b);
        }

        /// Emit float64 negation: dst = -src, which flips the sign of -0.0 and NaN too
        pub fn emitNegF64(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emit.vnegF64(dst, src);
        }

        /// Emit float64 absolute value: dst = |src|
        pub fn emitAbsF64(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emit.vabsF64(dst, src);
        }

        /// Emit float32 addition: dst = a + b
        pub fn emitAddF32(self: *Self, dst: FloatReg, a: FloatReg, b: FloatReg) Allocator.Error!void {
            try self.emit.vaddF32(dst.sLow(), a.sLow(), b.sLow());
        }

        /// Emit float32 subtraction: dst = a - b
        pub fn emitSubF32(self: *Self, dst: FloatReg, a: FloatReg, b: FloatReg) Allocator.Error!void {
            try self.emit.vsubF32(dst.sLow(), a.sLow(), b.sLow());
        }

        /// Emit float32 multiplication: dst = a * b
        pub fn emitMulF32(self: *Self, dst: FloatReg, a: FloatReg, b: FloatReg) Allocator.Error!void {
            try self.emit.vmulF32(dst.sLow(), a.sLow(), b.sLow());
        }

        /// Emit float32 division: dst = a / b
        pub fn emitDivF32(self: *Self, dst: FloatReg, a: FloatReg, b: FloatReg) Allocator.Error!void {
            try self.emit.vdivF32(dst.sLow(), a.sLow(), b.sLow());
        }

        /// Emit float32 negation: dst = -src, which flips the sign of -0.0 and NaN too
        pub fn emitNegF32(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emit.vnegF32(dst.sLow(), src.sLow());
        }

        /// Emit float32 absolute value: dst = |src|
        pub fn emitAbsF32(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emit.vabsF32(dst.sLow(), src.sLow());
        }

        // Control flow
        //
        // B and BL carry a signed 24-bit word displacement from PC+8, so both
        // reach 32 MiB. A call whose target is farther goes to a veneer
        // instead, which holds the target's distance in a MOVW/MOVT pair and
        // reaches the whole image. `BranchIslands` keeps the calls and places
        // the veneers.
        //
        // A veneer overwrites r12. No value is ever live in r12 at a BL: the
        // register allocator never hands it out, arguments go to r0-r3 and
        // the stack, and the AAPCS lets a linker's own veneers overwrite it.
        //
        // Calls to linked symbols are resolved by the linker or the image
        // loader, whose thunks and stubs sit after this code blob. Such a call
        // is registered too; once it ages, or once the finished image is at
        // least as long as the direct reach, it branches to a stub that adds
        // the symbol's relocated distance to PC.
        //
        // Jumps inside a procedure are not registered. One that does not
        // reach its target makes `patchJump` return `error.CodeTooLarge`.

        /// The farthest a B or BL reaches both forward and backward from its
        /// own address, plus one word. `branches.reach_limit` holds the value
        /// the island decisions use; tests lower it so small buffers exercise
        /// veneers, and the margins scale with it.
        pub const direct_branch_reach_bytes: usize = (32 << 20) - 4;
        /// MOVW, MOVT, ADD.
        pub const pcrel_veneer_bytes: usize = 3 * 4;
        /// MOVW, MOVT, ADD.
        pub const extern_stub_bytes: usize = 3 * 4;
        /// Bytes set aside after the code for each open call: its veneer, or
        /// the larger jump stub `HostSplice` or the run shim adds for a call
        /// that is still direct when the image is finished.
        pub const open_site_bytes: usize = 5 * 4;
        /// The relocation of a BL to a linked symbol.
        pub const extern_call_relocation: relocation_mod.FunctionRelocationKind = .arm32_call;

        const veneer_scratch = Call.SCRATCH_REG;
        comptime {
            // Every register that can hold a value or an argument at a call.
            const allocatable = INITIAL_FREE_GENERAL | CALLEE_SAVED_GENERAL_MASK;
            std.debug.assert(allocatable & (1 << veneer_scratch.enc()) == 0);
        }

        /// The reach new code generators use. `ROC_ARM32_BRANCH_REACH_BYTES`
        /// lowers it, so ordinary programs exercise veneers.
        fn branchReachLimit() usize {
            const text = dev_diagnostics.get(.arm32_branch_reach_bytes) orelse return direct_branch_reach_bytes;
            const bytes = std.fmt.parseInt(usize, text, 10) catch
                std.debug.panic("ROC_ARM32_BRANCH_REACH_BYTES must be an unsigned integer, not {s}", .{text});
            return @min(bytes, direct_branch_reach_bytes);
        }

        const BranchSite = BranchIslands.Site(Condition);
        const Islands = BranchIslands.Methods(Self, Condition);
        pub const registerAssembledCallSite = Islands.registerAssembledCallSite;
        pub const registerAssembledCallVeneer = Islands.registerAssembledCallVeneer;
        pub const registerAssembledExternCall = Islands.registerAssembledExternCall;
        pub const orderSitesFrom = Islands.orderSitesFrom;
        pub const callVeneer = Islands.callVeneer;
        pub const prepareForAppend = Islands.prepareForAppend;
        pub const emitCallPlaceholder = Islands.emitCallPlaceholder;
        pub const emitExternCall = Islands.emitExternCall;
        pub const patchCall = Islands.patchCall;
        pub const maybeEmitBranchIsland = Islands.maybeEmitBranchIsland;
        pub const finishImage = Islands.finishImage;
        pub const shiftBranchSites = Islands.shiftBranchSites;
        pub const compactBranchSites = Islands.compactBranchSites;

        /// The byte offset from the branch at `loc` to `target_loc`.
        fn branchOffset(loc: usize, target_loc: usize) i32 {
            if (!branchReaches(loc, target_loc)) {
                invariant("arm32 invariant violated: branch at 0x{x} to 0x{x} is out of A32 reach", .{ loc, target_loc });
            }
            return @intCast(@as(i64, @intCast(target_loc)) - @as(i64, @intCast(loc)));
        }

        /// Whether a B or BL at `loc` reaches `target_loc`.
        fn branchReaches(loc: usize, target_loc: usize) bool {
            return Emit.branchReaches(@as(i64, @intCast(target_loc)) - @as(i64, @intCast(loc)));
        }

        fn readInst(self: *Self, at: usize) u32 {
            return std.mem.readInt(u32, self.emit.buf.items[at..][0..4], .little);
        }

        fn writeInst(self: *Self, at: usize, inst: u32) void {
            std.mem.writeInt(u32, self.emit.buf.items[at..][0..4], inst, .little);
        }

        /// Whether the instruction at `loc` is a BL.
        fn isBlAt(self: *Self, loc: usize) bool {
            return (self.readInst(loc) >> 24) == 0xEB;
        }

        /// Emit unconditional jump (returns patch location for fixup)
        pub fn emitJump(self: *Self) Allocator.Error!usize {
            const at = self.currentOffset();
            try self.emit.b(0);
            return at;
        }

        /// Emit conditional jump (returns patch location for fixup)
        pub fn emitCondJump(self: *Self, cond: Condition) Allocator.Error!usize {
            const at = self.currentOffset();
            try self.emit.bcond(cond, 0);
            return at;
        }

        /// Point the branch at `patch_loc` to `target_loc`, keeping its
        /// condition. Returns `error.CodeTooLarge` when a B does not reach
        /// `target_loc`.
        pub fn patchJump(self: *Self, patch_loc: usize, target_loc: usize) (Allocator.Error || error{CodeTooLarge})!void {
            if (!branchReaches(patch_loc, target_loc)) return error.CodeTooLarge;
            const inst = self.readInst(patch_loc);
            std.debug.assert((inst >> 24) & 0xF == 0b1010); // B<cond>, not BL
            const cond: Condition = @fromBackingInt(@as(u4, @truncate(inst >> 28)));
            self.writeInst(patch_loc, Emit.encodeBranch(cond, false, branchOffset(patch_loc, target_loc)));
        }

        // Calls

        /// Call a procedure whose code offset is already known: a direct BL
        /// when it is in reach, otherwise the PC-relative address sequence
        /// followed by BLX. `patchDirectCall` re-encodes either form.
        pub fn emitDirectCall(self: *Self, target_loc: usize) Allocator.Error!enum { call, inline_call } {
            const loc = self.currentOffset();
            if (Islands.directBranchFits(self, loc, target_loc)) {
                try self.emit.bl(branchOffset(loc, target_loc));
                return .call;
            }
            _ = try self.emit.pcRelAddress(veneer_scratch);
            patchPcRelAddress(self.emit.buf.items, loc, target_loc);
            try self.emit.blxReg(veneer_scratch);
            return .inline_call;
        }

        /// Re-encode a call emitted by `emitDirectCall` after its site or its
        /// target moved because a prologue was prepended in front of a body.
        pub fn patchDirectCall(self: *Self, loc: usize, target_loc: usize) void {
            if (self.isBlAt(loc)) {
                self.patchBl(loc, target_loc);
            } else {
                patchPcRelAddress(self.emit.buf.items, loc, target_loc);
            }
        }

        /// Point the BL at `loc` to `target_loc`.
        fn patchBl(self: *Self, loc: usize, target_loc: usize) void {
            std.debug.assert(self.isBlAt(loc));
            self.writeInst(loc, Emit.encodeBranch(.al, true, branchOffset(loc, target_loc)));
        }

        /// Point the call at `loc` in `bytes` to itself, so its bytes do not
        /// depend on where its target is.
        pub fn resetCall(bytes: []u8, loc: usize) void {
            const field = bytes[loc..][0..4];
            std.debug.assert((std.mem.readInt(u32, field, .little) >> 24) == 0xEB); // BL
            std.mem.writeInt(u32, field, Emit.encodeBranch(.al, true, 0), .little);
        }

        /// The BL of `site`, which must reach its target or its veneer.
        pub fn siteBranchLoc(site: BranchSite) usize {
            assertCallSite(site);
            return site.loc;
        }

        /// Whether a BL at `from_loc` can encode `target_loc`.
        pub fn branchEncodes(from_loc: usize, target_loc: usize) bool {
            return branchReaches(from_loc, target_loc);
        }

        /// Point the BL of `site` at `target_loc`.
        pub fn writeSiteBranch(self: *Self, site: BranchSite, target_loc: usize) void {
            assertCallSite(site);
            self.patchBl(site.loc, target_loc);
        }

        fn assertCallSite(site: BranchSite) void {
            std.debug.assert(site.kind == .call or site.kind == .extern_call); // jumps are not registered
        }

        /// Emit MOVW/MOVT/ADD that adds a distance to PC, which jumps. The
        /// immediates are the REL addends of the pair's relocations.
        pub fn emitVeneerPlaceholder(self: *Self) Allocator.Error!void {
            // As `Emit.pcRelAddress`, but the ADD writes PC.
            try self.emit.movw(veneer_scratch, 0xFFF0);
            try self.emit.movt(veneer_scratch, 0xFFF4);
            try self.emit.addRegRegReg(.r15, .r15, veneer_scratch);
        }

        /// Point the veneer at `veneer` to `target_loc`.
        pub fn writeVeneer(self: *Self, veneer: usize, target_loc: usize) void {
            patchVeneer(self.emit.buf.items, veneer, target_loc);
        }

        /// Point the veneer at `loc` in `bytes` to `target_loc`, an offset in
        /// the same code.
        pub fn patchVeneer(bytes: []u8, loc: usize, target_loc: usize) void {
            std.debug.assert(std.mem.readInt(u32, bytes[loc + 8 ..][0..4], .little) == 0xE08FF000 | @as(u32, veneer_scratch.enc())); // ADD pc, pc, ip
            patchPcRelMove(bytes, loc, target_loc, veneer_scratch);
        }

        /// Emit a stub that jumps to a linked symbol: a veneer whose MOVW and
        /// MOVT are relocated against the symbol. A write to PC switches to
        /// Thumb for an odd address, so the symbol may be Thumb code.
        pub fn emitExternStubCode(self: *Self, symbol: SymbolTable.Id) Allocator.Error!void {
            const stub = self.currentOffset();
            try self.emitVeneerPlaceholder();
            try self.appendPcRelRelocations(stub, symbol);
        }

        /// Point the `Emit.pcRelAddress` sequence at `loc` in `bytes` to
        /// `target_loc`, an offset in the same code, keeping its register.
        pub fn patchPcRelAddress(bytes: []u8, loc: usize, target_loc: usize) void {
            const add = std.mem.readInt(u32, bytes[loc + 8 ..][0..4], .little);
            const dst: GeneralReg = @fromBackingInt(@as(u4, @truncate(add >> 12)));
            const rd: u32 = dst.enc();
            std.debug.assert(add == 0xE08F0000 | (rd << 12) | rd); // ADD rd, pc, rd
            patchPcRelMove(bytes, loc, target_loc, dst);
        }

        /// Make the MOVW and MOVT at `loc` load the distance from the PC that
        /// the ADD after them reads to `target_loc`.
        fn patchPcRelMove(bytes: []u8, loc: usize, target_loc: usize, dst: GeneralReg) void {
            const movw = bytes[loc..][0..4];
            const movt = bytes[loc + 4 ..][0..4];
            const rd: u32 = dst.enc();
            std.debug.assert(std.mem.readInt(u32, movw, .little) & 0xFFF0F000 == 0xE3000000 | (rd << 12));
            std.debug.assert(std.mem.readInt(u32, movt, .little) & 0xFFF0F000 == 0xE3400000 | (rd << 12));
            // PC reads as the ADD's address + 8.
            const delta: i32 = @intCast(@as(i64, @intCast(target_loc)) - @as(i64, @intCast(loc + 16)));
            const value: u32 = @bitCast(delta);
            std.mem.writeInt(u32, movw, Emit.encodeMovwMovt(false, dst, @truncate(value)), .little);
            std.mem.writeInt(u32, movt, Emit.encodeMovwMovt(true, dst, @truncate(value >> 16)), .little);
        }

        /// Emit a call to a linked symbol.
        pub fn emitCall(self: *Self, symbol: SymbolTable.Id) Allocator.Error!void {
            try self.emitExternCall(symbol);
        }

        /// dst = the address of `symbol`, by a PC-relative movw/movt/add
        /// sequence whose two halves are relocated.
        pub fn emitLoadDataAddress(self: *Self, dst: GeneralReg, symbol: SymbolTable.Id) Allocator.Error!void {
            const at = try self.emit.pcRelAddress(dst);
            try self.appendPcRelRelocations(at, symbol);
        }

        /// Relocate the MOVW and MOVT at `at` against `symbol`.
        fn appendPcRelRelocations(self: *Self, at: u64, symbol: SymbolTable.Id) Allocator.Error!void {
            try self.relocations.append(self.allocator, .{ .linked_data = .{ .offset = at, .symbol = symbol, .kind = .arm32_movw_prel } });
            try self.relocations.append(self.allocator, .{ .linked_data = .{ .offset = at + 4, .symbol = symbol, .kind = .arm32_movt_prel } });
        }

        // Memory access

        /// The base and offset an access of `form` at `base + offset` uses:
        /// the same pair when the offset is in range, otherwise LR holding the
        /// address and offset 0.
        fn reachable(self: *Self, form: MemForm, base: GeneralReg, offset: i32) Allocator.Error!EmitMod.Address {
            return EmitMod.reachable(&self.emit, form, base, offset, 0);
        }

        /// Load a word from `base + offset`.
        pub fn emitLoadMem(self: *Self, dst: GeneralReg, base: GeneralReg, offset: i32) Allocator.Error!void {
            const at = try self.reachable(.word, base, offset);
            try self.emit.ldrRegMem(dst, at.base, at.offset);
        }

        /// Store a word to `base + offset`.
        pub fn emitStoreMem(self: *Self, base: GeneralReg, offset: i32, src: GeneralReg) Allocator.Error!void {
            const at = try self.reachable(.word, base, offset);
            try self.emit.strRegMem(src, at.base, at.offset);
        }

        /// Load a byte from `base + offset`, zero-extended.
        pub fn emitLoadMemByte(self: *Self, dst: GeneralReg, base: GeneralReg, offset: i32) Allocator.Error!void {
            const at = try self.reachable(.byte, base, offset);
            try self.emit.ldrbRegMem(dst, at.base, at.offset);
        }

        /// Store the low byte of `src` to `base + offset`.
        pub fn emitStoreMemByte(self: *Self, base: GeneralReg, offset: i32, src: GeneralReg) Allocator.Error!void {
            const at = try self.reachable(.byte, base, offset);
            try self.emit.strbRegMem(src, at.base, at.offset);
        }

        /// Load a halfword from `base + offset`, zero-extended.
        pub fn emitLoadMemHalfword(self: *Self, dst: GeneralReg, base: GeneralReg, offset: i32) Allocator.Error!void {
            const at = try self.reachable(.halfword, base, offset);
            try self.emit.ldrhRegMem(dst, at.base, at.offset);
        }

        /// Store the low halfword of `src` to `base + offset`.
        pub fn emitStoreMemHalfword(self: *Self, base: GeneralReg, offset: i32, src: GeneralReg) Allocator.Error!void {
            const at = try self.reachable(.halfword, base, offset);
            try self.emit.strhRegMem(src, at.base, at.offset);
        }

        // Float and vector memory. VFP loads and stores reach ±1020 in words;
        // NEON's whole-register load and store take no offset, so their
        // address is formed first unless it is the base itself.

        /// dst = the f32 with these bits
        pub fn emitLoadImmF32(self: *Self, dst: FloatReg, bits: u32) Allocator.Error!void {
            try self.emit.movRegImm32(address_scratch, bits);
            try self.emit.vmovSFromCore(dst.sLow(), address_scratch);
        }

        /// dst = the f64 with these bits, set one S half at a time
        pub fn emitLoadImmF64(self: *Self, dst: FloatReg, bits: u64) Allocator.Error!void {
            const low = dst.sLow();
            const high: SReg = @fromBackingInt(low.enc() + 1);
            try self.emit.movRegImm32(address_scratch, @truncate(bits));
            try self.emit.vmovSFromCore(low, address_scratch);
            try self.emit.movRegImm32(address_scratch, @truncate(bits >> 32));
            try self.emit.vmovSFromCore(high, address_scratch);
        }

        /// Load a 128-bit vector from `base + offset`
        pub fn emitLoadV128(self: *Self, dst: FloatReg, base: GeneralReg, offset: i32) Allocator.Error!void {
            const at = try self.reachable(.neon, base, offset);
            try self.emit.vld1Q(dst.containingQ(), at.base);
        }

        /// Store a 128-bit vector to `base + offset`
        pub fn emitStoreV128(self: *Self, base: GeneralReg, offset: i32, src: FloatReg) Allocator.Error!void {
            const at = try self.reachable(.neon, base, offset);
            try self.emit.vst1Q(src.containingQ(), at.base);
        }

        // C-ABI float registers. AAPCS32 VFP numbers float arguments by S
        // register (an f64 starts at an even one, a vector at a multiple of
        // four), and returns a float aggregate's pieces in s0-s3, d0-d3 or
        // q0-q3 by their size. An odd S register is the high half of a D
        // register, which no `FloatReg` names, so these take the numbers.

        /// Store the incoming float argument whose first S register is
        /// `s_index` to a stack slot.
        pub fn emitStoreStackVfpArg(self: *Self, offset: i32, s_index: u16, size: u8) Allocator.Error!void {
            switch (size) {
                4 => {
                    std.debug.assert(s_index < 16);
                    const at = try self.reachable(.vfp, fp, offset);
                    try self.emit.vstrF32(@fromBackingInt(@as(u5, @intCast(s_index))), at.base, at.offset);
                },
                8 => {
                    std.debug.assert(s_index + 2 <= 16 and s_index % 2 == 0);
                    try self.emitStoreStackF64(offset, @fromBackingInt(@as(u5, @intCast(s_index / 2))));
                },
                16 => {
                    std.debug.assert(s_index + 4 <= 16 and s_index % 4 == 0);
                    try self.emitStoreStackV128(offset, @fromBackingInt(@as(u5, @intCast(s_index / 2))));
                },
                else => invariant("arm32 invariant violated: float argument of size {d}, expected 4, 8 or 16", .{size}),
            }
        }

        /// Store piece `index` of a float result, which is in s(index),
        /// d(index) or q(index) by its size, to a stack slot.
        pub fn emitStoreStackFloatResult(self: *Self, offset: i32, index: usize, size: u8) Allocator.Error!void {
            if (index >= 4) invariant("arm32 invariant violated: float result piece index {d}, expected 0-3", .{index});
            switch (size) {
                4 => {
                    const at = try self.reachable(.vfp, fp, offset);
                    try self.emit.vstrF32(@fromBackingInt(@as(u5, @intCast(index))), at.base, at.offset);
                },
                8 => try self.emitStoreStackF64(offset, @fromBackingInt(@as(u5, @intCast(index)))),
                16 => try self.emitStoreStackV128(offset, @fromBackingInt(@as(u5, @intCast(index * 2)))),
                else => invariant("arm32 invariant violated: float result piece of size {d}, expected 4, 8 or 16", .{size}),
            }
        }

        /// Load piece `index` of a float result from a stack slot into
        /// s(index), d(index) or q(index) by its size.
        pub fn emitLoadStackFloatResult(self: *Self, offset: i32, index: usize, size: u8) Allocator.Error!void {
            if (index >= 4) invariant("arm32 invariant violated: float result piece index {d}, expected 0-3", .{index});
            switch (size) {
                4 => {
                    const at = try self.reachable(.vfp, fp, offset);
                    try self.emit.vldrF32(@fromBackingInt(@as(u5, @intCast(index))), at.base, at.offset);
                },
                8 => try self.emitLoadStackF64(@fromBackingInt(@as(u5, @intCast(index))), offset),
                16 => try self.emitLoadStackV128(@fromBackingInt(@as(u5, @intCast(index * 2))), offset),
                else => invariant("arm32 invariant violated: float result piece of size {d}, expected 4, 8 or 16", .{size}),
            }
        }

        /// Copy a 128-bit vector register
        pub fn emitMoveV128(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            if (dst != src) try self.emit.vmovQ(dst.containingQ(), src.containingQ());
        }

        // Stack slots, at negative offsets from fp

        /// Load register from stack slot
        pub fn emitLoadStack(self: *Self, _: RegisterWidth, dst: GeneralReg, offset: i32) Allocator.Error!void {
            try self.emitLoadMem(dst, fp, offset);
        }

        /// Store register to stack slot
        pub fn emitStoreStack(self: *Self, _: RegisterWidth, offset: i32, src: GeneralReg) Allocator.Error!void {
            try self.emitStoreMem(fp, offset, src);
        }

        /// Load byte (zero-extended) from stack slot
        pub fn emitLoadStackByte(self: *Self, dst: GeneralReg, offset: i32) Allocator.Error!void {
            try self.emitLoadMemByte(dst, fp, offset);
        }

        /// Store byte to stack slot
        pub fn emitStoreStackByte(self: *Self, offset: i32, src: GeneralReg) Allocator.Error!void {
            try self.emitStoreMemByte(fp, offset, src);
        }

        /// Load halfword (zero-extended) from stack slot
        pub fn emitLoadStackHalfword(self: *Self, dst: GeneralReg, offset: i32) Allocator.Error!void {
            try self.emitLoadMemHalfword(dst, fp, offset);
        }

        /// Store halfword (2 bytes) to stack slot
        pub fn emitStoreStackHalfword(self: *Self, offset: i32, src: GeneralReg) Allocator.Error!void {
            try self.emitStoreMemHalfword(fp, offset, src);
        }

        /// Load float64 from stack slot
        pub fn emitLoadStackF64(self: *Self, dst: FloatReg, offset: i32) Allocator.Error!void {
            const at = try self.reachable(.vfp, fp, offset);
            try self.emit.vldrF64(dst, at.base, at.offset);
        }

        /// Store float64 to stack slot
        pub fn emitStoreStackF64(self: *Self, offset: i32, src: FloatReg) Allocator.Error!void {
            const at = try self.reachable(.vfp, fp, offset);
            try self.emit.vstrF64(src, at.base, at.offset);
        }

        /// Load float32 from stack slot
        pub fn emitLoadStackF32(self: *Self, dst: FloatReg, offset: i32) Allocator.Error!void {
            const at = try self.reachable(.vfp, fp, offset);
            try self.emit.vldrF32(dst.sLow(), at.base, at.offset);
        }

        /// Store float32 to stack slot
        pub fn emitStoreStackF32(self: *Self, offset: i32, src: FloatReg) Allocator.Error!void {
            const at = try self.reachable(.vfp, fp, offset);
            try self.emit.vstrF32(src.sLow(), at.base, at.offset);
        }

        /// Load a 128-bit vector from stack slot
        pub fn emitLoadStackV128(self: *Self, dst: FloatReg, offset: i32) Allocator.Error!void {
            try self.emitLoadV128(dst, fp, offset);
        }

        /// Store a 128-bit vector to stack slot
        pub fn emitStoreStackV128(self: *Self, offset: i32, src: FloatReg) Allocator.Error!void {
            try self.emitStoreV128(fp, offset, src);
        }
    };
}

const TestCodeGen = CodeGen(.arm32_aapcs_vfp);
const TestEmit = EmitMod.Emit(.arm32_aapcs_vfp);

/// Expect `cg`'s code to be exactly the instructions `build` emits.
fn expectCode(cg: *TestCodeGen, build: fn (*TestEmit) Allocator.Error!void) (Allocator.Error || error{TestExpectedEqual})!void {
    var want = TestEmit.init(std.testing.allocator);
    defer want.deinit();
    try build(&want);
    try std.testing.expectEqualSlices(u8, want.buf.items, cg.getCode());
}

test "general registers come from r0-r3, then r4-r10, which the prologue saves" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    for ([_]GeneralReg{ .r0, .r1, .r2, .r3, .r4, .r5, .r6, .r7, .r8, .r9, .r10 }) |want| {
        try std.testing.expectEqual(@as(?GeneralReg, want), cg.allocGeneral());
    }
    try std.testing.expectEqual(@as(?GeneralReg, null), cg.allocGeneral());
    try std.testing.expectEqual(TestCodeGen.CALLEE_SAVED_GENERAL_MASK, cg.callee_saved_used);
    cg.freeGeneral(.r5);
    cg.freeGeneral(.r2);
    try std.testing.expectEqual(@as(?GeneralReg, .r2), cg.allocGeneral());
    try std.testing.expectEqual(@as(?GeneralReg, .r5), cg.allocGeneral());
}

test "scalar floats get registers with S views, vectors prefer q8-q15" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    try std.testing.expectEqual(@as(?FloatReg, .d16), cg.allocVector());
    for ([_]FloatReg{ .d0, .d2, .d4, .d6 }) |want| {
        try std.testing.expectEqual(@as(?FloatReg, want), cg.allocFloat());
    }
    // With d18-d30 still free, an f32 still finds no register.
    try std.testing.expectEqual(@as(?FloatReg, null), cg.allocFloat());
    cg.freeFloat(.d4);
    try std.testing.expectEqual(@as(?FloatReg, .d4), cg.allocFloat());
}

test "a vector takes q0-q3 once q8-q15 are all live" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    for ([_]FloatReg{ .d16, .d18, .d20, .d22, .d24, .d26, .d28, .d30 }) |want| {
        try std.testing.expectEqual(@as(?FloatReg, want), cg.allocVector());
    }
    try std.testing.expectEqual(@as(?FloatReg, .d0), cg.allocVector());
    try std.testing.expectEqual(@as(?FloatReg, .d2), cg.allocFloat());
}

test "stack slots are 8-aligned, or 16-aligned above 8 bytes, below fp" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    try std.testing.expectEqual(@as(i32, -8), cg.allocStack(4));
    try std.testing.expectEqual(@as(i32, -32), cg.allocStack(12));
    try std.testing.expectEqual(@as(i32, -40), cg.allocStackSlot(8));
    try std.testing.expectEqual(@as(u32, 40), cg.getStackSize());
}

test "emitLoadImm loads a signed or unsigned word's bit pattern" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    try cg.emitLoadImm(.r0, 0xFF00);
    try cg.emitLoadImm(.r1, -1);
    try cg.emitLoadImm(.r2, std.math.minInt(i32));
    try cg.emitLoadImm(.r3, std.math.maxInt(u32));
    try expectCode(&cg, struct {
        fn build(e: *TestEmit) Allocator.Error!void {
            try e.movRegImm32(.r0, 0xFF00);
            try e.movRegImm32(.r1, 0xFFFF_FFFF);
            try e.movRegImm32(.r2, 0x8000_0000);
            try e.movRegImm32(.r3, 0xFFFF_FFFF);
        }
    }.build);
}

test "word and byte stack accesses reach ±4095 directly, then through lr" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    try cg.emitLoadStack(.w32, .r0, -4095);
    try cg.emitStoreStack(.w32, -4096, .r1);
    try cg.emitStoreStackByte(-4095, .r2);
    try cg.emitLoadStackByte(.r3, -4100);
    try expectCode(&cg, struct {
        fn build(e: *TestEmit) Allocator.Error!void {
            try e.ldrRegMem(.r0, .fp, -4095);
            // 4096 is a modified immediate: one sub forms the address.
            try e.subRegRegModImm(.lr, .fp, ModImm.of(4096));
            try e.strRegMem(.r1, .lr, 0);
            try e.strbRegMem(.r2, .fp, -4095);
            // 4100 is not: the offset goes to lr first.
            try e.movRegImm32(.lr, @bitCast(@as(i32, -4100)));
            try e.addRegRegReg(.lr, .fp, .lr);
            try e.ldrbRegMem(.r3, .lr, 0);
        }
    }.build);
}

test "a positive offset out of reach adds to the base in lr" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    try cg.emitLoadMem(.r0, .r1, 4096);
    try cg.emitLoadMem(.r2, .r3, 4100);
    try expectCode(&cg, struct {
        fn build(e: *TestEmit) Allocator.Error!void {
            // 4096 is a modified immediate: one add forms the address.
            try e.addRegRegModImm(.lr, .r1, ModImm.of(4096));
            try e.ldrRegMem(.r0, .lr, 0);
            // 4100 is not: the offset goes to lr first.
            try e.movRegImm32(.lr, 4100);
            try e.addRegRegReg(.lr, .r3, .lr);
            try e.ldrRegMem(.r2, .lr, 0);
        }
    }.build);
}

test "halfword stack accesses reach ±255 directly, then through lr" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    try cg.emitLoadStackHalfword(.r0, -255);
    try cg.emitStoreStackHalfword(-256, .r12);
    try expectCode(&cg, struct {
        fn build(e: *TestEmit) Allocator.Error!void {
            try e.ldrhRegMem(.r0, .fp, -255);
            try e.subRegRegModImm(.lr, .fp, ModImm.of(256));
            // r12 can be the data register of an out-of-range access.
            try e.strhRegMem(.r12, .lr, 0);
        }
    }.build);
}

test "the prologue saves the callee-saved registers the body used" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    for (0..5) |_| _ = cg.allocGeneral(); // r0-r3, then r4
    // The frame below fp: the callee-saved slots and the 16 bytes of locals.
    try std.testing.expectEqual(@as(u32, 48), try cg.emitPrologueWithAllocAndStackProbe(16, false, null));
    try cg.emitEpilogue();
    try expectCode(&cg, struct {
        fn build(e: *TestEmit) Allocator.Error!void {
            // sp is realigned to 16 bytes, with the entry sp saved above fp.
            try e.movRegReg(.ip, .sp);
            try e.bicRegRegModImm(.sp, .ip, ModImm.of(15));
            try e.subRegRegModImm(.sp, .sp, ModImm.of(8));
            try e.strRegMem(.ip, .sp, 0);
            try e.push(GeneralReg.fp.listBit() | GeneralReg.lr.listBit());
            try e.movRegReg(.fp, .sp);
            try e.subRegRegModImm(.sp, .sp, ModImm.of(48));
            try e.strRegMem(.r4, .fp, -4);
            try e.ldrRegMem(.r4, .fp, -4);
            try e.movRegReg(.sp, .fp);
            try e.pop(GeneralReg.fp.listBit() | GeneralReg.lr.listBit());
            try e.ldrRegMem(.sp, .sp, 0);
            try e.ret();
        }
    }.build);
}

test "integer operations are one A32 instruction each" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    try cg.emitAdd(.w32, .r0, .r1, .r2);
    try cg.emitSub(.w32, .r0, .r1, .r2);
    try cg.emitMul(.w32, .r0, .r1, .r2);
    try cg.emitNeg(.w32, .r3, .r4);
    try cg.emitAnd(.w32, .r0, .r1, .r2);
    try cg.emitOr(.w32, .r0, .r1, .r2);
    try cg.emitXor(.w32, .r0, .r1, .r2);
    try cg.emitNot(.w32, .r5, .r6);
    try expectCode(&cg, struct {
        fn build(e: *TestEmit) Allocator.Error!void {
            try e.addRegRegReg(.r0, .r1, .r2);
            try e.subRegRegReg(.r0, .r1, .r2);
            try e.mulRegRegReg(.r0, .r1, .r2);
            try e.rsbRegRegModImm(.r3, .r4, ModImm.of(0));
            try e.andRegRegReg(.r0, .r1, .r2);
            try e.orrRegRegReg(.r0, .r1, .r2);
            try e.eorRegRegReg(.r0, .r1, .r2);
            try e.mvnRegReg(.r5, .r6);
        }
    }.build);
}

test "emitCmp sets 0, then 1 under the condition" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    try cg.emitCmp(.w32, .r0, .r1, .r2, .lt);
    try expectCode(&cg, struct {
        fn build(e: *TestEmit) Allocator.Error!void {
            try e.cmpRegReg(.r1, .r2);
            try e.movRegModImm(.r0, ModImm.of(0));
            try e.movRegModImmCond(.lt, .r0, ModImm.of(1));
        }
    }.build);
}

test "emitAddImm adds any constant, in place and to sp, through lr when needed" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    try cg.emitAddImm(.r0, .r1, 0xFF0);
    try cg.emitAddImm(.r0, .r1, -4096);
    try cg.emitAddImm(.r0, .r0, 0x1234);
    try cg.emitAddImm(.r0, .fp, -0x1234);
    try cg.emitAddImm(.sp, .sp, -1032);
    try expectCode(&cg, struct {
        fn build(want: *TestEmit) Allocator.Error!void {
            try want.addRegRegModImm(.r0, .r1, ModImm.of(0xFF0));
            try want.subRegRegModImm(.r0, .r1, ModImm.of(4096));
            try want.movw(.lr, 0x1234);
            try want.addRegRegReg(.r0, .r0, .lr);
            try want.movw(.lr, 0xEDCC);
            try want.movt(.lr, 0xFFFF);
            try want.addRegRegReg(.r0, .fp, .lr);
            try want.movw(.lr, 0xFBF8);
            try want.movt(.lr, 0xFFFF);
            try want.addRegRegReg(.sp, .sp, .lr);
        }
    }.build);
}

test "emitCmpImm uses cmp, then cmn, then a constant in lr" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    try cg.emitCmpImm(.r1, 0);
    try cg.emitCmpImm(.r1, std.math.minInt(i32));
    try cg.emitCmpImm(.r1, -1);
    try cg.emitCmpImm(.r1, std.math.maxInt(u32));
    try cg.emitCmpImm(.r1, 0x1234);
    try expectCode(&cg, struct {
        fn build(want: *TestEmit) Allocator.Error!void {
            try want.cmpRegModImm(.r1, ModImm.of(0));
            try want.cmpRegModImm(.r1, ModImm.of(0x8000_0000));
            try want.cmnRegModImm(.r1, ModImm.of(1));
            try want.cmnRegModImm(.r1, ModImm.of(1));
            try want.movw(.lr, 0x1234);
            try want.cmpRegReg(.r1, .lr);
        }
    }.build);
}

test "a shift by a register is one instruction" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    try cg.emitShiftReg(.lsl, .r0, .r1, .r2);
    try cg.emitShiftReg(.lsr, .r2, .r1, .r2);
    try cg.emitShiftReg(.asr, .r1, .r1, .r1);
    try expectCode(&cg, struct {
        fn build(want: *TestEmit) Allocator.Error!void {
            try want.lslRegRegReg(.r0, .r1, .r2);
            try want.lsrRegRegReg(.r2, .r1, .r2);
            try want.asrRegRegReg(.r1, .r1, .r1);
        }
    }.build);
}

test "patchJump points a branch forward or backward and keeps its condition" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    const loop = cg.currentOffset();
    try cg.emitAdd(.w32, .r0, .r0, .r1);
    const exit = try cg.emitCondJump(.hs);
    const back = try cg.emitJump();
    try cg.patchJump(back, loop);
    try cg.patchJump(exit, cg.currentOffset());
    try std.testing.expectEqual(@as(usize, 4), exit);
    try expectCode(&cg, struct {
        fn build(e: *TestEmit) Allocator.Error!void {
            try e.addRegRegReg(.r0, .r0, .r1);
            try e.bcond(.hs, 8); // past the backward branch
            try e.b(-8); // back to the add
        }
    }.build);
}

test "patchJump reports a target out of B reach as CodeTooLarge" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    const jump = try cg.emitJump();
    // The farthest target forward: PC+8 plus 2^23 - 1 words.
    const farthest: usize = (1 << 25) + 4;
    try cg.patchJump(jump, farthest);
    try std.testing.expectError(error.CodeTooLarge, cg.patchJump(jump, farthest + 4));
}

test "f64 operations use D registers, f32 operations their low S halves" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    try cg.emitAddF64(.d0, .d2, .d4);
    try cg.emitSubF64(.d0, .d2, .d4);
    try cg.emitMulF64(.d0, .d2, .d4);
    try cg.emitDivF64(.d0, .d2, .d4);
    try cg.emitNegF64(.d6, .d0);
    try cg.emitAbsF64(.d6, .d0);
    try cg.emitAddF32(.d0, .d2, .d4);
    try cg.emitSubF32(.d0, .d2, .d4);
    try cg.emitMulF32(.d0, .d2, .d4);
    try cg.emitDivF32(.d0, .d2, .d4);
    try cg.emitNegF32(.d6, .d0);
    try cg.emitAbsF32(.d6, .d0);
    try expectCode(&cg, struct {
        fn build(e: *TestEmit) Allocator.Error!void {
            try e.vaddF64(.d0, .d2, .d4);
            try e.vsubF64(.d0, .d2, .d4);
            try e.vmulF64(.d0, .d2, .d4);
            try e.vdivF64(.d0, .d2, .d4);
            try e.vnegF64(.d6, .d0);
            try e.vabsF64(.d6, .d0);
            try e.vaddF32(.s0, .s4, .s8);
            try e.vsubF32(.s0, .s4, .s8);
            try e.vmulF32(.s0, .s4, .s8);
            try e.vdivF32(.s0, .s4, .s8);
            try e.vnegF32(.s12, .s0);
            try e.vabsF32(.s12, .s0);
        }
    }.build);
}

test "float compares copy the VFP flags to the core before setting the result" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    try cg.emitCmpF64(.r0, .d0, .d2, .mi);
    try cg.emitCmpF32(.r1, .d4, .d6, .ge);
    try expectCode(&cg, struct {
        fn build(e: *TestEmit) Allocator.Error!void {
            try e.vcmpF64(.d0, .d2);
            try e.vmrsApsrNzcv();
            try e.movRegModImm(.r0, ModImm.of(0));
            try e.movRegModImmCond(.mi, .r0, ModImm.of(1));
            try e.vcmpF32(.s8, .s12);
            try e.vmrsApsrNzcv();
            try e.movRegModImm(.r1, ModImm.of(0));
            try e.movRegModImmCond(.ge, .r1, ModImm.of(1));
        }
    }.build);
}

test "float stack accesses reach ±1020 in words directly, then through lr" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    try cg.emitLoadStackF64(.d0, -1020);
    try cg.emitStoreStackF64(-1024, .d2);
    try cg.emitStoreStackF32(-8, .d4);
    try cg.emitLoadStackF32(.d6, -1028);
    try expectCode(&cg, struct {
        fn build(e: *TestEmit) Allocator.Error!void {
            try e.vldrF64(.d0, .fp, -1020);
            try e.subRegRegModImm(.lr, .fp, ModImm.of(1024));
            try e.vstrF64(.d2, .lr, 0);
            try e.vstrF32(.s8, .fp, -8);
            // 1028 is not a modified immediate: the offset goes to lr first.
            try e.movRegImm32(.lr, @bitCast(@as(i32, -1028)));
            try e.addRegRegReg(.lr, .fp, .lr);
            try e.vldrF32(.s12, .lr, 0);
        }
    }.build);
}

test "vector accesses form any non-zero offset in lr, and a move to itself is nothing" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    try cg.emitLoadV128(.d16, .r0, 0);
    try cg.emitStoreStackV128(-32, .d16);
    try cg.emitLoadStackV128(.d0, -48);
    try cg.emitMoveV128(.d2, .d16);
    try cg.emitMoveV128(.d2, .d2);
    try expectCode(&cg, struct {
        fn build(e: *TestEmit) Allocator.Error!void {
            try e.vld1Q(.q8, .r0);
            try e.subRegRegModImm(.lr, .fp, ModImm.of(32));
            try e.vst1Q(.q8, .lr);
            try e.subRegRegModImm(.lr, .fp, ModImm.of(48));
            try e.vld1Q(.q0, .lr);
            try e.vmovQ(.q1, .q8);
        }
    }.build);
}

test "float constants are set through lr, an f64 one S half at a time" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    try cg.emitLoadImmF32(.d2, 0x3F80_0000);
    try cg.emitLoadImmF64(.d6, 0x1234_5678_0000_0001);
    try expectCode(&cg, struct {
        fn build(want: *TestEmit) Allocator.Error!void {
            try want.movRegImm32(.lr, 0x3F80_0000);
            try want.vmovSFromCore(.s4, .lr);
            try want.movRegImm32(.lr, 1);
            try want.vmovSFromCore(.s12, .lr);
            try want.movRegImm32(.lr, 0x1234_5678);
            try want.vmovSFromCore(.s13, .lr);
        }
    }.build);
}

test "C-ABI float arguments are stored by S register number" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    try cg.emitStoreStackVfpArg(-4, 1, 4); // s1, the high half of d0
    try cg.emitStoreStackVfpArg(-16, 2, 8); // d1
    try cg.emitStoreStackVfpArg(-48, 4, 16); // q1
    try cg.emitStoreStackVfpArg(-1028, 15, 4); // s15, out of VSTR reach
    try expectCode(&cg, struct {
        fn build(e: *TestEmit) Allocator.Error!void {
            try e.vstrF32(.s1, .fp, -4);
            try e.vstrF64(.d1, .fp, -16);
            try e.subRegRegModImm(.lr, .fp, ModImm.of(48));
            try e.vst1Q(.q1, .lr);
            try e.movRegImm32(.lr, @bitCast(@as(i32, -1028)));
            try e.addRegRegReg(.lr, .fp, .lr);
            try e.vstrF32(.s15, .lr, 0);
        }
    }.build);
}

test "C-ABI float result pieces are s0-s3, d0-d3 or q0-q3 by size" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    try cg.emitStoreStackFloatResult(-8, 3, 4); // s3
    try cg.emitStoreStackFloatResult(-16, 2, 8); // d2
    try cg.emitStoreStackFloatResult(-32, 0, 16); // q0
    try cg.emitLoadStackFloatResult(-8, 1, 4); // s1
    try cg.emitLoadStackFloatResult(-24, 3, 8); // d3
    try cg.emitLoadStackFloatResult(-64, 1, 16); // q1
    try expectCode(&cg, struct {
        fn build(e: *TestEmit) Allocator.Error!void {
            try e.vstrF32(.s3, .fp, -8);
            try e.vstrF64(.d2, .fp, -16);
            try e.subRegRegModImm(.lr, .fp, ModImm.of(32));
            try e.vst1Q(.q0, .lr);
            try e.vldrF32(.s1, .fp, -8);
            try e.vldrF64(.d3, .fp, -24);
            try e.subRegRegModImm(.lr, .fp, ModImm.of(64));
            try e.vld1Q(.q1, .lr);
        }
    }.build);
}

test "calls to placed and unplaced procedures are BLs that patch in place" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    try cg.emitAdd(.w32, .r0, .r0, .r1); // a callee placed before, at 0
    const pending = try cg.emitCallPlaceholder();
    try std.testing.expectEqual(.call, try cg.emitDirectCall(0));
    const later = cg.currentOffset();
    try cg.emitSub(.w32, .r0, .r0, .r1); // a callee placed after, at 12
    try cg.patchCall(pending, later);
    try expectCode(&cg, struct {
        fn build(e: *TestEmit) Allocator.Error!void {
            try e.addRegRegReg(.r0, .r0, .r1);
            try e.bl(8);
            try e.bl(-8);
            try e.subRegRegReg(.r0, .r0, .r1);
        }
    }.build);
    // The direct call is re-encoded for a callee now at 16.
    cg.patchDirectCall(8, 16);
    try std.testing.expectEqual(TestEmit.encodeBranch(.al, true, 8), std.mem.readInt(u32, cg.getCode()[8..12], .little));
}

test "a call to a linked symbol and a data address carry their relocations" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    const puts = try cg.symbols.internEmitted(std.testing.allocator, "puts");
    const table = try cg.symbols.internEmitted(std.testing.allocator, "table");
    try cg.emitCall(puts);
    try cg.emitLoadDataAddress(.r2, table);
    try expectCode(&cg, struct {
        fn build(e: *TestEmit) Allocator.Error!void {
            try e.bl(0); // holds the arm32_call addend, -8
            _ = try e.pcRelAddress(.r2);
        }
    }.build);
    try std.testing.expectEqualDeep(&[_]Relocation{
        .{ .linked_function = .{ .offset = 0, .symbol = puts, .kind = .arm32_call } },
        .{ .linked_data = .{ .offset = 4, .symbol = table, .kind = .arm32_movw_prel } },
        .{ .linked_data = .{ .offset = 8, .symbol = table, .kind = .arm32_movt_prel } },
    }, cg.relocations.items);
}

test "an address sequence is patched forward, backward and to itself" {
    for ([_]GeneralReg{ .r0, .r10, .lr }) |dst| {
        // The sequence is at 4, so its ADD reads PC as 20.
        for ([_]struct { target: usize, low: u16, high: u16 }{
            .{ .target = 0x12358, .low = 0x2344, .high = 1 },
            .{ .target = 20, .low = 0, .high = 0 },
            .{ .target = 0, .low = 0xFFEC, .high = 0xFFFF },
            .{ .target = 4, .low = 0xFFF0, .high = 0xFFFF },
        }) |case| {
            var cg = TestCodeGen.init(std.testing.allocator);
            defer cg.deinit();
            try cg.emit.nop();
            _ = try cg.emit.pcRelAddress(dst);
            TestCodeGen.patchPcRelAddress(cg.emit.buf.items, 4, case.target);

            var want = TestCodeGen.init(std.testing.allocator);
            defer want.deinit();
            try want.emit.nop();
            try want.emit.movw(dst, case.low);
            try want.emit.movt(dst, case.high);
            try want.emit.addRegRegReg(dst, .r15, dst);
            try std.testing.expectEqualSlices(u8, want.getCode(), cg.getCode());
        }
    }
}

test "a reset call has the same bytes wherever its target was" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    for (0..2) |_| _ = try cg.emitCallPlaceholder();
    try cg.patchCall(0, 4096);
    try cg.patchCall(4, 0);
    for ([_]usize{ 0, 4 }) |loc| TestCodeGen.resetCall(cg.emit.buf.items, loc);
    try expectCode(&cg, struct {
        fn build(e: *TestEmit) Allocator.Error!void {
            try e.bl(0);
            try e.bl(0);
        }
    }.build);
}

test "a branch reaches exactly as far as A32 encodes, measured from PC+8" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    // The farthest targets: 2^23 - 1 words forward and 2^23 words back from PC+8.
    // Only the branches need to be in the buffer, not their targets.
    try cg.emit.buf.appendNTimes(std.testing.allocator, 0, 1 << 25);
    const back_loc: usize = (1 << 25) - 8;
    const forward_loc: usize = 4;
    std.mem.writeInt(u32, cg.emit.buf.items[back_loc..][0..4], TestEmit.encodeBranch(.al, false, 0), .little);
    std.mem.writeInt(u32, cg.emit.buf.items[forward_loc..][0..4], TestEmit.encodeBranch(.al, false, 0), .little);
    try cg.patchJump(back_loc, 0);
    try cg.patchJump(forward_loc, forward_loc + 8 + ((1 << 25) - 4));
    try std.testing.expectEqual(TestEmit.encodeBranch(.al, false, -((1 << 25) - 8)), std.mem.readInt(u32, cg.emit.buf.items[back_loc..][0..4], .little));
    try std.testing.expectEqual(TestEmit.encodeBranch(.al, false, (1 << 25) + 4), std.mem.readInt(u32, cg.emit.buf.items[forward_loc..][0..4], .little));
}

/// Where the call at `loc` in `code` ends up, for tests: through the veneer
/// its BL branches to, or by its own MOVW/MOVT/ADD/BLX sequence.
pub fn callTarget(code: []const u8, loc: usize) usize {
    const word = struct {
        fn at(bytes: []const u8, offset: usize) u32 {
            return std.mem.readInt(u32, bytes[offset..][0..4], .little);
        }
    }.at;
    const branch = word(code, loc);
    const at = if (branch >> 24 == 0xEB) blk: {
        const words: i24 = @bitCast(@as(u24, @truncate(branch)));
        const target: usize = @intCast(@as(i64, @intCast(loc)) + 8 + @as(i64, words) * 4);
        const veneer = target + 12 <= code.len and word(code, target + 8) == 0xE08FF00C; // ADD pc, pc, ip
        if (!veneer) return target;
        break :blk target;
    } else loc;
    const movw = word(code, at);
    const movt = word(code, at + 4);
    const low = ((movw >> 4) & 0xF000) | (movw & 0xFFF);
    const high = ((movt >> 4) & 0xF000) | (movt & 0xFFF);
    const distance: i32 = @bitCast((high << 16) | low);
    return @intCast(@as(i64, @intCast(at)) + 16 + distance);
}

fn testPad(cg: *TestCodeGen, bytes: usize) Allocator.Error!void {
    try cg.emit.buf.appendNTimes(cg.allocator, 0, bytes);
}

/// The veneer at `veneer`, jumping to `target`.
fn expectVeneer(cg: *TestCodeGen, veneer: usize, target: usize) (Allocator.Error || error{TestExpectedEqual})!void {
    const distance: u32 = @bitCast(@as(i32, @intCast(@as(i64, @intCast(target)) - @as(i64, @intCast(veneer + 16)))));
    var want = TestEmit.init(std.testing.allocator);
    defer want.deinit();
    try want.movw(.ip, @truncate(distance));
    try want.movt(.ip, @truncate(distance >> 16));
    try want.addRegRegReg(.r15, .r15, .ip);
    try std.testing.expectEqualSlices(u8, want.buf.items, cg.getCode()[veneer..][0..TestCodeGen.pcrel_veneer_bytes]);
}

fn expectInst(cg: *TestCodeGen, loc: usize, inst: u32) error{TestExpectedEqual}!void {
    try std.testing.expectEqual(inst, std.mem.readInt(u32, cg.getCode()[loc..][0..4], .little));
}

fn testBl(from: usize, to: usize) u32 {
    return TestEmit.encodeBranch(.al, true, @intCast(@as(i64, @intCast(to)) - @as(i64, @intCast(from))));
}

test "a call to a far procedure placed later goes through a veneer, forward and backward" {
    for ([_]usize{ 4096, 0 }) |target| {
        var cg = TestCodeGen.init(std.testing.allocator);
        defer cg.deinit();
        cg.branches.reach_limit = 1024;
        try testPad(&cg, 2048);
        const call = try cg.emitCallPlaceholder();
        try testPad(&cg, 4096);
        const island = cg.currentOffset();
        try cg.patchCall(call, target);

        const veneer = island + 4;
        try expectInst(&cg, island, TestEmit.encodeBranch(.al, false, 4 + TestCodeGen.pcrel_veneer_bytes));
        try expectInst(&cg, call, testBl(call, veneer));
        try expectVeneer(&cg, veneer, target);
        try std.testing.expectEqual(target, callTarget(cg.getCode(), call));
    }
}

test "a call to a far placed procedure is an address sequence and BLX, patched in place" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    cg.branches.reach_limit = 1024;
    try testPad(&cg, 16);
    const near = cg.currentOffset();
    try std.testing.expectEqual(.call, try cg.emitDirectCall(0));
    try expectInst(&cg, near, testBl(near, 0));
    try testPad(&cg, 4096);
    const far = cg.currentOffset();
    try std.testing.expectEqual(.inline_call, try cg.emitDirectCall(0));
    try std.testing.expectEqual(far + 16, cg.currentOffset());
    try expectInst(&cg, far + 8, 0xE08FC00C); // ADD ip, pc, ip
    try expectInst(&cg, far + 12, 0xE12FFF3C); // BLX ip
    try std.testing.expectEqual(0, callTarget(cg.getCode(), far));

    cg.patchDirectCall(near, 8);
    cg.patchDirectCall(far, 8);
    try std.testing.expectEqual(8, callTarget(cg.getCode(), near));
    try std.testing.expectEqual(8, callTarget(cg.getCode(), far));
}

test "at full reach a call is direct up to the farthest BL that reaches both ways" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    const farthest = (32 << 20) - 8;
    const first = try cg.emitCallPlaceholder();
    const second = try cg.emitCallPlaceholder();
    try testPad(&cg, farthest - 8);
    const last = try cg.emitCallPlaceholder();
    const end = cg.currentOffset();
    try cg.patchCall(first, farthest);
    try cg.patchCall(last, 0);
    try std.testing.expectEqual(end, cg.currentOffset());
    try expectInst(&cg, first, testBl(first, farthest));
    try expectInst(&cg, last, testBl(last, 0));
    // One word more takes a veneer, which still reaches.
    try cg.patchCall(second, second + farthest + 4);
    try std.testing.expectEqual(end + 4 + TestCodeGen.pcrel_veneer_bytes, cg.currentOffset());
    try std.testing.expectEqual(second + farthest + 4, callTarget(cg.getCode(), second));
}

test "an aging open call gets a veneer in an island and keeps a near target direct" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    cg.branches.reach_limit = 8192;
    const call = try cg.emitCallPlaceholder();
    try testPad(&cg, 4096);
    try cg.maybeEmitBranchIsland();
    try std.testing.expectEqual(4100, cg.currentOffset());
    try testPad(&cg, 3500);
    const island = cg.currentOffset();
    try cg.maybeEmitBranchIsland();
    try expectInst(&cg, island, TestEmit.encodeBranch(.al, false, 4 + TestCodeGen.pcrel_veneer_bytes));
    try std.testing.expectEqual(island + 4, cg.callVeneer(call).?);

    try cg.patchCall(call, island);
    try expectInst(&cg, call, testBl(call, island));
    // Out of reach of the call itself, the target is reached by the veneer
    // already placed.
    try testPad(&cg, 8192);
    const end = cg.currentOffset();
    try cg.patchCall(call, end);
    try std.testing.expectEqual(end, cg.currentOffset());
    try expectInst(&cg, call, testBl(call, island + 4));
    try expectVeneer(&cg, island + 4, end);
}

test "a prologue moves a veneer and its target but not the call before the body" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    cg.branches.reach_limit = 1024;
    const call = try cg.emitCallPlaceholder();
    try testPad(&cg, 2044);
    const body_start = cg.currentOffset();
    try testPad(&cg, 64);
    const target = cg.currentOffset();
    try cg.patchCall(call, target);
    const body_end = cg.currentOffset();
    try cg.emit.buf.insertSlice(std.testing.allocator, body_start, &@as([16]u8, @splat(0)));
    try cg.shiftBranchSites(body_start, body_end, 16);
    try expectInst(&cg, call, testBl(call, target + 4 + 16));
    try expectVeneer(&cg, target + 4 + 16, target + 16);
}

/// `call` branches to a stub at `stub` that forms the symbol's address from
/// its relocations, and has no relocation of its own.
fn expectExternStub(cg: *TestCodeGen, call: usize, stub: usize, symbol: SymbolTable.Id) (Allocator.Error || error{TestExpectedEqual})!void {
    try expectInst(cg, call, testBl(call, stub));
    // The immediates are the relocations' addends, -16 and -12.
    try expectInst(cg, stub, TestEmit.encodeMovwMovt(false, .ip, 0xFFF0));
    try expectInst(cg, stub + 4, TestEmit.encodeMovwMovt(true, .ip, 0xFFF4));
    try expectInst(cg, stub + 8, 0xE08FF00C); // ADD pc, pc, ip
    try std.testing.expectEqualDeep(&[_]Relocation{
        .retired,
        .{ .linked_data = .{ .offset = stub, .symbol = symbol, .kind = .arm32_movw_prel } },
        .{ .linked_data = .{ .offset = stub + 4, .symbol = symbol, .kind = .arm32_movt_prel } },
    }, cg.relocations.items);
}

test "calls to linked symbols get stubs once they age or the image outgrows the reach" {
    for ([_]bool{ false, true }) |aged| {
        var cg = TestCodeGen.init(std.testing.allocator);
        defer cg.deinit();
        cg.branches.reach_limit = 8192;
        const symbol = try cg.symbols.intern(std.testing.allocator, "roc_far_target", .shared);
        try cg.emitExternCall(symbol);
        try testPad(&cg, if (aged) 7500 else 8192);
        const island = cg.currentOffset();
        if (aged) try cg.maybeEmitBranchIsland() else try cg.finishImage();
        try expectInst(&cg, island, TestEmit.encodeBranch(.al, false, 4 + TestCodeGen.extern_stub_bytes));
        try expectExternStub(&cg, 0, island + 4, symbol);

        // Bound far beyond a BL's reach, and to a Thumb function, whose
        // address keeps bit 0 for the ADD to switch on.
        const target = (100 << 20) + 1;
        const end = cg.currentOffset();
        for ([_]relocation_mod.DataRelocationKind{ .arm32_movw_prel, .arm32_movt_prel }, 0..) |kind, half| {
            const reloc = [_]relocation_mod.Relocation{.{ .linked_data = .{ .offset = island + 4 + half * 4, .name = "roc_far_target", .kind = kind } }};
            try relocation_mod.applyWithTarget(cg.emit.buf.items[0..end], 0, &reloc, target);
        }
        try std.testing.expectEqual(target, callTarget(cg.getCode(), 0));
    }
}

test "a call to a linked symbol stays direct in an image within reach" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    cg.branches.reach_limit = 1024;
    try cg.emitExternCall(try cg.symbols.intern(std.testing.allocator, "roc_near_target", .shared));
    try testPad(&cg, 256);
    const end = cg.currentOffset();
    try cg.finishImage();
    try std.testing.expectEqual(end, cg.currentOffset());
    try std.testing.expectEqual(1, cg.relocations.items.len);
    try expectInst(&cg, 0, testBl(0, 0));
}

test "a call still direct in a finished image reaches the jump stubs placed after it" {
    // The longest image whose first call is still direct: checked at every
    // 4 KiB, with as much code after the last check as may follow one.
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    try cg.emitExternCall(try cg.symbols.intern(std.testing.allocator, "roc_host", .shared));
    const step = 4096;
    while (cg.branches.open_unveneered == 1) {
        try testPad(&cg, step);
        try cg.maybeEmitBranchIsland();
    }
    const last_check = cg.currentOffset() - 4 - TestCodeGen.extern_stub_bytes - step;
    const longest = last_check + TestCodeGen.direct_branch_reach_bytes / 8;
    try std.testing.expect(longest < TestCodeGen.direct_branch_reach_bytes);

    // Far more functions than the compiler has, at 16 bytes a stub.
    const farthest_stub = longest + 16 * 10_000;
    var call: [4]u8 = undefined;
    std.mem.writeInt(u32, &call, testBl(0, 0), .little);
    const reloc = [_]relocation_mod.Relocation{.{ .linked_function = .{ .offset = 0, .name = "roc_host", .kind = .arm32_call } }};
    try relocation_mod.applyWithTarget(&call, 0, &reloc, std.mem.alignForward(usize, farthest_stub, 16));
}

test "an excerpt's call and veneer reservation import as they were produced" {
    var cg = TestCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    cg.branches.reach_limit = 8192;
    const call = try cg.emitCallPlaceholder();
    try cg.prepareForAppend(64);
    try std.testing.expectEqual(null, cg.callVeneer(call));
    try cg.prepareForAppend(16384);
    const veneer = cg.callVeneer(call).?;
    try testPad(&cg, 16384);
    const target = cg.currentOffset();
    try cg.patchCall(call, target);
    try std.testing.expectEqual(target, callTarget(cg.getCode(), call));

    var imported = TestCodeGen.init(std.testing.allocator);
    defer imported.deinit();
    imported.branches.reach_limit = 8192;
    try imported.emit.buf.appendSlice(std.testing.allocator, cg.getCode());
    try imported.registerAssembledCallVeneer(call, veneer);
    TestCodeGen.resetCall(imported.emit.buf.items, call);
    TestCodeGen.patchVeneer(imported.emit.buf.items, veneer, veneer);
    try imported.patchCall(call, target);
    try std.testing.expectEqualSlices(u8, cg.getCode(), imported.getCode());
}
