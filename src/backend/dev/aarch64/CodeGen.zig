//! aarch64-specific code generation.
//!
//! This module provides aarch64-specific code generation including
//! function prologues/epilogues and instruction selection.

const std = @import("std");
const collections = @import("collections");
const invariant = @import("base").invariant;
const dev_diagnostics = @import("base").dev_diagnostics;
const builtin = @import("builtin");
const Allocator = std.mem.Allocator;
const Abi = @import("../isa.zig").Abi;

const EmitMod = @import("Emit.zig");
const Registers = @import("Registers.zig");
const Call = @import("Call.zig");
const Relocation = @import("../Relocation.zig").IndexedRelocation;
const SymbolTable = @import("../SymbolTable.zig");
const FrameBuilderMod = @import("../FrameBuilder.zig");
const RegisterPool = @import("../RegisterPool.zig");

const GeneralReg = Registers.GeneralReg;
const FloatReg = Registers.FloatReg;
const RegisterWidth = Registers.RegisterWidth;

/// Parameterized aarch64 code generator.
/// All aarch64 targets use the AAPCS64 calling convention.
pub fn CodeGen(comptime machine_abi: Abi) type {
    if (machine_abi.isa() != .aarch64) {
        @compileError("aarch64.CodeGen requires an aarch64 ABI");
    }

    const Emit = EmitMod.Emit(machine_abi);
    const CC = Call; // AAPCS64 for all aarch64 targets

    return struct {
        const Self = @This();
        const nop_inst: u32 = 0xD503201F;

        /// The ABI this CodeGen was instantiated for
        pub const code_abi = machine_abi;

        /// Number of general-purpose registers
        pub const NUM_GENERAL_REGS = 32;
        /// Number of float registers
        pub const NUM_FLOAT_REGS = 32;

        /// Initial free register masks (caller-saved registers available at function entry)
        pub const INITIAL_FREE_GENERAL: u32 = CC.CALLER_SAVED_GENERAL_MASK;
        pub const INITIAL_FREE_FLOAT: u32 = CC.CALLER_SAVED_FLOAT_MASK;

        /// Size of callee-saved area in bytes (5 pairs * 16 bytes = 80)
        /// Used by MonoExprCodeGen to reserve stack space for callee-saved registers
        pub const CALLEE_SAVED_AREA_SIZE: i32 = 80;

        /// Bitmask of callee-saved general registers available for allocation
        /// X19-X28 (not FP/X29 or LR/X30 - they're special)
        pub const CALLEE_SAVED_GENERAL_MASK: u32 =
            (1 << @backingInt(GeneralReg.X19)) |
            (1 << @backingInt(GeneralReg.X20)) |
            (1 << @backingInt(GeneralReg.X21)) |
            (1 << @backingInt(GeneralReg.X22)) |
            (1 << @backingInt(GeneralReg.X23)) |
            (1 << @backingInt(GeneralReg.X24)) |
            (1 << @backingInt(GeneralReg.X25)) |
            (1 << @backingInt(GeneralReg.X26)) |
            (1 << @backingInt(GeneralReg.X27)) |
            (1 << @backingInt(GeneralReg.X28));

        emit: Emit,
        allocator: Allocator,
        stack_offset: i32,
        relocations: std.ArrayList(Relocation),
        symbols: SymbolTable.Table = .{},
        /// Logical calls survive retiring the placement-specific BL relocation.
        extern_stubs: std.ArrayList(ExternStub) = .empty,
        free_general: u32,
        free_float: u32,
        callee_saved_used: u32, // Bitmask of callee-saved regs we used

        /// Remaining callee-saved registers available (used after caller-saved exhausted)
        callee_saved_available: u32,

        /// Every branch site emitted so far, in emission order (see "Control flow").
        branch_sites: std.ArrayList(BranchSite),
        /// Index into `branch_sites` by the patch location's instruction
        /// word (see `instructionWord`).
        branch_site_index: collections.DenseMapUnmanaged(u32, u32),
        /// Finished bodies may discard branch worklists, but artifact capture
        /// still needs the exact in-body veneer reservations of their calls
        /// and jumps, by the branch's instruction word.
        retired_branch_veneers: collections.DenseMapUnmanaged(u32, RetiredVeneer) = .empty,
        /// Every landing stub in the buffer, in placement order.
        landing_stubs: std.ArrayList(LandingStub) = .empty,
        /// Every site whose location, veneer, or target was set, each with
        /// the buffer length at that moment, in the order they were set. A
        /// field is only ever set to an offset already emitted, so every site
        /// with a field inside a body appears at or after the first entry
        /// recorded once the buffer reached the body's start.
        branch_site_log: std.ArrayList(BranchSiteLogEntry) = .empty,
        /// The distinct sites a shift visits.
        branch_shift_sites: std.ArrayList(u32) = .empty,
        /// Every site before this index is resolved or has a veneer.
        branch_open_scan: u32,
        /// Open sites without a veneer.
        branch_open_unveneered: usize,
        /// Resolved sites kept since the last compaction.
        branch_resolved: usize,
        /// Direct reach assumed for island decisions; tests lower it.
        branch_reach_limit: usize,

        pub const BranchSiteLogEntry = struct { emitted: usize, index: u32 };

        /// `BTI c` and a `B` to `target`, placed within reach of it: where
        /// the veneer of a branch too far away for a direct one lands, so
        /// the target itself needs no landing pad (design.md "Branch
        /// Target Identification").
        pub const LandingStub = struct { stub: usize, target: usize };

        /// A discarded branch site's veneer, and the landing stub it lands on.
        const RetiredVeneer = struct { veneer: usize, landing: ?usize };

        pub const ExternStub = struct {
            call: usize,
            symbol: SymbolTable.Id,
            original_relocation: u32,
            page_relocation: usize,
        };

        pub fn init(allocator: Allocator) Self {
            return Self{
                .emit = Emit.init(allocator),
                .allocator = allocator,
                .stack_offset = 0,
                .relocations = .empty,
                .free_general = CC.CALLER_SAVED_GENERAL_MASK,
                .free_float = CC.CALLER_SAVED_FLOAT_MASK,
                .callee_saved_used = 0,
                .callee_saved_available = CALLEE_SAVED_GENERAL_MASK,
                .branch_sites = .empty,
                .branch_site_index = .empty,
                .branch_open_scan = 0,
                .branch_open_unveneered = 0,
                .branch_resolved = 0,
                .branch_reach_limit = initialBranchReach(),
            };
        }

        /// The direct reach code generation assumes. The
        /// developer-diagnostic variable `ROC_ARM64_BRANCH_REACH` lowers
        /// it so that programs of any size hold far branches.
        fn initialBranchReach() usize {
            const text = dev_diagnostics.get(.arm64_branch_reach) orelse return direct_branch_reach_bytes;
            const bytes = std.fmt.parseInt(usize, text, 10) catch std.debug.panic("ROC_ARM64_BRANCH_REACH must be an unsigned integer, not {s}", .{text});
            return @min(bytes, direct_branch_reach_bytes);
        }

        pub fn deinit(self: *Self) void {
            self.emit.deinit();
            self.relocations.deinit(self.allocator);
            self.extern_stubs.deinit(self.allocator);
            self.symbols.deinit(self.allocator);
            self.branch_sites.deinit(self.allocator);
            self.branch_site_index.deinit(self.allocator);
            self.retired_branch_veneers.deinit(self.allocator);
            self.landing_stubs.deinit(self.allocator);
            self.branch_site_log.deinit(self.allocator);
            self.branch_shift_sites.deinit(self.allocator);
        }

        pub fn reset(self: *Self) void {
            self.emit.buf.clearRetainingCapacity();
            self.relocations.clearRetainingCapacity();
            self.extern_stubs.clearRetainingCapacity();
            self.symbols.clearRetainingCapacity();
            self.stack_offset = 0;
            self.free_general = CC.CALLER_SAVED_GENERAL_MASK;
            self.free_float = CC.CALLER_SAVED_FLOAT_MASK;
            self.callee_saved_used = 0;
            self.callee_saved_available = CALLEE_SAVED_GENERAL_MASK;
            self.branch_sites.clearRetainingCapacity();
            self.branch_site_index.clearRetainingCapacity();
            self.retired_branch_veneers.clearRetainingCapacity();
            self.landing_stubs.clearRetainingCapacity();
            self.branch_site_log.clearRetainingCapacity();
            self.branch_open_scan = 0;
            self.branch_open_unveneered = 0;
            self.branch_resolved = 0;
        }

        const Pool = RegisterPool.Methods(Self, GeneralReg, FloatReg, CALLEE_SAVED_GENERAL_MASK);
        pub const getCode = Pool.getCode;
        pub const currentOffset = Pool.currentOffset;
        pub const allocGeneral = Pool.allocGeneral;
        pub const freeGeneral = Pool.freeGeneral;
        pub const markRegisterInUse = Pool.markRegisterInUse;
        pub const allocFloat = Pool.allocFloat;
        pub const freeFloat = Pool.freeFloat;

        // Stack management

        pub fn allocStack(self: *Self, size: u32) i32 {
            const aligned_size: i32 = @intCast((size + 15) & ~@as(u32, 15)); // 16-byte align
            const offset = self.stack_offset;
            self.stack_offset += aligned_size;
            return offset;
        }

        /// Alias for allocStack - allocate a stack slot of the given size
        pub fn allocStackSlot(self: *Self, size: u32) i32 {
            return self.allocStack(size);
        }

        pub fn getStackSize(self: *Self) u32 {
            const size: u32 = @intCast(-self.stack_offset);
            return (size + 15) & ~@as(u32, 15);
        }

        // Function prologue/epilogue

        /// Deferred frame builder type for this architecture (mask-based, body generated first)
        pub const DeferredFrameBuilder = FrameBuilderMod.DeferredFrameBuilder(Emit);

        /// Callee-saved registers in pairs for saving/restoring
        /// aarch64 saves registers in pairs for efficiency
        pub const CALLEE_SAVED_PAIRS = DeferredFrameBuilder.CALLEE_SAVED_PAIRS;

        /// Check if any register in a pair is used
        pub fn isPairUsed(self: *Self, pair: [2]GeneralReg) bool {
            const mask1 = @as(u32, 1) << @backingInt(pair[0]);
            const mask2 = @as(u32, 1) << @backingInt(pair[1]);
            return (self.callee_saved_used & (mask1 | mask2)) != 0;
        }

        /// Emit function prologue (called at start of function)
        /// Note: Call this AFTER register allocation is complete to know which
        /// callee-saved registers need to be preserved.
        pub fn emitPrologue(self: *Self) Allocator.Error!void {
            var builder = DeferredFrameBuilder.init();
            builder.setCalleeSavedMask(self.callee_saved_used);
            _ = try builder.emitPrologue(&self.emit);
        }

        /// Emit function epilogue and return
        pub fn emitEpilogue(self: *Self) Allocator.Error!void {
            var builder = DeferredFrameBuilder.init();
            builder.setCalleeSavedMask(self.callee_saved_used);
            try builder.emitEpilogue(&self.emit);
        }

        // Integer operations

        /// Emit integer addition: dst = a + b
        pub fn emitAdd(self: *Self, width: RegisterWidth, dst: GeneralReg, a: GeneralReg, b: GeneralReg) Allocator.Error!void {
            try self.emit.addRegRegReg(width, dst, a, b);
        }

        /// Emit integer subtraction: dst = a - b
        pub fn emitSub(self: *Self, width: RegisterWidth, dst: GeneralReg, a: GeneralReg, b: GeneralReg) Allocator.Error!void {
            try self.emit.subRegRegReg(width, dst, a, b);
        }

        /// Emit integer multiplication: dst = a * b
        pub fn emitMul(self: *Self, width: RegisterWidth, dst: GeneralReg, a: GeneralReg, b: GeneralReg) Allocator.Error!void {
            try self.emit.mulRegRegReg(width, dst, a, b);
        }

        /// Emit signed integer division: dst = a / b
        pub fn emitSDiv(self: *Self, width: RegisterWidth, dst: GeneralReg, a: GeneralReg, b: GeneralReg) Allocator.Error!void {
            try self.emit.sdivRegRegReg(width, dst, a, b);
        }

        /// Emit unsigned integer division: dst = a / b
        pub fn emitUDiv(self: *Self, width: RegisterWidth, dst: GeneralReg, a: GeneralReg, b: GeneralReg) Allocator.Error!void {
            try self.emit.udivRegRegReg(width, dst, a, b);
        }

        /// Emit signed integer modulo: dst = a % b
        /// Uses SDIV + MSUB: remainder = a - (a/b) * b
        pub fn emitSMod(self: *Self, width: RegisterWidth, dst: GeneralReg, a: GeneralReg, b: GeneralReg) Allocator.Error!void {
            // We need a temp register for the quotient
            // Since dst might be the same as a or b, we use dst for intermediate if safe
            // quotient = a / b
            try self.emit.sdivRegRegReg(width, dst, a, b);
            // remainder = a - quotient * b
            try self.emit.msubRegRegRegReg(width, dst, dst, b, a);
        }

        /// Emit unsigned integer modulo: dst = a % b
        /// Uses UDIV + MSUB: remainder = a - (a/b) * b
        pub fn emitUMod(self: *Self, width: RegisterWidth, dst: GeneralReg, a: GeneralReg, b: GeneralReg) Allocator.Error!void {
            // quotient = a / b
            try self.emit.udivRegRegReg(width, dst, a, b);
            // remainder = a - quotient * b
            try self.emit.msubRegRegRegReg(width, dst, dst, b, a);
        }

        /// Emit integer negation: dst = -src
        pub fn emitNeg(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg) Allocator.Error!void {
            try self.emit.negRegReg(width, dst, src);
        }

        /// Emit bitwise AND: dst = a & b
        pub fn emitAnd(self: *Self, width: RegisterWidth, dst: GeneralReg, a: GeneralReg, b: GeneralReg) Allocator.Error!void {
            try self.emit.andRegRegReg(width, dst, a, b);
        }

        /// Emit bitwise OR: dst = a | b
        pub fn emitOr(self: *Self, width: RegisterWidth, dst: GeneralReg, a: GeneralReg, b: GeneralReg) Allocator.Error!void {
            try self.emit.orrRegRegReg(width, dst, a, b);
        }

        /// Emit bitwise XOR: dst = a ^ b
        pub fn emitXor(self: *Self, width: RegisterWidth, dst: GeneralReg, a: GeneralReg, b: GeneralReg) Allocator.Error!void {
            try self.emit.eorRegRegReg(width, dst, a, b);
        }

        /// Emit bitwise NOT: dst = ~src
        pub fn emitNot(self: *Self, width: RegisterWidth, dst: GeneralReg, src: GeneralReg) Allocator.Error!void {
            // MVN <dst>, <src> is an alias for ORN <dst>, XZR, <src>.
            try self.emit.ornRegRegReg(width, dst, .ZRSP, src);
        }

        // Comparison operations

        /// Emit comparison and set condition: dst = (a op b) ? 1 : 0
        pub fn emitCmp(self: *Self, width: RegisterWidth, dst: GeneralReg, a: GeneralReg, b: GeneralReg, cond: Emit.Condition) Allocator.Error!void {
            try self.emit.cmpRegReg(width, a, b);
            try self.emit.cset(width, dst, cond);
        }

        /// Emit float64 compare and set: dst = (a cond b) ? 1 : 0
        pub fn emitCmpF64(self: *Self, dst: GeneralReg, a: FloatReg, b: FloatReg, cond: Emit.Condition) Allocator.Error!void {
            try self.emit.fcmpRegReg(.double, a, b);
            try self.emit.cset(.w64, dst, cond);
        }

        /// Emit float32 compare and set: dst = (a cond b) ? 1 : 0
        pub fn emitCmpF32(self: *Self, dst: GeneralReg, a: FloatReg, b: FloatReg, cond: Emit.Condition) Allocator.Error!void {
            try self.emit.fcmpRegReg(.single, a, b);
            try self.emit.cset(.w64, dst, cond);
        }

        // Floating-point operations

        /// Emit float64 addition: dst = a + b
        pub fn emitAddF64(self: *Self, dst: FloatReg, a: FloatReg, b: FloatReg) Allocator.Error!void {
            try self.emit.faddRegRegReg(.double, dst, a, b);
        }

        /// Emit float64 subtraction: dst = a - b
        pub fn emitSubF64(self: *Self, dst: FloatReg, a: FloatReg, b: FloatReg) Allocator.Error!void {
            try self.emit.fsubRegRegReg(.double, dst, a, b);
        }

        /// Emit float64 multiplication: dst = a * b
        pub fn emitMulF64(self: *Self, dst: FloatReg, a: FloatReg, b: FloatReg) Allocator.Error!void {
            try self.emit.fmulRegRegReg(.double, dst, a, b);
        }

        /// Emit float64 division: dst = a / b
        pub fn emitDivF64(self: *Self, dst: FloatReg, a: FloatReg, b: FloatReg) Allocator.Error!void {
            try self.emit.fdivRegRegReg(.double, dst, a, b);
        }

        /// Emit float64 negation: dst = -src
        pub fn emitNegF64(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emit.fnegRegReg(.double, dst, src);
        }

        pub fn emitAbsF64(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emit.fabsRegReg(.double, dst, src);
        }

        pub fn emitAbsF32(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emit.fabsRegReg(.single, dst, src);
        }

        /// Emit float32 addition: dst = a + b
        pub fn emitAddF32(self: *Self, dst: FloatReg, a: FloatReg, b: FloatReg) Allocator.Error!void {
            try self.emit.faddRegRegReg(.single, dst, a, b);
        }

        /// Emit float32 subtraction: dst = a - b
        pub fn emitSubF32(self: *Self, dst: FloatReg, a: FloatReg, b: FloatReg) Allocator.Error!void {
            try self.emit.fsubRegRegReg(.single, dst, a, b);
        }

        /// Emit float32 multiplication: dst = a * b
        pub fn emitMulF32(self: *Self, dst: FloatReg, a: FloatReg, b: FloatReg) Allocator.Error!void {
            try self.emit.fmulRegRegReg(.single, dst, a, b);
        }

        /// Emit float32 division: dst = a / b
        pub fn emitDivF32(self: *Self, dst: FloatReg, a: FloatReg, b: FloatReg) Allocator.Error!void {
            try self.emit.fdivRegRegReg(.single, dst, a, b);
        }

        /// Emit float32 negation: dst = -src
        pub fn emitNegF32(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            try self.emit.fnegRegReg(.single, dst, src);
        }

        // Memory operations

        /// Load from stack slot into register
        pub fn emitLoadStack(self: *Self, width: RegisterWidth, dst: GeneralReg, offset: i32) Allocator.Error!void {
            try self.emit.ldrRegMemSoff(width, dst, .FP, offset);
        }

        /// Store register to stack slot
        pub fn emitStoreStack(self: *Self, width: RegisterWidth, offset: i32, src: GeneralReg) Allocator.Error!void {
            try self.emit.strRegMemSoff(width, src, .FP, offset);
        }

        /// Store byte to stack slot
        pub fn emitStoreStackByte(self: *Self, offset: i32, src: GeneralReg) Allocator.Error!void {
            try self.emit.strbRegMemSoff(src, .FP, offset);
        }

        /// Store halfword (2 bytes) to stack slot
        pub fn emitStoreStackHalfword(self: *Self, offset: i32, src: GeneralReg) Allocator.Error!void {
            try self.emit.strhRegMemSoff(src, .FP, offset);
        }

        /// Load byte (zero-extended) from stack slot
        pub fn emitLoadStackByte(self: *Self, dst: GeneralReg, offset: i32) Allocator.Error!void {
            try self.emit.ldrbRegMemSoff(dst, .FP, offset);
        }

        /// Load halfword (zero-extended) from stack slot
        pub fn emitLoadStackHalfword(self: *Self, dst: GeneralReg, offset: i32) Allocator.Error!void {
            try self.emit.ldrhRegMemSoff(dst, .FP, offset);
        }

        /// Load float64 from stack slot
        pub fn emitLoadStackF64(self: *Self, dst: FloatReg, offset: i32) Allocator.Error!void {
            try self.emit.fldrRegMemSoff(.double, dst, .FP, offset);
        }

        /// Store float64 to stack slot
        pub fn emitStoreStackF64(self: *Self, offset: i32, src: FloatReg) Allocator.Error!void {
            try self.emit.fstrRegMemSoff(.double, src, .FP, offset);
        }

        /// Load float32 from stack slot.
        pub fn emitLoadStackF32(self: *Self, dst: FloatReg, offset: i32) Allocator.Error!void {
            try self.emit.fldrRegMemSoff(.single, dst, .FP, offset);
        }

        /// Store float32 to stack slot.
        pub fn emitStoreStackF32(self: *Self, offset: i32, src: FloatReg) Allocator.Error!void {
            try self.emit.fstrRegMemSoff(.single, src, .FP, offset);
        }

        pub fn emitLoadStackV128(self: *Self, dst: FloatReg, offset: i32) Allocator.Error!void {
            try self.emit.ldrQRegMemSoff(dst, .FP, offset);
        }

        pub fn emitStoreStackV128(self: *Self, offset: i32, src: FloatReg) Allocator.Error!void {
            try self.emit.strQRegMemSoff(src, .FP, offset);
        }

        pub fn emitMoveV128(self: *Self, dst: FloatReg, src: FloatReg) Allocator.Error!void {
            if (dst != src) try self.emit.movVectorRegReg(dst, src);
        }

        pub fn emitLoadV128(self: *Self, dst: FloatReg, base: GeneralReg, offset: i32) Allocator.Error!void {
            try self.emit.ldrQRegMemSoff(dst, base, offset);
        }

        pub fn emitStoreV128(self: *Self, base: GeneralReg, offset: i32, src: FloatReg) Allocator.Error!void {
            try self.emit.strQRegMemSoff(src, base, offset);
        }

        // Immediate loading

        /// Load immediate value into register
        pub fn emitLoadImm(self: *Self, dst: GeneralReg, value: i64) Allocator.Error!void {
            try self.emit.movRegImm64(dst, @bitCast(value));
        }

        pub fn emitLoadDataAddress(self: *Self, dst: GeneralReg, symbol: SymbolTable.Id) Allocator.Error!void {
            const page_offset = self.currentOffset();
            try self.emit.adrp(dst);
            const offset12 = self.currentOffset();
            try self.emit.addRegRegImm12(.w64, dst, dst, 0);
            try self.relocations.append(self.allocator, .{
                .linked_data = .{
                    .offset = @intCast(page_offset),
                    .symbol = symbol,
                    .kind = .page21,
                },
            });
            try self.relocations.append(self.allocator, .{
                .linked_data = .{
                    .offset = @intCast(offset12),
                    .symbol = symbol,
                    .kind = .pageoff12,
                },
            });
        }

        // Control flow
        //
        // B and BL carry a signed 26-bit word immediate, so a direct branch
        // reaches +/-128 MiB; B.cond carries 19 bits and reaches +/-1 MiB. A
        // site whose target lies beyond that reach branches to a veneer: the
        // PC-relative address sequence followed by a register branch, which
        // reaches the whole image. Where Branch Target Identification
        // applies, that register branch is a BR to the target's landing stub
        // when it has one, and otherwise a `RET x16`, which BTI does not
        // check but a CPU predicts poorly.
        // Veneers are grouped in islands behind a B over them, so an
        // island can sit at any instruction boundary. Every branch site is
        // registered when it is emitted: `maybeEmitBranchIsland` gives open
        // sites veneers before they age out of direct reach of the emission
        // point, and `patchJump`/`patchCall` place a veneer on demand when a
        // target that is already known turns out to be far away.
        //
        // Calls to linked symbols are resolved by the linker or the image
        // loader, which can only reach +/-128 MiB from the BL as well and
        // cannot insert a thunk inside this single code blob. Such a site
        // is registered too; once it ages, or once the finished image is at
        // least as long as the direct reach, it branches to a stub that
        // loads the symbol's address with page relocations and jumps there.
        // Images shorter than the reach keep their direct BLs: a linker can
        // thunk those at the blob's end, which every site reaches.

        pub const BranchSiteKind = enum(u8) { jump, cond_jump, call, extern_call };

        pub const BranchSite = struct {
            loc: usize,
            kind: BranchSiteKind,
            cond: Emit.Condition = .eq,
            /// Index of the site's `linked_function` relocation (`extern_call`).
            reloc_index: u32 = 0,
            veneer: ?usize = null,
            target: ?usize = null,
            /// The landing stub of the target, which the veneer branches to
            /// in its place.
            landing: ?usize = null,

            fn needsVeneer(self: BranchSite) bool {
                return self.target == null and self.veneer == null;
            }

            /// The word that must reach the target (or the veneer) directly.
            fn directWordLoc(self: BranchSite) usize {
                return switch (self.kind) {
                    .cond_jump => self.loc + 4,
                    .jump, .call, .extern_call => self.loc,
                };
            }

            fn veneerBytes(self: BranchSite) usize {
                return switch (self.kind) {
                    .extern_call => extern_stub_bytes,
                    .jump, .cond_jump, .call => pcrel_veneer_bytes,
                };
            }
        };

        /// Reach of a B/BL word immediate, in bytes, less a page: a link that
        /// drops unreached code keeps the alignment of the rest, which can
        /// move a branch away from its target by less than the code's
        /// alignment. `branch_reach_limit` holds the value the decisions
        /// below use; tests lower it so small buffers exercise veneers, and
        /// the margins scale with it.
        pub const direct_branch_reach_bytes: usize = (1 << 27) - 4096;
        /// ADR, MOVZ, MOVK, ADD/SUB, register branch.
        pub const pcrel_veneer_bytes: usize = 5 * 4;
        /// ADRP, ADD, register branch.
        pub const extern_stub_bytes: usize = 3 * 4;
        /// BTI c, B.
        pub const landing_stub_bytes: usize = 2 * 4;

        /// Whether a far register branch must land on a landing pad or be
        /// one Branch Target Identification does not check.
        pub const uses_landing_pads = machine_abi.usesBranchTargetIdentification();

        /// The register branch through x16 that ends a far sequence.
        /// `has_landing_pad` is whether its target starts with one.
        pub fn farBranchInst(has_landing_pad: bool) u32 {
            return if (has_landing_pad or !uses_landing_pads) Emit.encodeBr(.IP0) else Emit.encodeRetReg(.IP0);
        }

        /// Room kept when deciding that a direct encoding fits, so a prologue
        /// prepended in front of a body afterwards (a few hundred bytes) can
        /// move the site without pushing the encoding out of reach: 1 MiB at
        /// full reach.
        fn branchShiftMargin(self: *const Self) usize {
            return self.branch_reach_limit / 128;
        }

        /// Upper bound on the code emitted between two island checks: 16 MiB
        /// at full reach.
        fn islandGapMargin(self: *const Self) usize {
            return self.branch_reach_limit / 8;
        }

        /// Whether a branch word at `from_loc` may be encoded directly.
        fn directReachable(self: *const Self, from_loc: usize, target_loc: usize) bool {
            const distance = if (target_loc >= from_loc) target_loc - from_loc else from_loc - target_loc;
            return distance < self.branch_reach_limit;
        }

        pub const PcRelParts = struct { lo16: u16, hi16: u16, subtract: bool };

        /// How to reach `target_loc` from an anchor at `anchor`, as the
        /// immediates of the PC-relative address sequence. Shared by every
        /// emitter and patcher so a rewritten sequence is encoded exactly as
        /// a freshly emitted one.
        pub fn pcRelParts(anchor: usize, target_loc: usize) PcRelParts {
            const rel: i64 = @as(i64, @intCast(target_loc)) - @as(i64, @intCast(anchor));
            const subtract = rel < 0;
            const abs_rel: u64 = if (subtract) @intCast(-rel) else @intCast(rel);
            // The sequence carries a 32-bit delta; a single emit buffer past 4 GiB
            // is far beyond any real image, so trap rather than silently encoding
            // the wrong address.
            std.debug.assert(abs_rel < (1 << 32));
            return .{
                .lo16 = @truncate(abs_rel),
                .hi16 = @truncate(abs_rel >> 16),
                .subtract = subtract,
            };
        }

        fn readInst(self: *Self, loc: usize) u32 {
            return std.mem.readInt(u32, self.emit.buf.items[loc..][0..4], .little);
        }

        fn writeInst(self: *Self, loc: usize, inst: u32) void {
            std.mem.writeInt(u32, self.emit.buf.items[loc..][0..4], inst, .little);
        }

        /// Rewrite the PC-relative address sequence at `loc` to reach `target_loc`.
        fn writePcRelSequence(self: *Self, loc: usize, target_loc: usize, dst: GeneralReg, scratch: GeneralReg) void {
            const parts = pcRelParts(loc, target_loc);
            self.writeInst(loc, Emit.encodeAdrZero(dst));
            self.writeInst(loc + 4, Emit.encodeMovz64(scratch, parts.lo16, 0));
            self.writeInst(loc + 8, Emit.encodeMovk64(scratch, parts.hi16, 1));
            self.writeInst(loc + 12, Emit.encodeAddSubRegRegReg64(dst, dst, scratch, parts.subtract));
        }

        fn isBlInst(inst: u32) bool {
            return (inst >> 26) == 0b100101;
        }

        fn isBInst(inst: u32) bool {
            return (inst >> 26) == 0b000101;
        }

        /// Point the veneer at `veneer` to `target_loc`, through its
        /// landing stub when it has one.
        fn writeVeneer(self: *Self, veneer: usize, target_loc: usize, landing: ?usize) void {
            self.writePcRelSequence(veneer, landing orelse target_loc, .IP0, .IP1);
            self.writeInst(veneer + pcrel_veneer_bytes - 4, farBranchInst(landing != null));
        }

        /// `directReachable` with room for the site to move later.
        fn directBranchFits(self: *const Self, from_loc: usize, target_loc: usize) bool {
            const distance = if (target_loc >= from_loc) target_loc - from_loc else from_loc - target_loc;
            return distance + self.branchShiftMargin() < self.branch_reach_limit;
        }

        /// The index of the instruction word at code offset `loc`, which keys
        /// the branch-site tables. Instructions are word aligned.
        fn instructionWord(loc: usize) ?u32 {
            std.debug.assert(loc % 4 == 0);
            return std.math.cast(u32, loc / 4);
        }

        /// `instructionWord` for a location being recorded.
        fn recordedInstructionWord(loc: usize) Allocator.Error!u32 {
            return instructionWord(loc) orelse error.OutOfMemory;
        }

        fn registerBranchSite(self: *Self, site: BranchSite) Allocator.Error!void {
            const index: u32 = @intCast(self.branch_sites.items.len);
            const word = try recordedInstructionWord(site.loc);
            try self.branch_sites.append(self.allocator, site);
            try self.branch_site_index.put(self.allocator, word, index);
            self.branch_open_unveneered += 1;
            try self.logBranchSite(index);
        }

        fn logBranchSite(self: *Self, index: u32) Allocator.Error!void {
            const emitted = self.emit.buf.items.len;
            const log = self.branch_site_log.items;
            std.debug.assert(log.len == 0 or log[log.len - 1].emitted <= emitted);
            try self.branch_site_log.append(self.allocator, .{ .emitted = emitted, .index = index });
        }

        fn branchSiteAt(self: *const Self, loc: usize) ?u32 {
            return self.branch_site_index.get(instructionWord(loc) orelse return null);
        }

        fn branchSiteIndex(self: *Self, loc: usize) u32 {
            return self.branchSiteAt(loc) orelse
                invariant("AArch64 branch patch at 0x{x} names no registered branch site", .{loc});
        }

        /// Emit unconditional jump (returns patch location for fixup)
        pub fn emitJump(self: *Self) Allocator.Error!usize {
            const patch_loc = self.currentOffset();
            try self.emit.b(0); // Placeholder offset
            try self.registerBranchSite(.{ .loc = patch_loc, .kind = .jump });
            return patch_loc;
        }

        /// Emit conditional jump (returns patch location for fixup)
        pub fn emitCondJump(self: *Self, cond: Emit.Condition) Allocator.Error!usize {
            const patch_loc = self.currentOffset();
            // Reserve enough space for either:
            // - a short conditional branch plus nop, or
            // - an inverted conditional branch over a long unconditional branch.
            //
            // AArch64 B.cond reaches only +/-1 MiB (imm19), while B reaches
            // +/-128 MiB (imm26). The fixed-size placeholder keeps later code
            // offsets stable when a conditional target turns out to be far away.
            try self.emit.bcond(cond, 8);
            try self.emit.b(4);
            try self.registerBranchSite(.{ .loc = patch_loc, .kind = .cond_jump, .cond = cond });
            return patch_loc;
        }

        /// Register a BL (`.call`) or B (`.jump`) inside assembled artifact
        /// bytes as an open branch site, so re-resolving it can route through
        /// a veneer exactly as a branch emitted here would.
        pub fn registerAssembledBranchSite(self: *Self, loc: usize, kind: BranchSiteKind) Allocator.Error!void {
            std.debug.assert(kind == .call or kind == .jump);
            if (self.branchSiteAt(loc) != null) return;
            try self.registerBranchSite(.{ .loc = loc, .kind = kind });
        }

        /// Import the producer's exact reachable veneer reservation. A large
        /// body may put it far from its end, so it cannot be reconstructed at
        /// the consumer's current emission point.
        pub fn registerAssembledBranchVeneer(self: *Self, loc: usize, kind: BranchSiteKind, veneer: ?usize) Allocator.Error!void {
            try self.registerAssembledBranchSite(loc, kind);
            if (veneer) |reserved| {
                const index = self.branchSiteIndex(loc);
                if (self.branch_sites.items[index].veneer == null) try self.attachVeneer(index, reserved);
            }
        }

        pub fn branchVeneer(self: *const Self, loc: usize) ?usize {
            if (self.branchSiteAt(loc)) |index| return self.branch_sites.items[index].veneer;
            return (self.retiredVeneer(loc) orelse return null).veneer;
        }

        /// The veneer the call or jump at `loc`, patched to `target_loc`, branches
        /// through, or null when it branches straight to its target: the
        /// choice `patchBranchSite` made.
        pub fn branchVeneerTaken(self: *const Self, loc: usize, target_loc: usize) ?usize {
            if (self.directReachable(loc, target_loc)) return null;
            return self.branchVeneer(loc).?;
        }

        /// The landing stub the veneer of the branch at `loc` lands on, when
        /// its target has one.
        pub fn branchLanding(self: *const Self, loc: usize) ?usize {
            if (self.branchSiteAt(loc)) |index| return self.branch_sites.items[index].landing;
            return (self.retiredVeneer(loc) orelse return null).landing;
        }

        fn retiredVeneer(self: *const Self, loc: usize) ?RetiredVeneer {
            return self.retired_branch_veneers.get(instructionWord(loc) orelse return null);
        }

        /// Make the veneer of the branch at `loc`, if patching it needs
        /// one, land on `landing`, the landing stub of its target.
        pub fn setBranchLanding(self: *Self, loc: usize, landing: usize) void {
            const site = &self.branch_sites.items[self.branchSiteIndex(loc)];
            std.debug.assert(site.target == null);
            site.landing = landing;
        }

        /// Emit a landing stub whose target is placed next
        /// (`bindLandingStub`). Nothing may fall through to it.
        pub fn emitLandingStub(self: *Self) Allocator.Error!usize {
            const stub = self.currentOffset();
            try self.emit.btiC();
            try self.emit.b(0);
            return stub;
        }

        /// Point the landing stub at `stub` to its target, now placed.
        pub fn bindLandingStub(self: *Self, stub: usize, target_loc: usize) Allocator.Error!void {
            self.writeInst(stub + 4, encodeB(@divExact(branchByteOffset(stub + 4, target_loc), 4)));
            try self.landing_stubs.append(self.allocator, .{ .stub = stub, .target = target_loc });
        }

        /// Appended regions have no instruction-boundary callbacks. Reserve
        /// reachable islands before crossing that gap, using the real append
        /// length and the existing branch reach contract.
        pub fn prepareForAppend(self: *Self, byte_count: usize) Allocator.Error!void {
            const oldest = self.oldestOpenUnveneeredSite() orelse return;
            const age = self.currentOffset() - oldest.loc;
            if (age + byte_count + self.branch_open_unveneered * pcrel_veneer_bytes + self.islandGapMargin() + self.branchShiftMargin() < self.branch_reach_limit) return;
            var bytes: usize = 0;
            for (self.branch_sites.items) |site| {
                if (site.needsVeneer()) bytes += site.veneerBytes();
            }
            if (bytes == 0) return;
            try self.emit.b(@intCast(4 + bytes));
            var index: u32 = 0;
            while (index < self.branch_sites.items.len) : (index += 1) {
                if (self.branch_sites.items[index].needsVeneer()) try self.placeVeneer(index);
            }
        }

        /// Register a BL to a linked symbol inside assembled artifact bytes,
        /// so a far image redirects it to a stub exactly as `emitExternCall`
        /// sites are.
        pub fn registerAssembledExternCall(self: *Self, loc: usize, reloc_index: u32) Allocator.Error!void {
            try self.registerBranchSite(.{ .loc = loc, .kind = .extern_call, .reloc_index = reloc_index });
        }

        /// Emit a BL whose target is not known yet (returns the patch location
        /// for `patchCall`).
        pub fn emitCallPlaceholder(self: *Self) Allocator.Error!usize {
            const patch_loc = self.currentOffset();
            try self.emit.bl(0);
            try self.registerBranchSite(.{ .loc = patch_loc, .kind = .call });
            return patch_loc;
        }

        /// Emit a BL to a linked symbol, recorded as a `linked_function`
        /// relocation and registered so a far image can redirect it to a stub.
        pub fn emitExternCall(self: *Self, symbol: SymbolTable.Id) Allocator.Error!void {
            const loc = self.currentOffset();
            try self.emit.bl(0);
            const reloc_index: u32 = @intCast(self.relocations.items.len);
            try self.relocations.append(self.allocator, .{ .linked_function = .{ .offset = @intCast(loc), .symbol = symbol, .kind = .aarch64_call26 } });
            try self.registerBranchSite(.{ .loc = loc, .kind = .extern_call, .reloc_index = reloc_index });
        }

        /// Call a target whose code offset is already known with a direct BL,
        /// which `patchDirectCall` re-encodes, when it is in reach. Returns
        /// whether it is; `emitFarCall` calls one that is not.
        pub fn emitDirectCall(self: *Self, target_loc: usize) Allocator.Error!bool {
            const loc = self.currentOffset();
            if (!self.directBranchFits(loc, target_loc)) return false;
            try self.emit.bl(@intCast(branchByteOffset(loc, target_loc)));
            return true;
        }

        /// Call a target whose code offset is already known through a veneer
        /// placed right after the call. The call is a resolved branch site,
        /// which `shiftBranchSites` re-encodes.
        pub fn emitFarCall(self: *Self, target_loc: usize) Allocator.Error!void {
            const loc = try self.emitCallPlaceholder();
            const index = self.branchSiteIndex(loc);
            const veneer = try self.veneerForSite(index);
            self.writeInst(loc, encodeBl(@divExact(branchByteOffset(loc, veneer), 4)));
            self.writeVeneer(veneer, target_loc, null);
            try self.markBranchSiteResolved(index, target_loc);
        }

        /// Re-encode a branch straight to its target after its site or its
        /// target moved because a prologue was prepended in front of a body.
        pub fn patchDirectCall(self: *Self, loc: usize, target_loc: usize) void {
            const inst = self.readInst(loc);
            if (isBlInst(inst)) {
                const offset_words = @divExact(branchByteOffset(loc, target_loc), 4);
                assertBranchFits(offset_words, 26, "BL");
                self.writeInst(loc, encodeBl(offset_words));
                return;
            }
            std.debug.assert(isBInst(inst));
            self.writeInst(loc, encodeB(@divExact(branchByteOffset(loc, target_loc), 4)));
        }

        /// Patch a jump target
        pub fn patchJump(self: *Self, patch_loc: usize, target_loc: usize) Allocator.Error!void {
            const index = self.branchSiteIndex(patch_loc);
            if (builtin.mode == .debug and self.branch_sites.items[index].kind != .jump and self.branch_sites.items[index].kind != .cond_jump) {
                invariant("AArch64 patchJump called for the call site at 0x{x}", .{patch_loc});
            }
            try self.patchBranchSite(index, target_loc);
        }

        /// Patch a call emitted by `emitCallPlaceholder`.
        pub fn patchCall(self: *Self, patch_loc: usize, target_loc: usize) Allocator.Error!void {
            const index = self.branchSiteIndex(patch_loc);
            if (builtin.mode == .debug and self.branch_sites.items[index].kind != .call) {
                invariant("AArch64 patchCall called for a site at 0x{x} that is not a pending call", .{patch_loc});
            }
            try self.patchBranchSite(index, target_loc);
        }

        fn patchBranchSite(self: *Self, index: u32, target_loc: usize) Allocator.Error!void {
            const site = self.branch_sites.items[index];
            switch (site.kind) {
                .jump, .call => {
                    if (self.directReachable(site.loc, target_loc)) {
                        self.writeInst(site.loc, encodeDirectBranch(site.kind, @divExact(branchByteOffset(site.loc, target_loc), 4)));
                    } else {
                        const veneer = try self.veneerForSite(index);
                        self.writeInst(site.loc, encodeDirectBranch(site.kind, @divExact(branchByteOffset(site.loc, veneer), 4)));
                        self.writeVeneer(veneer, target_loc, site.landing);
                    }
                },
                .cond_jump => {
                    const offset_words = @divExact(branchByteOffset(site.loc, target_loc), 4);
                    if (fitsSignedBits(offset_words, 19) and self.directReachable(site.loc, target_loc)) {
                        self.writeInst(site.loc, encodeBCond(site.cond, offset_words));
                        self.writeInst(site.loc + 4, nop_inst);
                    } else {
                        // The inverted condition skips the long branch in the reserved slot.
                        self.writeInst(site.loc, encodeBCond(site.cond.invert(), 2));
                        const long_loc = site.loc + 4;
                        if (self.directReachable(long_loc, target_loc)) {
                            self.writeInst(long_loc, encodeB(@divExact(branchByteOffset(long_loc, target_loc), 4)));
                        } else {
                            const veneer = try self.veneerForSite(index);
                            self.writeInst(long_loc, encodeB(@divExact(branchByteOffset(long_loc, veneer), 4)));
                            self.writeVeneer(veneer, target_loc, site.landing);
                        }
                    }
                },
                .extern_call => unreachable, // only patchJump and patchCall reach here, and they require jump or call sites; extern calls resolve through emitExternStub
            }
            try self.markBranchSiteResolved(index, target_loc);
        }

        fn markBranchSiteResolved(self: *Self, index: u32, target_loc: usize) Allocator.Error!void {
            const site = &self.branch_sites.items[index];
            if (site.target == null) {
                if (site.veneer == null) self.branch_open_unveneered -= 1;
                self.branch_resolved += 1;
            }
            site.target = target_loc;
            try self.logBranchSite(index);
        }

        fn veneerForSite(self: *Self, index: u32) Allocator.Error!usize {
            if (self.branch_sites.items[index].veneer) |veneer| return veneer;
            // An island of one, reachable because `maybeEmitBranchIsland`
            // keeps every open site within direct reach of the emission point.
            try self.emit.b(@intCast(4 + pcrel_veneer_bytes));
            const veneer = self.currentOffset();
            try self.emitVeneerPlaceholder();
            try self.attachVeneer(index, veneer);
            return veneer;
        }

        fn emitVeneerPlaceholder(self: *Self) Allocator.Error!void {
            try self.emit.pcRelAddrSequence(.IP0, .IP1, 0, 0, false);
            try self.emit.emit32(farBranchInst(false));
        }

        /// Give an `extern_call` site a stub: ADRP/ADD carrying page
        /// relocations against the symbol, then a register branch. Only a
        /// support function is known to start with a landing pad
        /// (`SymbolTable.Scope`). The site's own branch relocation retires
        /// and its BL branches to the stub instead.
        fn emitExternStub(self: *Self, index: u32) Allocator.Error!void {
            const site = self.branch_sites.items[index];
            std.debug.assert(site.kind == .extern_call and site.veneer == null);
            const symbol = self.relocations.items[site.reloc_index].linked_function.symbol;
            const stub = self.currentOffset();
            try self.emit.adrp(.IP0);
            try self.emit.addRegRegImm12(.w64, .IP0, .IP0, 0);
            try self.emit.emit32(farBranchInst(self.symbols.scope(symbol) == .support));
            try self.extern_stubs.append(self.allocator, .{
                .call = site.loc,
                .symbol = symbol,
                .original_relocation = site.reloc_index,
                .page_relocation = self.relocations.items.len,
            });
            self.relocations.items[site.reloc_index] = .retired;
            try self.relocations.append(self.allocator, .{ .linked_data = .{ .offset = @intCast(stub), .symbol = symbol, .kind = .page21 } });
            try self.relocations.append(self.allocator, .{ .linked_data = .{ .offset = @intCast(stub + 4), .symbol = symbol, .kind = .pageoff12 } });
            try self.attachVeneer(index, stub);
            self.writeInst(site.loc, encodeBl(@divExact(branchByteOffset(site.loc, stub), 4)));
            try self.markBranchSiteResolved(index, stub);
        }

        fn placeVeneer(self: *Self, index: u32) Allocator.Error!void {
            if (self.branch_sites.items[index].kind == .extern_call) return self.emitExternStub(index);
            const veneer = self.currentOffset();
            try self.emitVeneerPlaceholder();
            try self.attachVeneer(index, veneer);
        }

        fn attachVeneer(self: *Self, index: u32, veneer: usize) Allocator.Error!void {
            const site = &self.branch_sites.items[index];
            std.debug.assert(site.veneer == null);
            if (builtin.mode == .debug) {
                if (!fitsSignedBits(@divExact(branchByteOffset(site.directWordLoc(), veneer), 4), 26)) {
                    invariant("AArch64 branch site at 0x{x} cannot reach its veneer at 0x{x}", .{ site.loc, veneer });
                }
            }
            if (site.target == null) self.branch_open_unveneered -= 1;
            site.veneer = veneer;
            try self.logBranchSite(index);
        }

        fn islandNeeded(self: *const Self, oldest_loc: usize, open_count: usize, limit: usize) bool {
            const age = self.emit.buf.items.len - oldest_loc;
            return age + open_count * pcrel_veneer_bytes + self.islandGapMargin() + self.branchShiftMargin() >= limit;
        }

        fn oldestOpenUnveneeredSite(self: *Self) ?BranchSite {
            const items = self.branch_sites.items;
            while (self.branch_open_scan < items.len and !items[self.branch_open_scan].needsVeneer()) {
                self.branch_open_scan += 1;
            }
            if (self.branch_open_scan >= items.len) return null;
            return items[self.branch_open_scan];
        }

        /// Call at an instruction boundary, where a jump over an island keeps
        /// control flow intact. Emits an island once the oldest open site,
        /// plus a veneer for every open site and the code that may follow
        /// before the next check, would no longer be within direct reach.
        pub fn maybeEmitBranchIsland(self: *Self) Allocator.Error!void {
            if (self.branch_open_unveneered == 0) return;
            const oldest = self.oldestOpenUnveneeredSite() orelse return;
            if (!self.islandNeeded(oldest.loc, self.branch_open_unveneered, self.branch_reach_limit)) return;
            try self.emitBranchIsland();
        }

        fn emitBranchIsland(self: *Self) Allocator.Error!void {
            // Sites are veneered oldest first until the rest sit within half
            // the reach, so consecutive islands do not chase each other
            // statement by statement.
            var count: usize = 0;
            var island_bytes: usize = 0;
            var remaining = self.branch_open_unveneered;
            var i = self.branch_open_scan;
            while (i < self.branch_sites.items.len) : (i += 1) {
                const site = self.branch_sites.items[i];
                if (!site.needsVeneer()) continue;
                if (!self.islandNeeded(site.loc, remaining, self.branch_reach_limit / 2)) break;
                count += 1;
                island_bytes += site.veneerBytes();
                remaining -= 1;
            }
            std.debug.assert(count > 0);

            try self.emit.b(@intCast(4 + island_bytes));
            i = self.branch_open_scan;
            var placed: usize = 0;
            while (placed < count) : (i += 1) {
                if (!self.branch_sites.items[i].needsVeneer()) continue;
                try self.placeVeneer(@intCast(i));
                placed += 1;
            }
        }

        /// Call once every instruction of the image is emitted. An image at
        /// least as long as the direct reach cannot rely on the linker or
        /// loader to reach linked symbols from every site, so every remaining
        /// direct BL to a linked symbol gets a stub here; every such site is
        /// still within reach of this point.
        pub fn finishImage(self: *Self) Allocator.Error!void {
            if (builtin.mode == .debug) {
                for (self.branch_sites.items) |site| {
                    if (site.kind != .extern_call and site.target == null) {
                        invariant("AArch64 branch site at 0x{x} was never patched", .{site.loc});
                    }
                }
            }
            if (self.currentOffset() < self.branch_reach_limit) return;
            var island_bytes: usize = 0;
            for (self.branch_sites.items) |site| {
                if (site.kind == .extern_call and site.needsVeneer()) island_bytes += extern_stub_bytes;
            }
            if (island_bytes == 0) return;
            try self.emit.b(@intCast(4 + island_bytes));
            var index: u32 = 0;
            while (index < self.branch_sites.items.len) : (index += 1) {
                const site = self.branch_sites.items[index];
                if (site.kind == .extern_call and site.needsVeneer()) try self.emitExternStub(index);
            }
        }

        /// Index of the first extern stub placed at or after `offset`.
        fn firstExternStubAtOrAfter(self: *const Self, offset: usize) usize {
            const stubs = self.extern_stubs.items;
            var low: usize = 0;
            var high: usize = stubs.len;
            while (low < high) {
                const mid = low + (high - low) / 2;
                if (self.relocations.items[stubs[mid].page_relocation].linked_data.offset < offset) low = mid + 1 else high = mid;
            }
            return low;
        }

        /// The body [body_start, body_end) at the end of the buffer moved
        /// forward by `delta` because a prologue was prepended in front of it.
        /// Moves the records of every site, veneer and resolved target inside
        /// it, and re-encodes a resolved veneered site whose parts ended up on
        /// different sides of the boundary. A target equal to `body_start`
        /// moves only for a jump inside the body: to a call, or from outside,
        /// that offset names the entry, which the prepended prologue now
        /// occupies.
        ///
        /// Only sites logged once the buffer reached `body_start`, and stubs
        /// placed at or after it, can have anything inside the body.
        pub fn shiftBranchSites(self: *Self, body_start: usize, body_end: usize, delta: usize) Allocator.Error!void {
            // Landing stubs belong to assembled images, whose procedures
            // are finished.
            std.debug.assert(self.landing_stubs.items.len == 0 or self.landing_stubs.items[self.landing_stubs.items.len - 1].stub < body_start);
            for (self.extern_stubs.items[self.firstExternStubAtOrAfter(body_start)..]) |*stub| {
                if (stub.call >= body_start and stub.call < body_end) stub.call += delta;
            }
            const log = self.branch_site_log.items;
            var low: usize = 0;
            var high: usize = log.len;
            while (low < high) {
                const mid = low + (high - low) / 2;
                if (log[mid].emitted < body_start) low = mid + 1 else high = mid;
            }
            const visited = &self.branch_shift_sites;
            visited.clearRetainingCapacity();
            for (log[low..]) |entry| try visited.append(self.allocator, entry.index);
            std.mem.sort(u32, visited.items, {}, std.sort.asc(u32));
            var distinct: usize = 0;
            for (visited.items) |index| {
                if (distinct > 0 and visited.items[distinct - 1] == index) continue;
                visited.items[distinct] = index;
                distinct += 1;
            }
            visited.shrinkRetainingCapacity(distinct);

            const items = self.branch_sites.items;
            for (visited.items) |index| {
                const site = items[index];
                if (site.loc >= body_start and site.loc < body_end) _ = self.branch_site_index.remove(instructionWord(site.loc).?);
            }
            for (visited.items) |index| {
                const site = &items[index];
                const loc_moved = site.loc >= body_start and site.loc < body_end;
                if (loc_moved) {
                    site.loc += delta;
                    try self.branch_site_index.put(self.allocator, try recordedInstructionWord(site.loc), index);
                }
                var veneer_moved = false;
                if (site.veneer) |veneer| {
                    if (veneer >= body_start and veneer < body_end) {
                        site.veneer = veneer + delta;
                        veneer_moved = true;
                    }
                }
                var target_moved = false;
                if (site.target) |target_loc| {
                    const past_entry = target_loc > body_start or (target_loc == body_start and loc_moved and site.kind != .call);
                    if (past_entry and target_loc < body_end) {
                        site.target = target_loc + delta;
                        target_moved = true;
                    }
                }
                const target_loc = site.target orelse continue;
                if (site.veneer) |veneer| {
                    if (loc_moved != veneer_moved) {
                        const word_loc = site.directWordLoc();
                        const words = @divExact(branchByteOffset(word_loc, veneer), 4);
                        const kind: BranchSiteKind = switch (site.kind) {
                            .cond_jump => .jump,
                            .extern_call => .call,
                            .jump, .call => site.kind,
                        };
                        self.writeInst(word_loc, encodeDirectBranch(kind, words));
                    }
                    if (veneer_moved != target_moved) self.writeVeneer(veneer, target_loc, site.landing);
                } else if (loc_moved != target_moved) {
                    invariant("AArch64 resolved branch at 0x{x} straddles the shifted body [0x{x}, 0x{x})", .{ site.loc, body_start, body_end });
                }
            }
        }

        /// Drop resolved sites. Only valid where nothing can patch them again,
        /// which is between top-level procedures.
        pub fn compactBranchSites(self: *Self) Allocator.Error!void {
            // No body is open here, so no shift needs an earlier entry, and
            // the sites the log names are renumbered below.
            self.branch_site_log.clearRetainingCapacity();
            const items = self.branch_sites.items;
            if (self.branch_resolved < 4096 or self.branch_resolved * 2 < items.len) return;
            for (items) |site| {
                if (site.target != null and (site.kind == .call or site.kind == .jump)) {
                    if (site.veneer) |veneer| try self.retired_branch_veneers.put(self.allocator, instructionWord(site.loc).?, .{ .veneer = veneer, .landing = site.landing });
                }
            }
            self.branch_site_index.clearRetainingCapacity();
            var kept: usize = 0;
            for (items) |site| {
                if (site.target != null) continue;
                items[kept] = site;
                try self.branch_site_index.put(self.allocator, instructionWord(site.loc).?, @intCast(kept));
                kept += 1;
            }
            self.branch_sites.shrinkRetainingCapacity(kept);
            self.branch_open_scan = 0;
            self.branch_resolved = 0;
        }

        fn branchByteOffset(from_loc: usize, target_loc: usize) i64 {
            const offset = @as(i64, @intCast(target_loc)) - @as(i64, @intCast(from_loc));
            std.debug.assert(@mod(offset, 4) == 0);
            return offset;
        }

        fn fitsSignedBits(value: i64, comptime bits: u6) bool {
            const min = -(@as(i64, 1) << (bits - 1));
            const max = (@as(i64, 1) << (bits - 1)) - 1;
            return value >= min and value <= max;
        }

        fn assertBranchFits(offset_words: i64, comptime bits: u6, comptime kind: []const u8) void {
            if (fitsSignedBits(offset_words, bits)) return;

            invariant(
                "AArch64 {s} target out of range: word offset {d} does not fit in signed {d}-bit immediate",
                .{ kind, offset_words, bits },
            );
        }

        fn encodeDirectBranch(kind: BranchSiteKind, offset_words: i64) u32 {
            return switch (kind) {
                .jump => encodeB(offset_words),
                .call => encodeBl(offset_words),
                .cond_jump, .extern_call => unreachable, // callers pass only jump or call kinds, mapping cond_jump and extern_call to those first
            };
        }

        fn encodeB(offset_words: i64) u32 {
            assertBranchFits(offset_words, 26, "B");
            const imm26: u26 = @bitCast(@as(i26, @intCast(offset_words)));
            return (@as(u32, 0b000101) << 26) | imm26;
        }

        fn encodeBl(offset_words: i64) u32 {
            assertBranchFits(offset_words, 26, "BL");
            const imm26: u26 = @bitCast(@as(i26, @intCast(offset_words)));
            return (@as(u32, 0b100101) << 26) | imm26;
        }

        fn encodeBCond(cond: Emit.Condition, offset_words: i64) u32 {
            assertBranchFits(offset_words, 19, "B.cond");
            const imm19: u19 = @bitCast(@as(i19, @intCast(offset_words)));
            return (@as(u32, 0b01010100) << 24) |
                (@as(u32, imm19) << 5) |
                @backingInt(cond);
        }
        /// Emit function call with relocation
        pub fn emitCall(self: *Self, symbol: SymbolTable.Id) Allocator.Error!void {
            try self.emitExternCall(symbol);
        }
    };
}

// Tests - use explicit target instantiation

const LinuxCodeGen = CodeGen(.aarch64_aapcs);
const WinCodeGen = CodeGen(.aarch64_windows);
const MacCodeGen = CodeGen(.aarch64_apple);

test "prologue and epilogue" {
    var cg = LinuxCodeGen.init(std.testing.allocator);
    defer cg.deinit();

    try cg.emitPrologue();
    try cg.emitEpilogue();

    const code = cg.getCode();
    // stp x29, x30, [sp, #-16]! (4 bytes)
    // mov x29, sp (4 bytes) - actually orr x29, xzr, sp
    // ldp x29, x30, [sp], #16 (4 bytes)
    // ret (4 bytes)
    try std.testing.expectEqual(@as(usize, 16), code.len);
}

test "load immediate" {
    var cg = LinuxCodeGen.init(std.testing.allocator);
    defer cg.deinit();

    try cg.emitLoadImm(.X0, 42);
    const code = cg.getCode();
    try std.testing.expect(code.len > 0);
}

test "integer operations" {
    var cg = LinuxCodeGen.init(std.testing.allocator);
    defer cg.deinit();

    try cg.emitAdd(.w64, .X0, .X1, .X2);
    try cg.emitSub(.w64, .X3, .X4, .X5);
    try cg.emitMul(.w64, .X6, .X7, .XR);

    try std.testing.expect(cg.getCode().len > 0);
}

test "float operations" {
    var cg = LinuxCodeGen.init(std.testing.allocator);
    defer cg.deinit();

    try cg.emitAddF32(.V0, .V1, .V2);
    try cg.emitSubF32(.V3, .V4, .V5);
    try cg.emitMulF32(.V6, .V7, .V8);
    try cg.emitDivF32(.V9, .V10, .V11);
    try cg.emitAddF64(.V0, .V1, .V2);
    try cg.emitSubF64(.V3, .V4, .V5);
    try cg.emitMulF64(.V6, .V7, .V8);
    try cg.emitDivF64(.V9, .V10, .V11);

    try std.testing.expect(cg.getCode().len > 0);
}

test "float allocation never relocates an allocated register" {
    var cg = LinuxCodeGen.init(std.testing.allocator);
    defer cg.deinit();

    const count: usize = @popCount(LinuxCodeGen.INITIAL_FREE_FLOAT);
    var regs: [LinuxCodeGen.NUM_FLOAT_REGS]FloatReg = undefined;
    for (0..count) |i| {
        regs[i] = cg.allocFloat().?;
    }

    const stack_offset = cg.stack_offset;
    const code_len = cg.getCode().len;
    try std.testing.expectEqual(@as(?FloatReg, null), cg.allocFloat());
    try std.testing.expectEqual(stack_offset, cg.stack_offset);
    try std.testing.expectEqual(code_len, cg.getCode().len);

    for (regs[0..count]) |reg| cg.freeFloat(reg);
}

test "vector allocation excludes AAPCS64 partial-width callee-saved registers" {
    var cg = LinuxCodeGen.init(std.testing.allocator);
    defer cg.deinit();

    const count: usize = @popCount(LinuxCodeGen.INITIAL_FREE_FLOAT);
    for (0..count) |_| {
        const reg = cg.allocFloat().?;
        const index = @backingInt(reg);
        try std.testing.expect(index <= 7 or index >= 16);
    }
    try std.testing.expectEqual(@as(?FloatReg, null), cg.allocFloat());
}

test "general allocation reports exhaustion after all allocatable registers" {
    var cg = LinuxCodeGen.init(std.testing.allocator);
    defer cg.deinit();

    const count: usize = @popCount(LinuxCodeGen.INITIAL_FREE_GENERAL) +
        @popCount(LinuxCodeGen.CALLEE_SAVED_GENERAL_MASK);
    var regs: [LinuxCodeGen.NUM_GENERAL_REGS]GeneralReg = undefined;
    for (0..count) |i| {
        regs[i] = cg.allocGeneral().?;
    }

    try std.testing.expectEqual(@as(?GeneralReg, null), cg.allocGeneral());
    for (regs[0..count]) |reg| cg.freeGeneral(reg);
}

test "CodeGen works for all aarch64 targets" {
    // All aarch64 targets use AAPCS64, so callee-saved masks should be identical
    try std.testing.expectEqual(LinuxCodeGen.CALLEE_SAVED_GENERAL_MASK, WinCodeGen.CALLEE_SAVED_GENERAL_MASK);
    try std.testing.expectEqual(LinuxCodeGen.CALLEE_SAVED_GENERAL_MASK, MacCodeGen.CALLEE_SAVED_GENERAL_MASK);

    try std.testing.expectEqual(Abi.aarch64_aapcs, LinuxCodeGen.code_abi);
    try std.testing.expectEqual(Abi.aarch64_windows, WinCodeGen.code_abi);
    try std.testing.expectEqual(Abi.aarch64_apple, MacCodeGen.code_abi);
}

test "patch conditional jump keeps near targets short" {
    var cg = LinuxCodeGen.init(std.testing.allocator);
    defer cg.deinit();

    const patch = try cg.emitCondJump(.ne);
    try cg.emit.movRegImm64(.X0, 1);
    const target = cg.currentOffset();

    try cg.patchJump(patch, target);

    const code = cg.getCode();
    const cond_inst = std.mem.readInt(u32, code[patch..][0..4], .little);
    const reserved_inst = std.mem.readInt(u32, code[patch + 4 ..][0..4], .little);

    try std.testing.expectEqual(@as(u4, @backingInt(EmitMod.Emit(.aarch64_aapcs).Condition.ne)), @as(u4, @truncate(cond_inst)));
    try std.testing.expectEqual(@as(u19, @intCast(@divExact(@as(i64, @intCast(target - patch)), 4))), @as(u19, @truncate(cond_inst >> 5)));
    try std.testing.expectEqual(@as(u32, 0xD503201F), reserved_inst);
}

test "patch conditional jump expands far targets" {
    var cg = LinuxCodeGen.init(std.testing.allocator);
    defer cg.deinit();

    const patch = try cg.emitCondJump(.ne);
    const target = patch + 0x110000;

    try cg.patchJump(patch, target);

    const code = cg.getCode();
    const skip_inst = std.mem.readInt(u32, code[patch..][0..4], .little);
    const branch_inst = std.mem.readInt(u32, code[patch + 4 ..][0..4], .little);

    try std.testing.expectEqual(@as(u4, @backingInt(EmitMod.Emit(.aarch64_aapcs).Condition.eq)), @as(u4, @truncate(skip_inst)));
    try std.testing.expectEqual(@as(u19, 2), @as(u19, @truncate(skip_inst >> 5)));
    try std.testing.expectEqual(@as(u6, 0b000101), @as(u6, @truncate(branch_inst >> 26)));
    try std.testing.expectEqual(@as(u26, @intCast(@divExact(@as(i64, @intCast(target - (patch + 4))), 4))), @as(u26, @truncate(branch_inst)));
}

const TestEmit = EmitMod.Emit(.aarch64_aapcs);
const test_veneer_bytes = LinuxCodeGen.pcrel_veneer_bytes;
const br_ip0_inst: u32 = 0xD61F0200;
const ret_ip0_inst: u32 = 0xD65F0200;

fn testInst(cg: *LinuxCodeGen, loc: usize) u32 {
    return std.mem.readInt(u32, cg.getCode()[loc..][0..4], .little);
}

fn testPad(cg: *LinuxCodeGen, bytes: usize) Allocator.Error!void {
    try cg.emit.buf.appendNTimes(cg.allocator, 0, bytes);
}

fn expectDirectBranch(comptime opcode: u6, inst: u32, from: usize, to: usize) error{TestExpectedEqual}!void {
    try std.testing.expectEqual(@as(u6, opcode), @as(u6, @truncate(inst >> 26)));
    const words: i64 = @divExact(@as(i64, @intCast(to)) - @as(i64, @intCast(from)), 4);
    try std.testing.expectEqual(@as(u26, @bitCast(@as(i26, @intCast(words)))), @as(u26, @truncate(inst)));
}

/// A veneer whose target has no landing stub.
fn expectVeneer(cg: *LinuxCodeGen, veneer: usize, target: usize) error{TestExpectedEqual}!void {
    try expectFarSequence(cg, veneer, target, ret_ip0_inst);
}

fn expectFarSequence(cg: *LinuxCodeGen, veneer: usize, target: usize, branch: u32) error{TestExpectedEqual}!void {
    const parts = LinuxCodeGen.pcRelParts(veneer, target);
    try std.testing.expectEqual(TestEmit.encodeAdrZero(.IP0), testInst(cg, veneer));
    try std.testing.expectEqual(TestEmit.encodeMovz64(.IP1, parts.lo16, 0), testInst(cg, veneer + 4));
    try std.testing.expectEqual(TestEmit.encodeMovk64(.IP1, parts.hi16, 1), testInst(cg, veneer + 8));
    try std.testing.expectEqual(TestEmit.encodeAddSubRegRegReg64(.IP0, .IP0, .IP1, parts.subtract), testInst(cg, veneer + 12));
    try std.testing.expectEqual(branch, testInst(cg, veneer + 16));
}

/// Prepend `prologue_bytes` zero bytes in front of the body at the end of the
/// buffer, the way deferred prologue emission moves a finished body.
fn testPrependPrologue(cg: *LinuxCodeGen, body_start: usize, prologue_bytes: usize) Allocator.Error!void {
    const body = try std.testing.allocator.dupe(u8, cg.getCode()[body_start..]);
    defer std.testing.allocator.free(body);
    const body_end = cg.currentOffset();
    cg.emit.buf.shrinkRetainingCapacity(body_start);
    try testPad(cg, prologue_bytes);
    try cg.emit.buf.appendSlice(cg.allocator, body);
    try cg.shiftBranchSites(body_start, body_end, prologue_bytes);
}

test "far jump is routed through an on-demand veneer" {
    var cg = LinuxCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    cg.branch_reach_limit = 4096;

    const patch = try cg.emitJump();
    try testPad(&cg, 8192);
    const target = cg.currentOffset();
    try cg.patchJump(patch, target);

    const veneer = target + 4;
    try std.testing.expectEqual(veneer + test_veneer_bytes, cg.currentOffset());
    try expectDirectBranch(0b000101, testInst(&cg, target), target, veneer + test_veneer_bytes);
    try expectDirectBranch(0b000101, testInst(&cg, patch), patch, veneer);
    try expectVeneer(&cg, veneer, target);
    try std.testing.expectEqual(@as(?usize, veneer), cg.branch_sites.items[0].veneer);
    try std.testing.expectEqual(@as(?usize, target), cg.branch_sites.items[0].target);
}

test "far conditional jump reaches its target through a veneer" {
    var cg = LinuxCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    cg.branch_reach_limit = 4096;

    const patch = try cg.emitCondJump(.ne);
    try testPad(&cg, 8192);
    const target = cg.currentOffset();
    try cg.patchJump(patch, target);

    const veneer = target + 4;
    const skip_inst = testInst(&cg, patch);
    try std.testing.expectEqual(@as(u4, @backingInt(TestEmit.Condition.eq)), @as(u4, @truncate(skip_inst)));
    try std.testing.expectEqual(@as(u19, 2), @as(u19, @truncate(skip_inst >> 5)));
    try expectDirectBranch(0b000101, testInst(&cg, patch + 4), patch + 4, veneer);
    try expectVeneer(&cg, veneer, target);
}

test "far call placeholder is patched through a veneer" {
    var cg = LinuxCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    cg.branch_reach_limit = 4096;

    const call = try cg.emitCallPlaceholder();
    try testPad(&cg, 8192);
    const target = cg.currentOffset();
    try cg.patchCall(call, target);

    const veneer = target + 4;
    try expectDirectBranch(0b100101, testInst(&cg, call), call, veneer);
    try expectVeneer(&cg, veneer, target);
}

test "a call to emitted code is a BL within reach and goes through a veneer beyond it" {
    var cg = LinuxCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    cg.branch_reach_limit = 4096;

    try testPad(&cg, 16);
    const near = cg.currentOffset();
    try std.testing.expect(try cg.emitDirectCall(0));
    try std.testing.expectEqual(near + 4, cg.currentOffset());
    try expectDirectBranch(0b100101, testInst(&cg, near), near, 0);
    cg.patchDirectCall(near, 8);
    try expectDirectBranch(0b100101, testInst(&cg, near), near, 8);

    try testPad(&cg, 8192);
    const far = cg.currentOffset();
    try std.testing.expect(!try cg.emitDirectCall(0));
    try std.testing.expectEqual(far, cg.currentOffset());
    try cg.emitFarCall(0);
    // BL, then a B over the veneer the call returns to.
    const veneer = far + 8;
    try std.testing.expectEqual(veneer + test_veneer_bytes, cg.currentOffset());
    try expectDirectBranch(0b100101, testInst(&cg, far), far, veneer);
    try expectDirectBranch(0b000101, testInst(&cg, far + 4), far + 4, veneer + test_veneer_bytes);
    try expectVeneer(&cg, veneer, 0);
}

test "a prologue moves a far call away from its target, and a recursive one with it" {
    var cg = LinuxCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    cg.branch_reach_limit = 4096;

    try testPad(&cg, 64);
    const body_start = cg.currentOffset();
    try testPad(&cg, 8192);
    const outward = cg.currentOffset();
    try cg.emitFarCall(16);
    const recursive = cg.currentOffset();
    try cg.emitFarCall(body_start);
    const loop = try cg.emitJump();
    try cg.patchJump(loop, body_start);
    const loop_veneer = cg.branchVeneer(loop).?;

    try testPrependPrologue(&cg, body_start, 32);

    try expectDirectBranch(0b100101, testInst(&cg, outward + 32), outward + 32, outward + 40);
    try expectVeneer(&cg, outward + 40, 16);
    // The call enters the prologue; the jump goes to the body's first
    // instruction after it.
    try expectDirectBranch(0b100101, testInst(&cg, recursive + 32), recursive + 32, recursive + 40);
    try expectVeneer(&cg, recursive + 40, body_start);
    try expectVeneer(&cg, loop_veneer + 32, body_start + 32);
}

test "a far branch to a target with a landing stub lands on it" {
    var cg = LinuxCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    cg.branch_reach_limit = 4096;

    const call = try cg.emitCallPlaceholder();
    const near = try cg.emitCallPlaceholder();
    try testPad(&cg, 8192);
    const stub = try cg.emitLandingStub();
    const target = cg.currentOffset();
    try cg.bindLandingStub(stub, target);
    try std.testing.expectEqual(EmitMod.bti_c_instruction, testInst(&cg, stub));
    try expectDirectBranch(0b000101, testInst(&cg, stub + 4), stub + 4, target);

    cg.setBranchLanding(call, stub);
    try cg.patchCall(call, target);
    const veneer = cg.branchVeneer(call).?;
    try expectDirectBranch(0b100101, testInst(&cg, call), call, veneer);
    try expectFarSequence(&cg, veneer, stub, br_ip0_inst);
    try std.testing.expectEqual(@as(?usize, stub), cg.branchLanding(call));

    // A target in reach is branched to directly, not through its stub.
    cg.setBranchLanding(near, stub);
    try cg.patchCall(near, 1024);
    try expectDirectBranch(0b100101, testInst(&cg, near), near, 1024);
}

test "a far branch needs no landing pad where BTI does not apply" {
    var cg = MacCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    cg.branch_reach_limit = 4096;
    const patch = try cg.emitJump();
    try cg.emit.buf.appendNTimes(cg.allocator, 0, 8192);
    try cg.patchJump(patch, cg.currentOffset());
    const veneer = cg.branchVeneer(patch).?;
    try std.testing.expectEqual(br_ip0_inst, std.mem.readInt(u32, cg.getCode()[veneer + 16 ..][0..4], .little));
}

test "island gives an aging open site a veneer and leaves direct encodings alone" {
    var cg = LinuxCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    cg.branch_reach_limit = 65536;

    const patch = try cg.emitJump();
    try testPad(&cg, 40000);
    try cg.maybeEmitBranchIsland();
    try std.testing.expectEqual(@as(usize, 40004), cg.currentOffset());

    try testPad(&cg, 20000);
    const island = cg.currentOffset();
    try cg.maybeEmitBranchIsland();
    try std.testing.expectEqual(island + 4 + test_veneer_bytes, cg.currentOffset());
    try expectDirectBranch(0b000101, testInst(&cg, island), island, island + 4 + test_veneer_bytes);
    try std.testing.expectEqual(@as(?usize, island + 4), cg.branch_sites.items[0].veneer);
    try std.testing.expectEqual(@as(usize, 0), cg.branch_open_unveneered);

    const target = cg.currentOffset();
    try cg.patchJump(patch, target);
    try expectDirectBranch(0b000101, testInst(&cg, patch), patch, target);
    try std.testing.expectEqual(TestEmit.encodeMovz64(.IP1, 0, 0), testInst(&cg, island + 8));
}

test "island veneers only the sites that would otherwise leave reach" {
    var cg = LinuxCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    cg.branch_reach_limit = 65536;

    _ = try cg.emitJump();
    try testPad(&cg, 50000);
    _ = try cg.emitJump();
    try testPad(&cg, 12000);
    const island = cg.currentOffset();
    try cg.maybeEmitBranchIsland();

    try std.testing.expectEqual(island + 4 + test_veneer_bytes, cg.currentOffset());
    try std.testing.expectEqual(@as(?usize, island + 4), cg.branch_sites.items[0].veneer);
    try std.testing.expectEqual(@as(?usize, null), cg.branch_sites.items[1].veneer);
    try std.testing.expectEqual(@as(usize, 1), cg.branch_open_unveneered);
}

test "shift re-encodes a veneered site whose veneer moved with the body" {
    var cg = LinuxCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    cg.branch_reach_limit = 4096;

    const patch = try cg.emitJump();
    try testPad(&cg, 4092);
    const body_start = cg.currentOffset();
    try testPad(&cg, 64);
    const target = cg.currentOffset();
    try cg.patchJump(patch, target);
    const veneer = target + 4;
    try expectDirectBranch(0b000101, testInst(&cg, patch), patch, veneer);

    try testPrependPrologue(&cg, body_start, 16);

    const site = cg.branch_sites.items[0];
    try std.testing.expectEqual(patch, site.loc);
    try std.testing.expectEqual(@as(?usize, veneer + 16), site.veneer);
    try std.testing.expectEqual(@as(?usize, target + 16), site.target);
    try expectDirectBranch(0b000101, testInst(&cg, patch), patch, veneer + 16);
    try expectVeneer(&cg, veneer + 16, target + 16);
}

test "shift rekeys the sites inside the moved body" {
    var cg = LinuxCodeGen.init(std.testing.allocator);
    defer cg.deinit();

    const patch = try cg.emitJump();
    try testPad(&cg, 12);
    try testPrependPrologue(&cg, 0, 16);

    const target = cg.currentOffset();
    try cg.patchJump(patch + 16, target);
    try expectDirectBranch(0b000101, testInst(&cg, patch + 16), patch + 16, target);
}

test "independent fragment append reserves far calls but keeps near calls direct" {
    var cg = LinuxCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    cg.branch_reach_limit = 65536;
    const call = try cg.emitCallPlaceholder();
    try cg.prepareForAppend(64);
    try std.testing.expectEqual(@as(usize, 4), cg.currentOffset());
    try std.testing.expect(cg.branchVeneer(call) == null);
    try cg.prepareForAppend(131072);
    const veneer = cg.branchVeneer(call).?;
    try testPad(&cg, 131072);
    const target = cg.currentOffset();
    try cg.patchCall(call, target);
    try expectDirectBranch(0b100101, testInst(&cg, call), call, veneer);

    var imported = LinuxCodeGen.init(std.testing.allocator);
    defer imported.deinit();
    imported.branch_reach_limit = cg.branch_reach_limit;
    try imported.emit.buf.appendSlice(std.testing.allocator, cg.emit.buf.items);
    try imported.registerAssembledBranchVeneer(call, .call, veneer);
    try imported.patchCall(call, target);
    try std.testing.expectEqualSlices(u8, cg.emit.buf.items, imported.emit.buf.items);
    // A reserved veneer never forces an indirect call if placement is near.
    try imported.patchCall(call, 4);
    try expectDirectBranch(0b100101, testInst(&imported, call), call, 4);
}

test "compaction drops resolved sites and keeps open ones findable" {
    var cg = LinuxCodeGen.init(std.testing.allocator);
    defer cg.deinit();

    var i: usize = 0;
    while (i < 5000) : (i += 1) {
        const patch = try cg.emitJump();
        try cg.patchJump(patch, patch + 4);
    }
    const call = try cg.emitCallPlaceholder();
    try cg.compactBranchSites();
    try std.testing.expectEqual(@as(usize, 1), cg.branch_sites.items.len);

    const target = cg.currentOffset();
    try cg.patchCall(call, target);
    try expectDirectBranch(0b100101, testInst(&cg, call), call, target);
}

test "compaction preserves artifact call reservations in finished bodies" {
    var cg = LinuxCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    cg.branch_reach_limit = 4096;
    const call = try cg.emitCallPlaceholder();
    try cg.prepareForAppend(8192);
    const veneer = cg.branchVeneer(call).?;
    try testPad(&cg, 8192);
    try cg.patchCall(call, cg.currentOffset());
    for (0..4096) |_| {
        const patch = try cg.emitJump();
        try cg.patchJump(patch, patch + 4);
    }
    try cg.compactBranchSites();
    try std.testing.expectEqual(@as(usize, 0), cg.branch_sites.items.len);
    try std.testing.expectEqual(@as(?usize, veneer), cg.branchVeneer(call));
    cg.reset();
    try std.testing.expectEqual(@as(?usize, null), cg.branchVeneer(call));
}

const TestDataRelocationKind = @import("../Relocation.zig").DataRelocationKind;
const adrp_ip0_zero_inst: u32 = 0x90000010;
const add_ip0_ip0_zero_inst: u32 = 0x91000210;

fn expectExternStub(cg: *LinuxCodeGen, call: usize, stub: usize, reloc_index: usize, branch: u32) error{ TestExpectedEqual, TestUnexpectedResult }!void {
    try expectDirectBranch(0b100101, testInst(cg, call), call, stub);
    try std.testing.expectEqual(adrp_ip0_zero_inst, testInst(cg, stub));
    try std.testing.expectEqual(add_ip0_ip0_zero_inst, testInst(cg, stub + 4));
    try std.testing.expectEqual(branch, testInst(cg, stub + 8));
    try std.testing.expect(cg.relocations.items[reloc_index] == .retired);
    const page = cg.relocations.items[cg.relocations.items.len - 2].linked_data;
    const page_off = cg.relocations.items[cg.relocations.items.len - 1].linked_data;
    try std.testing.expectEqual(@as(u64, stub), page.offset);
    try std.testing.expectEqual(TestDataRelocationKind.page21, page.kind);
    try std.testing.expectEqual(@as(u64, stub + 4), page_off.offset);
    try std.testing.expectEqual(TestDataRelocationKind.pageoff12, page_off.kind);
    try std.testing.expectEqual(page.symbol, page_off.symbol);
}

test "extern call sites get stubs once the image reaches the direct reach" {
    var cg = LinuxCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    cg.branch_reach_limit = 4096;

    const symbol = try cg.symbols.intern(std.testing.allocator, "roc_far_target", .shared);
    const call = cg.currentOffset();
    try cg.emitExternCall(symbol);
    try testPad(&cg, 8192);
    const island = cg.currentOffset();
    try cg.finishImage();

    const stub = island + 4;
    try std.testing.expectEqual(stub + LinuxCodeGen.extern_stub_bytes, cg.currentOffset());
    try expectDirectBranch(0b000101, testInst(&cg, island), island, stub + LinuxCodeGen.extern_stub_bytes);
    try std.testing.expectEqual(@as(usize, 3), cg.relocations.items.len);
    try expectExternStub(&cg, call, stub, 0, ret_ip0_inst);
    try std.testing.expectEqual(symbol, cg.relocations.items[1].linked_data.symbol);
}

test "extern call sites stay direct in an image within reach" {
    var cg = LinuxCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    cg.branch_reach_limit = 4096;

    const symbol = try cg.symbols.intern(std.testing.allocator, "roc_near_target", .shared);
    try testPad(&cg, 64);
    const call = cg.currentOffset();
    try cg.emitExternCall(symbol);
    try testPad(&cg, 64);
    const end = cg.currentOffset();
    try cg.finishImage();

    try std.testing.expectEqual(end, cg.currentOffset());
    try std.testing.expectEqual(@as(usize, 1), cg.relocations.items.len);
    try std.testing.expectEqual(@as(u64, call), cg.relocations.items[0].linked_function.offset);
    try expectDirectBranch(0b100101, testInst(&cg, call), call, call);
}

test "island gives an aging extern call site a stub, which may BR to a support function" {
    var cg = LinuxCodeGen.init(std.testing.allocator);
    defer cg.deinit();
    cg.branch_reach_limit = 65536;

    const symbol = try cg.symbols.intern(std.testing.allocator, "roc_aging_target", .support);
    const call = cg.currentOffset();
    try cg.emitExternCall(symbol);
    try testPad(&cg, 60000);
    const island = cg.currentOffset();
    try cg.maybeEmitBranchIsland();

    const stub = island + 4;
    try std.testing.expectEqual(stub + LinuxCodeGen.extern_stub_bytes, cg.currentOffset());
    try expectDirectBranch(0b000101, testInst(&cg, island), island, stub + LinuxCodeGen.extern_stub_bytes);
    try expectExternStub(&cg, call, stub, 0, br_ip0_inst);
    try std.testing.expectEqual(@as(usize, 0), cg.branch_open_unveneered);
}
