//! Lowers ARC-complete statement-only LIR (`CFStmt`) into target-independent
//! Virtual-Register Machine IR (`MachIR`).
//!
//! Highlights:
//! - Keeps scalar integers in `.gpr` VRegs and scalar floats (`f32`/`f64`) in
//!   `.fpr` VRegs (no mandatory stack-slot materialization).
//! - Deduplicates shared CFG continuations (`pred_count > 1`) into single
//!   basic blocks so diamond chains never experience exponential duplication.
//! - Automatically consumes `OverflowFusion` matches to turn overflow-predicate +
//!   switch + wrapping arithmetic into single Z3-verified trap ops (`sadd_trap`, etc.).
//! - Lowers checked division/remainder (`udiv_trap`, `urem_trap`, `sdiv_trap`, `srem_trap`),
//!   scalar FP ops (`fadd`, `fsub`, `fmul`, `fdiv`, `fneg`, `fabs`, `fsqrt`, `fcmp`),
//!   and exact/wrapping numeric conversions (`zext`, `sext`, `int_to_float`, `float_to_float`).
//! - Marks overflow/crash/default-cold branches with `Block.is_cold = true` for
//!   out-of-line trap placement and preserves exact Roc overflow/crash messages.
//! - Lowers `switch_stmt` directly to fused `branch_cmp_imm` / `branch_nz` terminators.
//! - Lowers explicit LIR `incref`/`decref`/`free` mechanically as opaque RC helper
//!   calls without inventing any ownership policy.

const std = @import("std");
const base = @import("base");
const builtins = @import("builtins");
const BuiltinFn = builtins.builtin_registry.BuiltinFn;
const LowLevelBuiltins = base.LowLevelBuiltins;
const RocStr = builtins.str.RocStr;
const RocList = builtins.list.RocList;
const numeric_conversion = base.numeric_conversion;
const collections = @import("collections");
const lir = @import("lir");
const layout_mod = @import("layout");
const MachIR = @import("MachIR.zig");

const str_bytes_offset: i32 = @intCast(RocStr.targetFieldOffset(.bytes, 8));
const str_len_offset: i32 = @intCast(RocStr.targetFieldOffset(.length, 8));
const str_cap_offset: i32 = @intCast(RocStr.targetFieldOffset(.capacity_or_alloc_ptr, 8));
const str_flag_byte_offset: i32 = @intCast(RocStr.targetFlagByteOffset(8));
const list_bytes_offset: i32 = @intCast(RocList.targetFieldOffset(.bytes, 8));
const list_len_offset: i32 = @intCast(RocList.targetFieldOffset(.length, 8));
const list_cap_offset: i32 = @intCast(RocList.targetFieldOffset(.capacity_or_alloc_ptr, 8));

const LIR = lir.LIR;
const LirStore = lir.LirStore;
const CheckedArithmetic = lir.CheckedArithmetic;
const OverflowFusion = lir.OverflowFusion;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;

/// Errors returned when lowering an LIR procedure to `MachIR`.
pub const LowerError = Allocator.Error || error{UnsupportedStmt};

/// Options controlling ABI thresholds when lowering LIR to `MachIR`.
/// Exact frozen constant 64-bit words at offsets +8 and +16 inside a `StaticDataId`
/// (populated only when the frozen static-data export has zero relocations overlapping those words).
pub const StaticDataConstWords = struct {
    word1: ?u64 = null,
    word2: ?u64 = null,
};

/// Callback allowing `LirToMach` to read exact frozen constant words of a `StaticDataId`.
pub const StaticDataWordsCallback = struct {
    ctx: *const anyopaque,
    lookupFn: *const fn (ctx: *const anyopaque, id: LIR.StaticDataId) StaticDataConstWords,
};

/// Options controlling LIR-to-MachIR lowering ABI and calling convention behavior.
pub const LowerOptions = struct {
    /// Maximum return-value byte size passed in registers before using a hidden `sret` pointer
    /// (24 on AArch64 `--opt=native`, 16 on x86-64).
    max_in_reg_ret_bytes: u32 = 24,
    /// When true (AArch64 internal ABI), align 128-bit (`i128`/`u128`/`Dec`) params/args
    /// to an even argument register index (`X0:X1`, `X2:X3`, `X4:X5`, `X6:X7`).
    align_128bit_params: bool = false,
    /// Maximum GPR argument registers in the internal Roc ABI (8 on AArch64, 6 on System V x86-64).
    max_reg_args: u8 = 8,
    /// Maximum GPR arguments supported for C-ABI builtin calls (excess GPR args spill to stack).
    max_c_gpr_args: u8 = 16,
    /// Leading bytes reserved before erased callable captures (0 normally,
    /// `hot_reload_capture_prefix_size` when hot reload is active).
    erased_capture_prefix: u32 = 0,
    /// When true, restrict lowering to the portable v1 baseline ISA
    /// (scalar loop for clmul, stack gather for x86-64 table_lookup).
    is_baseline_v1: bool = false,
    /// Target architecture discriminator for baseline lowering choices.
    is_aarch64: bool = true,
    /// Optional lookup for exact frozen 64-bit constant words inside static-data exports.
    static_data_words: ?StaticDataWordsCallback = null,
};

/// Stateful builder lowering one ARC-complete LIR procedure into `MachIR.Func`.
pub const Builder = struct {
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    func: MachIR.Func,
    current_proc_id: ?LIR.LirProcSpecId = null,
    max_in_reg_ret_bytes: u32 = 24,
    align_128bit_params: bool = false,
    max_reg_args: u8 = 8,
    max_c_gpr_args: u8 = 16,
    erased_capture_prefix: u32 = 0,
    is_baseline_v1: bool = false,
    is_aarch64: bool = true,
    static_data_words: ?StaticDataWordsCallback = null,
    proc_ret_layout: layout_mod.Idx = .u64,
    sret_ptr_vr: ?MachIR.VReg = null,
    pending_cell_vr: ?MachIR.VReg = null,
    caller_drives_vr: ?MachIR.VReg = null,
    hot_reload_code_ref_vr: ?MachIR.VReg = null,
    proven_trap_stmt: ?ProvenTrapStmt = null,
    arena_ptr_vr: ?MachIR.VReg = null,
    arena_mark_slots: []u32 = &.{},
    call_24b_scratch_slot: ?u32 = null,
    local_to_vreg: collections.DenseMapUnmanaged(LIR.LocalId, MachIR.VReg) = .{},
    local_to_vreg_hi: collections.DenseMapUnmanaged(LIR.LocalId, MachIR.VReg) = .{},
    local_to_stack_slot: collections.DenseMapUnmanaged(LIR.LocalId, u32) = .{},
    stack_box_slots: collections.DenseMapUnmanaged(LIR.CFStmtId, u32) = .{},
    join_to_block: collections.DenseMapUnmanaged(LIR.JoinPointId, MachIR.BlockId) = .{},
    pred_counts: collections.DenseMapUnmanaged(LIR.CFStmtId, u32) = .{},
    shared_stmt_to_block: collections.DenseMapUnmanaged(LIR.CFStmtId, MachIR.BlockId) = .{},
    local_const_dec: collections.DenseMapUnmanaged(LIR.LocalId, i128) = .{},
    local_str_literal: collections.DenseMapUnmanaged(LIR.LocalId, LIR.StrLiteral) = .{},
    local_copy_src: collections.DenseMapUnmanaged(LIR.LocalId, LIR.LocalId) = .{},
    str_slice_use_count: collections.DenseMapUnmanaged(LIR.LocalId, u32) = .{},
    cached_str_slice: collections.DenseMapUnmanaged(LIR.LocalId, StrByteSlice) = .{},
    local_mutated: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{},
    local_written: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{},
    local_def_count: collections.DenseMapUnmanaged(LIR.LocalId, u32) = .{},
    local_read_count: collections.DenseMapUnmanaged(LIR.LocalId, u32) = .{},
    local_ret_read_count: collections.DenseMapUnmanaged(LIR.LocalId, u32) = .{},
    local_in_place_mutated: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{},
    local_partial_mutated: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{},
    param_locals: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{},
    disallowed_sret_locals: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{},
    join_bodies: collections.DenseMapUnmanaged(LIR.JoinPointId, LIR.CFStmtId) = .{},
    non_loop_join_params: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{},
    static_data_ro_locals: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{},
    proc_has_loops: bool = false,
    ret_layout_writes: std.ArrayList(RetWriteSite) = .empty,
    reachable_stmts: std.ArrayList(LIR.CFStmtId) = .empty,
    pre_alias_parent: collections.DenseMapUnmanaged(LIR.LocalId, LIR.LocalId) = .{},
    direct_dest: collections.DenseMapUnmanaged(LIR.LocalId, DirectDest) = .{},
    direct_children_present: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{},
    direct_sret_parent: collections.DenseMapUnmanaged(LIR.LocalId, LIR.LocalId) = .{},
    ephemeral_alias_locals: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{},
    field_extract_def: collections.DenseMapUnmanaged(LIR.LocalId, FieldExtractInfo) = .{},
    alias_root: collections.DenseMapUnmanaged(LIR.LocalId, LIR.LocalId) = .{},
    direct_sret_locals: collections.DenseMapUnmanaged(LIR.LocalId, u32) = .{},
    readonly_ptr_params: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{},
    trap_blocks: std.ArrayList(TrapBlockEntry) = .empty,

    const RetWriteSite = struct {
        target: LIR.LocalId,
        next: LIR.CFStmtId,
    };

    const DirectDest = struct {
        root: LIR.LocalId,
        offset_bytes: u32,
        parent: LIR.LocalId,
    };

    const FieldExtractInfo = struct {
        source: LIR.LocalId,
        field_index: u32,
    };

    const BlockFieldExtract = struct {
        target: LIR.LocalId,
        source: LIR.LocalId,
        field_index: u32,
    };

    const TrapBlockEntry = struct {
        code: u16,
        block: MachIR.BlockId,
    };

    /// Initialize a `Builder` targeting `cc`.
    pub fn init(
        allocator: Allocator,
        store: *const LirStore,
        layouts: *const layout_mod.Store,
        cc: MachIR.CallingConv,
    ) Builder {
        return .{
            .allocator = allocator,
            .store = store,
            .layouts = layouts,
            .func = MachIR.Func.init(allocator, cc),
        };
    }

    /// Release all builder tables and any unreturned `MachIR.Func`.
    pub fn deinit(self: *Builder) void {
        self.local_to_vreg.deinit(self.allocator);
        self.local_to_vreg_hi.deinit(self.allocator);
        self.local_to_stack_slot.deinit(self.allocator);
        self.stack_box_slots.deinit(self.allocator);
        self.join_to_block.deinit(self.allocator);
        self.pred_counts.deinit(self.allocator);
        self.shared_stmt_to_block.deinit(self.allocator);
        self.local_const_dec.deinit(self.allocator);
        self.local_str_literal.deinit(self.allocator);
        self.local_copy_src.deinit(self.allocator);
        self.str_slice_use_count.deinit(self.allocator);
        self.cached_str_slice.deinit(self.allocator);
        self.local_mutated.deinit(self.allocator);
        self.local_written.deinit(self.allocator);
        self.local_def_count.deinit(self.allocator);
        self.local_read_count.deinit(self.allocator);
        self.local_ret_read_count.deinit(self.allocator);
        self.local_in_place_mutated.deinit(self.allocator);
        self.local_partial_mutated.deinit(self.allocator);
        self.param_locals.deinit(self.allocator);
        self.disallowed_sret_locals.deinit(self.allocator);
        self.join_bodies.deinit(self.allocator);
        self.non_loop_join_params.deinit(self.allocator);
        self.static_data_ro_locals.deinit(self.allocator);
        self.ret_layout_writes.deinit(self.allocator);
        self.reachable_stmts.deinit(self.allocator);
        self.pre_alias_parent.deinit(self.allocator);
        self.direct_dest.deinit(self.allocator);
        self.direct_children_present.deinit(self.allocator);
        self.direct_sret_parent.deinit(self.allocator);
        self.ephemeral_alias_locals.deinit(self.allocator);
        self.field_extract_def.deinit(self.allocator);
        self.alias_root.deinit(self.allocator);
        self.direct_sret_locals.deinit(self.allocator);
        self.readonly_ptr_params.deinit(self.allocator);
        self.trap_blocks.deinit(self.allocator);
        if (self.arena_mark_slots.len > 0) self.allocator.free(self.arena_mark_slots);
        self.func.deinit();
    }

    /// Reserve (or reuse) a fixed stack slot for a `.stack_frame`-promoted box
    /// statement and emit its address into `dst`.
    fn emitStackFrameBoxSlot(
        self: *Builder,
        block: MachIR.BlockId,
        stmt_id: LIR.CFStmtId,
        elem_size: u32,
        elem_align: u32,
        dst: MachIR.VReg,
    ) LowerError!void {
        const entry = try self.stack_box_slots.getOrPut(self.allocator, stmt_id);
        if (!entry.found_existing) {
            const slot_bytes = @max((elem_size + 7) & ~@as(u32, 7), 8);
            const slot_align = @max(elem_align, 8);
            entry.value_ptr.* = try self.func.allocStackSlot(slot_bytes, slot_align);
        }
        try self.func.appendInst(block, .{ .stack_addr = .{ .dst = dst, .slot_offset = entry.value_ptr.* } });
    }

    /// Mechanical inline bump-pointer fast path for a `.scoped_arena` allocation of
    /// compile-time-known `(size, alignment)`, falling back to `scoped_arena_alloc`
    /// on slab miss. Exact match to the Z3/Lean-4-proven `ScopedArena.alloc` contract.
    fn emitScopedArenaAllocConst(
        self: *Builder,
        block_ptr: *MachIR.BlockId,
        size: u64,
        alignment: u64,
        dst: MachIR.VReg,
    ) LowerError!void {
        const arena_ptr = self.arena_ptr_vr orelse return error.UnsupportedStmt;
        const align_eff: u64 = @max(alignment, 1);
        std.debug.assert((align_eff & (align_eff - 1)) == 0);
        if (size == 0) {
            try self.func.appendInst(block_ptr.*, .{ .const_i64 = .{ .dst = dst, .value = @bitCast(align_eff) } });
            return;
        }

        const start_blk = block_ptr.*;
        const fast_blk = try self.func.newBlock(false);
        const cold_blk = try self.func.newBlock(true);
        const join_blk = try self.func.newBlock(false);

        const cursor_vr = self.func.newVReg();
        const limit_vr = self.func.newVReg();
        try self.func.appendInst(start_blk, .{ .load_mem = .{ .dst = cursor_vr, .base = arena_ptr, .offset_bytes = 0, .kind = .u64 } });
        try self.func.appendInst(start_blk, .{ .load_mem = .{ .dst = limit_vr, .base = arena_ptr, .offset_bytes = 8, .kind = .u64 } });

        var check_blk = start_blk;
        var aligned_vr = cursor_vr;
        if (align_eff > 1) {
            const mask: u64 = align_eff - 1;
            const mask_vr = try self.emitConstI64(check_blk, @bitCast(mask));
            const inv_mask_vr = try self.emitConstI64(check_blk, @bitCast(~mask));
            const plus_mask = self.func.newVReg();
            const aligned = self.func.newVReg();
            try self.func.appendInst(check_blk, .{ .add_wrap = .{ .dst = plus_mask, .lhs = cursor_vr, .rhs = mask_vr } });
            try self.func.appendInst(check_blk, .{ .bit_and = .{ .dst = aligned, .lhs = plus_mask, .rhs = inv_mask_vr } });

            const no_wrap_blk = try self.func.newBlock(false);
            self.func.setTerm(check_blk, .{ .branch_cmp = .{
                .cond = .ge_u,
                .lhs = aligned,
                .rhs = cursor_vr,
                .if_true = no_wrap_blk,
                .if_false = cold_blk,
            } });

            const in_limit_blk = try self.func.newBlock(false);
            self.func.setTerm(no_wrap_blk, .{ .branch_cmp = .{
                .cond = .le_u,
                .lhs = aligned,
                .rhs = limit_vr,
                .if_true = in_limit_blk,
                .if_false = cold_blk,
            } });

            check_blk = in_limit_blk;
            aligned_vr = aligned;
        }

        const avail_vr = self.func.newVReg();
        const size_vr = try self.emitConstI64(check_blk, @bitCast(size));
        try self.func.appendInst(check_blk, .{ .sub_wrap = .{ .dst = avail_vr, .lhs = limit_vr, .rhs = aligned_vr } });
        self.func.setTerm(check_blk, .{ .branch_cmp = .{
            .cond = .ge_u,
            .lhs = avail_vr,
            .rhs = size_vr,
            .if_true = fast_blk,
            .if_false = cold_blk,
        } });

        // Fast path: advance cursor and yield `aligned_vr`.
        const next_cursor = self.func.newVReg();
        const fast_size_vr = try self.emitConstI64(fast_blk, @bitCast(size));
        try self.func.appendInst(fast_blk, .{ .add_wrap = .{ .dst = next_cursor, .lhs = aligned_vr, .rhs = fast_size_vr } });
        try self.func.appendInst(fast_blk, .{ .store_mem = .{ .base = arena_ptr, .offset_bytes = 0, .value = next_cursor, .kind = .u64 } });
        try self.func.appendInst(fast_blk, .{ .mov = .{ .dst = dst, .src = aligned_vr } });
        self.func.setTerm(fast_blk, .{ .jump = join_blk });

        // Cold path: grow slab via `roc_builtins_scoped_arena_alloc`.
        const cold_size_vr = try self.emitConstI64(cold_blk, @bitCast(size));
        const cold_align_vr = try self.emitConstI64(cold_blk, @bitCast(align_eff));
        try self.emitCallBuiltin(cold_blk, .scoped_arena_alloc, &.{ arena_ptr, cold_size_vr, cold_align_vr }, &.{dst});
        self.func.setTerm(cold_blk, .{ .jump = join_blk });

        block_ptr.* = join_blk;
    }

    fn updateModeImm(unique_args: u64) i64 {
        return @backingInt(if ((unique_args & 1) != 0) builtins.utils.UpdateMode.InPlace else builtins.utils.UpdateMode.Immutable);
    }

    const wy_primes = [5]u64{
        0xa0761d6478bd642f,
        0xe7037ed1a0b428db,
        0x8ebc6af09c88c6e3,
        0x589965cc75374cc3,
        0x1d8e4e27c47d124f,
    };

    fn emitWyMum(self: *Builder, block: MachIR.BlockId, a: MachIR.VReg, b: MachIR.VReg) Allocator.Error!MachIR.VReg {
        const lo = self.func.newVReg();
        const hi = self.func.newVReg();
        const out = self.func.newVReg();
        try self.func.appendInst(block, .{ .mul_wrap = .{ .dst = lo, .lhs = a, .rhs = b } });
        try self.func.appendInst(block, .{ .umulh = .{ .dst = hi, .lhs = a, .rhs = b } });
        try self.func.appendInst(block, .{ .bit_xor = .{ .dst = out, .lhs = lo, .rhs = hi } });
        return out;
    }

    /// Inline exact `builtins.hash.hasher_finish(seed)` (Z3 #41): 9-byte framed WyHash.
    fn emitWyHashFinish(self: *Builder, block: MachIR.BlockId, seed: MachIR.VReg, dst: MachIR.VReg) Allocator.Error!void {
        const a0_p0 = try self.emitConstI64(block, @bitCast((@as(u64, 0xFF) << 32) ^ wy_primes[0]));
        const p1 = try self.emitConstI64(block, @bitCast(wy_primes[1]));
        const p4 = try self.emitConstI64(block, @bitCast(wy_primes[4]));
        const nine = try self.emitConstI64(block, 9);
        const xa = self.func.newVReg();
        const xb = self.func.newVReg();
        try self.func.appendInst(block, .{ .bit_xor = .{ .dst = xa, .lhs = seed, .rhs = a0_p0 } });
        try self.func.appendInst(block, .{ .bit_xor = .{ .dst = xb, .lhs = seed, .rhs = p1 } });
        const s1 = try self.emitWyMum(block, xa, xb);
        const s2 = self.func.newVReg();
        try self.func.appendInst(block, .{ .bit_xor = .{ .dst = s2, .lhs = s1, .rhs = nine } });
        const lo = self.func.newVReg();
        const hi = self.func.newVReg();
        try self.func.appendInst(block, .{ .mul_wrap = .{ .dst = lo, .lhs = s2, .rhs = p4 } });
        try self.func.appendInst(block, .{ .umulh = .{ .dst = hi, .lhs = s2, .rhs = p4 } });
        try self.func.appendInst(block, .{ .bit_xor = .{ .dst = dst, .lhs = lo, .rhs = hi } });
    }

    /// Inline exact `builtins.hash.hasher_write_u64(seed, domain, value, width)` (Z3 #41)
    /// for compile-time `domain` and `width` in `{1, 2, 4, 8}`.
    fn emitWyHashWriteU64(
        self: *Builder,
        block: MachIR.BlockId,
        seed: MachIR.VReg,
        domain: u8,
        val: MachIR.VReg,
        width: u8,
        dst: MachIR.VReg,
    ) Allocator.Error!void {
        const a0_const: u64 = (@as(u64, domain) | (@as(u64, width) << 8)) << 32;
        const a0_p0 = try self.emitConstI64(block, @bitCast(a0_const ^ wy_primes[0]));
        const p1 = try self.emitConstI64(block, @bitCast(wy_primes[1]));
        const p4 = try self.emitConstI64(block, @bitCast(wy_primes[4]));
        const xa0 = self.func.newVReg();
        try self.func.appendInst(block, .{ .bit_xor = .{ .dst = xa0, .lhs = seed, .rhs = a0_p0 } });

        const b0 = blk_b0: {
            if (width == 1) {
                const v8 = self.func.newVReg();
                const out = self.func.newVReg();
                try self.func.appendInst(block, .{ .bit_and_imm = .{ .dst = v8, .lhs = val, .imm = 0xFF } });
                try self.func.appendInst(block, .{ .shl_imm = .{ .dst = out, .lhs = v8, .shift = 8 } });
                break :blk_b0 out;
            } else if (width == 2) {
                const lo = self.func.newVReg();
                const lo_sh = self.func.newVReg();
                const hi_sh = self.func.newVReg();
                const hi = self.func.newVReg();
                const out = self.func.newVReg();
                try self.func.appendInst(block, .{ .bit_and_imm = .{ .dst = lo, .lhs = val, .imm = 0xFF } });
                try self.func.appendInst(block, .{ .shl_imm = .{ .dst = lo_sh, .lhs = lo, .shift = 16 } });
                try self.func.appendInst(block, .{ .lsr_imm = .{ .dst = hi_sh, .lhs = val, .shift = 8 } });
                try self.func.appendInst(block, .{ .bit_and_imm = .{ .dst = hi, .lhs = hi_sh, .imm = 0xFF } });
                try self.func.appendInst(block, .{ .bit_or = .{ .dst = out, .lhs = lo_sh, .rhs = hi } });
                break :blk_b0 out;
            } else if (width == 4) {
                const lo = self.func.newVReg();
                const lo_sh = self.func.newVReg();
                const hi_sh = self.func.newVReg();
                const hi = self.func.newVReg();
                const out = self.func.newVReg();
                try self.func.appendInst(block, .{ .bit_and_imm = .{ .dst = lo, .lhs = val, .imm = 0xFFFFFF } });
                try self.func.appendInst(block, .{ .shl_imm = .{ .dst = lo_sh, .lhs = lo, .shift = 16 } });
                try self.func.appendInst(block, .{ .lsr_imm = .{ .dst = hi_sh, .lhs = val, .shift = 24 } });
                try self.func.appendInst(block, .{ .bit_and_imm = .{ .dst = hi, .lhs = hi_sh, .imm = 0xFF } });
                try self.func.appendInst(block, .{ .bit_or = .{ .dst = out, .lhs = lo_sh, .rhs = hi } });
                break :blk_b0 out;
            } else {
                std.debug.assert(width == 8);
                const lo = self.func.newVReg();
                const lo_sh = self.func.newVReg();
                const hi_sh = self.func.newVReg();
                const hi = self.func.newVReg();
                const out = self.func.newVReg();
                try self.func.appendInst(block, .{ .bit_and_imm = .{ .dst = lo, .lhs = val, .imm = 0xFFFFFF } });
                try self.func.appendInst(block, .{ .shl_imm = .{ .dst = lo_sh, .lhs = lo, .shift = 40 } });
                try self.func.appendInst(block, .{ .lsr_imm = .{ .dst = hi_sh, .lhs = val, .shift = 24 } });
                try self.func.appendInst(block, .{ .bit_and_imm = .{ .dst = hi, .lhs = hi_sh, .imm = 0xFFFF_FFFF } });
                try self.func.appendInst(block, .{ .bit_or = .{ .dst = out, .lhs = lo_sh, .rhs = hi } });
                break :blk_b0 out;
            }
        };

        const xb0_t = self.func.newVReg();
        const xb0 = self.func.newVReg();
        try self.func.appendInst(block, .{ .bit_xor = .{ .dst = xb0_t, .lhs = b0, .rhs = seed } });
        try self.func.appendInst(block, .{ .bit_xor = .{ .dst = xb0, .lhs = xb0_t, .rhs = p1 } });
        const m0 = try self.emitWyMum(block, xa0, xb0);

        const s1 = if (width == 8) blk_m1: {
            const p2 = try self.emitConstI64(block, @bitCast(wy_primes[2]));
            const p3_p4 = try self.emitConstI64(block, @bitCast(wy_primes[3] ^ wy_primes[4]));
            const a1 = self.func.newVReg();
            const xa1_t = self.func.newVReg();
            const xa1 = self.func.newVReg();
            const xb1 = self.func.newVReg();
            try self.func.appendInst(block, .{ .lsr_imm = .{ .dst = a1, .lhs = val, .shift = 56 } });
            try self.func.appendInst(block, .{ .bit_xor = .{ .dst = xa1_t, .lhs = a1, .rhs = seed } });
            try self.func.appendInst(block, .{ .bit_xor = .{ .dst = xa1, .lhs = xa1_t, .rhs = p2 } });
            try self.func.appendInst(block, .{ .bit_xor = .{ .dst = xb1, .lhs = seed, .rhs = p3_p4 } });
            const m1 = try self.emitWyMum(block, xa1, xb1);
            const xored = self.func.newVReg();
            try self.func.appendInst(block, .{ .bit_xor = .{ .dst = xored, .lhs = m0, .rhs = m1 } });
            break :blk_m1 xored;
        } else m0;

        const len_c = try self.emitConstI64(block, @as(i64, 9 + width));
        const s2 = self.func.newVReg();
        try self.func.appendInst(block, .{ .bit_xor = .{ .dst = s2, .lhs = s1, .rhs = len_c } });
        const lo = self.func.newVReg();
        const hi = self.func.newVReg();
        try self.func.appendInst(block, .{ .mul_wrap = .{ .dst = lo, .lhs = s2, .rhs = p4 } });
        try self.func.appendInst(block, .{ .umulh = .{ .dst = hi, .lhs = s2, .rhs = p4 } });
        try self.func.appendInst(block, .{ .bit_xor = .{ .dst = dst, .lhs = lo, .rhs = hi } });
    }

    fn constDecOf(self: *const Builder, local: LIR.LocalId) ?i128 {
        if (self.local_mutated.contains(local)) return null;
        return self.local_const_dec.get(local);
    }

    fn decReducedFraction(c: i128, is_div: bool) ?struct { num: u64, den: u64 } {
        if (c <= 0) return null;
        const ten18: u128 = 1_000_000_000_000_000_000;
        const cu: u128 = @intCast(c);
        const g = std.math.gcd(cu, ten18);
        const num128 = if (!is_div) cu / g else ten18 / g;
        const den128 = if (!is_div) ten18 / g else cu / g;
        if (num128 >= 1 and num128 <= 65535 and den128 >= 1 and den128 <= 65535) {
            return .{ .num = @intCast(num128), .den = @intCast(den128) };
        }
        return null;
    }

    /// Inline exact 128-bit `Dec` multiply or divide by a compile-time constant reduced
    /// fraction `num / den` (`1 <= num, den <= 65535`) on the fast path `0 <= a < 2^110`,
    /// delegating negative or huge magnitudes to the cold builtin fallback (Z3 #280).
    fn emitDecConstReducedMulDiv(
        self: *Builder,
        block_ptr: *MachIR.BlockId,
        a_lo: MachIR.VReg,
        a_hi: MachIR.VReg,
        rhs_lo: MachIR.VReg,
        rhs_hi: MachIR.VReg,
        dst_lo: MachIR.VReg,
        dst_hi: MachIR.VReg,
        num: u64,
        den: u64,
        fallback_builtin: BuiltinFn,
        swapped_mul: bool,
    ) LowerError!void {
        const block = block_ptr.*;
        const fast_blk = try self.func.newBlock(false);
        const cold_blk = try self.func.newBlock(true);
        const join_blk = try self.func.newBlock(false);

        const max_fast_hi = try self.emitConstI64(block, @as(i64, 1) << 46);
        self.func.setTerm(block, .{ .branch_cmp = .{
            .cond = .lt_u,
            .lhs = a_hi,
            .rhs = max_fast_hi,
            .if_true = fast_blk,
            .if_false = cold_blk,
        } });

        // 1. Exact 128-bit product `p = a * num` (guaranteed `< 2^126`, zero overflow!).
        var p_lo = a_lo;
        var p_hi = a_hi;
        if (num > 1) {
            const num_vr = try self.emitConstI64(fast_blk, @bitCast(num));
            const lo_p = self.func.newVReg();
            const hi_carry = self.func.newVReg();
            const hi_mul = self.func.newVReg();
            const hi_p = self.func.newVReg();
            try self.func.appendInst(fast_blk, .{ .mul_wrap = .{ .dst = lo_p, .lhs = a_lo, .rhs = num_vr } });
            try self.func.appendInst(fast_blk, .{ .umulh = .{ .dst = hi_carry, .lhs = a_lo, .rhs = num_vr } });
            try self.func.appendInst(fast_blk, .{ .mul_wrap = .{ .dst = hi_mul, .lhs = a_hi, .rhs = num_vr } });
            try self.func.appendInst(fast_blk, .{ .add_wrap = .{ .dst = hi_p, .lhs = hi_mul, .rhs = hi_carry } });
            p_lo = lo_p;
            p_hi = hi_p;
        }

        // 2. Exact right shift by `k_sh = ctz(den)`.
        const k_sh: u6 = @intCast(@ctz(den));
        const odd_d: u64 = den >> k_sh;
        var s_lo = p_lo;
        var s_hi = p_hi;
        if (k_sh > 0) {
            const lo_r = self.func.newVReg();
            const hi_l = self.func.newVReg();
            const lo_s = self.func.newVReg();
            const hi_s = self.func.newVReg();
            try self.func.appendInst(fast_blk, .{ .lsr_imm = .{ .dst = lo_r, .lhs = p_lo, .shift = k_sh } });
            try self.func.appendInst(fast_blk, .{ .shl_imm = .{ .dst = hi_l, .lhs = p_hi, .shift = @intCast(64 - @as(u7, k_sh)) } });
            try self.func.appendInst(fast_blk, .{ .bit_or = .{ .dst = lo_s, .lhs = lo_r, .rhs = hi_l } });
            try self.func.appendInst(fast_blk, .{ .lsr_imm = .{ .dst = hi_s, .lhs = p_hi, .shift = k_sh } });
            s_lo = lo_s;
            s_hi = hi_s;
        }

        // 3. Exact 128-by-odd_d division (Z3 #280): `udiv_trap` by constant `odd_d`
        //    is lowered by `MachOpt` to Granlund-Montgomery `umulh + lsr` (zero `udiv`!).
        if (odd_d == 1) {
            try self.func.appendInst(fast_blk, .{ .mov = .{ .dst = dst_lo, .src = s_lo } });
            try self.func.appendInst(fast_blk, .{ .mov = .{ .dst = dst_hi, .src = s_hi } });
        } else {
            const two64: u128 = @as(u128, 1) << 64;
            const q_b: u64 = @intCast(two64 / odd_d);
            const r_b: u64 = @intCast(two64 % odd_d);
            const d_vr = try self.emitConstI64(fast_blk, @bitCast(odd_d));
            const qb_vr = try self.emitConstI64(fast_blk, @bitCast(q_b));
            const rb_vr = try self.emitConstI64(fast_blk, @bitCast(r_b));
            const zero_vr = try self.emitConstI64(fast_blk, 0);
            const dummy_trap = try self.getOrCreateTrapBlock("Division by zero!");

            const q_hi_vr = self.func.newVReg();
            const qhi_d = self.func.newVReg();
            const r_hi_vr = self.func.newVReg();
            const adj = self.func.newVReg();
            const t0 = self.func.newVReg();
            const c_bit = self.func.newVReg();
            const c_rb = self.func.newVReg();
            const t1 = self.func.newVReg();
            const q_rem = self.func.newVReg();
            const rhi_c = self.func.newVReg();
            const q_hi_part = self.func.newVReg();
            const q_lo_vr = self.func.newVReg();

            try self.func.appendInst(fast_blk, .{ .udiv_trap = .{ .dst = q_hi_vr, .lhs = s_hi, .rhs = d_vr, .trap_block = dummy_trap } });
            try self.func.appendInst(fast_blk, .{ .mul_wrap = .{ .dst = qhi_d, .lhs = q_hi_vr, .rhs = d_vr } });
            try self.func.appendInst(fast_blk, .{ .sub_wrap = .{ .dst = r_hi_vr, .lhs = s_hi, .rhs = qhi_d } });
            try self.func.appendInst(fast_blk, .{ .mul_wrap = .{ .dst = adj, .lhs = r_hi_vr, .rhs = rb_vr } });
            try self.func.appendInst(fast_blk, .{ .add_wrap = .{ .dst = t0, .lhs = s_lo, .rhs = adj } });
            try self.func.appendInst(fast_blk, .{ .cmp = .{ .dst = c_bit, .cond = .lt_u, .lhs = t0, .rhs = s_lo } });
            try self.func.appendInst(fast_blk, .{ .select_imm = .{ .dst = c_rb, .cond = .ne, .lhs = c_bit, .imm = 0, .true_val = rb_vr, .false_val = zero_vr } });
            try self.func.appendInst(fast_blk, .{ .add_wrap = .{ .dst = t1, .lhs = t0, .rhs = c_rb } });
            try self.func.appendInst(fast_blk, .{ .udiv_trap = .{ .dst = q_rem, .lhs = t1, .rhs = d_vr, .trap_block = dummy_trap } });
            try self.func.appendInst(fast_blk, .{ .add_wrap = .{ .dst = rhi_c, .lhs = r_hi_vr, .rhs = c_bit } });
            try self.func.appendInst(fast_blk, .{ .mul_wrap = .{ .dst = q_hi_part, .lhs = rhi_c, .rhs = qb_vr } });
            try self.func.appendInst(fast_blk, .{ .add_wrap = .{ .dst = q_lo_vr, .lhs = q_hi_part, .rhs = q_rem } });
            try self.func.appendInst(fast_blk, .{ .mov = .{ .dst = dst_lo, .src = q_lo_vr } });
            try self.func.appendInst(fast_blk, .{ .mov = .{ .dst = dst_hi, .src = q_hi_vr } });
        }
        self.func.setTerm(fast_blk, .{ .jump = join_blk });

        if (swapped_mul) {
            try self.emitCallI128OutBuiltin(cold_blk, fallback_builtin, &.{ rhs_lo, rhs_hi, a_lo, a_hi }, dst_lo, dst_hi, null);
        } else {
            try self.emitCallI128OutBuiltin(cold_blk, fallback_builtin, &.{ a_lo, a_hi, rhs_lo, rhs_hi }, dst_lo, dst_hi, null);
        }
        self.func.setTerm(cold_blk, .{ .jump = join_blk });
        block_ptr.* = join_blk;
    }

    fn emitConstI64(self: *Builder, block: MachIR.BlockId, value: i64) Allocator.Error!MachIR.VReg {
        const vr = self.func.newVReg();
        try self.func.appendInst(block, .{ .const_i64 = .{ .dst = vr, .value = value } });
        return vr;
    }

    fn emitCallBuiltin(
        self: *Builder,
        block: MachIR.BlockId,
        builtin_fn: BuiltinFn,
        call_args: []const MachIR.VReg,
        call_rets: []const MachIR.VReg,
    ) LowerError!void {
        if (call_args.len > 16 or call_rets.len > 2) return error.UnsupportedStmt;
        var gpr_count: u8 = 0;
        var fpr_count: u8 = 0;
        for (call_args) |arg| {
            switch (self.func.vregClass(arg)) {
                .gpr => gpr_count += 1,
                .fpr => fpr_count += 1,
                .vec128 => unreachable, // builtin calls pass 128-bit vectors as GPR pairs
            }
        }
        if (gpr_count > self.max_c_gpr_args or fpr_count > 8) return error.UnsupportedStmt;
        var inst = MachIR.Inst{ .call_builtin = .{
            .builtin_fn = builtin_fn,
            .arg_count = @intCast(call_args.len),
            .ret_count = @intCast(call_rets.len),
        } };
        for (call_args, 0..) |arg, idx| inst.call_builtin.args[idx] = arg;
        for (call_rets, 0..) |ret, idx| inst.call_builtin.rets[idx] = ret;
        try self.func.appendInst(block, inst);
    }

    fn emitCallRuntimeSymbol(
        self: *Builder,
        block: MachIR.BlockId,
        symbol: builtins.in_process_host.Symbol,
        call_args: []const MachIR.VReg,
        call_rets: []const MachIR.VReg,
    ) LowerError!void {
        if (call_args.len > 4 or call_rets.len > 1) return error.UnsupportedStmt;
        var inst = MachIR.Inst{ .call_runtime_symbol = .{
            .symbol = symbol,
            .arg_count = @intCast(call_args.len),
            .ret_count = @intCast(call_rets.len),
        } };
        for (call_args, 0..) |arg, idx| inst.call_runtime_symbol.args[idx] = arg;
        for (call_rets, 0..) |ret, idx| inst.call_runtime_symbol.rets[idx] = ret;
        try self.func.appendInst(block, inst);
    }

    const ArgBlockPlan = struct {
        words_bytes: u32,
        pointees_bytes: u32,
        total_bytes: u32,
    };

    fn paramRegCount(self: *const Builder, layout_idx: layout_mod.Idx) u8 {
        const r = self.runtimeLayout(layout_idx);
        const sz = self.layoutByteSize(r);
        if (sz == 0) return 0;
        if (r == .str) return RocStr.word_count;
        if (is128BitLayout(r) or self.isVectorLayout(r)) return 2;
        if (self.isAggregateLayout(r)) {
            const lv = self.layouts.getLayout(r);
            if (lv.tag == .list or lv.tag == .list_of_zst) return RocList.word_count;
            if (sz <= 8) return 1;
            const regs = (sz + 7) / 8;
            if (regs > self.max_reg_args) return self.max_reg_args + 1;
            return @intCast(regs);
        }
        return 1;
    }

    fn pointeeBlockBytes(self: *const Builder, layout_idx: layout_mod.Idx) u32 {
        return std.mem.alignForward(u32, self.layoutByteSize(layout_idx), 8);
    }

    /// Mirror `LirCodeGen.computePassByPtrPlan` + `LirCodeGen.callArgBlock` identically
    /// so `MachIR` procs interoperate seamlessly with `LirCodeGen` procs in either direction.
    fn computeCallAbiPlan(
        self: *const Builder,
        arg_layouts: []const layout_mod.Idx,
        initial_reg_idx: u8,
        pass_by_ptr: []bool,
    ) ArgBlockPlan {
        std.debug.assert(arg_layouts.len == pass_by_ptr.len);
        @memset(pass_by_ptr, false);

        var reg_count: u8 = initial_reg_idx;
        for (arg_layouts, 0..) |lay, i| {
            const nr = self.paramRegCount(lay);
            if (nr == 0) continue;
            if (self.align_128bit_params and is128BitLayout(lay) and reg_count < self.max_reg_args and (reg_count % 2) != 0) {
                reg_count += 1;
            }
            if (reg_count + nr <= self.max_reg_args) {
                reg_count += nr;
            } else if (nr > 1) {
                pass_by_ptr[i] = true;
                if (reg_count + 1 <= self.max_reg_args) {
                    reg_count += 1;
                } else {
                    reg_count = self.max_reg_args;
                }
            } else {
                reg_count = self.max_reg_args;
            }
        }

        var words: u32 = 0;
        var pointees: u32 = 0;
        reg_count = initial_reg_idx;
        for (arg_layouts, 0..) |lay, i| {
            const nr = self.paramRegCount(lay);
            if (nr == 0) continue;
            const pbp = pass_by_ptr[i];
            if (pbp) pointees += self.pointeeBlockBytes(lay);
            if (!pbp and self.align_128bit_params and is128BitLayout(lay) and reg_count < self.max_reg_args and (reg_count % 2) != 0) {
                reg_count += 1;
            }
            const eff_nr: u8 = if (pbp) 1 else nr;
            if (reg_count + eff_nr <= self.max_reg_args) {
                reg_count += eff_nr;
            } else {
                words += @as(u32, eff_nr) * 8;
                reg_count = self.max_reg_args;
            }
        }

        const total = std.mem.alignForward(u32, words + pointees, 16);
        return .{
            .words_bytes = words,
            .pointees_bytes = pointees,
            .total_bytes = total,
        };
    }

    const StrMatchSource = struct {
        bytes: MachIR.VReg,
        len: MachIR.VReg,
        is_small: MachIR.VReg,
        alloc_word: MachIR.VReg,
    };

    fn emitLoadStrSourceShape(self: *Builder, block: MachIR.BlockId, source_ptr: MachIR.VReg) Allocator.Error!StrMatchSource {
        const raw_bytes = self.func.newVReg();
        const raw_len = self.func.newVReg();
        const raw_cap = self.func.newVReg();
        try self.func.appendInst(block, .{ .load_mem = .{ .dst = raw_bytes, .base = source_ptr, .offset_bytes = str_bytes_offset, .kind = .u64 } });
        try self.func.appendInst(block, .{ .load_mem = .{ .dst = raw_len, .base = source_ptr, .offset_bytes = str_len_offset, .kind = .u64 } });
        try self.func.appendInst(block, .{ .load_mem = .{ .dst = raw_cap, .base = source_ptr, .offset_bytes = str_cap_offset, .kind = .u64 } });

        const is_small = self.func.newVReg();
        const sm_len = self.func.newVReg();
        try self.func.appendInst(block, .{ .small_str_is_inline = .{ .dst = is_small, .word2 = raw_len } });
        try self.func.appendInst(block, .{ .small_str_len = .{ .dst = sm_len, .word2 = raw_len } });

        const bytes = self.func.newVReg();
        const len = self.func.newVReg();
        try self.func.appendInst(block, .{ .select_imm = .{ .dst = bytes, .cond = .ne, .lhs = is_small, .imm = 0, .true_val = source_ptr, .false_val = raw_bytes } });
        try self.func.appendInst(block, .{ .select_imm = .{ .dst = len, .cond = .ne, .lhs = is_small, .imm = 0, .true_val = sm_len, .false_val = raw_len } });

        const slice_tag = try self.emitConstI64(block, builtins.list.SEAMLESS_SLICE_TAG);
        const cap_has_tag = self.func.newVReg();
        try self.func.appendInst(block, .{ .bit_and = .{ .dst = cap_has_tag, .lhs = raw_cap, .rhs = slice_tag } });
        const tagged_bytes = self.func.newVReg();
        try self.func.appendInst(block, .{ .bit_or = .{ .dst = tagged_bytes, .lhs = raw_bytes, .rhs = slice_tag } });
        const heap_alloc = self.func.newVReg();
        try self.func.appendInst(block, .{ .select_imm = .{ .dst = heap_alloc, .cond = .ne, .lhs = cap_has_tag, .imm = 0, .true_val = raw_cap, .false_val = tagged_bytes } });
        const zero = try self.emitConstI64(block, 0);
        const alloc_word = self.func.newVReg();
        try self.func.appendInst(block, .{ .select_imm = .{ .dst = alloc_word, .cond = .ne, .lhs = is_small, .imm = 0, .true_val = zero, .false_val = heap_alloc } });

        return .{
            .bytes = bytes,
            .len = len,
            .is_small = is_small,
            .alloc_word = alloc_word,
        };
    }

    const StrByteSlice = struct {
        bytes: MachIR.VReg,
        len: MachIR.VReg,
    };

    const max_inline_str_literal_bytes: usize = 64;

    /// Returns the compile-time string literal held by `local` when `local` has
    /// exactly one definition in this procedure (an `assign_literal` or a chain
    /// of single-definition `set_local` copies of one). See design.md.
    fn strLiteralOf(self: *const Builder, local: LIR.LocalId) ?LIR.StrLiteral {
        var cur = local;
        var hops: usize = 0;
        while (hops < 8) : (hops += 1) {
            if ((self.local_def_count.get(cur) orelse 0) != 1) return null;
            if (self.local_partial_mutated.contains(cur)) return null;
            if (self.local_str_literal.get(cur)) |lit| return lit;
            if (self.local_copy_src.get(cur)) |src| {
                if (src == cur) return null;
                cur = src;
            } else {
                return null;
            }
        }
        return null;
    }

    fn emitLoadStrByteSliceForLocal(self: *Builder, block: MachIR.BlockId, local: LIR.LocalId, source_ptr: MachIR.VReg) Allocator.Error!StrByteSlice {
        if (self.cached_str_slice.get(local)) |cached| return cached;
        return self.emitLoadStrByteSlice(block, source_ptr);
    }

    fn emitLoadStrByteSlice(self: *Builder, block: MachIR.BlockId, source_ptr: MachIR.VReg) Allocator.Error!StrByteSlice {
        const raw_bytes = self.func.newVReg();
        const raw_len = self.func.newVReg();
        try self.func.appendInst(block, .{ .load_mem = .{ .dst = raw_bytes, .base = source_ptr, .offset_bytes = str_bytes_offset, .kind = .u64 } });
        try self.func.appendInst(block, .{ .load_mem = .{ .dst = raw_len, .base = source_ptr, .offset_bytes = str_len_offset, .kind = .u64 } });

        const sm_len = self.func.newVReg();
        try self.func.appendInst(block, .{ .small_str_len = .{ .dst = sm_len, .word2 = raw_len } });

        const bytes = self.func.newVReg();
        const len = self.func.newVReg();
        try self.func.appendInst(block, .{ .select_imm = .{ .dst = bytes, .cond = .lt_s, .lhs = raw_len, .imm = 0, .true_val = source_ptr, .false_val = raw_bytes } });
        try self.func.appendInst(block, .{ .select_imm = .{ .dst = len, .cond = .lt_s, .lhs = raw_len, .imm = 0, .true_val = sm_len, .false_val = raw_len } });

        return .{ .bytes = bytes, .len = len };
    }

    fn emitSubConstUsize(self: *Builder, block: MachIR.BlockId, lhs: MachIR.VReg, amount: usize) Allocator.Error!MachIR.VReg {
        if (amount == 0) return lhs;
        const out = self.func.newVReg();
        if (amount <= 4095) {
            try self.func.appendInst(block, .{ .sub_imm = .{ .dst = out, .lhs = lhs, .imm = @intCast(amount) } });
        } else {
            const amt_vr = try self.emitConstI64(block, @intCast(amount));
            try self.func.appendInst(block, .{ .sub_wrap = .{ .dst = out, .lhs = lhs, .rhs = amt_vr } });
        }
        return out;
    }

    /// Compare `len_vr` bytes at `lhs_bytes` and `rhs_bytes`, branching to
    /// `eq_blk` if identical and `ne_blk` otherwise. Uses 8-byte word chunks
    /// with an overlapping tail word for `len >= 8`, overlapping 4-byte loads
    /// for `4 <= len <= 7`, and unrolled byte checks for `1 <= len <= 3`.
    fn emitByteSlicesEqualBranch(
        self: *Builder,
        start_block: MachIR.BlockId,
        lhs_bytes: MachIR.VReg,
        rhs_bytes: MachIR.VReg,
        len_vr: MachIR.VReg,
        eq_blk: MachIR.BlockId,
        ne_blk: MachIR.BlockId,
    ) Allocator.Error!void {
        const nonempty_blk = try self.func.newBlock(false);
        self.func.setTerm(start_block, .{ .branch_nz = .{
            .cond = len_vr,
            .if_nonzero = nonempty_blk,
            .if_zero = eq_blk,
        } });

        const short_blk = try self.func.newBlock(false);
        const long_init_blk = try self.func.newBlock(false);
        self.func.setTerm(nonempty_blk, .{ .branch_cmp_imm = .{
            .cond = .lt_u,
            .lhs = len_vr,
            .imm = 8,
            .if_true = short_blk,
            .if_false = long_init_blk,
        } });

        // len >= 8: 8-byte loop + overlapping final 8-byte tail compare.
        const off_vr = self.func.newVReg();
        const limit_vr = self.func.newVReg();
        try self.func.appendInst(long_init_blk, .{ .const_i64 = .{ .dst = off_vr, .value = 0 } });
        try self.func.appendInst(long_init_blk, .{ .sub_imm = .{ .dst = limit_vr, .lhs = len_vr, .imm = 8 } });
        const word_loop_blk = try self.func.newBlock(false);
        const word_step_blk = try self.func.newBlock(false);
        const long_tail_blk = try self.func.newBlock(false);
        const long_tail_cmp_blk = try self.func.newBlock(false);
        self.func.setTerm(long_init_blk, .{ .jump = word_loop_blk });

        const lp = self.func.newVReg();
        const rp = self.func.newVReg();
        const lw = self.func.newVReg();
        const rw = self.func.newVReg();
        try self.func.appendInst(word_loop_blk, .{ .add_wrap = .{ .dst = lp, .lhs = lhs_bytes, .rhs = off_vr } });
        try self.func.appendInst(word_loop_blk, .{ .add_wrap = .{ .dst = rp, .lhs = rhs_bytes, .rhs = off_vr } });
        try self.func.appendInst(word_loop_blk, .{ .load_mem = .{ .dst = lw, .base = lp, .offset_bytes = 0, .kind = .u64 } });
        try self.func.appendInst(word_loop_blk, .{ .load_mem = .{ .dst = rw, .base = rp, .offset_bytes = 0, .kind = .u64 } });
        self.func.setTerm(word_loop_blk, .{ .branch_cmp = .{
            .cond = .ne,
            .lhs = lw,
            .rhs = rw,
            .if_true = ne_blk,
            .if_false = word_step_blk,
        } });

        try self.func.appendInst(word_step_blk, .{ .add_imm = .{ .dst = off_vr, .lhs = off_vr, .imm = 8 } });
        self.func.setTerm(word_step_blk, .{ .branch_cmp = .{
            .cond = .le_u,
            .lhs = off_vr,
            .rhs = limit_vr,
            .if_true = word_loop_blk,
            .if_false = long_tail_blk,
        } });

        self.func.setTerm(long_tail_blk, .{ .branch_cmp = .{
            .cond = .eq,
            .lhs = off_vr,
            .rhs = len_vr,
            .if_true = eq_blk,
            .if_false = long_tail_cmp_blk,
        } });

        const tlp = self.func.newVReg();
        const trp = self.func.newVReg();
        const tlw = self.func.newVReg();
        const trw = self.func.newVReg();
        try self.func.appendInst(long_tail_cmp_blk, .{ .add_wrap = .{ .dst = tlp, .lhs = lhs_bytes, .rhs = limit_vr } });
        try self.func.appendInst(long_tail_cmp_blk, .{ .add_wrap = .{ .dst = trp, .lhs = rhs_bytes, .rhs = limit_vr } });
        try self.func.appendInst(long_tail_cmp_blk, .{ .load_mem = .{ .dst = tlw, .base = tlp, .offset_bytes = 0, .kind = .u64 } });
        try self.func.appendInst(long_tail_cmp_blk, .{ .load_mem = .{ .dst = trw, .base = trp, .offset_bytes = 0, .kind = .u64 } });
        self.func.setTerm(long_tail_cmp_blk, .{ .branch_cmp = .{
            .cond = .ne,
            .lhs = tlw,
            .rhs = trw,
            .if_true = ne_blk,
            .if_false = eq_blk,
        } });

        // 1 <= len <= 7.
        const tiny_blk = try self.func.newBlock(false);
        const mid_blk = try self.func.newBlock(false);
        self.func.setTerm(short_blk, .{ .branch_cmp_imm = .{
            .cond = .lt_u,
            .lhs = len_vr,
            .imm = 4,
            .if_true = tiny_blk,
            .if_false = mid_blk,
        } });

        // 4 <= len <= 7: two overlapping u32 loads at [0..4) and [len-4..len).
        const m1 = self.func.newVReg();
        const m2 = self.func.newVReg();
        const mid_tail_blk = try self.func.newBlock(false);
        try self.func.appendInst(mid_blk, .{ .load_mem = .{ .dst = m1, .base = lhs_bytes, .offset_bytes = 0, .kind = .u32 } });
        try self.func.appendInst(mid_blk, .{ .load_mem = .{ .dst = m2, .base = rhs_bytes, .offset_bytes = 0, .kind = .u32 } });
        self.func.setTerm(mid_blk, .{ .branch_cmp = .{
            .cond = .ne,
            .lhs = m1,
            .rhs = m2,
            .if_true = ne_blk,
            .if_false = mid_tail_blk,
        } });

        const mid_off = self.func.newVReg();
        const mlp = self.func.newVReg();
        const mrp = self.func.newVReg();
        const mt1 = self.func.newVReg();
        const mt2 = self.func.newVReg();
        try self.func.appendInst(mid_tail_blk, .{ .sub_imm = .{ .dst = mid_off, .lhs = len_vr, .imm = 4 } });
        try self.func.appendInst(mid_tail_blk, .{ .add_wrap = .{ .dst = mlp, .lhs = lhs_bytes, .rhs = mid_off } });
        try self.func.appendInst(mid_tail_blk, .{ .add_wrap = .{ .dst = mrp, .lhs = rhs_bytes, .rhs = mid_off } });
        try self.func.appendInst(mid_tail_blk, .{ .load_mem = .{ .dst = mt1, .base = mlp, .offset_bytes = 0, .kind = .u32 } });
        try self.func.appendInst(mid_tail_blk, .{ .load_mem = .{ .dst = mt2, .base = mrp, .offset_bytes = 0, .kind = .u32 } });
        self.func.setTerm(mid_tail_blk, .{ .branch_cmp = .{
            .cond = .ne,
            .lhs = mt1,
            .rhs = mt2,
            .if_true = ne_blk,
            .if_false = eq_blk,
        } });

        // 1 <= len <= 3: unrolled byte comparisons.
        const b0a = self.func.newVReg();
        const b0b = self.func.newVReg();
        const tiny_chk1_blk = try self.func.newBlock(false);
        const tiny_b1_blk = try self.func.newBlock(false);
        const tiny_chk2_blk = try self.func.newBlock(false);
        const tiny_b2_blk = try self.func.newBlock(false);
        try self.func.appendInst(tiny_blk, .{ .load_mem = .{ .dst = b0a, .base = lhs_bytes, .offset_bytes = 0, .kind = .u8 } });
        try self.func.appendInst(tiny_blk, .{ .load_mem = .{ .dst = b0b, .base = rhs_bytes, .offset_bytes = 0, .kind = .u8 } });
        self.func.setTerm(tiny_blk, .{ .branch_cmp = .{
            .cond = .ne,
            .lhs = b0a,
            .rhs = b0b,
            .if_true = ne_blk,
            .if_false = tiny_chk1_blk,
        } });
        self.func.setTerm(tiny_chk1_blk, .{ .branch_cmp_imm = .{
            .cond = .eq,
            .lhs = len_vr,
            .imm = 1,
            .if_true = eq_blk,
            .if_false = tiny_b1_blk,
        } });
        const b1a = self.func.newVReg();
        const b1b = self.func.newVReg();
        try self.func.appendInst(tiny_b1_blk, .{ .load_mem = .{ .dst = b1a, .base = lhs_bytes, .offset_bytes = 1, .kind = .u8 } });
        try self.func.appendInst(tiny_b1_blk, .{ .load_mem = .{ .dst = b1b, .base = rhs_bytes, .offset_bytes = 1, .kind = .u8 } });
        self.func.setTerm(tiny_b1_blk, .{ .branch_cmp = .{
            .cond = .ne,
            .lhs = b1a,
            .rhs = b1b,
            .if_true = ne_blk,
            .if_false = tiny_chk2_blk,
        } });
        self.func.setTerm(tiny_chk2_blk, .{ .branch_cmp_imm = .{
            .cond = .eq,
            .lhs = len_vr,
            .imm = 2,
            .if_true = eq_blk,
            .if_false = tiny_b2_blk,
        } });
        const b2a = self.func.newVReg();
        const b2b = self.func.newVReg();
        try self.func.appendInst(tiny_b2_blk, .{ .load_mem = .{ .dst = b2a, .base = lhs_bytes, .offset_bytes = 2, .kind = .u8 } });
        try self.func.appendInst(tiny_b2_blk, .{ .load_mem = .{ .dst = b2b, .base = rhs_bytes, .offset_bytes = 2, .kind = .u8 } });
        self.func.setTerm(tiny_b2_blk, .{ .branch_cmp = .{
            .cond = .ne,
            .lhs = b2a,
            .rhs = b2b,
            .if_true = ne_blk,
            .if_false = eq_blk,
        } });
    }

    fn emitStrBoolJoin(
        self: *Builder,
        dst: MachIR.VReg,
        true_blk: MachIR.BlockId,
        false_blk: MachIR.BlockId,
    ) Allocator.Error!MachIR.BlockId {
        const done_blk = try self.func.newBlock(false);
        try self.func.appendInst(true_blk, .{ .const_i64 = .{ .dst = dst, .value = 1 } });
        self.func.setTerm(true_blk, .{ .jump = done_blk });
        try self.func.appendInst(false_blk, .{ .const_i64 = .{ .dst = dst, .value = 0 } });
        self.func.setTerm(false_blk, .{ .jump = done_blk });
        return done_blk;
    }

    fn emitStrIsEq(
        self: *Builder,
        start_block: MachIR.BlockId,
        dst: MachIR.VReg,
        lhs_local: LIR.LocalId,
        lhs_ptr: MachIR.VReg,
        rhs_local: LIR.LocalId,
        rhs_ptr: MachIR.VReg,
    ) Allocator.Error!MachIR.BlockId {
        // Fast path: one operand is a single-def compile-time literal (<= 64 bytes).
        const lit_pair: ?struct { other_local: LIR.LocalId, other_ptr: MachIR.VReg, bytes: []const u8 } = blk_lit: {
            if (self.strLiteralOf(rhs_local)) |lit| {
                const bytes = self.store.getStringLiteral(lit);
                if (bytes.len <= max_inline_str_literal_bytes) break :blk_lit .{ .other_local = lhs_local, .other_ptr = lhs_ptr, .bytes = bytes };
            }
            if (self.strLiteralOf(lhs_local)) |lit| {
                const bytes = self.store.getStringLiteral(lit);
                if (bytes.len <= max_inline_str_literal_bytes) break :blk_lit .{ .other_local = rhs_local, .other_ptr = rhs_ptr, .bytes = bytes };
            }
            break :blk_lit null;
        };

        if (lit_pair) |lp| {
            const slice = try self.emitLoadStrByteSliceForLocal(start_block, lp.other_local, lp.other_ptr);
            if (lp.bytes.len == 0) {
                try self.func.appendInst(start_block, .{ .cmp_imm = .{ .dst = dst, .cond = .eq, .lhs = slice.len, .imm = 0 } });
                return start_block;
            }
            const true_blk = try self.func.newBlock(false);
            const false_blk = try self.func.newBlock(false);
            const cmp_blk = try self.func.newBlock(false);
            self.func.setTerm(start_block, .{ .branch_cmp_imm = .{
                .cond = .ne,
                .lhs = slice.len,
                .imm = @intCast(lp.bytes.len),
                .if_true = false_blk,
                .if_false = cmp_blk,
            } });
            const matched_blk = try self.emitCompareLiteralBytes(cmp_blk, slice.bytes, lp.bytes, false_blk);
            self.func.setTerm(matched_blk, .{ .jump = true_blk });
            return self.emitStrBoolJoin(dst, true_blk, false_blk);
        }

        // General inline comparison of two runtime strings.
        const a = try self.emitLoadStrByteSliceForLocal(start_block, lhs_local, lhs_ptr);
        const b = try self.emitLoadStrByteSliceForLocal(start_block, rhs_local, rhs_ptr);
        const true_blk = try self.func.newBlock(false);
        const false_blk = try self.func.newBlock(false);
        const same_len_blk = try self.func.newBlock(false);
        const cmp_blk = try self.func.newBlock(false);
        self.func.setTerm(start_block, .{ .branch_cmp = .{
            .cond = .ne,
            .lhs = a.len,
            .rhs = b.len,
            .if_true = false_blk,
            .if_false = same_len_blk,
        } });
        self.func.setTerm(same_len_blk, .{ .branch_cmp = .{
            .cond = .eq,
            .lhs = a.bytes,
            .rhs = b.bytes,
            .if_true = true_blk,
            .if_false = cmp_blk,
        } });
        try self.emitByteSlicesEqualBranch(cmp_blk, a.bytes, b.bytes, a.len, true_blk, false_blk);
        return self.emitStrBoolJoin(dst, true_blk, false_blk);
    }

    fn emitStrAffixMatch(
        self: *Builder,
        start_block: MachIR.BlockId,
        dst: MachIR.VReg,
        lhs_local: LIR.LocalId,
        lhs_ptr: MachIR.VReg,
        rhs_local: LIR.LocalId,
        rhs_ptr: MachIR.VReg,
        is_suffix: bool,
    ) Allocator.Error!MachIR.BlockId {
        if (self.strLiteralOf(rhs_local)) |lit| {
            const affix = self.store.getStringLiteral(lit);
            if (affix.len == 0) {
                try self.func.appendInst(start_block, .{ .const_i64 = .{ .dst = dst, .value = 1 } });
                return start_block;
            }
            if (affix.len <= max_inline_str_literal_bytes) {
                const hay = try self.emitLoadStrByteSliceForLocal(start_block, lhs_local, lhs_ptr);
                const true_blk = try self.func.newBlock(false);
                const false_blk = try self.func.newBlock(false);
                const cmp_blk = try self.func.newBlock(false);
                self.func.setTerm(start_block, .{ .branch_cmp_imm = .{
                    .cond = .lt_u,
                    .lhs = hay.len,
                    .imm = @intCast(affix.len),
                    .if_true = false_blk,
                    .if_false = cmp_blk,
                } });
                const cmp_ptr = if (!is_suffix) hay.bytes else blk_suf: {
                    const start_off = try self.emitSubConstUsize(cmp_blk, hay.len, affix.len);
                    const p = self.func.newVReg();
                    try self.func.appendInst(cmp_blk, .{ .add_wrap = .{ .dst = p, .lhs = hay.bytes, .rhs = start_off } });
                    break :blk_suf p;
                };
                const matched_blk = try self.emitCompareLiteralBytes(cmp_blk, cmp_ptr, affix, false_blk);
                self.func.setTerm(matched_blk, .{ .jump = true_blk });
                return self.emitStrBoolJoin(dst, true_blk, false_blk);
            }
        }

        const hay = try self.emitLoadStrByteSliceForLocal(start_block, lhs_local, lhs_ptr);
        const needle = try self.emitLoadStrByteSliceForLocal(start_block, rhs_local, rhs_ptr);
        const true_blk = try self.func.newBlock(false);
        const false_blk = try self.func.newBlock(false);
        const cmp_blk = try self.func.newBlock(false);
        self.func.setTerm(start_block, .{ .branch_cmp = .{
            .cond = .lt_u,
            .lhs = hay.len,
            .rhs = needle.len,
            .if_true = false_blk,
            .if_false = cmp_blk,
        } });
        const cmp_ptr = if (!is_suffix) hay.bytes else blk_suf: {
            const start_off = self.func.newVReg();
            const p = self.func.newVReg();
            try self.func.appendInst(cmp_blk, .{ .sub_wrap = .{ .dst = start_off, .lhs = hay.len, .rhs = needle.len } });
            try self.func.appendInst(cmp_blk, .{ .add_wrap = .{ .dst = p, .lhs = hay.bytes, .rhs = start_off } });
            break :blk_suf p;
        };
        try self.emitByteSlicesEqualBranch(cmp_blk, cmp_ptr, needle.bytes, needle.len, true_blk, false_blk);
        return self.emitStrBoolJoin(dst, true_blk, false_blk);
    }

    fn emitStrDropAffix(
        self: *Builder,
        start_block: MachIR.BlockId,
        target: LIR.LocalId,
        lhs_local: LIR.LocalId,
        lhs_ptr: MachIR.VReg,
        rhs_local: LIR.LocalId,
        rhs_ptr: MachIR.VReg,
        is_suffix: bool,
    ) LowerError!MachIR.BlockId {
        const dst_ptr = try self.getOrCreateAggregateSlot(start_block, target);
        const aliased = (target == lhs_local);

        if (self.strLiteralOf(rhs_local)) |lit| {
            const affix = self.store.getStringLiteral(lit);
            if (affix.len == 0) {
                if (!aliased) {
                    try self.emitByteCopy(start_block, dst_ptr, lhs_ptr, @sizeOf(RocStr));
                }
                return start_block;
            }
            if (affix.len <= max_inline_str_literal_bytes) {
                const result_ptr = if (aliased) blk_tmp: {
                    const tmp_slot = try self.func.allocStackSlot(@sizeOf(RocStr), 8);
                    const p = self.func.newVReg();
                    try self.func.appendInst(start_block, .{ .stack_addr = .{ .dst = p, .slot_offset = tmp_slot } });
                    break :blk_tmp p;
                } else dst_ptr;

                const source = try self.emitLoadStrSourceShape(start_block, lhs_ptr);
                const no_match_blk = try self.func.newBlock(false);
                const cmp_blk = try self.func.newBlock(false);
                const done_blk = try self.func.newBlock(false);
                self.func.setTerm(start_block, .{ .branch_cmp_imm = .{
                    .cond = .lt_u,
                    .lhs = source.len,
                    .imm = @intCast(affix.len),
                    .if_true = no_match_blk,
                    .if_false = cmp_blk,
                } });

                const cmp_ptr = if (!is_suffix) source.bytes else blk_suf: {
                    const start_off = try self.emitSubConstUsize(cmp_blk, source.len, affix.len);
                    const p = self.func.newVReg();
                    try self.func.appendInst(cmp_blk, .{ .add_wrap = .{ .dst = p, .lhs = source.bytes, .rhs = start_off } });
                    break :blk_suf p;
                };
                const match_blk = try self.emitCompareLiteralBytes(cmp_blk, cmp_ptr, affix, no_match_blk);

                const new_len = try self.emitSubConstUsize(match_blk, source.len, affix.len);
                const start_vr = if (is_suffix)
                    try self.emitConstI64(match_blk, 0)
                else
                    try self.emitConstI64(match_blk, @intCast(affix.len));
                const after_cap = try self.emitStoreStrCaptureLen(match_blk, result_ptr, lhs_ptr, source, start_vr, new_len, is_suffix);
                if (aliased) {
                    try self.emitByteCopy(after_cap, dst_ptr, result_ptr, @sizeOf(RocStr));
                }
                self.func.setTerm(after_cap, .{ .jump = done_blk });

                if (!aliased) {
                    try self.emitByteCopy(no_match_blk, dst_ptr, lhs_ptr, @sizeOf(RocStr));
                }
                self.func.setTerm(no_match_blk, .{ .jump = done_blk });
                return done_blk;
            }
        }

        const result_ptr = if (aliased) blk_tmp: {
            const tmp_slot = try self.func.allocStackSlot(@sizeOf(RocStr), 8);
            const p = self.func.newVReg();
            try self.func.appendInst(start_block, .{ .stack_addr = .{ .dst = p, .slot_offset = tmp_slot } });
            break :blk_tmp p;
        } else dst_ptr;

        const source = try self.emitLoadStrSourceShape(start_block, lhs_ptr);
        const affix = try self.emitLoadStrByteSliceForLocal(start_block, rhs_local, rhs_ptr);
        const no_match_blk = try self.func.newBlock(false);
        const cmp_blk = try self.func.newBlock(false);
        const match_blk = try self.func.newBlock(false);
        const done_blk = try self.func.newBlock(false);
        self.func.setTerm(start_block, .{ .branch_cmp = .{
            .cond = .lt_u,
            .lhs = source.len,
            .rhs = affix.len,
            .if_true = no_match_blk,
            .if_false = cmp_blk,
        } });

        const cmp_ptr = if (!is_suffix) source.bytes else blk_suf: {
            const start_off = self.func.newVReg();
            const p = self.func.newVReg();
            try self.func.appendInst(cmp_blk, .{ .sub_wrap = .{ .dst = start_off, .lhs = source.len, .rhs = affix.len } });
            try self.func.appendInst(cmp_blk, .{ .add_wrap = .{ .dst = p, .lhs = source.bytes, .rhs = start_off } });
            break :blk_suf p;
        };
        try self.emitByteSlicesEqualBranch(cmp_blk, cmp_ptr, affix.bytes, affix.len, match_blk, no_match_blk);

        const new_len = self.func.newVReg();
        try self.func.appendInst(match_blk, .{ .sub_wrap = .{ .dst = new_len, .lhs = source.len, .rhs = affix.len } });
        const start_vr = if (is_suffix) try self.emitConstI64(match_blk, 0) else affix.len;
        const after_cap = try self.emitStoreStrCaptureLen(match_blk, result_ptr, lhs_ptr, source, start_vr, new_len, is_suffix);
        if (aliased) {
            try self.emitByteCopy(after_cap, dst_ptr, result_ptr, @sizeOf(RocStr));
        }
        self.func.setTerm(after_cap, .{ .jump = done_blk });

        if (!aliased) {
            try self.emitByteCopy(no_match_blk, dst_ptr, lhs_ptr, @sizeOf(RocStr));
        }
        self.func.setTerm(no_match_blk, .{ .jump = done_blk });
        return done_blk;
    }

    fn emitStrSubstringUnsafe(
        self: *Builder,
        start_block: MachIR.BlockId,
        target: LIR.LocalId,
        src_local: LIR.LocalId,
        src_ptr: MachIR.VReg,
        start_vr: MachIR.VReg,
        len_vr: MachIR.VReg,
    ) LowerError!MachIR.BlockId {
        const dst_ptr = try self.getOrCreateAggregateSlot(start_block, target);
        const aliased = (target == src_local);
        const result_ptr = if (aliased) blk_tmp: {
            const tmp_slot = try self.func.allocStackSlot(@sizeOf(RocStr), 8);
            const p = self.func.newVReg();
            try self.func.appendInst(start_block, .{ .stack_addr = .{ .dst = p, .slot_offset = tmp_slot } });
            break :blk_tmp p;
        } else dst_ptr;

        const source = try self.emitLoadStrSourceShape(start_block, src_ptr);
        const after_cap = try self.emitStoreStrCaptureLen(start_block, result_ptr, src_ptr, source, start_vr, len_vr, false);
        if (aliased) {
            try self.emitByteCopy(after_cap, dst_ptr, result_ptr, @sizeOf(RocStr));
        }
        return after_cap;
    }

    fn emitStrFromParts(
        self: *Builder,
        start_block: MachIR.BlockId,
        target: LIR.LocalId,
        args_span: LIR.LocalSpan,
    ) LowerError!MachIR.BlockId {
        const args = self.store.getLocalSpan(args_span);
        const count: usize = args.len;
        const dst_ptr = try self.getOrCreateAggregateSlot(start_block, target);

        if (count == 0) {
            const zero = try self.emitConstI64(start_block, 0);
            const empty_w2 = try self.emitConstI64(start_block, @bitCast(@as(u64, RocStr.small_str_flag) << 56));
            try self.func.appendInst(start_block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = str_bytes_offset, .value = zero, .kind = .u64 } });
            try self.func.appendInst(start_block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = str_cap_offset, .value = zero, .kind = .u64 } });
            try self.func.appendInst(start_block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = str_len_offset, .value = empty_w2, .kind = .u64 } });
            return start_block;
        }

        // Fold all-literal concatenations that fit in a small Str (<= 23 bytes)
        // into 3 constant 64-bit stores (zero calls, zero branches).
        {
            var all_lit = true;
            var const_total: usize = 0;
            for (0..count) |pi| {
                const part_local = GuardedList.at(args, pi);
                if (self.strLiteralOf(part_local)) |lit| {
                    const lb = self.store.getStringLiteral(lit);
                    const_total +|= lb.len;
                    if (const_total >= @sizeOf(RocStr)) {
                        all_lit = false;
                        break;
                    }
                } else {
                    all_lit = false;
                    break;
                }
            }
            if (all_lit) {
                var buf: [@sizeOf(RocStr)]u8 = @splat(0);
                var pos: usize = 0;
                for (0..count) |pi| {
                    const lb = self.store.getStringLiteral(self.strLiteralOf(GuardedList.at(args, pi)).?);
                    @memcpy(buf[pos..][0..lb.len], lb);
                    pos += lb.len;
                }
                buf[@sizeOf(RocStr) - 1] = RocStr.small_str_flag | @as(u8, @intCast(const_total));
                const w0 = try self.emitConstI64(start_block, @bitCast(std.mem.readInt(u64, buf[0..8], .little)));
                const w1 = try self.emitConstI64(start_block, @bitCast(std.mem.readInt(u64, buf[8..16], .little)));
                const w2 = try self.emitConstI64(start_block, @bitCast(std.mem.readInt(u64, buf[16..24], .little)));
                try self.func.appendInst(start_block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = str_bytes_offset, .value = w0, .kind = .u64 } });
                try self.func.appendInst(start_block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = str_cap_offset, .value = w1, .kind = .u64 } });
                try self.func.appendInst(start_block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = str_len_offset, .value = w2, .kind = .u64 } });
                return start_block;
            }
        }

        // For 2- and 3-part concatenations, pass part pointers directly to the
        // specialized builtins (skips copying 48B/72B of RocStr structs into a
        // stack array while keeping callers compact and branch-free).
        if (count == 2 or count == 3) {
            var aliased = false;
            var part_ptrs: [3]MachIR.VReg = undefined;
            for (0..count) |pi| {
                const part_local = GuardedList.at(args, pi);
                if (part_local == target) aliased = true;
                part_ptrs[pi] = try self.getOrCreateVReg(part_local);
            }
            const result_ptr = if (aliased) blk_tmp: {
                const tmp_slot = try self.func.allocStackSlot(@sizeOf(RocStr), 8);
                const p = self.func.newVReg();
                try self.func.appendInst(start_block, .{ .stack_addr = .{ .dst = p, .slot_offset = tmp_slot } });
                break :blk_tmp p;
            } else dst_ptr;

            if (count == 2) {
                try self.emitCallBuiltin(start_block, .str_from_parts_2, &.{ result_ptr, part_ptrs[0], part_ptrs[1] }, &.{});
            } else {
                try self.emitCallBuiltin(start_block, .str_from_parts_3, &.{ result_ptr, part_ptrs[0], part_ptrs[1], part_ptrs[2] }, &.{});
            }
            if (aliased) {
                try self.emitByteCopy(start_block, dst_ptr, result_ptr, @sizeOf(RocStr));
            }
            return start_block;
        }

        const region_bytes: u32 = @max(@as(u32, @intCast(count)) * 24, 8);
        const region_slot = try self.func.allocStackSlot(region_bytes, 8);
        const region_ptr = self.func.newVReg();
        try self.func.appendInst(start_block, .{ .stack_addr = .{ .dst = region_ptr, .slot_offset = region_slot } });
        for (0..count) |pi| {
            const part_ptr = try self.getOrCreateVReg(GuardedList.at(args, pi));
            const slot_dst = try self.emitPtrOffset(start_block, region_ptr, @intCast(pi * 24));
            try self.emitByteCopy(start_block, slot_dst, part_ptr, 24);
        }
        const cnt_vr = try self.emitConstI64(start_block, @intCast(count));
        try self.emitCallBuiltin(start_block, LowLevelBuiltins.strOp(.str_from_parts), &.{ dst_ptr, region_ptr, cnt_vr }, &.{});
        return start_block;
    }

    fn emitCompareLiteralBytes(
        self: *Builder,
        start_block: MachIR.BlockId,
        ptr_vr: MachIR.VReg,
        literal: []const u8,
        mismatch_block: MachIR.BlockId,
    ) Allocator.Error!MachIR.BlockId {
        var cur_blk = start_block;
        var offset: usize = 0;
        while (offset < literal.len) {
            const rem = literal.len - offset;
            const chunk_len: usize = if (rem >= 8) 8 else if (rem >= 4) 4 else if (rem >= 2) 2 else 1;
            const kind: MachIR.MemKind = switch (chunk_len) {
                8 => .u64,
                4 => .u32,
                2 => .u16,
                1 => .u8,
                else => unreachable, // chunk_len is 8, 4, 2, or 1 above
            };
            const loaded = self.func.newVReg();
            try self.func.appendInst(cur_blk, .{ .load_mem = .{
                .dst = loaded,
                .base = ptr_vr,
                .offset_bytes = @intCast(offset),
                .kind = kind,
            } });
            var expected: u64 = 0;
            for (literal[offset..][0..chunk_len], 0..) |byte, bi| {
                expected |= @as(u64, byte) << @intCast(bi * 8);
            }
            const next_blk = try self.func.newBlock(false);
            self.func.setTerm(cur_blk, .{ .branch_cmp_imm = .{
                .cond = .ne,
                .lhs = loaded,
                .imm = @bitCast(expected),
                .if_true = mismatch_block,
                .if_false = next_blk,
            } });
            cur_blk = next_blk;
            offset += chunk_len;
        }
        return cur_blk;
    }

    fn emitStoreStrCapture(
        self: *Builder,
        start_block: MachIR.BlockId,
        dest_ptr: MachIR.VReg,
        source: StrMatchSource,
        start_vr: MachIR.VReg,
        end_vr: MachIR.VReg,
    ) Allocator.Error!MachIR.BlockId {
        const cap_len = self.func.newVReg();
        try self.func.appendInst(start_block, .{ .sub_wrap = .{ .dst = cap_len, .lhs = end_vr, .rhs = start_vr } });
        return self.emitStoreStrCaptureLen(start_block, dest_ptr, source.bytes, source, start_vr, cap_len, false);
    }

    fn emitStoreStrCaptureLen(
        self: *Builder,
        start_block: MachIR.BlockId,
        dest_ptr: MachIR.VReg,
        source_ptr: MachIR.VReg,
        source: StrMatchSource,
        start_vr: MachIR.VReg,
        cap_len: MachIR.VReg,
        start_is_zero: bool,
    ) Allocator.Error!MachIR.BlockId {
        const small_blk = try self.func.newBlock(false);
        const heap_blk = try self.func.newBlock(false);
        const done_blk = try self.func.newBlock(false);
        self.func.setTerm(start_block, .{ .branch_nz = .{
            .cond = source.is_small,
            .if_nonzero = small_blk,
            .if_zero = heap_blk,
        } });

        // Small-string capture: when `start_is_zero`, preserve bytes[0..cap_len) by
        // copying the 24-byte slot and updating the length flag byte (matching
        // `builtins.str.substringUnsafe`); otherwise zero 24B, copy `cap_len` bytes,
        // and write flag byte `cap_len + 0x80`.
        if (start_is_zero) {
            try self.emitByteCopy(small_blk, dest_ptr, source_ptr, @sizeOf(RocStr));
            const flag_vr = self.func.newVReg();
            try self.func.appendInst(small_blk, .{ .add_imm = .{ .dst = flag_vr, .lhs = cap_len, .imm = RocStr.small_str_flag } });
            try self.func.appendInst(small_blk, .{ .store_mem = .{ .base = dest_ptr, .offset_bytes = str_flag_byte_offset, .value = flag_vr, .kind = .u8 } });
            self.func.setTerm(small_blk, .{ .jump = done_blk });
        } else {
            try self.emitZeroBytes(small_blk, dest_ptr, @sizeOf(RocStr));
            const src_cur = self.func.newVReg();
            const dst_cur = self.func.newVReg();
            const rem_vr = self.func.newVReg();
            try self.func.appendInst(small_blk, .{ .add_wrap = .{ .dst = src_cur, .lhs = source.bytes, .rhs = start_vr } });
            try self.func.appendInst(small_blk, .{ .mov = .{ .dst = dst_cur, .src = dest_ptr } });
            try self.func.appendInst(small_blk, .{ .mov = .{ .dst = rem_vr, .src = cap_len } });
            const copy_head = try self.func.newBlock(false);
            const copy_body = try self.func.newBlock(false);
            const copy_done = try self.func.newBlock(false);
            self.func.setTerm(small_blk, .{ .jump = copy_head });

            self.func.setTerm(copy_head, .{ .branch_nz = .{
                .cond = rem_vr,
                .if_nonzero = copy_body,
                .if_zero = copy_done,
            } });
            const byte_vr = self.func.newVReg();
            try self.func.appendInst(copy_body, .{ .load_mem = .{ .dst = byte_vr, .base = src_cur, .offset_bytes = 0, .kind = .u8 } });
            try self.func.appendInst(copy_body, .{ .store_mem = .{ .base = dst_cur, .offset_bytes = 0, .value = byte_vr, .kind = .u8 } });
            try self.func.appendInst(copy_body, .{ .add_imm = .{ .dst = src_cur, .lhs = src_cur, .imm = 1 } });
            try self.func.appendInst(copy_body, .{ .add_imm = .{ .dst = dst_cur, .lhs = dst_cur, .imm = 1 } });
            try self.func.appendInst(copy_body, .{ .sub_imm = .{ .dst = rem_vr, .lhs = rem_vr, .imm = 1 } });
            self.func.setTerm(copy_body, .{ .jump = copy_head });

            const flag_vr = self.func.newVReg();
            try self.func.appendInst(copy_done, .{ .add_imm = .{ .dst = flag_vr, .lhs = cap_len, .imm = RocStr.small_str_flag } });
            try self.func.appendInst(copy_done, .{ .store_mem = .{ .base = dest_ptr, .offset_bytes = str_flag_byte_offset, .value = flag_vr, .kind = .u8 } });
            self.func.setTerm(copy_done, .{ .jump = done_blk });
        }

        // Heap-string capture: seamless slice `{ bytes + start, alloc_word, cap_len }`.
        const slice_bytes = self.func.newVReg();
        try self.func.appendInst(heap_blk, .{ .add_wrap = .{ .dst = slice_bytes, .lhs = source.bytes, .rhs = start_vr } });
        try self.func.appendInst(heap_blk, .{ .store_mem = .{ .base = dest_ptr, .offset_bytes = str_bytes_offset, .value = slice_bytes, .kind = .u64 } });
        try self.func.appendInst(heap_blk, .{ .store_mem = .{ .base = dest_ptr, .offset_bytes = str_cap_offset, .value = source.alloc_word, .kind = .u64 } });
        try self.func.appendInst(heap_blk, .{ .store_mem = .{ .base = dest_ptr, .offset_bytes = str_len_offset, .value = cap_len, .kind = .u64 } });
        self.func.setTerm(heap_blk, .{ .jump = done_blk });

        return done_blk;
    }

    fn emitStrMatchArm(
        self: *Builder,
        start_block: MachIR.BlockId,
        source: StrMatchSource,
        prefix_lit: LIR.StrLiteral,
        steps_span: LIR.StrMatchStepSpan,
        end_kind: LIR.StrPatternEnd,
        miss_block: MachIR.BlockId,
    ) LowerError!MachIR.BlockId {
        var cur_blk = start_block;
        const steps = self.store.getStrMatchSteps(steps_span);

        const staged_slots = try self.allocator.alloc(?u32, steps.len);
        defer self.allocator.free(staged_slots);
        for (0..steps.len) |si| {
            staged_slots[si] = switch (GuardedList.at(steps, si).capture) {
                .discard => null,
                .view => try self.func.allocStackSlot(@sizeOf(RocStr), 8),
            };
        }

        const cursor_vr = self.func.newVReg();
        try self.func.appendInst(cur_blk, .{ .const_i64 = .{ .dst = cursor_vr, .value = 0 } });

        const prefix = self.store.getStringLiteral(prefix_lit);
        if (prefix.len > 0) {
            const avail_ok = try self.func.newBlock(false);
            self.func.setTerm(cur_blk, .{ .branch_cmp_imm = .{
                .cond = .lt_u,
                .lhs = source.len,
                .imm = @intCast(prefix.len),
                .if_true = miss_block,
                .if_false = avail_ok,
            } });
            cur_blk = try self.emitCompareLiteralBytes(avail_ok, source.bytes, prefix, miss_block);
            if (prefix.len <= 4095) {
                try self.func.appendInst(cur_blk, .{ .add_imm = .{ .dst = cursor_vr, .lhs = cursor_vr, .imm = @intCast(prefix.len) } });
            } else {
                const plen_vr = try self.emitConstI64(cur_blk, @intCast(prefix.len));
                try self.func.appendInst(cur_blk, .{ .add_wrap = .{ .dst = cursor_vr, .lhs = cursor_vr, .rhs = plen_vr } });
            }
        }

        for (0..steps.len) |si| {
            const step = GuardedList.at(steps, si);
            const cap_start = self.func.newVReg();
            try self.func.appendInst(cur_blk, .{ .mov = .{ .dst = cap_start, .src = cursor_vr } });

            const delimiter = self.store.getStringLiteral(step.delimiter);
            const is_final_tail_capture = end_kind == .tail and si + 1 == steps.len and delimiter.len == 0;
            if (is_final_tail_capture) {
                if (staged_slots[si]) |slot_off| {
                    const stage_ptr = self.func.newVReg();
                    try self.func.appendInst(cur_blk, .{ .stack_addr = .{ .dst = stage_ptr, .slot_offset = slot_off } });
                    cur_blk = try self.emitStoreStrCapture(cur_blk, stage_ptr, source, cap_start, source.len);
                }
                try self.func.appendInst(cur_blk, .{ .mov = .{ .dst = cursor_vr, .src = source.len } });
                continue;
            }

            if (delimiter.len > builtins.delimiter.max_inline_len) {
                const needle_base = self.func.newVReg();
                try self.func.appendInst(cur_blk, .{ .load_addr = .{ .dst = needle_base, .target = .{ .static_str = step.delimiter.backing } } });
                const needle_ptr = try self.emitPtrOffset(cur_blk, needle_base, @intCast(step.delimiter.offset));
                const plan = builtins.delimiter.Plan.init(delimiter);
                const dlen_vr = try self.emitConstI64(cur_blk, @intCast(delimiter.len));
                const cut_vr = try self.emitConstI64(cur_blk, @intCast(plan.cut));
                const per_vr = try self.emitConstI64(cur_blk, @intCast(plan.period));
                const found_vr = self.func.newVReg();
                try self.emitCallBuiltin(cur_blk, .str_find_delimiter, &.{ source.bytes, source.len, cursor_vr, needle_ptr, dlen_vr, cut_vr, per_vr }, &.{found_vr});
                try self.func.appendInst(cur_blk, .{ .mov = .{ .dst = cursor_vr, .src = found_vr } });
                const found_ok = try self.func.newBlock(false);
                self.func.setTerm(cur_blk, .{ .branch_cmp = .{
                    .cond = .eq,
                    .lhs = cursor_vr,
                    .rhs = source.len,
                    .if_true = miss_block,
                    .if_false = found_ok,
                } });
                cur_blk = found_ok;
            } else if (delimiter.len > 0) {
                const dlen_vr = try self.emitConstI64(cur_blk, @intCast(delimiter.len));
                const len_ok = try self.func.newBlock(false);
                self.func.setTerm(cur_blk, .{ .branch_cmp = .{
                    .cond = .lt_u,
                    .lhs = source.len,
                    .rhs = dlen_vr,
                    .if_true = miss_block,
                    .if_false = len_ok,
                } });
                const limit_vr = self.func.newVReg();
                try self.func.appendInst(len_ok, .{ .sub_wrap = .{ .dst = limit_vr, .lhs = source.len, .rhs = dlen_vr } });

                const loop_head = try self.func.newBlock(false);
                const loop_check = try self.func.newBlock(false);
                const retry_blk = try self.func.newBlock(false);
                const found_blk = try self.func.newBlock(false);
                self.func.setTerm(len_ok, .{ .jump = loop_head });

                self.func.setTerm(loop_head, .{ .branch_cmp = .{
                    .cond = .gt_u,
                    .lhs = cursor_vr,
                    .rhs = limit_vr,
                    .if_true = miss_block,
                    .if_false = loop_check,
                } });

                const cand_ptr = self.func.newVReg();
                try self.func.appendInst(loop_check, .{ .add_wrap = .{ .dst = cand_ptr, .lhs = source.bytes, .rhs = cursor_vr } });
                const first_byte = self.func.newVReg();
                try self.func.appendInst(loop_check, .{ .load_mem = .{ .dst = first_byte, .base = cand_ptr, .offset_bytes = 0, .kind = .u8 } });
                if (delimiter.len == 1) {
                    self.func.setTerm(loop_check, .{ .branch_cmp_imm = .{
                        .cond = .ne,
                        .lhs = first_byte,
                        .imm = delimiter[0],
                        .if_true = retry_blk,
                        .if_false = found_blk,
                    } });
                } else {
                    const check_rest = try self.func.newBlock(false);
                    self.func.setTerm(loop_check, .{ .branch_cmp_imm = .{
                        .cond = .ne,
                        .lhs = first_byte,
                        .imm = delimiter[0],
                        .if_true = retry_blk,
                        .if_false = check_rest,
                    } });
                    const after_cmp = try self.emitCompareLiteralBytes(check_rest, cand_ptr, delimiter, retry_blk);
                    self.func.setTerm(after_cmp, .{ .jump = found_blk });
                }

                try self.func.appendInst(retry_blk, .{ .add_imm = .{ .dst = cursor_vr, .lhs = cursor_vr, .imm = 1 } });
                self.func.setTerm(retry_blk, .{ .jump = loop_head });

                cur_blk = found_blk;
            }

            if (staged_slots[si]) |slot_off| {
                const stage_ptr = self.func.newVReg();
                try self.func.appendInst(cur_blk, .{ .stack_addr = .{ .dst = stage_ptr, .slot_offset = slot_off } });
                cur_blk = try self.emitStoreStrCapture(cur_blk, stage_ptr, source, cap_start, cursor_vr);
            }

            if (delimiter.len > 0) {
                if (delimiter.len <= 4095) {
                    try self.func.appendInst(cur_blk, .{ .add_imm = .{ .dst = cursor_vr, .lhs = cursor_vr, .imm = @intCast(delimiter.len) } });
                } else {
                    const adv_vr = try self.emitConstI64(cur_blk, @intCast(delimiter.len));
                    try self.func.appendInst(cur_blk, .{ .add_wrap = .{ .dst = cursor_vr, .lhs = cursor_vr, .rhs = adv_vr } });
                }
            }
        }

        switch (end_kind) {
            .exact => {
                const exact_ok = try self.func.newBlock(false);
                self.func.setTerm(cur_blk, .{ .branch_cmp = .{
                    .cond = .ne,
                    .lhs = cursor_vr,
                    .rhs = source.len,
                    .if_true = miss_block,
                    .if_false = exact_ok,
                } });
                cur_blk = exact_ok;
            },
            .tail => {},
        }

        // All delimiters and final shape check succeeded: copy staged captures into their locals.
        for (0..steps.len) |si| {
            switch (GuardedList.at(steps, si).capture) {
                .discard => {},
                .view => |local| {
                    const stage_ptr = self.func.newVReg();
                    try self.func.appendInst(cur_blk, .{ .stack_addr = .{ .dst = stage_ptr, .slot_offset = staged_slots[si].? } });
                    const dst_ptr = try self.getOrCreateAggregateSlot(cur_blk, local);
                    try self.emitByteCopy(cur_blk, dst_ptr, stage_ptr, @sizeOf(RocStr));
                },
            }
        }

        return cur_blk;
    }

    fn emitRcCallbackAddr(
        self: *Builder,
        block: MachIR.BlockId,
        op: layout_mod.RcOp,
        elem_layout_idx: ?layout_mod.Idx,
        contains_refcounted: bool,
    ) Allocator.Error!MachIR.VReg {
        if (!contains_refcounted or elem_layout_idx == null) {
            return try self.emitConstI64(block, 0);
        }
        const key = layout_mod.RcHelperKey{ .op = op, .layout_idx = elem_layout_idx.? };
        if (self.layouts.rcHelperPlan(key) == .noop) {
            return try self.emitConstI64(block, 0);
        }
        const encoded: u64 = (@as(u64, @backingInt(LIR.RcAtomicity.atomic)) << layout_mod.RcHelperKey.encoded_bits) | key.encode();
        const vr = self.func.newVReg();
        try self.func.appendInst(block, .{ .load_addr = .{ .dst = vr, .target = .{ .rc_helper = encoded } } });
        return vr;
    }

    fn materializeLocalAddr(
        self: *Builder,
        block: MachIR.BlockId,
        local: LIR.LocalId,
        layout_idx: layout_mod.Idx,
    ) LowerError!MachIR.VReg {
        const vr = try self.getOrCreateVReg(local);
        if (self.isAggregateLayout(layout_idx)) return vr;
        const sz = self.layoutByteSize(layout_idx);
        const slot_off = try self.func.allocStackSlot(@max(sz, 8), 8);
        const ptr = self.func.newVReg();
        try self.func.appendInst(block, .{ .stack_addr = .{ .dst = ptr, .slot_offset = slot_off } });
        if (is128BitLayout(layout_idx)) {
            const hi = try self.getOrCreateVRegHi(local);
            try self.func.appendInst(block, .{ .store_mem = .{ .base = ptr, .offset_bytes = 0, .value = vr, .kind = .u64 } });
            try self.func.appendInst(block, .{ .store_mem = .{ .base = ptr, .offset_bytes = 8, .value = hi, .kind = .u64 } });
        } else if (self.isVectorLayout(layout_idx)) {
            try self.func.appendInst(block, .{ .vstore128 = .{ .base = ptr, .offset_bytes = 0, .value = vr } });
        } else if (self.memKindForLayout(layout_idx)) |mk| {
            try self.func.appendInst(block, .{ .store_mem = .{ .base = ptr, .offset_bytes = 0, .value = vr, .kind = mk } });
        } else {
            return error.UnsupportedStmt;
        }
        return ptr;
    }

    fn loadStrWords(self: *Builder, block: MachIR.BlockId, ptr: MachIR.VReg) Allocator.Error![3]MachIR.VReg {
        const w0 = self.func.newVReg();
        const w1 = self.func.newVReg();
        const w2 = self.func.newVReg();
        try self.func.appendInst(block, .{ .load_mem = .{ .dst = w0, .base = ptr, .offset_bytes = str_bytes_offset, .kind = .u64 } });
        try self.func.appendInst(block, .{ .load_mem = .{ .dst = w1, .base = ptr, .offset_bytes = str_len_offset, .kind = .u64 } });
        try self.func.appendInst(block, .{ .load_mem = .{ .dst = w2, .base = ptr, .offset_bytes = str_cap_offset, .kind = .u64 } });
        return .{ w0, w1, w2 };
    }

    fn loadListWords(self: *Builder, block: MachIR.BlockId, ptr: MachIR.VReg) Allocator.Error![3]MachIR.VReg {
        const w0 = self.func.newVReg();
        const w1 = self.func.newVReg();
        const w2 = self.func.newVReg();
        try self.func.appendInst(block, .{ .load_mem = .{ .dst = w0, .base = ptr, .offset_bytes = list_bytes_offset, .kind = .u64 } });
        try self.func.appendInst(block, .{ .load_mem = .{ .dst = w1, .base = ptr, .offset_bytes = list_len_offset, .kind = .u64 } });
        try self.func.appendInst(block, .{ .load_mem = .{ .dst = w2, .base = ptr, .offset_bytes = list_cap_offset, .kind = .u64 } });
        return .{ w0, w1, w2 };
    }

    fn emitCallI128OutBuiltin(
        self: *Builder,
        block: MachIR.BlockId,
        builtin_fn: BuiltinFn,
        extra_args: []const MachIR.VReg,
        dst_lo: MachIR.VReg,
        dst_hi: MachIR.VReg,
        ret_vr: ?MachIR.VReg,
    ) LowerError!void {
        if (2 + extra_args.len > 8) return error.UnsupportedStmt;
        const slot_off = try self.func.allocStackSlot(16, 8);
        const out_lo = self.func.newVReg();
        const out_hi = self.func.newVReg();
        try self.func.appendInst(block, .{ .stack_addr = .{ .dst = out_lo, .slot_offset = slot_off } });
        try self.func.appendInst(block, .{ .stack_addr = .{ .dst = out_hi, .slot_offset = slot_off + 8 } });
        var call_args: [8]MachIR.VReg = @splat(.none);
        call_args[0] = out_lo;
        call_args[1] = out_hi;
        for (extra_args, 0..) |a, idx| call_args[2 + idx] = a;
        if (ret_vr) |rv| {
            try self.emitCallBuiltin(block, builtin_fn, call_args[0 .. 2 + extra_args.len], &.{rv});
        } else {
            try self.emitCallBuiltin(block, builtin_fn, call_args[0 .. 2 + extra_args.len], &.{});
        }
        try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst_lo, .base = out_lo, .offset_bytes = 0, .kind = .u64 } });
        try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst_hi, .base = out_hi, .offset_bytes = 0, .kind = .u64 } });
    }

    fn loadHasherSeed(self: *Builder, block: MachIR.BlockId, vr: MachIR.VReg, idx: layout_mod.Idx) Allocator.Error!MachIR.VReg {
        if (self.isAggregateLayout(idx)) {
            const seed = self.func.newVReg();
            try self.func.appendInst(block, .{ .load_mem = .{ .dst = seed, .base = vr, .offset_bytes = 0, .kind = .u64 } });
            return seed;
        }
        return vr;
    }

    fn storeHasherSeed(self: *Builder, block: MachIR.BlockId, target: LIR.LocalId, target_layout: layout_mod.Idx, seed: MachIR.VReg) Allocator.Error!void {
        if (self.isAggregateLayout(target_layout)) {
            const dst_ptr = try self.getOrCreateAggregateSlot(block, target);
            try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = 0, .value = seed, .kind = .u64 } });
        } else {
            const dst = try self.getOrCreateVReg(target);
            try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = seed } });
        }
    }

    /// Emit portable 64-bit SWAR popcount (`dst = @popCount(src)`), exact for all u64 inputs.
    fn emitPopcount64(self: *Builder, block: MachIR.BlockId, dst: MachIR.VReg, src: MachIR.VReg) Allocator.Error!void {
        const m1 = try self.emitConstI64(block, @bitCast(@as(u64, 0x5555_5555_5555_5555)));
        const m2 = try self.emitConstI64(block, @bitCast(@as(u64, 0x3333_3333_3333_3333)));
        const m4 = try self.emitConstI64(block, @bitCast(@as(u64, 0x0F0F_0F0F_0F0F_0F0F)));
        const h01 = try self.emitConstI64(block, @bitCast(@as(u64, 0x0101_0101_0101_0101)));

        const s1 = self.func.newVReg();
        const a1 = self.func.newVReg();
        const x1 = self.func.newVReg();
        try self.func.appendInst(block, .{ .lsr_imm = .{ .dst = s1, .lhs = src, .shift = 1 } });
        try self.func.appendInst(block, .{ .bit_and = .{ .dst = a1, .lhs = s1, .rhs = m1 } });
        try self.func.appendInst(block, .{ .sub_wrap = .{ .dst = x1, .lhs = src, .rhs = a1 } });

        const x1_lo = self.func.newVReg();
        const x1_hi_s = self.func.newVReg();
        const x1_hi = self.func.newVReg();
        const x2 = self.func.newVReg();
        try self.func.appendInst(block, .{ .bit_and = .{ .dst = x1_lo, .lhs = x1, .rhs = m2 } });
        try self.func.appendInst(block, .{ .lsr_imm = .{ .dst = x1_hi_s, .lhs = x1, .shift = 2 } });
        try self.func.appendInst(block, .{ .bit_and = .{ .dst = x1_hi, .lhs = x1_hi_s, .rhs = m2 } });
        try self.func.appendInst(block, .{ .add_wrap = .{ .dst = x2, .lhs = x1_lo, .rhs = x1_hi } });

        const x2_s = self.func.newVReg();
        const x2_sum = self.func.newVReg();
        const x3 = self.func.newVReg();
        try self.func.appendInst(block, .{ .lsr_imm = .{ .dst = x2_s, .lhs = x2, .shift = 4 } });
        try self.func.appendInst(block, .{ .add_wrap = .{ .dst = x2_sum, .lhs = x2, .rhs = x2_s } });
        try self.func.appendInst(block, .{ .bit_and = .{ .dst = x3, .lhs = x2_sum, .rhs = m4 } });

        const prod = self.func.newVReg();
        try self.func.appendInst(block, .{ .mul_wrap = .{ .dst = prod, .lhs = x3, .rhs = h01 } });
        try self.func.appendInst(block, .{ .lsr_imm = .{ .dst = dst, .lhs = prod, .shift = 56 } });
    }

    fn emitZstListStore(
        self: *Builder,
        block: MachIR.BlockId,
        dst_ptr: MachIR.VReg,
        len_vr: MachIR.VReg,
        cap_count_vr: MachIR.VReg,
    ) Allocator.Error!void {
        const zero = try self.emitConstI64(block, 0);
        const cap_vr = self.func.newVReg();
        try self.func.appendInst(block, .{ .shl_imm = .{ .dst = cap_vr, .lhs = cap_count_vr, .shift = RocList.capacity_shift } });
        try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = list_bytes_offset, .value = zero, .kind = .u64 } });
        try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = list_len_offset, .value = len_vr, .kind = .u64 } });
        try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = list_cap_offset, .value = cap_vr, .kind = .u64 } });
    }

    fn emitZstListKeeping(
        self: *Builder,
        block: MachIR.BlockId,
        dst_ptr: MachIR.VReg,
        src_list_ptr: MachIR.VReg,
        new_len_vr: MachIR.VReg,
    ) Allocator.Error!void {
        const old_cap_raw = self.func.newVReg();
        const old_cap = self.func.newVReg();
        const cap_count = self.func.newVReg();
        try self.func.appendInst(block, .{ .load_mem = .{ .dst = old_cap_raw, .base = src_list_ptr, .offset_bytes = list_cap_offset, .kind = .u64 } });
        try self.func.appendInst(block, .{ .lsr_imm = .{ .dst = old_cap, .lhs = old_cap_raw, .shift = RocList.capacity_shift } });
        try self.func.appendInst(block, .{ .select = .{
            .dst = cap_count,
            .cond = .gt_u,
            .lhs = old_cap,
            .rhs = new_len_vr,
            .true_val = old_cap,
            .false_val = new_len_vr,
        } });
        try self.emitZstListStore(block, dst_ptr, new_len_vr, cap_count);
    }

    fn emitZstListGrownBy(
        self: *Builder,
        block: MachIR.BlockId,
        dst_ptr: MachIR.VReg,
        src_list_ptr: MachIR.VReg,
        delta_vr: MachIR.VReg,
    ) Allocator.Error!void {
        const old_len = self.func.newVReg();
        const new_len = self.func.newVReg();
        try self.func.appendInst(block, .{ .load_mem = .{ .dst = old_len, .base = src_list_ptr, .offset_bytes = list_len_offset, .kind = .u64 } });
        try self.func.appendInst(block, .{ .add_wrap = .{ .dst = new_len, .lhs = old_len, .rhs = delta_vr } });
        try self.emitZstListKeeping(block, dst_ptr, src_list_ptr, new_len);
    }

    fn unwrapSingleFieldPayloadLayout(self: *const Builder, layout_idx: layout_mod.Idx) ?layout_mod.Idx {
        const lv = self.layouts.getLayout(layout_idx);
        if (lv.tag != .struct_) return null;
        const sdata = self.layouts.getStructData(lv.getStruct().idx);
        const fields = self.layouts.struct_fields.sliceRange(sdata.getFields());
        if (fields.len != 1) return null;
        const f = fields.get(0);
        if (f.index != 0) return null;
        return f.layout;
    }

    fn emitI128ZeroCheck(
        self: *Builder,
        block: *MachIR.BlockId,
        rhs_lo: MachIR.VReg,
        rhs_hi: MachIR.VReg,
        zero_trap: MachIR.BlockId,
    ) Allocator.Error!void {
        const any_nz = self.func.newVReg();
        try self.func.appendInst(block.*, .{ .bit_or = .{ .dst = any_nz, .lhs = rhs_lo, .rhs = rhs_hi } });
        const cont = try self.func.newBlock(false);
        self.func.setTerm(block.*, .{ .branch_nz = .{
            .cond = any_nz,
            .if_nonzero = cont,
            .if_zero = zero_trap,
        } });
        block.* = cont;
    }

    fn emitI128SignedMinNegOneFlag(
        self: *Builder,
        block: MachIR.BlockId,
        lhs_lo: MachIR.VReg,
        lhs_hi: MachIR.VReg,
        rhs_lo: MachIR.VReg,
        rhs_hi: MachIR.VReg,
    ) Allocator.Error!MachIR.VReg {
        const min_hi = try self.emitConstI64(block, std.math.minInt(i64));
        const neg1 = try self.emitConstI64(block, -1);
        const d_hi = self.func.newVReg();
        const d_rlo = self.func.newVReg();
        const d_rhi = self.func.newVReg();
        const o1 = self.func.newVReg();
        const o2 = self.func.newVReg();
        const diff_all = self.func.newVReg();
        try self.func.appendInst(block, .{ .bit_xor = .{ .dst = d_hi, .lhs = lhs_hi, .rhs = min_hi } });
        try self.func.appendInst(block, .{ .bit_xor = .{ .dst = d_rlo, .lhs = rhs_lo, .rhs = neg1 } });
        try self.func.appendInst(block, .{ .bit_xor = .{ .dst = d_rhi, .lhs = rhs_hi, .rhs = neg1 } });
        try self.func.appendInst(block, .{ .bit_or = .{ .dst = o1, .lhs = lhs_lo, .rhs = d_hi } });
        try self.func.appendInst(block, .{ .bit_or = .{ .dst = o2, .lhs = d_rlo, .rhs = d_rhi } });
        try self.func.appendInst(block, .{ .bit_or = .{ .dst = diff_all, .lhs = o1, .rhs = o2 } });
        return diff_all; // 0 iff lhs == minInt(i128) && rhs == -1
    }

    fn emitIntTryConversion(
        self: *Builder,
        block: MachIR.BlockId,
        target: LIR.LocalId,
        a0_local: LIR.LocalId,
        a0: MachIR.VReg,
        spec: numeric_conversion.Conversion,
    ) LowerError!void {
        const target_layout = self.runtimeLayout(self.store.getLocal(target).layout_idx);
        const ret_lv = self.layouts.getLayout(target_layout);
        if (ret_lv.tag != .tag_union) return error.UnsupportedStmt;
        const tu = self.layouts.getTagUnionData(ret_lv.getTagUnion().idx);
        const tu_size = tu.size.get(self.layouts.targetUsize());
        const disc_offset: u32 = tu.discriminant_offset.get(self.layouts.targetUsize());
        const payload_size: u32 = disc_offset;

        const dst_ptr = try self.getOrCreateAggregateSlot(block, target);
        try self.emitZeroBytes(block, dst_ptr, tu_size);

        const payload_vr = try self.emitConstI64(block, @intCast(payload_size));
        const disc_vr = try self.emitConstI64(block, @intCast(disc_offset));

        if (spec.src.bits() > 64) {
            const a0_hi = try self.getOrCreateVRegHi(a0_local);
            const tbits_vr = try self.emitConstI64(block, @intCast(spec.dst.bits()));
            const tsigned_vr = try self.emitConstI64(block, if (spec.dst.isSigned()) 1 else 0);
            try self.emitCallBuiltin(
                block,
                LowLevelBuiltins.intTryConvert(true, spec.src.isSigned()),
                &.{ dst_ptr, a0, a0_hi, tbits_vr, tsigned_vr, payload_vr, disc_vr },
                &.{},
            );
            return;
        }

        // Source is already canonically extended to 64 bits in MachIR VRegs.
        if (spec.src.isSigned()) {
            const min_val: i64 = if (spec.dst.isSigned()) blk: {
                if (spec.dst.bits() >= 64) break :blk std.math.minInt(i64);
                const sh: u6 = @intCast(spec.dst.bits() - 1);
                break :blk -(@as(i64, 1) << sh);
            } else 0;
            const max_val: i64 = if (spec.dst.isSigned()) blk: {
                if (spec.dst.bits() >= 64) break :blk std.math.maxInt(i64);
                const sh: u6 = @intCast(spec.dst.bits() - 1);
                break :blk (@as(i64, 1) << sh) - 1;
            } else blk: {
                if (spec.dst.bits() >= 64) break :blk std.math.maxInt(i64);
                const sh: u6 = @intCast(spec.dst.bits());
                break :blk (@as(i64, 1) << sh) - 1;
            };
            const min_vr = try self.emitConstI64(block, min_val);
            const max_vr = try self.emitConstI64(block, max_val);
            try self.emitCallBuiltin(
                block,
                LowLevelBuiltins.intTryConvert(false, true),
                &.{ dst_ptr, a0, min_vr, max_vr, payload_vr, disc_vr },
                &.{},
            );
        } else {
            const max_val: u64 = if (spec.dst.isSigned()) blk: {
                if (spec.dst.bits() >= 64) break :blk @as(u64, @bitCast(@as(i64, std.math.maxInt(i64))));
                const sh: u6 = @intCast(spec.dst.bits() - 1);
                break :blk @as(u64, @intCast((@as(i64, 1) << sh) - 1));
            } else blk: {
                if (spec.dst.bits() >= 64) break :blk std.math.maxInt(u64);
                const sh: u6 = @intCast(spec.dst.bits());
                break :blk (@as(u64, 1) << sh) - 1;
            };
            const max_vr = try self.emitConstI64(block, @bitCast(max_val));
            try self.emitCallBuiltin(
                block,
                LowLevelBuiltins.intTryConvert(false, false),
                &.{ dst_ptr, a0, max_vr, payload_vr, disc_vr },
                &.{},
            );
        }
    }

    fn emitFloatDecTryUnsafeConversion(
        self: *Builder,
        block: MachIR.BlockId,
        target: LIR.LocalId,
        a0_local: LIR.LocalId,
        a0: MachIR.VReg,
        spec: numeric_conversion.Conversion,
    ) LowerError!void {
        const target_layout = self.runtimeLayout(self.store.getLocal(target).layout_idx);
        const ret_lv = self.layouts.getLayout(target_layout);
        if (ret_lv.tag != .struct_) return error.UnsupportedStmt;
        const struct_idx = ret_lv.getStruct().idx;
        const ret_size = self.layoutByteSize(target_layout);
        const success_off = self.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, 0);
        const value_off = self.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, 1);

        const dst_ptr = try self.getOrCreateAggregateSlot(block, target);
        try self.emitZeroBytes(block, dst_ptr, ret_size);
        const succ_vr = try self.emitConstI64(block, @intCast(success_off));
        const val_off_vr = try self.emitConstI64(block, @intCast(value_off));

        switch (spec.dst.class()) {
            .int => {
                const tbits_vr = try self.emitConstI64(block, @intCast(spec.dst.bits()));
                const tsigned_vr = try self.emitConstI64(block, if (spec.dst.isSigned()) 1 else 0);
                const vsz_vr = try self.emitConstI64(block, @intCast(spec.dst.bytes()));
                if (spec.src == .dec) {
                    const a0_hi = try self.getOrCreateVRegHi(a0_local);
                    try self.emitCallBuiltin(block, .dec_to_int_try_unsafe, &.{ dst_ptr, a0, a0_hi, tbits_vr, tsigned_vr, vsz_vr, succ_vr, val_off_vr }, &.{});
                } else {
                    const bfn: BuiltinFn = if (spec.src == .f32) .f32_to_int_try_unsafe else .f64_to_int_try_unsafe;
                    try self.emitCallBuiltin(block, bfn, &.{ dst_ptr, a0, tbits_vr, tsigned_vr, vsz_vr, succ_vr, val_off_vr }, &.{});
                }
            },
            .float => {
                if (spec.src == .dec) {
                    const a0_hi = try self.getOrCreateVRegHi(a0_local);
                    try self.emitCallBuiltin(block, .dec_to_f32_try_unsafe, &.{ dst_ptr, a0, a0_hi, succ_vr, val_off_vr }, &.{});
                } else {
                    try self.emitCallBuiltin(block, .f64_to_f32_try_unsafe, &.{ dst_ptr, a0, succ_vr, val_off_vr }, &.{});
                }
            },
            .dec => {
                const a0_hi = try self.getOrCreateVRegHi(a0_local);
                const bfn: BuiltinFn = if (spec.src.isSigned()) .i128_to_dec_try_unsafe else .u128_to_dec_try_unsafe;
                try self.emitCallBuiltin(block, bfn, &.{ dst_ptr, a0, a0_hi, succ_vr, val_off_vr }, &.{});
            },
        }
    }

    fn emitNumFromStr(
        self: *Builder,
        block_ptr: *MachIR.BlockId,
        target: LIR.LocalId,
        str_ptr: MachIR.VReg,
        parse_spec: numeric_conversion.NumericParseSpec,
    ) LowerError!void {
        const block = block_ptr.*;
        const target_layout = self.runtimeLayout(self.store.getLocal(target).layout_idx);
        const ret_lv = self.layouts.getLayout(target_layout);
        if (ret_lv.tag != .tag_union) return error.UnsupportedStmt;
        const tu = self.layouts.getTagUnionData(ret_lv.getTagUnion().idx);
        const tu_size = tu.size.get(self.layouts.targetUsize());
        const disc_offset: u32 = tu.discriminant_offset.get(self.layouts.targetUsize());

        const dst_ptr = try self.getOrCreateAggregateSlot(block, target);
        const sw = try self.loadStrWords(block, str_ptr);
        const disc_vr = try self.emitConstI64(block, @intCast(disc_offset));

        switch (parse_spec) {
            .dec => {
                try self.emitZeroBytes(block, dst_ptr, tu_size);
                try self.emitCallBuiltin(block, LowLevelBuiltins.numFromStr(.dec), &.{ dst_ptr, sw[0], sw[1], sw[2], disc_vr }, &.{});
            },
            .float => |fl| {
                try self.emitZeroBytes(block, dst_ptr, tu_size);
                const w_vr = try self.emitConstI64(block, @intCast(fl.width_bytes));
                try self.emitCallBuiltin(block, LowLevelBuiltins.numFromStr(.float), &.{ dst_ptr, sw[0], sw[1], sw[2], w_vr, disc_vr }, &.{});
            },
            .int => |iv| {
                // Z3 #281 + #291: Inline 1..18-digit ASCII decimal fast path for 64-bit `i64`/`u64`
                // (`10^18 - 1 < 2^63 - 1`, so zero overflow possible). For 1..8-byte small strings,
                // parse directly from `sw[0]` in registers without touching `str_ptr` (Z3 #291);
                // 9..18-byte small strings and 1..18-byte big strings use the byte-load loop;
                // cold fallback handles signs, 19+ digits, underscores, prefixes, and invalid inputs
                // bit-identically. Note: `loadStrWords` returns `(bytes, length, cap)`, so `sw[1]`
                // is the `length` word carrying `SMALL_STR_BIT` and small length in bits 56..63.
                if (iv.width_bytes == 8 and tu_size <= 24) {
                    const is_small = self.func.newVReg();
                    try self.func.appendInst(block, .{ .small_str_is_inline = .{ .dst = is_small, .word2 = sw[1] } });

                    const small_chk = try self.func.newBlock(false);
                    const reg_init = try self.func.newBlock(false);
                    const reg_peel_ok = try self.func.newBlock(false);
                    const reg_loop_init = try self.func.newBlock(false);
                    const reg_body = try self.func.newBlock(false);
                    const reg_ok = try self.func.newBlock(false);
                    const small_mem_chk = try self.func.newBlock(false);
                    const small_mem_init = try self.func.newBlock(false);
                    const big_chk = try self.func.newBlock(false);
                    const big_mem_init = try self.func.newBlock(false);
                    const mem_init = try self.func.newBlock(false);
                    const loop_body = try self.func.newBlock(false);
                    const digit_ok = try self.func.newBlock(false);
                    const fast_done = try self.func.newBlock(false);
                    const cold_blk = try self.func.newBlock(true);
                    const join_blk = try self.func.newBlock(false);

                    const acc_vr = self.func.newVReg();
                    const len_vr = self.func.newVReg();
                    const data_ptr = self.func.newVReg();

                    self.func.setTerm(block, .{ .branch_nz = .{
                        .cond = is_small,
                        .if_nonzero = small_chk,
                        .if_zero = big_chk,
                    } });

                    // Small string path: `1 <= small_len <= 8` stays register-only (`sw[0]`).
                    const small_len = self.func.newVReg();
                    const sm_m1 = self.func.newVReg();
                    try self.func.appendInst(small_chk, .{ .small_str_len = .{ .dst = small_len, .word2 = sw[1] } });
                    try self.func.appendInst(small_chk, .{ .sub_imm = .{ .dst = sm_m1, .lhs = small_len, .imm = 1 } });
                    self.func.setTerm(small_chk, .{ .branch_cmp_imm = .{
                        .cond = .lt_u,
                        .lhs = sm_m1,
                        .imm = 8,
                        .if_true = reg_init,
                        .if_false = small_mem_chk,
                    } });

                    // Peel iteration 0 of 1..8-byte small string path (Z3 #326): avoids `acc = 0` +
                    // `0 * 10 + d0` multiply-add on every call and exits immediately for 1-digit ints.
                    const cur_w = self.func.newVReg();
                    const rem_vr = self.func.newVReg();
                    const r0_byte = self.func.newVReg();
                    const r0_digit = self.func.newVReg();
                    try self.func.appendInst(reg_init, .{ .bit_and_imm = .{ .dst = r0_byte, .lhs = sw[0], .imm = 0xFF } });
                    try self.func.appendInst(reg_init, .{ .sub_imm = .{ .dst = r0_digit, .lhs = r0_byte, .imm = '0' } });
                    self.func.setTerm(reg_init, .{ .branch_cmp_imm = .{
                        .cond = .lt_u,
                        .lhs = r0_digit,
                        .imm = 10,
                        .if_true = reg_peel_ok,
                        .if_false = cold_blk,
                    } });

                    const reg_peel1_done = try self.func.newBlock(false);
                    const reg_peel2_chk = try self.func.newBlock(false);
                    const reg_peel2_ok = try self.func.newBlock(false);
                    self.func.setTerm(reg_peel_ok, .{ .branch_nz = .{
                        .cond = sm_m1,
                        .if_nonzero = reg_peel2_chk,
                        .if_zero = reg_peel1_done,
                    } });
                    try self.func.appendInst(reg_peel1_done, .{ .mov = .{ .dst = acc_vr, .src = r0_digit } });
                    self.func.setTerm(reg_peel1_done, .{ .jump = fast_done });

                    // Peel iteration 1 (2-digit fast path; Z3 #343(c) & #344(b,c)): exits straight to `fast_done`
                    // on 2-digit strings with zero loop setup/branch, and saves 1 iteration on 3..8-digit strings.
                    const r1_shifted = self.func.newVReg();
                    const r1_byte = self.func.newVReg();
                    const r1_digit = self.func.newVReg();
                    try self.func.appendInst(reg_peel2_chk, .{ .lsr_imm = .{ .dst = r1_shifted, .lhs = sw[0], .shift = 8 } });
                    try self.func.appendInst(reg_peel2_chk, .{ .bit_and_imm = .{ .dst = r1_byte, .lhs = r1_shifted, .imm = 0xFF } });
                    try self.func.appendInst(reg_peel2_chk, .{ .sub_imm = .{ .dst = r1_digit, .lhs = r1_byte, .imm = '0' } });
                    self.func.setTerm(reg_peel2_chk, .{ .branch_cmp_imm = .{
                        .cond = .lt_u,
                        .lhs = r1_digit,
                        .imm = 10,
                        .if_true = reg_peel2_ok,
                        .if_false = cold_blk,
                    } });

                    const r1_acc5 = self.func.newVReg();
                    const r1_acc = self.func.newVReg();
                    try self.func.appendInst(reg_peel2_ok, .{ .add_shl_imm = .{ .dst = r1_acc5, .lhs = r0_digit, .rhs = r0_digit, .shift = 2 } });
                    try self.func.appendInst(reg_peel2_ok, .{ .add_shl_imm = .{ .dst = r1_acc, .lhs = r1_digit, .rhs = r1_acc5, .shift = 1 } });
                    try self.func.appendInst(reg_peel2_ok, .{ .mov = .{ .dst = acc_vr, .src = r1_acc } });
                    self.func.setTerm(reg_peel2_ok, .{ .branch_cmp_imm = .{
                        .cond = .eq,
                        .lhs = sm_m1,
                        .imm = 1,
                        .if_true = fast_done,
                        .if_false = reg_loop_init,
                    } });

                    try self.func.appendInst(reg_loop_init, .{ .lsr_imm = .{ .dst = cur_w, .lhs = sw[0], .shift = 16 } });
                    try self.func.appendInst(reg_loop_init, .{ .sub_imm = .{ .dst = rem_vr, .lhs = sm_m1, .imm = 1 } });
                    self.func.setTerm(reg_loop_init, .{ .jump = reg_body });

                    const r_byte = self.func.newVReg();
                    const r_digit = self.func.newVReg();
                    try self.func.appendInst(reg_body, .{ .bit_and_imm = .{ .dst = r_byte, .lhs = cur_w, .imm = 0xFF } });
                    try self.func.appendInst(reg_body, .{ .sub_imm = .{ .dst = r_digit, .lhs = r_byte, .imm = '0' } });
                    self.func.setTerm(reg_body, .{ .branch_cmp_imm = .{
                        .cond = .lt_u,
                        .lhs = r_digit,
                        .imm = 10,
                        .if_true = reg_ok,
                        .if_false = cold_blk,
                    } });

                    const r_acc5 = self.func.newVReg();
                    const r_acc_next = self.func.newVReg();
                    const r_w_next = self.func.newVReg();
                    const r_rem_next = self.func.newVReg();
                    try self.func.appendInst(reg_ok, .{ .add_shl_imm = .{ .dst = r_acc5, .lhs = acc_vr, .rhs = acc_vr, .shift = 2 } });
                    try self.func.appendInst(reg_ok, .{ .add_shl_imm = .{ .dst = r_acc_next, .lhs = r_digit, .rhs = r_acc5, .shift = 1 } });
                    try self.func.appendInst(reg_ok, .{ .lsr_imm = .{ .dst = r_w_next, .lhs = cur_w, .shift = 8 } });
                    try self.func.appendInst(reg_ok, .{ .sub_imm = .{ .dst = r_rem_next, .lhs = rem_vr, .imm = 1 } });
                    try self.func.appendInst(reg_ok, .{ .mov = .{ .dst = acc_vr, .src = r_acc_next } });
                    try self.func.appendInst(reg_ok, .{ .mov = .{ .dst = cur_w, .src = r_w_next } });
                    try self.func.appendInst(reg_ok, .{ .mov = .{ .dst = rem_vr, .src = r_rem_next } });
                    self.func.setTerm(reg_ok, .{ .branch_nz = .{
                        .cond = r_rem_next,
                        .if_nonzero = reg_body,
                        .if_zero = fast_done,
                    } });

                    // 9..18-byte small string path: spill words locally so `str_ptr` does not escape
                    // on the hot 1..8-byte register-only path (Z3 #291).
                    self.func.setTerm(small_mem_chk, .{ .branch_cmp_imm = .{
                        .cond = .lt_u,
                        .lhs = sm_m1,
                        .imm = 18,
                        .if_true = small_mem_init,
                        .if_false = cold_blk,
                    } });
                    const sm_spill_slot = try self.func.allocStackSlot(24, 8);
                    const sm_spill_ptr = self.func.newVReg();
                    try self.func.appendInst(small_mem_init, .{ .stack_addr = .{ .dst = sm_spill_ptr, .slot_offset = sm_spill_slot } });
                    try self.func.appendInst(small_mem_init, .{ .store_mem = .{ .base = sm_spill_ptr, .offset_bytes = str_bytes_offset, .value = sw[0], .kind = .u64 } });
                    try self.func.appendInst(small_mem_init, .{ .store_mem = .{ .base = sm_spill_ptr, .offset_bytes = str_cap_offset, .value = sw[2], .kind = .u64 } });
                    try self.func.appendInst(small_mem_init, .{ .store_mem = .{ .base = sm_spill_ptr, .offset_bytes = str_len_offset, .value = sw[1], .kind = .u64 } });
                    try self.func.appendInst(small_mem_init, .{ .mov = .{ .dst = len_vr, .src = small_len } });
                    try self.func.appendInst(small_mem_init, .{ .mov = .{ .dst = data_ptr, .src = sm_spill_ptr } });
                    self.func.setTerm(small_mem_init, .{ .jump = mem_init });

                    // Big string path (`is_small == 0`, so bit 63 of `sw[1]` is 0 and `sw[1]` is exact length).
                    const big_m1 = self.func.newVReg();
                    try self.func.appendInst(big_chk, .{ .sub_imm = .{ .dst = big_m1, .lhs = sw[1], .imm = 1 } });
                    self.func.setTerm(big_chk, .{ .branch_cmp_imm = .{
                        .cond = .lt_u,
                        .lhs = big_m1,
                        .imm = 18,
                        .if_true = big_mem_init,
                        .if_false = cold_blk,
                    } });
                    try self.func.appendInst(big_mem_init, .{ .mov = .{ .dst = len_vr, .src = sw[1] } });
                    try self.func.appendInst(big_mem_init, .{ .mov = .{ .dst = data_ptr, .src = sw[0] } });
                    self.func.setTerm(big_mem_init, .{ .jump = mem_init });

                    const idx_vr = self.func.newVReg();
                    try self.func.appendInst(mem_init, .{ .const_i64 = .{ .dst = idx_vr, .value = 0 } });
                    try self.func.appendInst(mem_init, .{ .const_i64 = .{ .dst = acc_vr, .value = 0 } });
                    self.func.setTerm(mem_init, .{ .jump = loop_body });

                    const byte_vr = self.func.newVReg();
                    const digit_vr = self.func.newVReg();
                    try self.func.appendInst(loop_body, .{ .load_mem_idx = .{ .dst = byte_vr, .base = data_ptr, .index = idx_vr, .scale = 0, .kind = .u8 } });
                    try self.func.appendInst(loop_body, .{ .sub_imm = .{ .dst = digit_vr, .lhs = byte_vr, .imm = '0' } });
                    self.func.setTerm(loop_body, .{ .branch_cmp_imm = .{
                        .cond = .lt_u,
                        .lhs = digit_vr,
                        .imm = 10,
                        .if_true = digit_ok,
                        .if_false = cold_blk,
                    } });

                    const acc5 = self.func.newVReg();
                    const acc_next = self.func.newVReg();
                    const idx_next = self.func.newVReg();
                    try self.func.appendInst(digit_ok, .{ .add_shl_imm = .{ .dst = acc5, .lhs = acc_vr, .rhs = acc_vr, .shift = 2 } });
                    try self.func.appendInst(digit_ok, .{ .add_shl_imm = .{ .dst = acc_next, .lhs = digit_vr, .rhs = acc5, .shift = 1 } });
                    try self.func.appendInst(digit_ok, .{ .add_imm = .{ .dst = idx_next, .lhs = idx_vr, .imm = 1 } });
                    try self.func.appendInst(digit_ok, .{ .mov = .{ .dst = acc_vr, .src = acc_next } });
                    try self.func.appendInst(digit_ok, .{ .mov = .{ .dst = idx_vr, .src = idx_next } });
                    self.func.setTerm(digit_ok, .{ .branch_cmp = .{
                        .cond = .lt_u,
                        .lhs = idx_next,
                        .rhs = len_vr,
                        .if_true = loop_body,
                        .if_false = fast_done,
                    } });

                    const ok_tag = try self.emitConstI64(fast_done, 1);
                    try self.func.appendInst(fast_done, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = 0, .value = acc_vr, .kind = .u64 } });
                    try self.func.appendInst(fast_done, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = @intCast(disc_offset), .value = ok_tag, .kind = .u8 } });
                    self.func.setTerm(fast_done, .{ .jump = join_blk });

                    // Isolate the cold builtin call's `stack_addr` into a dedicated scratch slot so
                    // `dst_ptr` stays non-escaping on the hot inline fast path (allowing SROA / byte-range DSE).
                    const cold_out_slot = try self.func.allocStackSlot(tu_size, 8);
                    const cold_out_ptr = self.func.newVReg();
                    try self.func.appendInst(cold_blk, .{ .stack_addr = .{ .dst = cold_out_ptr, .slot_offset = cold_out_slot } });
                    try self.emitZeroBytes(cold_blk, cold_out_ptr, tu_size);
                    const w_vr = try self.emitConstI64(cold_blk, @intCast(iv.width_bytes));
                    const s_vr = try self.emitConstI64(cold_blk, if (iv.signed) 1 else 0);
                    try self.emitCallBuiltin(cold_blk, LowLevelBuiltins.numFromStr(.int), &.{ cold_out_ptr, sw[0], sw[1], sw[2], w_vr, s_vr, disc_vr }, &.{});
                    const cold_val = self.func.newVReg();
                    const cold_tag = self.func.newVReg();
                    try self.func.appendInst(cold_blk, .{ .load_mem = .{ .dst = cold_val, .base = cold_out_ptr, .offset_bytes = 0, .kind = .u64 } });
                    try self.func.appendInst(cold_blk, .{ .load_mem = .{ .dst = cold_tag, .base = cold_out_ptr, .offset_bytes = @intCast(disc_offset), .kind = .u8 } });
                    try self.func.appendInst(cold_blk, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = 0, .value = cold_val, .kind = .u64 } });
                    try self.func.appendInst(cold_blk, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = @intCast(disc_offset), .value = cold_tag, .kind = .u8 } });
                    self.func.setTerm(cold_blk, .{ .jump = join_blk });

                    block_ptr.* = join_blk;
                } else {
                    try self.emitZeroBytes(block, dst_ptr, tu_size);
                    const w_vr = try self.emitConstI64(block, @intCast(iv.width_bytes));
                    const s_vr = try self.emitConstI64(block, if (iv.signed) 1 else 0);
                    try self.emitCallBuiltin(block, LowLevelBuiltins.numFromStr(.int), &.{ dst_ptr, sw[0], sw[1], sw[2], w_vr, s_vr, disc_vr }, &.{});
                }
            },
        }
    }

    fn emitNumFromStrPrefix(
        self: *Builder,
        block: MachIR.BlockId,
        target: LIR.LocalId,
        src_ptr: MachIR.VReg,
        spec: numeric_conversion.NumericPrefixParseSpec,
    ) LowerError!void {
        const target_layout = self.runtimeLayout(self.store.getLocal(target).layout_idx);
        const ret_lv = self.layouts.getLayout(target_layout);
        if (ret_lv.tag != .struct_) return error.UnsupportedStmt;
        const rec_idx = ret_lv.getStruct().idx;
        const rec_size = self.layoutByteSize(target_layout);

        const dst_ptr = try self.getOrCreateAggregateSlot(block, target);
        try self.emitZeroBytes(block, dst_ptr, rec_size);

        const Layout = builtins.dev_wrappers.NumPrefixParseLayout;
        const layout_slot = try self.func.allocStackSlot(@sizeOf(Layout), 8);
        const layout_ptr = self.func.newVReg();
        try self.func.appendInst(block, .{ .stack_addr = .{ .dst = layout_ptr, .slot_offset = layout_slot } });
        const f0 = try self.emitConstI64(block, @intCast(self.layouts.getStructFieldOffsetByOriginalIndex(rec_idx, 0)));
        const f1 = try self.emitConstI64(block, @intCast(self.layouts.getStructFieldOffsetByOriginalIndex(rec_idx, 1)));
        const f2 = try self.emitConstI64(block, @intCast(self.layouts.getStructFieldOffsetByOriginalIndex(rec_idx, 2)));
        try self.func.appendInst(block, .{ .store_mem = .{ .base = layout_ptr, .offset_bytes = @offsetOf(Layout, "err_offset"), .value = f0, .kind = .u32 } });
        try self.func.appendInst(block, .{ .store_mem = .{ .base = layout_ptr, .offset_bytes = @offsetOf(Layout, "rest_offset"), .value = f1, .kind = .u32 } });
        try self.func.appendInst(block, .{ .store_mem = .{ .base = layout_ptr, .offset_bytes = @offsetOf(Layout, "value_offset"), .value = f2, .kind = .u32 } });

        const w = switch (spec.source) {
            .str => try self.loadStrWords(block, src_ptr),
            .utf8 => try self.loadListWords(block, src_ptr),
        };
        switch (spec.parse) {
            .int => |iv| {
                const wb = try self.emitConstI64(block, @intCast(iv.width_bytes));
                const sg = try self.emitConstI64(block, if (iv.signed) 1 else 0);
                try self.emitCallBuiltin(block, LowLevelBuiltins.numFromStrPrefix(.int, spec.source), &.{ dst_ptr, w[0], w[1], w[2], wb, sg, layout_ptr }, &.{});
            },
            .float => |fl| {
                const wb = try self.emitConstI64(block, @intCast(fl.width_bytes));
                try self.emitCallBuiltin(block, LowLevelBuiltins.numFromStrPrefix(.float, spec.source), &.{ dst_ptr, w[0], w[1], w[2], wb, layout_ptr }, &.{});
            },
            .dec => {
                try self.emitCallBuiltin(block, LowLevelBuiltins.numFromStrPrefix(.dec, spec.source), &.{ dst_ptr, w[0], w[1], w[2], layout_ptr }, &.{});
            },
        }
    }

    fn isFloatLayout(idx: layout_mod.Idx) bool {
        return idx == .f32 or idx == .f64;
    }

    fn is128BitLayout(idx: layout_mod.Idx) bool {
        return idx == .i128 or idx == .u128 or idx == .dec;
    }

    fn simdKindForLayout(self: *const Builder, idx: layout_mod.Idx) ?builtins.simd.Kind {
        const r = self.runtimeLayout(idx);
        if (@backingInt(r) >= self.layouts.layouts.len()) return null;
        const lv = self.layouts.getLayout(r);
        if (lv.tag != .scalar or lv.getScalar().tag != .vector) return null;
        return switch (lv.getScalar().getVector()) {
            .u8x16 => .u8x16,
            .i8x16 => .i8x16,
            .u16x8 => .u16x8,
            .i16x8 => .i16x8,
            .u32x4 => .u32x4,
            .i32x4 => .i32x4,
            .u64x2 => .u64x2,
            .i64x2 => .i64x2,
            .f32x4 => .f32x4,
            .f64x2 => .f64x2,
        };
    }

    fn isVectorLayout(self: *const Builder, idx: layout_mod.Idx) bool {
        return self.simdKindForLayout(idx) != null;
    }

    fn simdLaneIndexBytes(kind: builtins.simd.Kind) u128 {
        const lane_bytes: u8 = @intCast(kind.laneBits() / 8);
        var bits: u128 = 0;
        for (0..16) |byte_index| {
            bits |= @as(u128, @intCast(byte_index / lane_bytes)) << @intCast(byte_index * 8);
        }
        return bits;
    }

    fn simdSplatBits(kind: builtins.simd.Kind, value: u64) u128 {
        var bits: u128 = 0;
        for (0..kind.laneCount()) |lane| {
            bits = builtins.simd.withLane(bits, kind, @intCast(lane), value);
        }
        return bits;
    }

    const SimdLowLevel = enum(u16) {
        simd_load_16_unchecked = @backingInt(LIR.LowLevel.simd_load_16_unchecked),
        simd_store_16_unchecked = @backingInt(LIR.LowLevel.simd_store_16_unchecked),
        simd_append_16 = @backingInt(LIR.LowLevel.simd_append_16),
        simd_add_wrap = @backingInt(LIR.LowLevel.simd_add_wrap),
        simd_sub_wrap = @backingInt(LIR.LowLevel.simd_sub_wrap),
        simd_add_sat = @backingInt(LIR.LowLevel.simd_add_sat),
        simd_sub_sat = @backingInt(LIR.LowLevel.simd_sub_sat),
        simd_neg_wrap = @backingInt(LIR.LowLevel.simd_neg_wrap),
        simd_abs_wrap = @backingInt(LIR.LowLevel.simd_abs_wrap),
        simd_min = @backingInt(LIR.LowLevel.simd_min),
        simd_max = @backingInt(LIR.LowLevel.simd_max),
        simd_abs_diff = @backingInt(LIR.LowLevel.simd_abs_diff),
        simd_avg_rounded = @backingInt(LIR.LowLevel.simd_avg_rounded),
        simd_and = @backingInt(LIR.LowLevel.simd_and),
        simd_or = @backingInt(LIR.LowLevel.simd_or),
        simd_xor = @backingInt(LIR.LowLevel.simd_xor),
        simd_not = @backingInt(LIR.LowLevel.simd_not),
        simd_bit_select = @backingInt(LIR.LowLevel.simd_bit_select),
        simd_eq_lanes = @backingInt(LIR.LowLevel.simd_eq_lanes),
        simd_gt_lanes = @backingInt(LIR.LowLevel.simd_gt_lanes),
        simd_gte_lanes = @backingInt(LIR.LowLevel.simd_gte_lanes),
        simd_interleave_lo = @backingInt(LIR.LowLevel.simd_interleave_lo),
        simd_interleave_hi = @backingInt(LIR.LowLevel.simd_interleave_hi),
        simd_splat = @backingInt(LIR.LowLevel.simd_splat),
        simd_get_lane_unchecked = @backingInt(LIR.LowLevel.simd_get_lane_unchecked),
        simd_with_lane_unchecked = @backingInt(LIR.LowLevel.simd_with_lane_unchecked),
        simd_to_u128_bits = @backingInt(LIR.LowLevel.simd_to_u128_bits),
        simd_from_u128_bits = @backingInt(LIR.LowLevel.simd_from_u128_bits),
        simd_mul_wrap = @backingInt(LIR.LowLevel.simd_mul_wrap),
        simd_mul_high = @backingInt(LIR.LowLevel.simd_mul_high),
        simd_mul_q15_sat = @backingInt(LIR.LowLevel.simd_mul_q15_sat),
        simd_mul_wide_lo = @backingInt(LIR.LowLevel.simd_mul_wide_lo),
        simd_mul_wide_hi = @backingInt(LIR.LowLevel.simd_mul_wide_hi),
        simd_dot_pairs = @backingInt(LIR.LowLevel.simd_dot_pairs),
        simd_dot_pairs_sat = @backingInt(LIR.LowLevel.simd_dot_pairs_sat),
        simd_sad = @backingInt(LIR.LowLevel.simd_sad),
        simd_bitmask = @backingInt(LIR.LowLevel.simd_bitmask),
        simd_shl_wrap = @backingInt(LIR.LowLevel.simd_shl_wrap),
        simd_shr_wrap = @backingInt(LIR.LowLevel.simd_shr_wrap),
        simd_shr_zf_wrap = @backingInt(LIR.LowLevel.simd_shr_zf_wrap),
        simd_shr_rounded = @backingInt(LIR.LowLevel.simd_shr_rounded),
        simd_even_lanes = @backingInt(LIR.LowLevel.simd_even_lanes),
        simd_odd_lanes = @backingInt(LIR.LowLevel.simd_odd_lanes),
        simd_reverse_lanes = @backingInt(LIR.LowLevel.simd_reverse_lanes),
        simd_table_lookup = @backingInt(LIR.LowLevel.simd_table_lookup),
        simd_concat_shift_bytes = @backingInt(LIR.LowLevel.simd_concat_shift_bytes),
        simd_widen_lo = @backingInt(LIR.LowLevel.simd_widen_lo),
        simd_widen_hi = @backingInt(LIR.LowLevel.simd_widen_hi),
        simd_pairwise_add_widen = @backingInt(LIR.LowLevel.simd_pairwise_add_widen),
        simd_narrow_wrap = @backingInt(LIR.LowLevel.simd_narrow_wrap),
        simd_narrow_sat = @backingInt(LIR.LowLevel.simd_narrow_sat),
        simd_sum_lanes = @backingInt(LIR.LowLevel.simd_sum_lanes),
        simd_sum_lanes_wrap = @backingInt(LIR.LowLevel.simd_sum_lanes_wrap),
        simd_clmul_lo = @backingInt(LIR.LowLevel.simd_clmul_lo),
        simd_clmul_hi = @backingInt(LIR.LowLevel.simd_clmul_hi),
        simd_store_16_in_place_unchecked = @backingInt(LIR.LowLevel.simd_store_16_in_place_unchecked),
        simd_fadd = @backingInt(LIR.LowLevel.simd_fadd),
        simd_fsub = @backingInt(LIR.LowLevel.simd_fsub),
        simd_fmul = @backingInt(LIR.LowLevel.simd_fmul),
        simd_fdiv = @backingInt(LIR.LowLevel.simd_fdiv),
        simd_fneg = @backingInt(LIR.LowLevel.simd_fneg),
        simd_fabs = @backingInt(LIR.LowLevel.simd_fabs),
        simd_fsqrt = @backingInt(LIR.LowLevel.simd_fsqrt),
    };

    fn tryNarrowSimdOp(op: LIR.LowLevel) ?SimdLowLevel {
        const raw = @backingInt(op);
        inline for (@typeInfo(SimdLowLevel).@"enum".field_values) |v| {
            if (raw == v) return @fromBackingInt(@intCast(v));
        }
        return null;
    }

    /// Returns true if `op` is one of the 55 128-bit integer SIMD low-level operations.
    pub fn isSimdLowLevel(op: LIR.LowLevel) bool {
        return tryNarrowSimdOp(op) != null;
    }

    fn lowerSimdLowLevel(
        self: *Builder,
        start_block: MachIR.BlockId,
        target: LIR.LocalId,
        op: LIR.LowLevel,
        args: anytype,
        extra: LIR.LowLevelExtra,
    ) LowerError!?MachIR.BlockId {
        const simd_op = tryNarrowSimdOp(op) orelse return null;
        const block = start_block;
        const target_layout = self.runtimeLayout(self.store.getLocal(target).layout_idx);
        switch (simd_op) {
            .simd_load_16_unchecked => {
                const list_local = GuardedList.at(args, 0);
                const idx_vr = try self.getOrCreateVReg(GuardedList.at(args, 1));
                const list_ptr = try self.getOrCreateVReg(list_local);
                const list_abi = self.layouts.builtinListAbi(self.runtimeLayout(self.store.getLocal(list_local).layout_idx));
                const bytes_ptr = self.func.newVReg();
                try self.func.appendInst(block, .{ .load_mem = .{ .dst = bytes_ptr, .base = list_ptr, .offset_bytes = list_bytes_offset, .kind = .u64 } });
                const byte_off = if (list_abi.elem_size == 1) idx_vr else blk_sh: {
                    const sh = self.func.newVReg();
                    try self.func.appendInst(block, .{ .shl_imm = .{ .dst = sh, .lhs = idx_vr, .shift = @intCast(@ctz(list_abi.elem_size)) } });
                    break :blk_sh sh;
                };
                const addr = self.func.newVReg();
                try self.func.appendInst(block, .{ .add_wrap = .{ .dst = addr, .lhs = bytes_ptr, .rhs = byte_off } });
                const dst = try self.getOrCreateVReg(target);
                try self.func.appendInst(block, .{ .vload128 = .{ .dst = dst, .base = addr, .offset_bytes = 0 } });
                return block;
            },
            .simd_store_16_unchecked => {
                const vec_vr = try self.getOrCreateVReg(GuardedList.at(args, 0));
                const list_ptr = try self.getOrCreateVReg(GuardedList.at(args, 1));
                const idx_vr = try self.getOrCreateVReg(GuardedList.at(args, 2));
                const dst_ptr = try self.getOrCreateAggregateSlot(block, target);
                if ((extra.unique_args & 2) != 0) {
                    const bytes_ptr = self.func.newVReg();
                    try self.func.appendInst(block, .{ .load_mem = .{ .dst = bytes_ptr, .base = list_ptr, .offset_bytes = list_bytes_offset, .kind = .u64 } });
                    const addr = self.func.newVReg();
                    try self.func.appendInst(block, .{ .add_wrap = .{ .dst = addr, .lhs = bytes_ptr, .rhs = idx_vr } });
                    try self.func.appendInst(block, .{ .vstore128 = .{ .base = addr, .offset_bytes = 0, .value = vec_vr } });
                    try self.emitByteCopy(block, dst_ptr, list_ptr, 24);
                } else {
                    const lo = self.func.newVReg();
                    const hi = self.func.newVReg();
                    try self.func.appendInst(block, .{ .vto_u128 = .{ .dst_lo = lo, .dst_hi = hi, .src = vec_vr } });
                    const w = try self.loadListWords(block, list_ptr);
                    const mode = try self.emitConstI64(block, @backingInt(builtins.utils.UpdateMode.Immutable));
                    try self.emitCallBuiltin(block, .simd_store_16, &.{ dst_ptr, lo, hi, w[0], w[1], w[2], idx_vr, mode }, &.{});
                }
                return block;
            },
            .simd_store_16_in_place_unchecked => {
                const vec_vr = try self.getOrCreateVReg(GuardedList.at(args, 0));
                const list_local = GuardedList.at(args, 1);
                const list_ptr = try self.getOrCreateVReg(list_local);
                const idx_vr = try self.getOrCreateVReg(GuardedList.at(args, 2));
                const list_abi = self.layouts.builtinListAbi(self.runtimeLayout(self.store.getLocal(list_local).layout_idx));
                std.debug.assert(list_abi.elem_size == 1 or list_abi.elem_size == 2 or list_abi.elem_size == 4 or list_abi.elem_size == 8);
                const dst_ptr = try self.getOrCreateAggregateSlot(block, target);
                const bytes_ptr = self.func.newVReg();
                try self.func.appendInst(block, .{ .load_mem = .{ .dst = bytes_ptr, .base = list_ptr, .offset_bytes = list_bytes_offset, .kind = .u64 } });
                const byte_off = if (list_abi.elem_size == 1) idx_vr else blk_sh: {
                    const sh = self.func.newVReg();
                    try self.func.appendInst(block, .{ .shl_imm = .{ .dst = sh, .lhs = idx_vr, .shift = @intCast(@ctz(list_abi.elem_size)) } });
                    break :blk_sh sh;
                };
                const addr = self.func.newVReg();
                try self.func.appendInst(block, .{ .add_wrap = .{ .dst = addr, .lhs = bytes_ptr, .rhs = byte_off } });
                try self.func.appendInst(block, .{ .vstore128 = .{ .base = addr, .offset_bytes = 0, .value = vec_vr } });
                try self.emitByteCopy(block, dst_ptr, list_ptr, 24);
                return block;
            },
            .simd_append_16 => {
                const vec_vr = try self.getOrCreateVReg(GuardedList.at(args, 0));
                const list_ptr = try self.getOrCreateVReg(GuardedList.at(args, 1));
                const dst_ptr = try self.getOrCreateAggregateSlot(block, target);
                const lo = self.func.newVReg();
                const hi = self.func.newVReg();
                try self.func.appendInst(block, .{ .vto_u128 = .{ .dst_lo = lo, .dst_hi = hi, .src = vec_vr } });
                const w = try self.loadListWords(block, list_ptr);
                const mode = try self.emitConstI64(block, @backingInt(if ((extra.unique_args & 2) != 0) builtins.utils.UpdateMode.InPlace else builtins.utils.UpdateMode.Immutable));
                try self.emitCallBuiltin(block, .simd_append_16, &.{ dst_ptr, lo, hi, w[0], w[1], w[2], mode }, &.{});
                return block;
            },
            .simd_splat => {
                const kind = self.simdKindForLayout(target_layout) orelse return error.UnsupportedStmt;
                const scalar_vr = try self.getOrCreateVReg(GuardedList.at(args, 0));
                const dst = try self.getOrCreateVReg(target);
                try self.func.appendInst(block, .{ .vsplat = .{ .dst = dst, .src = scalar_vr, .kind = kind } });
                return block;
            },
            .simd_from_u128_bits => {
                const bits_local = GuardedList.at(args, 0);
                const lo = try self.getOrCreateVReg(bits_local);
                const hi = try self.getOrCreateVRegHi(bits_local);
                const dst = try self.getOrCreateVReg(target);
                try self.func.appendInst(block, .{ .vfrom_u128 = .{ .dst = dst, .lo = lo, .hi = hi } });
                return block;
            },
            .simd_to_u128_bits => {
                const vec_vr = try self.getOrCreateVReg(GuardedList.at(args, 0));
                const dst_lo = try self.getOrCreateVReg(target);
                const dst_hi = try self.getOrCreateVRegHi(target);
                try self.func.appendInst(block, .{ .vto_u128 = .{ .dst_lo = dst_lo, .dst_hi = dst_hi, .src = vec_vr } });
                return block;
            },
            .simd_get_lane_unchecked => {
                const vec_local = GuardedList.at(args, 0);
                const kind = self.simdKindForLayout(self.store.getLocal(vec_local).layout_idx) orelse return error.UnsupportedStmt;
                const vec_vr = try self.getOrCreateVReg(vec_local);
                const idx_vr = try self.getOrCreateVReg(GuardedList.at(args, 1));
                const slot = try self.func.allocStackSlot(16, 16);
                const slot_ptr = self.func.newVReg();
                try self.func.appendInst(block, .{ .stack_addr = .{ .dst = slot_ptr, .slot_offset = slot } });
                try self.func.appendInst(block, .{ .vstore128 = .{ .base = slot_ptr, .offset_bytes = 0, .value = vec_vr } });
                const lane_bytes: u32 = @intCast(kind.laneBits() / 8);
                const byte_off = if (lane_bytes == 1) idx_vr else blk_sh: {
                    const sh = self.func.newVReg();
                    try self.func.appendInst(block, .{ .shl_imm = .{ .dst = sh, .lhs = idx_vr, .shift = @intCast(@ctz(lane_bytes)) } });
                    break :blk_sh sh;
                };
                const lane_ptr = self.func.newVReg();
                try self.func.appendInst(block, .{ .add_wrap = .{ .dst = lane_ptr, .lhs = slot_ptr, .rhs = byte_off } });
                const mk = self.memKindForLayout(target_layout) orelse return error.UnsupportedStmt;
                const dst = try self.getOrCreateVReg(target);
                try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst, .base = lane_ptr, .offset_bytes = 0, .kind = mk } });
                return block;
            },
            .simd_with_lane_unchecked => {
                const vec_local = GuardedList.at(args, 0);
                const kind = self.simdKindForLayout(self.store.getLocal(vec_local).layout_idx) orelse return error.UnsupportedStmt;
                const vec_vr = try self.getOrCreateVReg(vec_local);
                const idx_vr = try self.getOrCreateVReg(GuardedList.at(args, 1));
                const scalar_vr = try self.getOrCreateVReg(GuardedList.at(args, 2));
                const idx_vec = try self.func.newVecReg();
                try self.func.appendInst(block, .{ .vsplat = .{ .dst = idx_vec, .src = idx_vr, .kind = .u8x16 } });
                const lane_bits = simdLaneIndexBytes(kind);
                const lane_vec = try self.func.newVecReg();
                try self.func.appendInst(block, .{ .vconst = .{ .dst = lane_vec, .lo = @truncate(lane_bits), .hi = @truncate(lane_bits >> 64) } });
                const mask = try self.func.newVecReg();
                try self.func.appendInst(block, .{ .vbinop = .{ .op = .eq_lanes, .dst = mask, .lhs = lane_vec, .rhs = idx_vec, .kind = .u8x16, .dst_kind = .u8x16 } });
                const splat_v = try self.func.newVecReg();
                try self.func.appendInst(block, .{ .vsplat = .{ .dst = splat_v, .src = scalar_vr, .kind = kind } });
                const dst = try self.getOrCreateVReg(target);
                try self.func.appendInst(block, .{ .vbit_select = .{ .dst = dst, .mask = mask, .on_true = splat_v, .on_false = vec_vr } });
                return block;
            },
            .simd_bitmask => {
                const vec_local = GuardedList.at(args, 0);
                const kind = self.simdKindForLayout(self.store.getLocal(vec_local).layout_idx) orelse return error.UnsupportedStmt;
                const vec_vr = try self.getOrCreateVReg(vec_local);
                const dst = try self.getOrCreateVReg(target);
                const raw = self.func.newVReg();
                try self.func.appendInst(block, .{ .vbitmask = .{ .dst = raw, .src = vec_vr, .kind = kind } });
                try self.normalizeNarrowValue(block, dst, raw, target_layout);
                return block;
            },
            .simd_sum_lanes, .simd_sum_lanes_wrap => {
                const vec_local = GuardedList.at(args, 0);
                const kind = self.simdKindForLayout(self.store.getLocal(vec_local).layout_idx) orelse return error.UnsupportedStmt;
                const vec_vr = try self.getOrCreateVReg(vec_local);
                const dst = try self.getOrCreateVReg(target);
                const raw = self.func.newVReg();
                try self.func.appendInst(block, .{ .vsum_lanes = .{ .dst = raw, .src = vec_vr, .kind = kind } });
                try self.normalizeNarrowValue(block, dst, raw, target_layout);
                return block;
            },
            .simd_neg_wrap,
            .simd_abs_wrap,
            .simd_not,
            .simd_reverse_lanes,
            .simd_widen_lo,
            .simd_widen_hi,
            .simd_pairwise_add_widen,
            .simd_fneg,
            .simd_fabs,
            .simd_fsqrt,
            => {
                const vec_local = GuardedList.at(args, 0);
                const src_kind = self.simdKindForLayout(self.store.getLocal(vec_local).layout_idx) orelse return error.UnsupportedStmt;
                const dst_kind = self.simdKindForLayout(target_layout) orelse src_kind;
                const src_vr = try self.getOrCreateVReg(vec_local);
                const dst = try self.getOrCreateVReg(target);
                const uop: MachIR.SimdUnaryOp = if (simd_op == .simd_neg_wrap)
                    .neg_wrap
                else if (simd_op == .simd_abs_wrap)
                    .abs_wrap
                else if (simd_op == .simd_not)
                    .not
                else if (simd_op == .simd_reverse_lanes)
                    .reverse_lanes
                else if (simd_op == .simd_widen_lo)
                    .widen_lo
                else if (simd_op == .simd_widen_hi)
                    .widen_hi
                else if (simd_op == .simd_pairwise_add_widen)
                    .pairwise_add_widen
                else if (simd_op == .simd_fneg)
                    .fneg
                else if (simd_op == .simd_fabs)
                    .fabs
                else
                    .fsqrt;
                try self.func.appendInst(block, .{ .vunop = .{ .op = uop, .dst = dst, .src = src_vr, .kind = src_kind, .dst_kind = dst_kind } });
                return block;
            },
            .simd_bit_select => {
                const mask_vr = try self.getOrCreateVReg(GuardedList.at(args, 0));
                const true_vr = try self.getOrCreateVReg(GuardedList.at(args, 1));
                const false_vr = try self.getOrCreateVReg(GuardedList.at(args, 2));
                const dst = try self.getOrCreateVReg(target);
                try self.func.appendInst(block, .{ .vbit_select = .{ .dst = dst, .mask = mask_vr, .on_true = true_vr, .on_false = false_vr } });
                return block;
            },
            .simd_shl_wrap, .simd_shr_wrap, .simd_shr_zf_wrap => {
                const vec_local = GuardedList.at(args, 0);
                const kind = self.simdKindForLayout(self.store.getLocal(vec_local).layout_idx) orelse return error.UnsupportedStmt;
                const vec_vr = try self.getOrCreateVReg(vec_local);
                const cnt_vr = try self.getOrCreateVReg(GuardedList.at(args, 1));
                const dst = try self.getOrCreateVReg(target);
                const sop: MachIR.SimdShiftOp = if (simd_op == .simd_shl_wrap)
                    .shl_wrap
                else if (simd_op == .simd_shr_wrap)
                    .shr_wrap
                else
                    .shr_zf_wrap;
                try self.func.appendInst(block, .{ .vshift = .{ .op = sop, .dst = dst, .vec = vec_vr, .count = cnt_vr, .kind = kind } });
                return block;
            },
            .simd_shr_rounded => {
                const vec_local = GuardedList.at(args, 0);
                const kind = self.simdKindForLayout(self.store.getLocal(vec_local).layout_idx) orelse return error.UnsupportedStmt;
                const vec_vr = try self.getOrCreateVReg(vec_local);
                const cnt_vr = try self.getOrCreateVReg(GuardedList.at(args, 1));
                const dst = try self.getOrCreateVReg(target);

                const zero_blk = try self.func.newBlock(false);
                const nonzero_blk = try self.func.newBlock(false);
                const oor_blk = try self.func.newBlock(false);
                const normal_blk = try self.func.newBlock(false);
                const done_blk = try self.func.newBlock(false);

                self.func.setTerm(block, .{ .branch_cmp_imm = .{
                    .cond = .eq,
                    .lhs = cnt_vr,
                    .imm = 0,
                    .if_true = zero_blk,
                    .if_false = nonzero_blk,
                } });
                try self.func.appendInst(zero_blk, .{ .vmov = .{ .dst = dst, .src = vec_vr } });
                self.func.setTerm(zero_blk, .{ .jump = done_blk });

                self.func.setTerm(nonzero_blk, .{ .branch_cmp_imm = .{
                    .cond = .ge_u,
                    .lhs = cnt_vr,
                    .imm = kind.laneBits(),
                    .if_true = oor_blk,
                    .if_false = normal_blk,
                } });
                try self.func.appendInst(oor_blk, .{ .vconst = .{ .dst = dst, .lo = 0, .hi = 0 } });
                self.func.setTerm(oor_blk, .{ .jump = done_blk });

                const wide_kind: builtins.simd.Kind = if (kind == .i16x8) .i32x4 else .i64x2;
                const lo_w = try self.func.newVecReg();
                const hi_w = try self.func.newVecReg();
                try self.func.appendInst(normal_blk, .{ .vunop = .{ .op = .widen_lo, .dst = lo_w, .src = vec_vr, .kind = kind, .dst_kind = wide_kind } });
                try self.func.appendInst(normal_blk, .{ .vunop = .{ .op = .widen_hi, .dst = hi_w, .src = vec_vr, .kind = kind, .dst_kind = wide_kind } });

                const one = try self.emitConstI64(normal_blk, 1);
                const shift_m1 = self.func.newVReg();
                try self.func.appendInst(normal_blk, .{ .sub_imm = .{ .dst = shift_m1, .lhs = cnt_vr, .imm = 1 } });
                const bias_scalar = self.func.newVReg();
                try self.func.appendInst(normal_blk, .{ .shl = .{ .dst = bias_scalar, .lhs = one, .rhs = shift_m1 } });
                const bias_v = try self.func.newVecReg();
                try self.func.appendInst(normal_blk, .{ .vsplat = .{ .dst = bias_v, .src = bias_scalar, .kind = wide_kind } });

                const lo_b = try self.func.newVecReg();
                const hi_b = try self.func.newVecReg();
                try self.func.appendInst(normal_blk, .{ .vbinop = .{ .op = .add_wrap, .dst = lo_b, .lhs = lo_w, .rhs = bias_v, .kind = wide_kind, .dst_kind = wide_kind } });
                try self.func.appendInst(normal_blk, .{ .vbinop = .{ .op = .add_wrap, .dst = hi_b, .lhs = hi_w, .rhs = bias_v, .kind = wide_kind, .dst_kind = wide_kind } });

                const lo_s = try self.func.newVecReg();
                const hi_s = try self.func.newVecReg();
                try self.func.appendInst(normal_blk, .{ .vshift = .{ .op = .shr_wrap, .dst = lo_s, .vec = lo_b, .count = cnt_vr, .kind = wide_kind } });
                try self.func.appendInst(normal_blk, .{ .vshift = .{ .op = .shr_wrap, .dst = hi_s, .vec = hi_b, .count = cnt_vr, .kind = wide_kind } });

                try self.func.appendInst(normal_blk, .{ .vbinop = .{ .op = .narrow_wrap, .dst = dst, .lhs = lo_s, .rhs = hi_s, .kind = wide_kind, .dst_kind = kind } });
                self.func.setTerm(normal_blk, .{ .jump = done_blk });
                return done_blk;
            },
            .simd_concat_shift_bytes => {
                const lhs_vr = try self.getOrCreateVReg(GuardedList.at(args, 0));
                const rhs_vr = try self.getOrCreateVReg(GuardedList.at(args, 1));
                const dst = try self.getOrCreateVReg(target);
                if (extra.simd_concat_count) |c| {
                    if (c == 0) {
                        try self.func.appendInst(block, .{ .vmov = .{ .dst = dst, .src = lhs_vr } });
                    } else if (c >= 16) {
                        try self.func.appendInst(block, .{ .vmov = .{ .dst = dst, .src = rhs_vr } });
                    } else {
                        try self.func.appendInst(block, .{ .vext_imm = .{ .dst = dst, .lhs = lhs_vr, .rhs = rhs_vr, .shift = @intCast(c) } });
                    }
                    return block;
                }
                const cnt_vr = try self.getOrCreateVReg(GuardedList.at(args, 2));
                const done_blk = try self.func.newBlock(false);
                var cur_blk = block;
                for (0..16) |shift| {
                    const arm_blk = try self.func.newBlock(false);
                    const next_blk = try self.func.newBlock(false);
                    self.func.setTerm(cur_blk, .{ .branch_cmp_imm = .{
                        .cond = .eq,
                        .lhs = cnt_vr,
                        .imm = @intCast(shift),
                        .if_true = arm_blk,
                        .if_false = next_blk,
                    } });
                    if (shift == 0) {
                        try self.func.appendInst(arm_blk, .{ .vmov = .{ .dst = dst, .src = lhs_vr } });
                    } else {
                        try self.func.appendInst(arm_blk, .{ .vext_imm = .{ .dst = dst, .lhs = lhs_vr, .rhs = rhs_vr, .shift = @intCast(shift) } });
                    }
                    self.func.setTerm(arm_blk, .{ .jump = done_blk });
                    cur_blk = next_blk;
                }
                try self.func.appendInst(cur_blk, .{ .vmov = .{ .dst = dst, .src = rhs_vr } });
                self.func.setTerm(cur_blk, .{ .jump = done_blk });
                return done_blk;
            },
            .simd_min, .simd_max => {
                const lhs_local = GuardedList.at(args, 0);
                const kind = self.simdKindForLayout(self.store.getLocal(lhs_local).layout_idx) orelse return error.UnsupportedStmt;
                const lhs_vr = try self.getOrCreateVReg(lhs_local);
                const rhs_vr = try self.getOrCreateVReg(GuardedList.at(args, 1));
                const dst = try self.getOrCreateVReg(target);
                if (kind.laneBits() == 64) {
                    const gt = try self.func.newVecReg();
                    try self.func.appendInst(block, .{ .vbinop = .{ .op = .gt_lanes, .dst = gt, .lhs = lhs_vr, .rhs = rhs_vr, .kind = kind, .dst_kind = .u64x2 } });
                    try self.func.appendInst(block, .{ .vbit_select = .{
                        .dst = dst,
                        .mask = gt,
                        .on_true = if (op == .simd_max) lhs_vr else rhs_vr,
                        .on_false = if (op == .simd_max) rhs_vr else lhs_vr,
                    } });
                } else {
                    try self.func.appendInst(block, .{ .vbinop = .{
                        .op = if (op == .simd_max) .max else .min,
                        .dst = dst,
                        .lhs = lhs_vr,
                        .rhs = rhs_vr,
                        .kind = kind,
                        .dst_kind = kind,
                    } });
                }
                return block;
            },
            .simd_table_lookup => {
                const table_vr = try self.getOrCreateVReg(GuardedList.at(args, 0));
                const idx_vr = try self.getOrCreateVReg(GuardedList.at(args, 1));
                const dst = try self.getOrCreateVReg(target);
                if (self.is_baseline_v1 and !self.is_aarch64) {
                    const table_slot = try self.func.allocStackSlot(32, 16);
                    const index_slot = try self.func.allocStackSlot(16, 16);
                    const table_ptr = self.func.newVReg();
                    const index_ptr = self.func.newVReg();
                    try self.func.appendInst(block, .{ .stack_addr = .{ .dst = table_ptr, .slot_offset = table_slot } });
                    try self.func.appendInst(block, .{ .stack_addr = .{ .dst = index_ptr, .slot_offset = index_slot } });
                    try self.func.appendInst(block, .{ .vstore128 = .{ .base = table_ptr, .offset_bytes = 0, .value = table_vr } });
                    const zero = try self.emitConstI64(block, 0);
                    try self.func.appendInst(block, .{ .store_mem = .{ .base = table_ptr, .offset_bytes = 16, .value = zero, .kind = .u64 } });
                    const lim_bits = simdSplatBits(.u8x16, 16);
                    const lim_v = try self.func.newVecReg();
                    try self.func.appendInst(block, .{ .vconst = .{ .dst = lim_v, .lo = @truncate(lim_bits), .hi = @truncate(lim_bits >> 64) } });
                    const clamped = try self.func.newVecReg();
                    try self.func.appendInst(block, .{ .vbinop = .{ .op = .min, .dst = clamped, .lhs = idx_vr, .rhs = lim_v, .kind = .u8x16, .dst_kind = .u8x16 } });
                    try self.func.appendInst(block, .{ .vstore128 = .{ .base = index_ptr, .offset_bytes = 0, .value = clamped } });
                    for (0..16) |lane| {
                        const off: i32 = @intCast(lane);
                        const idx_b = self.func.newVReg();
                        try self.func.appendInst(block, .{ .load_mem = .{ .dst = idx_b, .base = index_ptr, .offset_bytes = off, .kind = .u8 } });
                        const src_p = self.func.newVReg();
                        try self.func.appendInst(block, .{ .add_wrap = .{ .dst = src_p, .lhs = table_ptr, .rhs = idx_b } });
                        const val_b = self.func.newVReg();
                        try self.func.appendInst(block, .{ .load_mem = .{ .dst = val_b, .base = src_p, .offset_bytes = 0, .kind = .u8 } });
                        try self.func.appendInst(block, .{ .store_mem = .{ .base = index_ptr, .offset_bytes = off, .value = val_b, .kind = .u8 } });
                    }
                    try self.func.appendInst(block, .{ .vload128 = .{ .dst = dst, .base = index_ptr, .offset_bytes = 0 } });
                } else {
                    try self.func.appendInst(block, .{ .vbinop = .{ .op = .table_lookup, .dst = dst, .lhs = table_vr, .rhs = idx_vr, .kind = .u8x16, .dst_kind = .u8x16 } });
                }
                return block;
            },
            .simd_clmul_lo, .simd_clmul_hi => {
                const lhs_vr = try self.getOrCreateVReg(GuardedList.at(args, 0));
                const rhs_vr = try self.getOrCreateVReg(GuardedList.at(args, 1));
                const dst = try self.getOrCreateVReg(target);
                if (self.is_baseline_v1) {
                    const lane: u4 = if (op == .simd_clmul_hi) 1 else 0;
                    const a_vr = self.func.newVReg();
                    const b_vr = self.func.newVReg();
                    try self.func.appendInst(block, .{ .vextract_lane = .{ .dst = a_vr, .src = lhs_vr, .kind = .u64x2, .lane = lane } });
                    try self.func.appendInst(block, .{ .vextract_lane = .{ .dst = b_vr, .src = rhs_vr, .kind = .u64x2, .lane = lane } });
                    const prod_lo = try self.emitConstI64(block, 0);
                    const prod_hi = try self.emitConstI64(block, 0);
                    const count = try self.emitConstI64(block, 64);

                    const loop_blk = try self.func.newBlock(false);
                    const done_blk = try self.func.newBlock(false);
                    self.func.setTerm(block, .{ .jump = loop_blk });

                    const carry = self.func.newVReg();
                    try self.func.appendInst(loop_blk, .{ .lsr_imm = .{ .dst = carry, .lhs = prod_lo, .shift = 63 } });
                    try self.func.appendInst(loop_blk, .{ .shl_imm = .{ .dst = prod_hi, .lhs = prod_hi, .shift = 1 } });
                    try self.func.appendInst(loop_blk, .{ .bit_or = .{ .dst = prod_hi, .lhs = prod_hi, .rhs = carry } });
                    try self.func.appendInst(loop_blk, .{ .shl_imm = .{ .dst = prod_lo, .lhs = prod_lo, .shift = 1 } });
                    const mask = self.func.newVReg();
                    try self.func.appendInst(loop_blk, .{ .asr_imm = .{ .dst = mask, .lhs = b_vr, .shift = 63 } });
                    const addend = self.func.newVReg();
                    try self.func.appendInst(loop_blk, .{ .bit_and = .{ .dst = addend, .lhs = mask, .rhs = a_vr } });
                    try self.func.appendInst(loop_blk, .{ .bit_xor = .{ .dst = prod_lo, .lhs = prod_lo, .rhs = addend } });
                    try self.func.appendInst(loop_blk, .{ .shl_imm = .{ .dst = b_vr, .lhs = b_vr, .shift = 1 } });
                    try self.func.appendInst(loop_blk, .{ .sub_imm = .{ .dst = count, .lhs = count, .imm = 1 } });
                    self.func.setTerm(loop_blk, .{ .branch_nz = .{ .cond = count, .if_nonzero = loop_blk, .if_zero = done_blk } });

                    try self.func.appendInst(done_blk, .{ .vfrom_u128 = .{ .dst = dst, .lo = prod_lo, .hi = prod_hi } });
                    return done_blk;
                }
                try self.func.appendInst(block, .{ .vbinop = .{
                    .op = if (op == .simd_clmul_hi) .clmul_hi else .clmul_lo,
                    .dst = dst,
                    .lhs = lhs_vr,
                    .rhs = rhs_vr,
                    .kind = .u64x2,
                    .dst_kind = .u64x2,
                } });
                return block;
            },
            .simd_add_wrap,
            .simd_sub_wrap,
            .simd_add_sat,
            .simd_sub_sat,
            .simd_abs_diff,
            .simd_avg_rounded,
            .simd_and,
            .simd_or,
            .simd_xor,
            .simd_eq_lanes,
            .simd_gt_lanes,
            .simd_gte_lanes,
            .simd_interleave_lo,
            .simd_interleave_hi,
            .simd_even_lanes,
            .simd_odd_lanes,
            .simd_mul_wrap,
            .simd_mul_high,
            .simd_mul_q15_sat,
            .simd_mul_wide_lo,
            .simd_mul_wide_hi,
            .simd_dot_pairs,
            .simd_dot_pairs_sat,
            .simd_sad,
            .simd_narrow_wrap,
            .simd_narrow_sat,
            .simd_fadd,
            .simd_fsub,
            .simd_fmul,
            .simd_fdiv,
            => {
                const lhs_local = GuardedList.at(args, 0);
                const src_kind = self.simdKindForLayout(self.store.getLocal(lhs_local).layout_idx) orelse return error.UnsupportedStmt;
                const dst_kind = self.simdKindForLayout(target_layout) orelse src_kind;
                const lhs_vr = try self.getOrCreateVReg(lhs_local);
                const rhs_vr = try self.getOrCreateVReg(GuardedList.at(args, 1));
                const dst = try self.getOrCreateVReg(target);
                const bop: MachIR.SimdBinaryOp = if (simd_op == .simd_add_wrap)
                    .add_wrap
                else if (simd_op == .simd_sub_wrap)
                    .sub_wrap
                else if (simd_op == .simd_add_sat)
                    .add_sat
                else if (simd_op == .simd_sub_sat)
                    .sub_sat
                else if (simd_op == .simd_abs_diff)
                    .abs_diff
                else if (simd_op == .simd_avg_rounded)
                    .avg_rounded
                else if (simd_op == .simd_and)
                    .and_
                else if (simd_op == .simd_or)
                    .or_
                else if (simd_op == .simd_xor)
                    .xor_
                else if (simd_op == .simd_eq_lanes)
                    .eq_lanes
                else if (simd_op == .simd_gt_lanes)
                    .gt_lanes
                else if (simd_op == .simd_gte_lanes)
                    .gte_lanes
                else if (simd_op == .simd_interleave_lo)
                    .interleave_lo
                else if (simd_op == .simd_interleave_hi)
                    .interleave_hi
                else if (simd_op == .simd_even_lanes)
                    .even_lanes
                else if (simd_op == .simd_odd_lanes)
                    .odd_lanes
                else if (simd_op == .simd_mul_wrap)
                    .mul_wrap
                else if (simd_op == .simd_mul_high)
                    .mul_high
                else if (simd_op == .simd_mul_q15_sat)
                    .mul_q15_sat
                else if (simd_op == .simd_mul_wide_lo)
                    .mul_wide_lo
                else if (simd_op == .simd_mul_wide_hi)
                    .mul_wide_hi
                else if (simd_op == .simd_dot_pairs)
                    .dot_pairs
                else if (simd_op == .simd_dot_pairs_sat)
                    .dot_pairs_sat
                else if (simd_op == .simd_sad)
                    .sad
                else if (simd_op == .simd_narrow_wrap)
                    .narrow_wrap
                else if (simd_op == .simd_narrow_sat)
                    .narrow_sat
                else if (simd_op == .simd_fadd)
                    .fadd
                else if (simd_op == .simd_fsub)
                    .fsub
                else if (simd_op == .simd_fmul)
                    .fmul
                else
                    .fdiv;
                try self.func.appendInst(block, .{ .vbinop = .{ .op = bop, .dst = dst, .lhs = lhs_vr, .rhs = rhs_vr, .kind = src_kind, .dst_kind = dst_kind } });
                return block;
            },
        }
    }

    fn isSignedLayout(idx: layout_mod.Idx) bool {
        return idx == .i8 or idx == .i16 or idx == .i32 or idx == .i64 or idx == .i128 or idx == .dec;
    }

    fn discOnlyTagUnionSize(self: *const Builder, idx: layout_mod.Idx) ?u8 {
        const r = self.runtimeLayout(idx);
        if (@backingInt(r) >= self.layouts.layouts.len()) return null;
        const lv = self.layouts.getLayout(r);
        if (lv.tag != .tag_union) return null;
        const tu = self.layouts.getTagUnionData(lv.getTagUnion().idx);
        const sz = self.layouts.layoutSizeAlign(lv).size;
        const disc_off = tu.discriminant_offset.get(self.layouts.targetUsize());
        if (disc_off == 0 and sz == tu.discriminant_size and
            (tu.discriminant_size == 1 or tu.discriminant_size == 2 or tu.discriminant_size == 4 or tu.discriminant_size == 8))
        {
            return tu.discriminant_size;
        }
        return null;
    }

    fn intBitsOf(self: *const Builder, idx: layout_mod.Idx) u8 {
        if (idx == .bool) return 8;
        if (idx == .u8 or idx == .i8) return 8;
        if (idx == .u16 or idx == .i16) return 16;
        if (idx == .u32 or idx == .i32) return 32;
        if (self.discOnlyTagUnionSize(idx)) |dsz| return dsz * 8;
        return 64;
    }

    fn isPtrOrBoxLayout(self: *const Builder, idx: layout_mod.Idx) bool {
        const r = self.runtimeLayout(idx);
        if (r == .opaque_ptr) return true;
        if (@backingInt(r) >= self.layouts.layouts.len()) return false;
        const tag = self.layouts.getLayout(r).tag;
        return tag == .ptr or tag == .box or tag == .box_of_zst or tag == .erased_callable;
    }

    fn emitStoreLocalToMem(
        self: *Builder,
        block: MachIR.BlockId,
        base_ptr: MachIR.VReg,
        offset_bytes: u32,
        local: LIR.LocalId,
        val_layout: layout_mod.Idx,
    ) LowerError!void {
        const sz = self.layoutByteSize(val_layout);
        if (sz == 0) return;
        const dst_ptr = if (offset_bytes == 0) base_ptr else try self.emitPtrOffset(block, base_ptr, @intCast(offset_bytes));
        if (self.isAggregateLayout(val_layout)) {
            const src_ptr = try self.getOrCreateVReg(local);
            try self.emitByteCopy(block, dst_ptr, src_ptr, sz);
        } else if (is128BitLayout(val_layout)) {
            const lo = try self.getOrCreateVReg(local);
            const hi = try self.getOrCreateVRegHi(local);
            try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = 0, .value = lo, .kind = .u64 } });
            try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = 8, .value = hi, .kind = .u64 } });
        } else if (self.isVectorLayout(val_layout)) {
            const vr = try self.getOrCreateVReg(local);
            try self.func.appendInst(block, .{ .vstore128 = .{ .base = dst_ptr, .offset_bytes = 0, .value = vr } });
        } else {
            const mk = self.memKindForLayout(val_layout) orelse return error.UnsupportedStmt;
            const vr = try self.getOrCreateVReg(local);
            try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = 0, .value = vr, .kind = mk } });
        }
    }

    fn emitLoadLocalFromMem(
        self: *Builder,
        block: MachIR.BlockId,
        local: LIR.LocalId,
        val_layout: layout_mod.Idx,
        base_ptr: MachIR.VReg,
        offset_bytes: u32,
    ) LowerError!void {
        const sz = self.layoutByteSize(val_layout);
        if (sz == 0) {
            const zvr = try self.getOrCreateVReg(local);
            try self.func.appendInst(block, .{ .const_i64 = .{ .dst = zvr, .value = 0 } });
            return;
        }
        const src_ptr = if (offset_bytes == 0) base_ptr else try self.emitPtrOffset(block, base_ptr, @intCast(offset_bytes));
        if (self.isAggregateLayout(val_layout)) {
            const dst_ptr = try self.getOrCreateAggregateSlot(block, local);
            try self.emitByteCopy(block, dst_ptr, src_ptr, sz);
        } else if (is128BitLayout(val_layout)) {
            const lo = try self.getOrCreateVReg(local);
            const hi = try self.getOrCreateVRegHi(local);
            try self.func.appendInst(block, .{ .load_mem = .{ .dst = lo, .base = src_ptr, .offset_bytes = 0, .kind = .u64 } });
            try self.func.appendInst(block, .{ .load_mem = .{ .dst = hi, .base = src_ptr, .offset_bytes = 8, .kind = .u64 } });
        } else if (self.isVectorLayout(val_layout)) {
            const dst = try self.getOrCreateVReg(local);
            try self.func.appendInst(block, .{ .vload128 = .{ .dst = dst, .base = src_ptr, .offset_bytes = 0 } });
        } else {
            const mk = self.memKindForLayout(val_layout) orelse return error.UnsupportedStmt;
            const dst = try self.getOrCreateVReg(local);
            try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst, .base = src_ptr, .offset_bytes = 0, .kind = mk } });
        }
    }

    fn emitMaterializeErasedOnDrop(
        self: *Builder,
        block: MachIR.BlockId,
        on_drop: LIR.ErasedCallableOnDrop,
    ) Allocator.Error!MachIR.VReg {
        switch (on_drop) {
            .none => return try self.emitConstI64(block, 0),
            .rc_helper => |helper_key| {
                if (self.layouts.rcHelperPlan(helper_key) == .noop) {
                    return try self.emitConstI64(block, 0);
                }
                const encoded: u64 = (@as(u64, @backingInt(LIR.RcAtomicity.atomic)) << layout_mod.RcHelperKey.encoded_bits) | helper_key.encode();
                const vr = self.func.newVReg();
                try self.func.appendInst(block, .{ .load_addr = .{ .dst = vr, .target = .{ .rc_helper = encoded } } });
                return vr;
            },
        }
    }

    fn emitWriteErasedCaptureMetadata(
        self: *Builder,
        block: MachIR.BlockId,
        payload_ptr: MachIR.VReg,
        base_capture_size: u32,
        on_copy: LIR.ErasedCallableOnDrop,
    ) Allocator.Error!void {
        const on_copy_vr = if (self.erased_capture_prefix != 0) blk_hr: {
            const vr = self.func.newVReg();
            try self.func.appendInst(block, .{ .load_addr = .{ .dst = vr, .target = .{ .builtin = .hot_reload_erased_callable_copy } } });
            break :blk_hr vr;
        } else try self.emitMaterializeErasedOnDrop(block, on_copy);
        try self.func.appendInst(block, .{ .store_mem = .{
            .base = payload_ptr,
            .offset_bytes = @intCast(@offsetOf(builtins.erased_callable.Payload, "on_copy")),
            .value = on_copy_vr,
            .kind = .u64,
        } });
        const sz_vr = try self.emitConstI64(block, @intCast(base_capture_size));
        try self.func.appendInst(block, .{ .store_mem = .{
            .base = payload_ptr,
            .offset_bytes = @intCast(@offsetOf(builtins.erased_callable.Payload, "capture_size")),
            .value = sz_vr,
            .kind = .u64,
        } });
    }

    fn emitOwnPendingCell(
        self: *Builder,
        block: MachIR.BlockId,
        invocation_vr: ?MachIR.VReg,
    ) LowerError!void {
        const word_size: u32 = @sizeOf(u64);
        const cell_slot = try self.func.allocStackSlot(builtins.native_callable.pendingByteSize(word_size), 8);
        const own_addr = self.func.newVReg();
        try self.func.appendInst(block, .{ .stack_addr = .{ .dst = own_addr, .slot_offset = cell_slot } });
        const zero_vr = try self.emitConstI64(block, 0);
        for (0..builtins.native_callable.zeroed_words) |wi| {
            try self.func.appendInst(block, .{ .store_mem = .{
                .base = own_addr,
                .offset_bytes = @intCast(wi * word_size),
                .value = zero_vr,
                .kind = .u64,
            } });
        }
        if (invocation_vr) |inv| {
            const caller_cell = self.func.newVReg();
            try self.emitCallBuiltin(block, .native_callable_caller_cell, &.{inv}, &.{caller_cell});
            self.caller_drives_vr = caller_cell;
            const active_cell = self.func.newVReg();
            try self.func.appendInst(block, .{ .select_imm = .{
                .dst = active_cell,
                .cond = .ne,
                .lhs = caller_cell,
                .imm = 0,
                .true_val = caller_cell,
                .false_val = own_addr,
            } });
            self.pending_cell_vr = active_cell;
        } else {
            self.pending_cell_vr = own_addr;
        }
    }

    fn emitDrivePending(
        self: *Builder,
        block: MachIR.BlockId,
        drive: LIR.PendingDrive,
        target_local: LIR.LocalId,
        target_layout: layout_mod.Idx,
    ) LowerError!MachIR.BlockId {
        if (!drive.canDriveHere()) return block;
        const cell_vr = self.pending_cell_vr orelse return error.UnsupportedStmt;
        const sz = self.layoutByteSize(target_layout);
        const ret_ptr: MachIR.VReg = if (sz == 0)
            try self.emitConstI64(block, 0)
        else if (self.isAggregateLayout(target_layout))
            try self.getOrCreateAggregateSlot(block, target_local)
        else blk_tmp: {
            const slot = try self.func.allocStackSlot(sz, 8);
            const ptr = self.func.newVReg();
            try self.func.appendInst(block, .{ .stack_addr = .{ .dst = ptr, .slot_offset = slot } });
            try self.emitStoreLocalToMem(block, ptr, 0, target_local, target_layout);
            break :blk_tmp ptr;
        };

        var cur_blk = block;
        if (drive == .unless_caller_drives) {
            const flag_vr = self.caller_drives_vr orelse return error.UnsupportedStmt;
            const drive_blk = try self.func.newBlock(false);
            const done_blk = try self.func.newBlock(false);
            self.func.setTerm(cur_blk, .{ .branch_nz = .{
                .cond = flag_vr,
                .if_nonzero = done_blk,
                .if_zero = drive_blk,
            } });
            try self.emitCallBuiltin(drive_blk, .native_callable_drive, &.{ cell_vr, ret_ptr }, &.{});
            self.func.setTerm(drive_blk, .{ .jump = done_blk });
            cur_blk = done_blk;
        } else {
            try self.emitCallBuiltin(cur_blk, .native_callable_drive, &.{ cell_vr, ret_ptr }, &.{});
        }

        if (sz > 0 and !self.isAggregateLayout(target_layout)) {
            try self.emitLoadLocalFromMem(cur_blk, target_local, target_layout, ret_ptr, 0);
        }
        return cur_blk;
    }

    fn memKindForLayout(self: *const Builder, idx: layout_mod.Idx) ?MachIR.MemKind {
        if (idx == .bool or idx == .u8) return .u8;
        if (idx == .i8) return .i8;
        if (idx == .u16) return .u16;
        if (idx == .i16) return .i16;
        if (idx == .u32) return .u32;
        if (idx == .i32) return .i32;
        if (idx == .u64 or idx == .i64 or idx == .opaque_ptr) return .u64;
        if (idx == .f32) return .f32;
        if (idx == .f64) return .f64;
        if (self.isPtrOrBoxLayout(idx)) return .u64;
        if (self.discOnlyTagUnionSize(idx)) |dsz| return memKindForDiscSize(dsz);
        return null;
    }

    fn memKindForDiscSize(disc_size: u8) ?MachIR.MemKind {
        return switch (disc_size) {
            1 => .u8,
            2 => .u16,
            4 => .u32,
            8 => .u64,
            else => null,
        };
    }

    fn wordMemKind(rem_bytes: u32) MachIR.MemKind {
        return switch (rem_bytes) {
            1 => .u8,
            2 => .u16,
            4 => .u32,
            else => .u64,
        };
    }

    fn normalizeNarrowValue(
        self: *Builder,
        block: MachIR.BlockId,
        dst: MachIR.VReg,
        src: MachIR.VReg,
        idx: layout_mod.Idx,
    ) Allocator.Error!void {
        const bits = self.intBitsOf(idx);
        if (bits < 64) {
            if (isSignedLayout(idx)) {
                try self.func.appendInst(block, .{ .sext = .{ .dst = dst, .src = src, .from_bits = bits } });
            } else {
                try self.func.appendInst(block, .{ .zext = .{ .dst = dst, .src = src, .from_bits = bits } });
            }
        } else if (dst != src) {
            try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = src } });
        }
    }

    fn runtimeLayout(self: *const Builder, idx: layout_mod.Idx) layout_mod.Idx {
        var cur = idx;
        while (@backingInt(cur) < self.layouts.layouts.len()) {
            const lv = self.layouts.getLayout(cur);
            if (lv.tag == .closure) {
                cur = lv.getClosure().captures_layout_idx;
            } else {
                return cur;
            }
        }
        return cur;
    }

    fn layoutByteSize(self: *const Builder, idx: layout_mod.Idx) u32 {
        const r = self.runtimeLayout(idx);
        if (@backingInt(r) >= self.layouts.layouts.len()) return 8;
        const lv = self.layouts.getLayout(r);
        if (lv.tag == .zst) return 0;
        return self.layouts.layoutSizeAlign(lv).size;
    }

    fn isZstLayout(self: *const Builder, idx: layout_mod.Idx) bool {
        return self.layoutByteSize(idx) == 0;
    }

    fn isAggregateLayout(self: *const Builder, idx: layout_mod.Idx) bool {
        const r = self.runtimeLayout(idx);
        if (@backingInt(r) >= self.layouts.layouts.len()) return false;
        const lv = self.layouts.getLayout(r);
        if (self.layouts.layoutSizeAlign(lv).size == 0) return false;
        // Discriminant-only tag unions (including `Bool` = `[False, True]`) are pure
        // scalar integers in GPRs, never stack-pointer-backed aggregates.
        if (self.discOnlyTagUnionSize(r) != null) return false;
        return lv.tag == .struct_ or lv.tag == .tag_union or lv.tag == .list or lv.tag == .list_of_zst or r == .str;
    }

    fn emitPtrOffset(self: *Builder, block: MachIR.BlockId, base_vr: MachIR.VReg, offset_bytes: i32) Allocator.Error!MachIR.VReg {
        if (offset_bytes == 0) return base_vr;
        const out = self.func.newVReg();
        if (offset_bytes > 0 and offset_bytes <= 4095) {
            try self.func.appendInst(block, .{ .add_imm = .{ .dst = out, .lhs = base_vr, .imm = @intCast(offset_bytes) } });
        } else {
            const off_vr = self.func.newVReg();
            try self.func.appendInst(block, .{ .const_i64 = .{ .dst = off_vr, .value = @as(i64, offset_bytes) } });
            try self.func.appendInst(block, .{ .add_wrap = .{ .dst = out, .lhs = base_vr, .rhs = off_vr } });
        }
        return out;
    }

    fn emitZeroBytes(self: *Builder, block: MachIR.BlockId, dst_ptr: MachIR.VReg, size_bytes: u32) Allocator.Error!void {
        if (size_bytes == 0) return;
        const zero = self.func.newVReg();
        try self.func.appendInst(block, .{ .const_i64 = .{ .dst = zero, .value = 0 } });
        var off: u32 = 0;
        while (off + 8 <= size_bytes) : (off += 8) {
            try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = @intCast(off), .value = zero, .kind = .u64 } });
        }
        if (off + 4 <= size_bytes) {
            try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = @intCast(off), .value = zero, .kind = .u32 } });
            off += 4;
        }
        if (off + 2 <= size_bytes) {
            try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = @intCast(off), .value = zero, .kind = .u16 } });
            off += 2;
        }
        if (off < size_bytes) {
            try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = @intCast(off), .value = zero, .kind = .u8 } });
        }
    }

    fn emitAllocWithRefcountConst(
        self: *Builder,
        block: MachIR.BlockId,
        elem_size: u32,
        elem_alignment: u32,
        contains_refcounted: bool,
        dst: MachIR.VReg,
    ) LowerError!void {
        // Exact inline lowering of `utils.allocateWithRefcount` for compile-time constant sizes/alignments
        // (matching LLVM's direct `roc_alloc` lowering; skips the `allocate_with_refcount` wrapper call):
        //   alignment      = max(8, elem_alignment)
        //   required_space = if (contains_refcounted) 16 else 8
        //   extra_bytes    = max(required_space, elem_alignment)
        //   raw_ptr        = roc_alloc(elem_size + extra_bytes, alignment)
        //   *(raw_ptr + extra_bytes - 8) = 1
        //   dst            = raw_ptr + extra_bytes
        const ptr_width: u64 = 8;
        const alignment: u64 = @max(ptr_width, elem_alignment);
        const required_space: u64 = if (contains_refcounted) 2 * ptr_width else ptr_width;
        const extra_bytes: u64 = @max(required_space, elem_alignment);
        std.debug.assert(extra_bytes <= 4095);
        const total_bytes: u64 = @as(u64, elem_size) + extra_bytes;
        const len_vr = try self.emitConstI64(block, @bitCast(total_bytes));
        const al_vr = try self.emitConstI64(block, @bitCast(alignment));
        const raw_ptr = self.func.newVReg();
        try self.emitCallRuntimeSymbol(block, .roc_alloc, &.{ len_vr, al_vr }, &.{raw_ptr});
        const rc_one = try self.emitConstI64(block, 1);
        try self.func.appendInst(block, .{ .store_mem = .{
            .base = raw_ptr,
            .offset_bytes = @intCast(extra_bytes - ptr_width),
            .value = rc_one,
            .kind = .u64,
        } });
        try self.func.appendInst(block, .{ .add_imm = .{
            .dst = dst,
            .lhs = raw_ptr,
            .imm = @intCast(extra_bytes),
        } });
    }

    fn emitRcHelperCallDirect(
        self: *Builder,
        block: MachIR.BlockId,
        value_local: LIR.LocalId,
        rc_helper: LIR.RcHelper,
        atomicity: LIR.RcAtomicity,
        count: u32,
        is_incref: bool,
    ) LowerError!MachIR.BlockId {
        const key = rc_helper.concrete;
        const target_key: u64 = (@as(u64, @backingInt(atomicity)) << layout_mod.RcHelperKey.encoded_bits) | key.encode();
        const val_layout = self.runtimeLayout(self.store.getLocal(value_local).layout_idx);
        // For a scalar `.box` explicit LIR incref/decref/free, lower the exact runtime RC operation
        // directly (inline single-thread `ldur`/`stur` fast path matching LLVM, or direct builtin call).
        if (self.layouts.getLayout(val_layout).tag == .box) {
            if (is_incref) {
                const v = try self.getOrCreateVReg(value_local);
                if (atomicity == .single_thread) {
                    const aligned = self.func.newVReg();
                    try self.func.appendInst(block, .{ .bit_and_imm = .{ .dst = aligned, .lhs = v, .imm = ~@as(u64, 7) } });
                    const check_rc_blk = try self.func.newBlock(false);
                    const store_blk = try self.func.newBlock(false);
                    const done_blk = try self.func.newBlock(false);
                    self.func.setTerm(block, .{ .branch_nz = .{
                        .cond = aligned,
                        .if_nonzero = check_rc_blk,
                        .if_zero = done_blk,
                    } });
                    const rc_vr = self.func.newVReg();
                    try self.func.appendInst(check_rc_blk, .{ .load_mem = .{
                        .dst = rc_vr,
                        .base = aligned,
                        .offset_bytes = -8,
                        .kind = .u64,
                    } });
                    self.func.setTerm(check_rc_blk, .{ .branch_nz = .{
                        .cond = rc_vr,
                        .if_nonzero = store_blk,
                        .if_zero = done_blk,
                    } });
                    const new_rc = self.func.newVReg();
                    if (count <= 4095) {
                        try self.func.appendInst(store_blk, .{ .add_imm = .{
                            .dst = new_rc,
                            .lhs = rc_vr,
                            .imm = @intCast(count),
                        } });
                    } else {
                        const cnt_vr = try self.emitConstI64(store_blk, @intCast(count));
                        try self.func.appendInst(store_blk, .{ .add_wrap = .{
                            .dst = new_rc,
                            .lhs = rc_vr,
                            .rhs = cnt_vr,
                        } });
                    }
                    try self.func.appendInst(store_blk, .{ .store_mem = .{
                        .base = aligned,
                        .offset_bytes = -8,
                        .value = new_rc,
                        .kind = .u64,
                    } });
                    self.func.setTerm(store_blk, .{ .jump = done_blk });
                    return done_blk;
                }
                const cnt_vr = try self.emitConstI64(block, @intCast(count));
                try self.emitCallBuiltin(block, .incref_data_ptr, &.{ v, cnt_vr }, &.{});
                return block;
            }
            const helper_plan = self.layouts.rcHelperPlan(key);
            if (helper_plan == .box_decref_queued or helper_plan == .box_free_queued) {
                const box_plan = if (helper_plan == .box_decref_queued)
                    helper_plan.box_decref_queued
                else
                    helper_plan.box_free_queued;
                const v = try self.getOrCreateVReg(value_local);
                if (helper_plan == .box_decref_queued and atomicity == .single_thread) {
                    const aligned = self.func.newVReg();
                    try self.func.appendInst(block, .{ .bit_and_imm = .{ .dst = aligned, .lhs = v, .imm = ~@as(u64, 7) } });
                    const check_rc_blk = try self.func.newBlock(false);
                    const dec_blk = try self.func.newBlock(false);
                    const slow_free_blk = try self.func.newBlock(true);
                    const done_blk = try self.func.newBlock(false);
                    self.func.setTerm(block, .{ .branch_nz = .{
                        .cond = aligned,
                        .if_nonzero = check_rc_blk,
                        .if_zero = done_blk,
                    } });
                    const rc_vr = self.func.newVReg();
                    try self.func.appendInst(check_rc_blk, .{ .load_mem = .{
                        .dst = rc_vr,
                        .base = aligned,
                        .offset_bytes = -8,
                        .kind = .u64,
                    } });
                    self.func.setTerm(check_rc_blk, .{ .branch_nz = .{
                        .cond = rc_vr,
                        .if_nonzero = dec_blk,
                        .if_zero = done_blk,
                    } });
                    const new_rc = self.func.newVReg();
                    try self.func.appendInst(dec_blk, .{ .sub_imm = .{
                        .dst = new_rc,
                        .lhs = rc_vr,
                        .imm = 1,
                    } });
                    try self.func.appendInst(dec_blk, .{ .store_mem = .{
                        .base = aligned,
                        .offset_bytes = -8,
                        .value = new_rc,
                        .kind = .u64,
                    } });
                    self.func.setTerm(dec_blk, .{ .branch_nz = .{
                        .cond = new_rc,
                        .if_nonzero = done_blk,
                        .if_zero = slow_free_blk,
                    } });
                    const align_vr = try self.emitConstI64(slow_free_blk, @intCast(box_plan.elem_alignment));
                    const child_key: u64 = (@as(u64, @backingInt(atomicity)) << layout_mod.RcHelperKey.encoded_bits) | box_plan.child.encode();
                    const child_fn_vr = self.func.newVReg();
                    try self.func.appendInst(slow_free_blk, .{ .load_addr = .{ .dst = child_fn_vr, .target = .{ .rc_helper = child_key } } });
                    const queue_vr = try self.emitConstI64(slow_free_blk, 0);
                    const free_mode_vr = try self.emitConstI64(slow_free_blk, @intCast(@backingInt(builtins.utils.DropMode.free)));
                    try self.emitCallBuiltin(slow_free_blk, .box_drop_queued, &.{ v, align_vr, child_fn_vr, queue_vr, free_mode_vr }, &.{});
                    self.func.setTerm(slow_free_blk, .{ .jump = done_blk });
                    return done_blk;
                }
                const mode: builtins.utils.DropMode = if (helper_plan == .box_decref_queued)
                    .decref_atomic
                else
                    .free;
                const align_vr = try self.emitConstI64(block, @intCast(box_plan.elem_alignment));
                const child_key: u64 = (@as(u64, @backingInt(atomicity)) << layout_mod.RcHelperKey.encoded_bits) | box_plan.child.encode();
                const child_fn_vr = self.func.newVReg();
                try self.func.appendInst(block, .{ .load_addr = .{ .dst = child_fn_vr, .target = .{ .rc_helper = child_key } } });
                const queue_vr = try self.emitConstI64(block, 0);
                const mode_vr = try self.emitConstI64(block, @intCast(@backingInt(mode)));
                try self.emitCallBuiltin(block, .box_drop_queued, &.{ v, align_vr, child_fn_vr, queue_vr, mode_vr }, &.{});
                return block;
            }
        }
        const val_ptr = if (self.isListOrStrLayout(val_layout)) blk_24b: {
            // Stage 24-byte `RocList`/`RocStr` headers through a reusable scratch slot so the
            // local's own stack slot never escapes to `call_rc_helper` (still mechanically
            // emitting the exact explicit LIR RC helper call).
            const orig_ptr = try self.getOrCreateVReg(value_local);
            const raw_w = try self.load24BWords(block, orig_ptr);
            const scratch_off = try self.getOrAlloc24BScratchSlot();
            try self.func.appendInst(block, .{ .store_stack = .{ .slot_offset = scratch_off, .value = raw_w[0], .kind = .u64 } });
            try self.func.appendInst(block, .{ .store_stack = .{ .slot_offset = scratch_off + 8, .value = raw_w[1], .kind = .u64 } });
            try self.func.appendInst(block, .{ .store_stack = .{ .slot_offset = scratch_off + 16, .value = raw_w[2], .kind = .u64 } });
            const scratch_ptr = self.func.newVReg();
            try self.func.appendInst(block, .{ .stack_addr = .{ .dst = scratch_ptr, .slot_offset = scratch_off } });
            break :blk_24b scratch_ptr;
        } else if (self.isAggregateLayout(val_layout))
            try self.getOrCreateVReg(value_local)
        else blk_tmp: {
            const slot_entry = try self.local_to_stack_slot.getOrPut(self.allocator, value_local);
            if (!slot_entry.found_existing) {
                slot_entry.value_ptr.* = try self.func.allocStackSlot(8, 8);
            }
            const ptr = self.func.newVReg();
            try self.func.appendInst(block, .{ .stack_addr = .{ .dst = ptr, .slot_offset = slot_entry.value_ptr.* } });
            const v = try self.getOrCreateVReg(value_local);
            try self.func.appendInst(block, .{ .store_mem = .{ .base = ptr, .offset_bytes = 0, .value = v, .kind = .u64 } });
            break :blk_tmp ptr;
        };
        try self.func.appendInst(block, .{ .call_rc_helper = .{
            .target_key = target_key,
            .value_ptr = val_ptr,
            .count = count,
            .is_incref = is_incref,
        } });
        return block;
    }

    fn emitRcHelperCall(
        self: *Builder,
        block: MachIR.BlockId,
        value_local: LIR.LocalId,
        rc_ref: LIR.RcHelperRef,
        atomicity: LIR.RcAtomicity,
        count: u32,
        is_incref: bool,
    ) LowerError!MachIR.BlockId {
        return self.emitRcHelperCallDirect(block, value_local, self.store.rcHelper(rc_ref), atomicity, count, is_incref);
    }

    fn isListOrStrLayout(self: *const Builder, idx: layout_mod.Idx) bool {
        if (idx == .str) return true;
        const lv = self.layouts.getLayout(idx);
        return lv.tag == .list or lv.tag == .list_of_zst or (lv.tag == .scalar and lv.getScalar().tag == .str);
    }

    fn load24BWords(self: *Builder, block: MachIR.BlockId, ptr: MachIR.VReg) Allocator.Error![3]MachIR.VReg {
        const w0 = self.func.newVReg();
        const w1 = self.func.newVReg();
        const w2 = self.func.newVReg();
        try self.func.appendInst(block, .{ .load_mem = .{ .dst = w0, .base = ptr, .offset_bytes = 0, .kind = .u64 } });
        try self.func.appendInst(block, .{ .load_mem = .{ .dst = w1, .base = ptr, .offset_bytes = 8, .kind = .u64 } });
        try self.func.appendInst(block, .{ .load_mem = .{ .dst = w2, .base = ptr, .offset_bytes = 16, .kind = .u64 } });
        return .{ w0, w1, w2 };
    }

    fn store24BWords(self: *Builder, block: MachIR.BlockId, dst_ptr: MachIR.VReg, w0: MachIR.VReg, w1: MachIR.VReg, w2: MachIR.VReg) Allocator.Error!void {
        try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = 0, .value = w0, .kind = .u64 } });
        try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = 8, .value = w1, .kind = .u64 } });
        try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = 16, .value = w2, .kind = .u64 } });
    }

    fn getOrAlloc24BScratchSlot(self: *Builder) Allocator.Error!u32 {
        if (self.call_24b_scratch_slot) |off| return off;
        const off = try self.func.allocStackSlot(24, 8);
        self.call_24b_scratch_slot = off;
        return off;
    }

    /// Invoke a C-ABI builtin whose first argument is a 24-byte `RocList`/`RocStr`
    /// out-pointer, staging the call through a reusable 24-byte scratch slot and
    /// storing the 3 resulting `u64` words into `dst_ptr` so `dst_ptr`'s stack slot
    /// never escapes (`MachOpt.promoteNonEscapingStackSlots` promotes it to VRegs).
    fn emitCallBuiltin24BOut(
        self: *Builder,
        block: MachIR.BlockId,
        builtin_fn: BuiltinFn,
        dst_ptr: MachIR.VReg,
        rest_args: []const MachIR.VReg,
    ) LowerError!void {
        const scratch_off = try self.getOrAlloc24BScratchSlot();
        const scratch_ptr = self.func.newVReg();
        try self.func.appendInst(block, .{ .stack_addr = .{ .dst = scratch_ptr, .slot_offset = scratch_off } });
        var call_args: [16]MachIR.VReg = undefined;
        if (1 + rest_args.len > call_args.len) return error.UnsupportedStmt;
        call_args[0] = scratch_ptr;
        @memcpy(call_args[1 .. 1 + rest_args.len], rest_args);
        try self.emitCallBuiltin(block, builtin_fn, call_args[0 .. 1 + rest_args.len], &.{});
        const w0 = self.func.newVReg();
        const w1 = self.func.newVReg();
        const w2 = self.func.newVReg();
        try self.func.appendInst(block, .{ .load_stack = .{ .dst = w0, .slot_offset = scratch_off, .kind = .u64 } });
        try self.func.appendInst(block, .{ .load_stack = .{ .dst = w1, .slot_offset = scratch_off + 8, .kind = .u64 } });
        try self.func.appendInst(block, .{ .load_stack = .{ .dst = w2, .slot_offset = scratch_off + 16, .kind = .u64 } });
        try self.store24BWords(block, dst_ptr, w0, w1, w2);
    }

    fn allocOrGetLocalStackSlot(self: *Builder, local: LIR.LocalId) Allocator.Error!u32 {
        const entry = try self.local_to_stack_slot.getOrPut(self.allocator, local);
        if (!entry.found_existing) {
            const idx = self.runtimeLayout(self.store.getLocal(local).layout_idx);
            const sa = self.layouts.layoutSizeAlign(self.layouts.getLayout(idx));
            // Round up to a multiple of 8 bytes so multi-word u64 loads/stores are always in-bounds.
            const slot_bytes = @max((sa.size + 7) & ~@as(u32, 7), 8);
            const slot_align = @max(@as(u32, @intCast(sa.alignment.toByteUnits())), 8);
            entry.value_ptr.* = try self.func.allocStackSlot(slot_bytes, slot_align);
        }
        return entry.value_ptr.*;
    }

    fn getOrCreateAggregateSlot(self: *Builder, block: MachIR.BlockId, local: LIR.LocalId) Allocator.Error!MachIR.VReg {
        std.debug.assert(!self.readonly_ptr_params.contains(local));
        if (self.direct_sret_locals.get(local)) |sret_off| {
            if (sret_off == 0) return self.sret_ptr_vr.?;
            return self.emitPtrOffset(block, self.sret_ptr_vr.?, @intCast(sret_off));
        }
        const vr = try self.getOrCreateVReg(local);
        const slot_off = try self.allocOrGetLocalStackSlot(local);
        try self.func.appendInst(block, .{ .stack_addr = .{ .dst = vr, .slot_offset = slot_off } });
        return vr;
    }

    fn emitFreshAggregateSlotPtr(self: *Builder, block: MachIR.BlockId, local: LIR.LocalId) Allocator.Error!MachIR.VReg {
        std.debug.assert(!self.readonly_ptr_params.contains(local));
        if (self.direct_sret_locals.get(local)) |sret_off| {
            if (sret_off == 0) return self.sret_ptr_vr.?;
            return self.emitPtrOffset(block, self.sret_ptr_vr.?, @intCast(sret_off));
        }
        const slot_off = try self.allocOrGetLocalStackSlot(local);
        const tmp = self.func.newVReg();
        try self.func.appendInst(block, .{ .stack_addr = .{ .dst = tmp, .slot_offset = slot_off } });
        return tmp;
    }

    fn emitDirectDestPtr(self: *Builder, block: MachIR.BlockId, dd: DirectDest) Allocator.Error!MachIR.VReg {
        if (self.direct_sret_locals.get(dd.root)) |sret_off| {
            const total_off = sret_off + dd.offset_bytes;
            if (total_off == 0) return self.sret_ptr_vr.?;
            return self.emitPtrOffset(block, self.sret_ptr_vr.?, @intCast(total_off));
        }
        const root_vr = try self.getOrCreateAggregateSlot(block, dd.root);
        if (dd.offset_bytes == 0) return root_vr;
        return self.emitPtrOffset(block, root_vr, @intCast(dd.offset_bytes));
    }

    fn isDirectChildOf(self: *const Builder, child: LIR.LocalId, parent: LIR.LocalId) bool {
        if (self.direct_dest.get(child)) |dd| {
            if (dd.parent == parent) return true;
        }
        if (self.direct_sret_parent.get(child)) |sp| {
            if (sp == parent) return true;
        }
        return false;
    }

    fn emitZeroTailPadding(
        self: *Builder,
        block: MachIR.BlockId,
        base_vr: MachIR.VReg,
        total_sz: u32,
        has_direct_children: bool,
    ) Allocator.Error!void {
        if (total_sz % 8 == 0 or total_sz == 1 or total_sz == 2 or total_sz == 4) return;
        const zero = self.func.newVReg();
        try self.func.appendInst(block, .{ .const_i64 = .{ .dst = zero, .value = 0 } });
        if (!has_direct_children) {
            try self.func.appendInst(block, .{ .store_mem = .{
                .base = base_vr,
                .offset_bytes = @intCast((total_sz / 8) * 8),
                .value = zero,
                .kind = .u64,
            } });
            return;
        }
        // When direct children were already written inside `[0, total_sz)`, zero only
        // the exact trailing padding bytes `[total_sz, aligned_sz)` so `[0, total_sz)` is untouched.
        const aligned_sz = (total_sz + 7) & ~@as(u32, 7);
        var off: u32 = total_sz;
        while (off + 4 <= aligned_sz) : (off += 4) {
            try self.func.appendInst(block, .{ .store_mem = .{ .base = base_vr, .offset_bytes = @intCast(off), .value = zero, .kind = .u32 } });
        }
        while (off + 2 <= aligned_sz) : (off += 2) {
            try self.func.appendInst(block, .{ .store_mem = .{ .base = base_vr, .offset_bytes = @intCast(off), .value = zero, .kind = .u16 } });
        }
        while (off < aligned_sz) : (off += 1) {
            try self.func.appendInst(block, .{ .store_mem = .{ .base = base_vr, .offset_bytes = @intCast(off), .value = zero, .kind = .u8 } });
        }
    }

    const ByteRange = struct { start: u32, end: u32 };

    fn emitByteCopyExcluding(
        self: *Builder,
        block: MachIR.BlockId,
        dst_ptr: MachIR.VReg,
        src_ptr: MachIR.VReg,
        total_sz: u32,
        excluded: []ByteRange,
    ) Allocator.Error!void {
        if (excluded.len == 0) {
            try self.emitByteCopy(block, dst_ptr, src_ptr, total_sz);
            return;
        }
        // Insertion-sort excluded ranges by start offset (typically 1..4 entries).
        var i: usize = 1;
        while (i < excluded.len) : (i += 1) {
            const key = excluded[i];
            var j: usize = i;
            while (j > 0 and excluded[j - 1].start > key.start) : (j -= 1) {
                excluded[j] = excluded[j - 1];
            }
            excluded[j] = key;
        }
        var cursor: u32 = 0;
        for (excluded) |r| {
            if (r.start > cursor) {
                const seg_len = r.start - cursor;
                const d = try self.emitPtrOffset(block, dst_ptr, @intCast(cursor));
                const s = try self.emitPtrOffset(block, src_ptr, @intCast(cursor));
                try self.emitByteCopy(block, d, s, seg_len);
            }
            if (r.end > cursor) cursor = r.end;
        }
        if (cursor < total_sz) {
            const seg_len = total_sz - cursor;
            const d = try self.emitPtrOffset(block, dst_ptr, @intCast(cursor));
            const s = try self.emitPtrOffset(block, src_ptr, @intCast(cursor));
            try self.emitByteCopy(block, d, s, seg_len);
        }
    }

    fn normalizeConstForLayout(val: i64, idx: layout_mod.Idx) i64 {
        const u: u64 = @bitCast(val);
        if (idx == .bool) return if (val != 0) 1 else 0;
        if (idx == .u8) return @bitCast(u & 0xFF);
        if (idx == .u16) return @bitCast(u & 0xFFFF);
        if (idx == .u32) return @bitCast(u & 0xFFFF_FFFF);
        if (idx == .i8) return @as(i8, @truncate(val));
        if (idx == .i16) return @as(i16, @truncate(val));
        if (idx == .i32) return @as(i32, @truncate(val));
        return val;
    }

    const bulk_copy_threshold_bytes: u32 = 64;

    fn emitByteCopy(self: *Builder, block: MachIR.BlockId, dst_ptr: MachIR.VReg, src_ptr: MachIR.VReg, size_bytes: u32) Allocator.Error!void {
        if (size_bytes == 0) return;
        if (size_bytes > bulk_copy_threshold_bytes) {
            try self.func.appendInst(block, .{ .mem_copy = .{ .dst = dst_ptr, .src = src_ptr, .size_bytes = size_bytes } });
            return;
        }
        var off: u32 = 0;
        while (off + 8 <= size_bytes) : (off += 8) {
            const tmp = self.func.newVReg();
            try self.func.appendInst(block, .{ .load_mem = .{ .dst = tmp, .base = src_ptr, .offset_bytes = @intCast(off), .kind = .u64 } });
            try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = @intCast(off), .value = tmp, .kind = .u64 } });
        }
        if (off + 4 <= size_bytes) {
            const tmp = self.func.newVReg();
            try self.func.appendInst(block, .{ .load_mem = .{ .dst = tmp, .base = src_ptr, .offset_bytes = @intCast(off), .kind = .u32 } });
            try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = @intCast(off), .value = tmp, .kind = .u32 } });
            off += 4;
        }
        if (off + 2 <= size_bytes) {
            const tmp = self.func.newVReg();
            try self.func.appendInst(block, .{ .load_mem = .{ .dst = tmp, .base = src_ptr, .offset_bytes = @intCast(off), .kind = .u16 } });
            try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = @intCast(off), .value = tmp, .kind = .u16 } });
            off += 2;
        }
        if (off < size_bytes) {
            const tmp = self.func.newVReg();
            try self.func.appendInst(block, .{ .load_mem = .{ .dst = tmp, .base = src_ptr, .offset_bytes = @intCast(off), .kind = .u8 } });
            try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = @intCast(off), .value = tmp, .kind = .u8 } });
        }
    }

    /// Z3 #296: 128-bit SIMD bulk copy (`vload128`/`vstore128`) for heap/box aggregate copies `>= 16` bytes.
    fn emitByteCopySimd(self: *Builder, block: MachIR.BlockId, dst_ptr: MachIR.VReg, src_ptr: MachIR.VReg, size_bytes: u32) Allocator.Error!void {
        if (size_bytes == 0) return;
        if (size_bytes > bulk_copy_threshold_bytes) {
            try self.func.appendInst(block, .{ .mem_copy = .{ .dst = dst_ptr, .src = src_ptr, .size_bytes = size_bytes } });
            return;
        }
        var off: u32 = 0;
        while (off + 16 <= size_bytes) : (off += 16) {
            const tmp = try self.func.newVecReg();
            try self.func.appendInst(block, .{ .vload128 = .{ .dst = tmp, .base = src_ptr, .offset_bytes = @intCast(off) } });
            try self.func.appendInst(block, .{ .vstore128 = .{ .base = dst_ptr, .offset_bytes = @intCast(off), .value = tmp } });
        }
        while (off + 8 <= size_bytes) : (off += 8) {
            const tmp = self.func.newVReg();
            try self.func.appendInst(block, .{ .load_mem = .{ .dst = tmp, .base = src_ptr, .offset_bytes = @intCast(off), .kind = .u64 } });
            try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = @intCast(off), .value = tmp, .kind = .u64 } });
        }
        if (off + 4 <= size_bytes) {
            const tmp = self.func.newVReg();
            try self.func.appendInst(block, .{ .load_mem = .{ .dst = tmp, .base = src_ptr, .offset_bytes = @intCast(off), .kind = .u32 } });
            try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = @intCast(off), .value = tmp, .kind = .u32 } });
            off += 4;
        }
        if (off + 2 <= size_bytes) {
            const tmp = self.func.newVReg();
            try self.func.appendInst(block, .{ .load_mem = .{ .dst = tmp, .base = src_ptr, .offset_bytes = @intCast(off), .kind = .u16 } });
            try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = @intCast(off), .value = tmp, .kind = .u16 } });
            off += 2;
        }
        if (off < size_bytes) {
            const tmp = self.func.newVReg();
            try self.func.appendInst(block, .{ .load_mem = .{ .dst = tmp, .base = src_ptr, .offset_bytes = @intCast(off), .kind = .u8 } });
            try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = @intCast(off), .value = tmp, .kind = .u8 } });
        }
    }

    fn emitStoreListWords(self: *Builder, block: MachIR.BlockId, dst_ptr: MachIR.VReg, bytes_vr: MachIR.VReg, len_vr: MachIR.VReg, cap_vr: MachIR.VReg) Allocator.Error!void {
        try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = list_bytes_offset, .value = bytes_vr, .kind = .u64 } });
        try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = list_len_offset, .value = len_vr, .kind = .u64 } });
        try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = list_cap_offset, .value = cap_vr, .kind = .u64 } });
    }

    fn emitElemAddr(self: *Builder, block: MachIR.BlockId, bytes_ptr: MachIR.VReg, idx_vr: MachIR.VReg, elem_size: u32) Allocator.Error!MachIR.VReg {
        const off_vr = if (elem_size == 1) idx_vr else blk_off: {
            const sz_vr = try self.emitConstI64(block, @intCast(elem_size));
            const prod_vr = self.func.newVReg();
            try self.func.appendInst(block, .{ .mul_wrap = .{ .dst = prod_vr, .lhs = idx_vr, .rhs = sz_vr } });
            break :blk_off prod_vr;
        };
        const elem_dst = self.func.newVReg();
        try self.func.appendInst(block, .{ .add_wrap = .{ .dst = elem_dst, .lhs = bytes_ptr, .rhs = off_vr } });
        return elem_dst;
    }

    fn emitStoreLocalAtPtr(self: *Builder, block: MachIR.BlockId, dst_ptr: MachIR.VReg, local: LIR.LocalId, elem_layout: layout_mod.Idx, elem_size: u32) LowerError!void {
        if (elem_size == 0) return;
        const elem_vr = try self.getOrCreateVReg(local);
        if (self.isAggregateLayout(elem_layout)) {
            try self.emitByteCopy(block, dst_ptr, elem_vr, elem_size);
        } else if (is128BitLayout(elem_layout)) {
            const elem_hi = try self.getOrCreateVRegHi(local);
            try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = 0, .value = elem_vr, .kind = .u64 } });
            try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = 8, .value = elem_hi, .kind = .u64 } });
        } else if (self.isVectorLayout(elem_layout)) {
            try self.func.appendInst(block, .{ .vstore128 = .{ .base = dst_ptr, .offset_bytes = 0, .value = elem_vr } });
        } else if (self.memKindForLayout(elem_layout)) |mk| {
            try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = 0, .value = elem_vr, .kind = mk } });
        } else {
            return error.UnsupportedStmt;
        }
    }

    fn emitByteSwap(self: *Builder, block: MachIR.BlockId, p1: MachIR.VReg, p2: MachIR.VReg, size_bytes: u32) Allocator.Error!void {
        var off: u32 = 0;
        // Pair 16-byte chunks consecutively so AArch64 emits `LDP`/`STP` pairs (4 ops instead of 8!).
        while (off + 16 <= size_bytes) : (off += 16) {
            const a0 = self.func.newVReg();
            const a1 = self.func.newVReg();
            const b0 = self.func.newVReg();
            const b1 = self.func.newVReg();
            try self.func.appendInst(block, .{ .load_mem = .{ .dst = a0, .base = p1, .offset_bytes = @intCast(off), .kind = .u64 } });
            try self.func.appendInst(block, .{ .load_mem = .{ .dst = a1, .base = p1, .offset_bytes = @intCast(off + 8), .kind = .u64 } });
            try self.func.appendInst(block, .{ .load_mem = .{ .dst = b0, .base = p2, .offset_bytes = @intCast(off), .kind = .u64 } });
            try self.func.appendInst(block, .{ .load_mem = .{ .dst = b1, .base = p2, .offset_bytes = @intCast(off + 8), .kind = .u64 } });
            try self.func.appendInst(block, .{ .store_mem = .{ .base = p1, .offset_bytes = @intCast(off), .value = b0, .kind = .u64 } });
            try self.func.appendInst(block, .{ .store_mem = .{ .base = p1, .offset_bytes = @intCast(off + 8), .value = b1, .kind = .u64 } });
            try self.func.appendInst(block, .{ .store_mem = .{ .base = p2, .offset_bytes = @intCast(off), .value = a0, .kind = .u64 } });
            try self.func.appendInst(block, .{ .store_mem = .{ .base = p2, .offset_bytes = @intCast(off + 8), .value = a1, .kind = .u64 } });
        }
        while (off + 8 <= size_bytes) : (off += 8) {
            const a = self.func.newVReg();
            const b = self.func.newVReg();
            try self.func.appendInst(block, .{ .load_mem = .{ .dst = a, .base = p1, .offset_bytes = @intCast(off), .kind = .u64 } });
            try self.func.appendInst(block, .{ .load_mem = .{ .dst = b, .base = p2, .offset_bytes = @intCast(off), .kind = .u64 } });
            try self.func.appendInst(block, .{ .store_mem = .{ .base = p1, .offset_bytes = @intCast(off), .value = b, .kind = .u64 } });
            try self.func.appendInst(block, .{ .store_mem = .{ .base = p2, .offset_bytes = @intCast(off), .value = a, .kind = .u64 } });
        }
        if (off + 4 <= size_bytes) {
            const a = self.func.newVReg();
            const b = self.func.newVReg();
            try self.func.appendInst(block, .{ .load_mem = .{ .dst = a, .base = p1, .offset_bytes = @intCast(off), .kind = .u32 } });
            try self.func.appendInst(block, .{ .load_mem = .{ .dst = b, .base = p2, .offset_bytes = @intCast(off), .kind = .u32 } });
            try self.func.appendInst(block, .{ .store_mem = .{ .base = p1, .offset_bytes = @intCast(off), .value = b, .kind = .u32 } });
            try self.func.appendInst(block, .{ .store_mem = .{ .base = p2, .offset_bytes = @intCast(off), .value = a, .kind = .u32 } });
            off += 4;
        }
        if (off + 2 <= size_bytes) {
            const a = self.func.newVReg();
            const b = self.func.newVReg();
            try self.func.appendInst(block, .{ .load_mem = .{ .dst = a, .base = p1, .offset_bytes = @intCast(off), .kind = .u16 } });
            try self.func.appendInst(block, .{ .load_mem = .{ .dst = b, .base = p2, .offset_bytes = @intCast(off), .kind = .u16 } });
            try self.func.appendInst(block, .{ .store_mem = .{ .base = p1, .offset_bytes = @intCast(off), .value = b, .kind = .u16 } });
            try self.func.appendInst(block, .{ .store_mem = .{ .base = p2, .offset_bytes = @intCast(off), .value = a, .kind = .u16 } });
            off += 2;
        }
        if (off < size_bytes) {
            const a = self.func.newVReg();
            const b = self.func.newVReg();
            try self.func.appendInst(block, .{ .load_mem = .{ .dst = a, .base = p1, .offset_bytes = @intCast(off), .kind = .u8 } });
            try self.func.appendInst(block, .{ .load_mem = .{ .dst = b, .base = p2, .offset_bytes = @intCast(off), .kind = .u8 } });
            try self.func.appendInst(block, .{ .store_mem = .{ .base = p1, .offset_bytes = @intCast(off), .value = b, .kind = .u8 } });
            try self.func.appendInst(block, .{ .store_mem = .{ .base = p2, .offset_bytes = @intCast(off), .value = a, .kind = .u8 } });
        }
    }

    fn getOrCreateVReg(self: *Builder, local: LIR.LocalId) Allocator.Error!MachIR.VReg {
        const entry = try self.local_to_vreg.getOrPut(self.allocator, local);
        if (!entry.found_existing) {
            const idx = self.runtimeLayout(self.store.getLocal(local).layout_idx);
            entry.value_ptr.* = if (self.isVectorLayout(idx))
                try self.func.newVecReg()
            else if (isFloatLayout(idx))
                try self.func.newFReg()
            else
                self.func.newVReg();
        }
        return entry.value_ptr.*;
    }

    fn getOrCreateVRegHi(self: *Builder, local: LIR.LocalId) Allocator.Error!MachIR.VReg {
        const entry = try self.local_to_vreg_hi.getOrPut(self.allocator, local);
        if (!entry.found_existing) {
            entry.value_ptr.* = self.func.newVReg();
        }
        return entry.value_ptr.*;
    }

    fn getOrCreateTrapBlock(self: *Builder, message: []const u8) Allocator.Error!MachIR.BlockId {
        const code = try self.func.internTrapMessage(message);
        for (self.trap_blocks.items) |entry| {
            if (entry.code == code) return entry.block;
        }
        const b = try self.func.newBlock(true);
        self.func.setTerm(b, .{ .trap = code });
        try self.trap_blocks.append(self.allocator, .{ .code = code, .block = b });
        return b;
    }

    fn bumpStrSliceUse(self: *Builder, local: LIR.LocalId) Allocator.Error!void {
        const entry = try self.str_slice_use_count.getOrPut(self.allocator, local);
        if (entry.found_existing) {
            entry.value_ptr.* +|= 1;
        } else {
            entry.value_ptr.* = 1;
        }
    }

    fn bumpLocalDef(self: *Builder, local: LIR.LocalId) Allocator.Error!void {
        const gop = try self.local_def_count.getOrPut(self.allocator, local);
        if (!gop.found_existing) {
            gop.value_ptr.* = 1;
        } else {
            gop.value_ptr.* +|= 1;
        }
    }

    fn bumpLocalRead(self: *Builder, local: LIR.LocalId) Allocator.Error!void {
        const gop = try self.local_read_count.getOrPut(self.allocator, local);
        if (!gop.found_existing) {
            gop.value_ptr.* = 1;
        } else {
            gop.value_ptr.* +|= 1;
        }
    }

    fn bumpLocalSpanReads(self: *Builder, span: LIR.LocalSpan) Allocator.Error!void {
        const locals = self.store.getLocalSpan(span);
        for (0..locals.len) |i| {
            try self.bumpLocalRead(GuardedList.at(locals, i));
        }
    }

    fn bumpLocalRetRead(self: *Builder, local: LIR.LocalId) Allocator.Error!void {
        const e = try self.local_ret_read_count.getOrPut(self.allocator, local);
        if (!e.found_existing) {
            e.value_ptr.* = 1;
        } else {
            e.value_ptr.* +|= 1;
        }
    }

    fn preAliasRoot(self: *const Builder, local: LIR.LocalId) LIR.LocalId {
        var cur = local;
        var steps: u32 = 0;
        while (steps < 32) : (steps += 1) {
            cur = self.pre_alias_parent.get(cur) orelse break;
        }
        return cur;
    }

    fn isImmutableLocal(self: *const Builder, local: LIR.LocalId) bool {
        if (self.local_in_place_mutated.contains(local)) return false;
        return (self.local_def_count.get(local) orelse 0) <= 1;
    }

    /// True iff an aggregate write (`set_local` or `assign_ref`) targeting `dst` from `src`
    /// can alias `src`'s pointer directly (`mov dst_vr, src_ptr`) without copying bytes:
    /// `dst` is never partially mutated or `sret`-bound, `src` is immutable (not a direct-dest
    /// child), and `src` cannot be re-executed/overwritten while `dst` remains live.
    fn canZeroCopyAliasSource(self: *const Builder, dst: LIR.LocalId, src: LIR.LocalId) bool {
        if (dst == src) return false;
        if (self.local_partial_mutated.contains(dst)) return false;
        if (self.direct_sret_locals.contains(dst)) return false;
        if (self.direct_dest.contains(src)) return false;
        if (self.ephemeral_alias_locals.contains(src)) return false;
        if (!self.isImmutableLocal(src)) return false;
        // Never create a multi-slot pointer phi for a 24-byte `RocList`/`RocStr`
        // non-loop join parameter in a procedure with loops: a 3-word `u64` copy
        // folds cleanly to `load_stack`/`store_stack` and lets SROA promote
        // `(ptr, len, cap)` directly into pure virtual registers.
        if (self.proc_has_loops and self.non_loop_join_params.contains(dst)) {
            if (self.isListOrStrLayout(self.runtimeLayout(self.store.getLocal(dst).layout_idx))) {
                return false;
            }
        }
        const root = self.preAliasRoot(src);
        if (self.static_data_ro_locals.contains(root)) return true;
        if (self.param_locals.contains(root) and !self.local_written.contains(root)) return true;
        if (!self.proc_has_loops) return true;
        return self.non_loop_join_params.contains(dst);
    }

    fn stmtExactReadCount(self: *const Builder, stmt: *const LIR.CFStmt, needle: LIR.LocalId) u32 {
        var cnt: u32 = 0;
        switch (stmt.*) {
            .assign_ref => |s| {
                if (s.op.source == needle) cnt += 1;
            },
            .set_local => |s| {
                if (s.value == needle) cnt += 1;
            },
            .store_struct => |s| {
                if (s.dest == needle) cnt += 1;
                const fs = self.store.getLocalSpan(s.fields);
                for (0..fs.len) |i| {
                    if (GuardedList.at(fs, i) == needle) cnt += 1;
                }
            },
            .store_tag => |s| {
                if (s.dest == needle) cnt += 1;
                if (s.payload == needle) cnt += 1;
            },
            .assign_struct => |s| {
                const fs = self.store.getLocalSpan(s.fields);
                for (0..fs.len) |i| {
                    if (GuardedList.at(fs, i) == needle) cnt += 1;
                }
            },
            .assign_tag => |s| {
                if (s.payload == needle) cnt += 1;
            },
            .assign_list => |s| {
                const es = self.store.getLocalSpan(s.elems);
                for (0..es.len) |i| {
                    if (GuardedList.at(es, i) == needle) cnt += 1;
                }
            },
            .assign_low_level => |s| {
                const as = self.store.getLocalSpan(s.args);
                for (0..as.len) |i| {
                    if (GuardedList.at(as, i) == needle) cnt += 1;
                }
            },
            .assign_call => |s| {
                const as = self.store.getLocalSpan(s.args);
                for (0..as.len) |i| {
                    if (GuardedList.at(as, i) == needle) cnt += 1;
                }
            },
            .assign_call_erased => |s| {
                const assign = self.store.stmtRow(s.data);
                if (assign.closure == needle) cnt += 1;
                const as = self.store.getLocalSpan(assign.args);
                for (0..as.len) |i| {
                    if (GuardedList.at(as, i) == needle) cnt += 1;
                }
            },
            .assign_packed_erased_fn => |s| {
                const assign = self.store.stmtRow(s.data);
                if (assign.reuse.get() == needle) cnt += 1;
                if (assign.capture.get() == needle) cnt += 1;
            },
            .incref => |s| {
                if (s.value == needle) cnt += 1;
            },
            .decref => |s| {
                if (s.value == needle) cnt += 1;
            },
            .decref_if_initialized => |s| {
                if (s.value == needle) cnt += 1;
                if (s.cond == needle) cnt += 1;
            },
            .free => |s| {
                if (s.value == needle) cnt += 1;
            },
            .arena_enter, .arena_exit => {},
            .debug => |s| {
                if (s.message == needle) cnt += 1;
            },
            .expect => |s| {
                if (s.condition == needle) cnt += 1;
            },
            .ret => |s| {
                if (s.value == needle) cnt += 1;
            },
            .switch_stmt => |s| {
                if (s.cond == needle) cnt += 1;
            },
            .switch_initialized_payload => |s| {
                if (s.cond == needle) cnt += 1;
            },
            .str_match => |s| {
                if (s.source == needle) cnt += 1;
            },
            .str_match_set => |s| {
                if (s.source == needle) cnt += 1;
            },
            .crash => |s| switch (s.msg) {
                .local => |l| {
                    if (l == needle) cnt += 1;
                },
                .literal => {},
            },
            .expect_err => |s| {
                if (s.message == needle) cnt += 1;
            },
            .init_uninitialized,
            .assign_literal,
            .join,
            .jump,
            .comptime_exhaustiveness_failed,
            .runtime_error,
            .dyn,
            => {},
        }
        return cnt;
    }

    /// True iff immutable aggregate projection `target` of mutable `source` consumes ALL
    /// of its reads along an unshared straight-line chain starting at `next_stmt` before
    /// `source` (or its alias root) can be written again. When true, `target` may safely
    /// alias `source + offset` ephemerally (never re-aliased downstream).
    fn canEphemerallyAliasBeforeSourceWrite(
        self: *const Builder,
        next_stmt: LIR.CFStmtId,
        target: LIR.LocalId,
        source: LIR.LocalId,
    ) bool {
        if (!self.isImmutableLocal(target)) return false;
        if (self.param_locals.contains(target)) return false;
        if (self.direct_sret_locals.contains(target)) return false;
        if (self.direct_dest.contains(target)) return false;
        if (self.ephemeral_alias_locals.contains(source)) return false;
        const total_reads = self.local_read_count.get(target) orelse 0;
        if (total_reads == 0) return false;
        const src_root = self.aliasRoot(source);

        var cur = next_stmt;
        var reads_seen: u32 = 0;
        var steps: u32 = 0;
        while (steps < 32) : (steps += 1) {
            if ((self.pred_counts.get(cur) orelse 0) != 1) return false;
            const cstmt = self.store.getCFStmtImmediate(cur);
            if (stmtWriteTarget(cstmt)) |wt| {
                if (wt == source or wt == src_root) return false;
                if (self.direct_dest.get(wt)) |wdd| {
                    if (wdd.root == source or wdd.root == src_root) return false;
                }
            }
            reads_seen += self.stmtExactReadCount(cstmt, target);
            if (reads_seen >= total_reads) return true;
            cur = self.straightLineNext(cstmt) orelse return false;
        }
        return false;
    }

    /// Detect loop joins (joins whose `body` can jump back to themselves) vs acyclic joins.
    fn analyzeLoops(self: *Builder) Allocator.Error!void {
        var loop_join_params: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
        defer loop_join_params.deinit(self.allocator);
        var acyclic_candidates: std.ArrayList(LIR.LocalId) = .empty;
        defer acyclic_candidates.deinit(self.allocator);

        var work: std.ArrayList(LIR.CFStmtId) = .empty;
        defer work.deinit(self.allocator);
        var visited: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
        defer visited.deinit(self.allocator);

        for (self.reachable_stmts.items) |sid| {
            const stmt = self.store.getCFStmtImmediate(sid);
            if (stmt.* != .join) continue;
            const j = stmt.join;
            work.clearRetainingCapacity();
            visited.clearRetainingCapacity();
            try work.append(self.allocator, j.body);
            try visited.put(self.allocator, j.body, {});
            var is_loop = false;

            const pushVis = struct {
                fn add(
                    allocator: Allocator,
                    vis: *collections.DenseMapUnmanaged(LIR.CFStmtId, void),
                    stk: *std.ArrayList(LIR.CFStmtId),
                    target: LIR.CFStmtId,
                ) Allocator.Error!void {
                    const e = try vis.getOrPut(allocator, target);
                    if (!e.found_existing) try stk.append(allocator, target);
                }
            }.add;

            while (work.pop()) |cur| {
                const cs = self.store.getCFStmtImmediate(cur);
                switch (cs.*) {
                    .jump => |jp| {
                        if (jp.target == j.id) {
                            is_loop = true;
                            break;
                        }
                    },
                    .switch_stmt => |sw| {
                        const brs = self.store.getCFSwitchBranches(sw.branches);
                        for (0..brs.len) |bi| {
                            try pushVis(self.allocator, &visited, &work, GuardedList.at(brs, bi).body);
                        }
                        try pushVis(self.allocator, &visited, &work, sw.default_branch);
                    },
                    .switch_initialized_payload => |sw| {
                        try pushVis(self.allocator, &visited, &work, sw.initialized_branch);
                        try pushVis(self.allocator, &visited, &work, sw.uninitialized_branch);
                    },
                    .str_match => |sm| {
                        try pushVis(self.allocator, &visited, &work, sm.on_match);
                        try pushVis(self.allocator, &visited, &work, sm.on_miss);
                    },
                    .str_match_set => |sm| {
                        const arms = self.store.getStrMatchArms(sm.arms);
                        for (0..arms.len) |ai| {
                            try pushVis(self.allocator, &visited, &work, GuardedList.at(arms, ai).on_match);
                        }
                        try pushVis(self.allocator, &visited, &work, sm.on_miss);
                    },
                    .join => |nj| {
                        try pushVis(self.allocator, &visited, &work, nj.remainder);
                        try pushVis(self.allocator, &visited, &work, nj.body);
                    },
                    .init_uninitialized => |s| try pushVis(self.allocator, &visited, &work, s.next),
                    .assign_literal => |s| try pushVis(self.allocator, &visited, &work, s.next),
                    .assign_ref => |s| try pushVis(self.allocator, &visited, &work, s.next),
                    .set_local => |s| try pushVis(self.allocator, &visited, &work, s.next),
                    .store_struct => |s| try pushVis(self.allocator, &visited, &work, s.next),
                    .store_tag => |s| try pushVis(self.allocator, &visited, &work, s.next),
                    .assign_struct => |s| try pushVis(self.allocator, &visited, &work, s.next),
                    .assign_tag => |s| try pushVis(self.allocator, &visited, &work, s.next),
                    .assign_list => |s| try pushVis(self.allocator, &visited, &work, s.next),
                    .assign_low_level => |s| try pushVis(self.allocator, &visited, &work, s.next),
                    .assign_call => |s| {
                        if (self.store.stmtRowOrDefault(s.extra).frame_call == .ordinary) {
                            try pushVis(self.allocator, &visited, &work, s.next);
                        }
                    },
                    .assign_call_erased => |s| try pushVis(self.allocator, &visited, &work, s.next),
                    .assign_packed_erased_fn => |s| try pushVis(self.allocator, &visited, &work, s.next),
                    .incref => |s| try pushVis(self.allocator, &visited, &work, s.next),
                    .decref => |s| try pushVis(self.allocator, &visited, &work, s.next),
                    .decref_if_initialized => |s| try pushVis(self.allocator, &visited, &work, s.next),
                    .free => |s| try pushVis(self.allocator, &visited, &work, s.next),
                    inline .arena_enter, .arena_exit => |s| try pushVis(self.allocator, &visited, &work, s.next),
                    .debug => |s| try pushVis(self.allocator, &visited, &work, s.next),
                    .expect => |s| try pushVis(self.allocator, &visited, &work, s.next),
                    .ret,
                    .crash,
                    .expect_err,
                    .comptime_exhaustiveness_failed,
                    .runtime_error,
                    .dyn,
                    => {},
                }
            }

            const jparams = self.store.getLocalSpan(j.params);
            if (is_loop) {
                self.proc_has_loops = true;
                for (0..jparams.len) |pi| {
                    try loop_join_params.put(self.allocator, GuardedList.at(jparams, pi), {});
                }
            } else {
                for (0..jparams.len) |pi| {
                    try acyclic_candidates.append(self.allocator, GuardedList.at(jparams, pi));
                }
            }
        }

        for (acyclic_candidates.items) |jp| {
            if (!loop_join_params.contains(jp)) {
                try self.non_loop_join_params.put(self.allocator, jp, {});
            }
        }
    }

    fn aliasRoot(self: *const Builder, local: LIR.LocalId) LIR.LocalId {
        var cur = local;
        var steps: u32 = 0;
        while (steps < 32) : (steps += 1) {
            cur = self.alias_root.get(cur) orelse break;
        }
        return cur;
    }

    /// True iff `next_stmt` is a straight-line chain of ARC statements (not referencing `target`)
    /// and unconditional `.jump`s ending immediately in `.ret { value = target }`.
    fn returnsLocalDirectly(self: *const Builder, next_stmt: LIR.CFStmtId, target: LIR.LocalId) bool {
        var cur = next_stmt;
        var steps: u32 = 0;
        while (steps < 32) : (steps += 1) {
            switch (self.store.getCFStmtImmediate(cur).*) {
                .ret => |r| return r.value == target,
                .jump => |j| {
                    cur = self.join_bodies.get(j.target) orelse return false;
                },
                .incref => |s| {
                    if (s.value == target) return false;
                    cur = s.next;
                },
                .decref => |s| {
                    if (s.value == target) return false;
                    cur = s.next;
                },
                .decref_if_initialized => |s| {
                    if (s.value == target or s.cond == target) return false;
                    cur = s.next;
                },
                .free => |s| {
                    if (s.value == target) return false;
                    cur = s.next;
                },
                inline .arena_enter, .arena_exit => |s| cur = s.next,
                .init_uninitialized,
                .assign_literal,
                .assign_ref,
                .set_local,
                .store_struct,
                .store_tag,
                .assign_struct,
                .assign_tag,
                .assign_list,
                .assign_low_level,
                .assign_call,
                .debug,
                .expect,
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .join,
                .crash,
                .expect_err,
                .comptime_exhaustiveness_failed,
                .runtime_error,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .dyn,
                => return false,
            }
        }
        return false;
    }

    fn straightLineNext(self: *const Builder, stmt: *const LIR.CFStmt) ?LIR.CFStmtId {
        return switch (stmt.*) {
            .init_uninitialized => |s| s.next,
            .assign_literal => |s| s.next,
            .assign_ref => |s| s.next,
            .set_local => |s| s.next,
            .store_struct => |s| s.next,
            .store_tag => |s| s.next,
            .assign_struct => |s| s.next,
            .assign_tag => |s| s.next,
            .assign_list => |s| s.next,
            .assign_low_level => |s| s.next,
            .assign_call => |s| if (self.store.stmtRowOrDefault(s.extra).frame_call != .ordinary) null else s.next,
            .assign_call_erased => |s| s.next,
            .assign_packed_erased_fn => |s| s.next,
            .incref => |s| s.next,
            .decref => |s| s.next,
            .decref_if_initialized => |s| s.next,
            .free => |s| s.next,
            inline .arena_enter, .arena_exit => |s| s.next,
            .debug => |s| s.next,
            .expect => |s| s.next,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .jump,
            .ret,
            .crash,
            .expect_err,
            .comptime_exhaustiveness_failed,
            .runtime_error,
            .dyn,
            => null,
        };
    }

    fn stmtReadsLocal(self: *const Builder, stmt: *const LIR.CFStmt, needle: LIR.LocalId, check_aliases: bool) bool {
        const matches = struct {
            fn m(b: *const Builder, candidate: LIR.LocalId, target: LIR.LocalId, aliases: bool) bool {
                if (candidate == target) return true;
                if (aliases and b.preAliasRoot(candidate) == target) return true;
                return false;
            }
        }.m;
        return switch (stmt.*) {
            .assign_ref => |s| matches(self, s.op.source, needle, check_aliases),
            .set_local => |s| matches(self, s.value, needle, check_aliases),
            .store_struct => |s| blk: {
                if (matches(self, s.dest, needle, check_aliases)) break :blk true;
                const fs = self.store.getLocalSpan(s.fields);
                for (0..fs.len) |i| {
                    if (matches(self, GuardedList.at(fs, i), needle, check_aliases)) break :blk true;
                }
                break :blk false;
            },
            .store_tag => |s| matches(self, s.dest, needle, check_aliases) or
                (if (s.payload) |p| matches(self, p, needle, check_aliases) else false),
            .assign_struct => |s| blk: {
                const fs = self.store.getLocalSpan(s.fields);
                for (0..fs.len) |i| {
                    const fl = GuardedList.at(fs, i);
                    if (matches(self, fl, needle, check_aliases)) break :blk true;
                    // Also guard `update_base` reconstruction from `field_extract_def` sources.
                    if (check_aliases) {
                        if (self.field_extract_def.get(fl)) |info| {
                            if (matches(self, info.source, needle, true)) break :blk true;
                        }
                    }
                }
                break :blk false;
            },
            .assign_tag => |s| if (s.payload) |p| matches(self, p, needle, check_aliases) else false,
            .assign_list => |s| blk: {
                const es = self.store.getLocalSpan(s.elems);
                for (0..es.len) |i| {
                    if (matches(self, GuardedList.at(es, i), needle, check_aliases)) break :blk true;
                }
                break :blk false;
            },
            .assign_low_level => |s| blk: {
                const as = self.store.getLocalSpan(s.args);
                for (0..as.len) |i| {
                    if (matches(self, GuardedList.at(as, i), needle, check_aliases)) break :blk true;
                }
                break :blk false;
            },
            .assign_call => |s| blk: {
                const as = self.store.getLocalSpan(s.args);
                for (0..as.len) |i| {
                    if (matches(self, GuardedList.at(as, i), needle, check_aliases)) break :blk true;
                }
                break :blk false;
            },
            .assign_call_erased => |s| blk: {
                const assign = self.store.stmtRow(s.data);
                if (matches(self, assign.closure, needle, check_aliases)) break :blk true;
                const as = self.store.getLocalSpan(assign.args);
                for (0..as.len) |i| {
                    if (matches(self, GuardedList.at(as, i), needle, check_aliases)) break :blk true;
                }
                break :blk false;
            },
            .assign_packed_erased_fn => |s| blk: {
                const assign = self.store.stmtRow(s.data);
                if (assign.reuse.get()) |rl| {
                    if (matches(self, rl, needle, check_aliases)) break :blk true;
                }
                if (assign.capture.get()) |cl| {
                    if (matches(self, cl, needle, check_aliases)) break :blk true;
                }
                break :blk false;
            },
            .incref => |s| matches(self, s.value, needle, check_aliases),
            .decref => |s| matches(self, s.value, needle, check_aliases),
            .decref_if_initialized => |s| matches(self, s.value, needle, check_aliases) or matches(self, s.cond, needle, check_aliases),
            .free => |s| matches(self, s.value, needle, check_aliases),
            .arena_enter, .arena_exit => false,
            .debug => |s| matches(self, s.message, needle, check_aliases),
            .expect => |s| matches(self, s.condition, needle, check_aliases),
            .ret => |s| matches(self, s.value, needle, check_aliases),
            .switch_stmt => |s| matches(self, s.cond, needle, check_aliases),
            .switch_initialized_payload => |s| matches(self, s.cond, needle, check_aliases),
            .str_match => |s| matches(self, s.source, needle, check_aliases),
            .str_match_set => |s| matches(self, s.source, needle, check_aliases),
            .crash => |s| switch (s.msg) {
                .local => |l| matches(self, l, needle, check_aliases),
                .literal => false,
            },
            .expect_err => |s| matches(self, s.message, needle, check_aliases),
            .init_uninitialized,
            .assign_literal,
            .join,
            .jump,
            .comptime_exhaustiveness_failed,
            .runtime_error,
            .dyn,
            => false,
        };
    }

    fn stmtWriteTarget(stmt: *const LIR.CFStmt) ?LIR.LocalId {
        return switch (stmt.*) {
            .init_uninitialized => |s| s.target,
            .assign_literal => |s| s.target,
            .assign_ref => |s| s.target,
            .set_local => |s| s.target,
            .store_struct => |s| s.dest,
            .store_tag => |s| s.dest,
            .assign_struct => |s| s.target,
            .assign_tag => |s| s.target,
            .assign_list => |s| s.target,
            .assign_low_level => |s| s.target,
            .assign_call => |s| s.target,
            .assign_call_erased => |s| s.target,
            .assign_packed_erased_fn => |s| s.target,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .arena_enter,
            .arena_exit,
            .debug,
            .expect,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .jump,
            .ret,
            .crash,
            .expect_err,
            .comptime_exhaustiveness_failed,
            .runtime_error,
            .dyn,
            => null,
        };
    }

    /// Identify aggregate locals whose every read is `.ret { value = L }` and whose
    /// every write flows straight (via ARC/jump) to `.ret { value = L }`. Binding them
    /// directly to `sret_ptr_vr` eliminates epilogue copies across joins and branches.
    fn computeDirectSretLocals(self: *Builder) Allocator.Error!void {
        if (self.sret_ptr_vr == null or !self.isAggregateLayout(self.proc_ret_layout)) return;

        var invalid: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
        defer invalid.deinit(self.allocator);

        for (self.ret_layout_writes.items) |ws| {
            if (self.disallowed_sret_locals.contains(ws.target)) continue;
            if (invalid.contains(ws.target)) continue;
            if (!self.returnsLocalDirectly(ws.next, ws.target)) {
                try invalid.put(self.allocator, ws.target, {});
            }
        }

        var it = self.local_ret_read_count.iterator();
        while (it.next()) |entry| {
            const local = entry.key_ptr.*;
            const ret_reads = entry.value_ptr.*;
            if (ret_reads == 0) continue;
            if (self.disallowed_sret_locals.contains(local)) continue;
            if (invalid.contains(local)) continue;
            if (self.runtimeLayout(self.store.getLocal(local).layout_idx) != self.proc_ret_layout) continue;
            const total_reads = self.local_read_count.get(local) orelse 0;
            if (total_reads != ret_reads) continue;
            try self.direct_sret_locals.put(self.allocator, local, 0);
            try self.local_to_vreg.put(self.allocator, local, self.sret_ptr_vr.?);
        }
    }

    fn sretOffsetForLocal(self: *const Builder, local: LIR.LocalId) ?u32 {
        if (self.direct_sret_locals.get(local)) |off| return off;
        if (self.direct_dest.get(local)) |dd| {
            if (self.direct_sret_locals.get(dd.root)) |r_off| {
                return r_off + dd.offset_bytes;
            }
        }
        return null;
    }

    /// True iff walking forward from `start` along straight-line statements (not calling,
    /// branching, reading `local`, or writing any `sret`-bound local) and `.jump`s reaches `goal`.
    fn reachesStmtForSretChild(
        self: *const Builder,
        start: LIR.CFStmtId,
        goal: LIR.CFStmtId,
        local: LIR.LocalId,
    ) bool {
        var cur = start;
        var steps: u32 = 0;
        while (steps < 32) : (steps += 1) {
            if (cur == goal) return true;
            const cs = self.store.getCFStmtImmediate(cur);
            if (cs.* == .jump) {
                cur = self.join_bodies.get(cs.jump.target) orelse return false;
                continue;
            }
            switch (cs.*) {
                .assign_call,
                .assign_call_erased,
                .store_struct,
                .store_tag,
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .join,
                .ret,
                .crash,
                .expect_err,
                .comptime_exhaustiveness_failed,
                .runtime_error,
                .dyn,
                => return false,
                .init_uninitialized,
                .assign_literal,
                .assign_ref,
                .set_local,
                .assign_struct,
                .assign_tag,
                .assign_list,
                .assign_low_level,
                .assign_packed_erased_fn,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .arena_enter,
                .arena_exit,
                .debug,
                .expect,
                => {
                    if (self.stmtReadsLocal(cs, local, false)) return false;
                    if (stmtWriteTarget(cs)) |wt| {
                        if (wt == local or self.sretOffsetForLocal(wt) != null) return false;
                    }
                    cur = self.straightLineNext(cs) orelse return false;
                },
                .jump => unreachable, // Handled immediately above.
            }
        }
        return false;
    }

    /// Promote single-read join/branch aggregate locals whose sole consumer is a field or
    /// tag payload of a `sret`-bound `assign_struct`/`assign_tag` directly to `sret + offset`.
    fn promoteSretSubFieldJoins(self: *Builder) Allocator.Error!bool {
        if (self.sret_ptr_vr == null) return false;

        var promoted_any = false;
        for (self.reachable_stmts.items) |use_sid| {
            const use_stmt = self.store.getCFStmtImmediate(use_sid);
            const parent: LIR.LocalId = switch (use_stmt.*) {
                .assign_struct => |s| s.target,
                .assign_tag => |s| s.target,
                .init_uninitialized,
                .assign_literal,
                .assign_ref,
                .set_local,
                .store_struct,
                .store_tag,
                .assign_list,
                .assign_low_level,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .arena_enter,
                .arena_exit,
                .debug,
                .expect,
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .join,
                .jump,
                .ret,
                .crash,
                .expect_err,
                .comptime_exhaustiveness_failed,
                .runtime_error,
                .dyn,
                => continue,
            };
            const parent_sret_off = self.sretOffsetForLocal(parent) orelse continue;

            const ChildCand = struct { local: LIR.LocalId, field_off: u32 };
            var cands: std.ArrayList(ChildCand) = .empty;
            defer cands.deinit(self.allocator);

            switch (use_stmt.*) {
                .assign_struct => |as| {
                    const pl_idx = self.runtimeLayout(self.store.getLocal(as.target).layout_idx);
                    const pl = self.layouts.getLayout(pl_idx);
                    if (!self.isAggregateLayout(pl_idx) or pl.tag != .struct_) continue;
                    const s_idx = pl.getStruct().idx;
                    const fspan = self.store.getLocalSpan(as.fields);
                    for (0..fspan.len) |fi_u| {
                        const fl = GuardedList.at(fspan, fi_u);
                        const fl_layout = self.runtimeLayout(self.store.getLocal(fl).layout_idx);
                        const fl_sz = self.layoutByteSize(fl_layout);
                        if (fl_sz == 0 or !self.isAggregateLayout(fl_layout)) continue;
                        const fi: u32 = @intCast(fi_u);
                        if (self.layouts.getStructFieldSizeByOriginalIndex(s_idx, fi) != fl_sz) continue;
                        const foff = self.layouts.getStructFieldOffsetByOriginalIndex(s_idx, fi);
                        try cands.append(self.allocator, .{ .local = fl, .field_off = foff });
                    }
                },
                .assign_tag => |at| {
                    const pl = at.payload orelse continue;
                    const pl_layout = self.runtimeLayout(self.store.getLocal(pl).layout_idx);
                    if (self.layoutByteSize(pl_layout) == 0 or !self.isAggregateLayout(pl_layout)) continue;
                    const tl_idx = self.runtimeLayout(self.store.getLocal(at.target).layout_idx);
                    if (self.discOnlyTagUnionSize(tl_idx) != null or self.layouts.getLayout(tl_idx).tag != .tag_union) continue;
                    try cands.append(self.allocator, .{ .local = pl, .field_off = 0 });
                },
                .init_uninitialized,
                .assign_literal,
                .assign_ref,
                .set_local,
                .store_struct,
                .store_tag,
                .assign_list,
                .assign_low_level,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .arena_enter,
                .arena_exit,
                .debug,
                .expect,
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .join,
                .jump,
                .ret,
                .crash,
                .expect_err,
                .comptime_exhaustiveness_failed,
                .runtime_error,
                .dyn,
                => unreachable, // Filtered above.
            }

            for (cands.items) |cand| {
                const j = cand.local;
                if (j == parent) continue;
                if (self.direct_sret_locals.contains(j)) continue;
                if (self.direct_dest.contains(j)) continue;
                if (self.param_locals.contains(j)) continue;
                if (self.disallowed_sret_locals.contains(j)) continue;
                if (self.local_partial_mutated.contains(j)) continue;
                if ((self.local_read_count.get(j) orelse 0) != 1) continue;

                // Verify every write site to `j` is an allowed whole-value write flowing
                // straight (via ARC/pure stmts/jump) to `use_sid` without touching `sret`.
                var write_count: u32 = 0;
                var all_writes_ok = true;
                for (self.reachable_stmts.items) |wsid| {
                    const wstmt = self.store.getCFStmtImmediate(wsid);
                    if (stmtWriteTarget(wstmt) != j) continue;
                    write_count += 1;
                    const wnext: LIR.CFStmtId = switch (wstmt.*) {
                        .set_local => |s| s.next,
                        .assign_struct => |s| s.next,
                        .assign_tag => |s| blk_at: {
                            const jl_idx = self.runtimeLayout(self.store.getLocal(j).layout_idx);
                            if (self.discOnlyTagUnionSize(jl_idx) != null or self.layouts.getLayout(jl_idx).tag != .tag_union) {
                                all_writes_ok = false;
                                break;
                            }
                            break :blk_at s.next;
                        },
                        .assign_call => |s| blk_ac: {
                            const extra = self.store.stmtRowOrDefault(s.extra);
                            if (extra.frame_call != .ordinary or extra.drive.canDriveHere()) {
                                all_writes_ok = false;
                                break;
                            }
                            const callee = self.store.getProcSpec(s.proc);
                            if (self.layoutByteSize(self.runtimeLayout(callee.ret_layout)) <= self.max_in_reg_ret_bytes) {
                                all_writes_ok = false;
                                break;
                            }
                            break :blk_ac s.next;
                        },
                        .init_uninitialized,
                        .assign_literal,
                        .assign_ref,
                        .store_struct,
                        .store_tag,
                        .assign_list,
                        .assign_low_level,
                        .assign_call_erased,
                        .assign_packed_erased_fn,
                        .incref,
                        .decref,
                        .decref_if_initialized,
                        .free,
                        .arena_enter,
                        .arena_exit,
                        .debug,
                        .expect,
                        .switch_stmt,
                        .switch_initialized_payload,
                        .str_match,
                        .str_match_set,
                        .join,
                        .jump,
                        .ret,
                        .crash,
                        .expect_err,
                        .comptime_exhaustiveness_failed,
                        .runtime_error,
                        .dyn,
                        => {
                            all_writes_ok = false;
                            break;
                        },
                    };
                    if (!self.reachesStmtForSretChild(wnext, use_sid, j)) {
                        all_writes_ok = false;
                        break;
                    }
                }
                if (write_count == 0 or !all_writes_ok) continue;

                try self.direct_sret_locals.put(self.allocator, j, parent_sret_off + cand.field_off);
                try self.direct_sret_parent.put(self.allocator, j, parent);
                try self.direct_children_present.put(self.allocator, parent, {});
                promoted_any = true;
            }
        }
        return promoted_any;
    }

    /// Compute transitive straight-line direct construction destinations for single-def,
    /// single-use aggregate locals (`assign_struct` / `assign_tag` / `assign_call` sret)
    /// feeding `set_local`, `assign_tag`, or `assign_struct`.
    fn computeDirectDests(self: *Builder) Allocator.Error!void {
        const RawLink = struct {
            def_stmt: LIR.CFStmtId,
            use_stmt: LIR.CFStmtId,
            parent: LIR.LocalId,
            offset_bytes: u32,
        };
        var raw_links: collections.DenseMapUnmanaged(LIR.LocalId, RawLink) = .{};
        defer raw_links.deinit(self.allocator);
        var link_keys: std.ArrayList(LIR.LocalId) = .empty;
        defer link_keys.deinit(self.allocator);

        for (self.reachable_stmts.items) |sid| {
            const stmt = self.store.getCFStmtImmediate(sid);
            const producer: struct { target: LIR.LocalId, next: LIR.CFStmtId } = switch (stmt.*) {
                .assign_struct => |s| .{ .target = s.target, .next = s.next },
                .assign_tag => |s| blk: {
                    const tl_idx = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                    if (self.discOnlyTagUnionSize(tl_idx) != null or self.layouts.getLayout(tl_idx).tag != .tag_union) continue;
                    break :blk .{ .target = s.target, .next = s.next };
                },
                .assign_call => |s| blk: {
                    const extra = self.store.stmtRowOrDefault(s.extra);
                    if (extra.frame_call != .ordinary or extra.drive.canDriveHere()) continue;
                    const callee = self.store.getProcSpec(s.proc);
                    if (self.layoutByteSize(self.runtimeLayout(callee.ret_layout)) <= self.max_in_reg_ret_bytes) continue;
                    break :blk .{ .target = s.target, .next = s.next };
                },
                .init_uninitialized,
                .assign_literal,
                .assign_ref,
                .set_local,
                .store_struct,
                .store_tag,
                .assign_list,
                .assign_low_level,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .arena_enter,
                .arena_exit,
                .debug,
                .expect,
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .join,
                .jump,
                .ret,
                .crash,
                .expect_err,
                .comptime_exhaustiveness_failed,
                .runtime_error,
                .dyn,
                => continue,
            };
            const v = producer.target;
            const v_layout = self.runtimeLayout(self.store.getLocal(v).layout_idx);
            const v_size = self.layoutByteSize(v_layout);
            if (v_size == 0 or !self.isAggregateLayout(v_layout)) continue;
            if (self.direct_sret_locals.contains(v)) continue;
            if (self.param_locals.contains(v)) continue;
            if ((self.local_def_count.get(v) orelse 0) != 1) continue;
            if ((self.local_read_count.get(v) orelse 0) != 1) continue;
            if (self.local_in_place_mutated.contains(v)) continue;

            var cur = producer.next;
            var steps: u32 = 0;
            while (steps < 16) : (steps += 1) {
                if ((self.pred_counts.get(cur) orelse 0) != 1) break;
                const cstmt = self.store.getCFStmtImmediate(cur);
                if (self.stmtReadsLocal(cstmt, v, false)) {
                    switch (cstmt.*) {
                        .set_local => |sl| {
                            if (sl.value == v and sl.target != v and !self.readonly_ptr_params.contains(sl.target) and
                                self.runtimeLayout(self.store.getLocal(sl.target).layout_idx) == v_layout)
                            {
                                try raw_links.put(self.allocator, v, .{
                                    .def_stmt = sid,
                                    .use_stmt = cur,
                                    .parent = sl.target,
                                    .offset_bytes = 0,
                                });
                                try link_keys.append(self.allocator, v);
                            }
                        },
                        .assign_tag => |at| {
                            if (at.payload == v and at.target != v) {
                                const pl_idx = self.runtimeLayout(self.store.getLocal(at.target).layout_idx);
                                if (self.isAggregateLayout(pl_idx) and self.discOnlyTagUnionSize(pl_idx) == null and
                                    self.layouts.getLayout(pl_idx).tag == .tag_union)
                                {
                                    try raw_links.put(self.allocator, v, .{
                                        .def_stmt = sid,
                                        .use_stmt = cur,
                                        .parent = at.target,
                                        .offset_bytes = 0,
                                    });
                                    try link_keys.append(self.allocator, v);
                                }
                            }
                        },
                        .assign_struct => |as| {
                            if (as.target != v) {
                                const pl_idx = self.runtimeLayout(self.store.getLocal(as.target).layout_idx);
                                const pl = self.layouts.getLayout(pl_idx);
                                if (self.isAggregateLayout(pl_idx) and pl.tag == .struct_) {
                                    const s_idx = pl.getStruct().idx;
                                    const fspan = self.store.getLocalSpan(as.fields);
                                    var found_fi: ?u32 = null;
                                    for (0..fspan.len) |fi_u| {
                                        if (GuardedList.at(fspan, fi_u) == v) {
                                            found_fi = @intCast(fi_u);
                                            break;
                                        }
                                    }
                                    if (found_fi) |fi| {
                                        const fsz = self.layouts.getStructFieldSizeByOriginalIndex(s_idx, fi);
                                        if (fsz == v_size) {
                                            const foff = self.layouts.getStructFieldOffsetByOriginalIndex(s_idx, fi);
                                            try raw_links.put(self.allocator, v, .{
                                                .def_stmt = sid,
                                                .use_stmt = cur,
                                                .parent = as.target,
                                                .offset_bytes = foff,
                                            });
                                            try link_keys.append(self.allocator, v);
                                        }
                                    }
                                }
                            }
                        },
                        .init_uninitialized,
                        .assign_literal,
                        .assign_ref,
                        .store_struct,
                        .store_tag,
                        .assign_list,
                        .assign_low_level,
                        .assign_call,
                        .assign_call_erased,
                        .assign_packed_erased_fn,
                        .incref,
                        .decref,
                        .decref_if_initialized,
                        .free,
                        .arena_enter,
                        .arena_exit,
                        .debug,
                        .expect,
                        .switch_stmt,
                        .switch_initialized_payload,
                        .str_match,
                        .str_match_set,
                        .join,
                        .jump,
                        .ret,
                        .crash,
                        .expect_err,
                        .comptime_exhaustiveness_failed,
                        .runtime_error,
                        .dyn,
                        => {},
                    }
                    break;
                }
                cur = self.straightLineNext(cstmt) orelse break;
            }
        }

        if (link_keys.items.len == 0) return;

        // Top-down resolution from roots: a link `v -> parent` is validated once `parent`
        // is settled (no raw_link, already accepted into `direct_dest`, or rejected).
        var root_use_stmt: collections.DenseMapUnmanaged(LIR.LocalId, LIR.CFStmtId) = .{};
        defer root_use_stmt.deinit(self.allocator);
        var rejected: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
        defer rejected.deinit(self.allocator);

        var pass: u32 = 0;
        while (pass < 16) : (pass += 1) {
            var progressed = false;
            for (link_keys.items) |v| {
                if (self.direct_dest.contains(v) or rejected.contains(v)) continue;
                const link = raw_links.get(v).?;
                var root: LIR.LocalId = undefined;
                var total_off: u32 = undefined;
                var final_use: LIR.CFStmtId = undefined;
                if (self.direct_dest.get(link.parent)) |pdd| {
                    root = pdd.root;
                    total_off = pdd.offset_bytes + link.offset_bytes;
                    final_use = root_use_stmt.get(link.parent).?;
                } else if (!raw_links.contains(link.parent) or rejected.contains(link.parent)) {
                    root = link.parent;
                    total_off = link.offset_bytes;
                    final_use = link.use_stmt;
                } else {
                    continue;
                }

                progressed = true;
                const root_is_sret = self.direct_sret_locals.contains(root);
                const root_is_immutable = !root_is_sret and self.isImmutableLocal(root);
                const def_s = self.store.getCFStmtImmediate(link.def_stmt);

                // Hazard 1: `def_stmt` must not read `root` or any alias of `root`.
                var ok = root_is_sret or !self.stmtReadsLocal(def_s, root, true);

                // Hazard 2: Walk every statement strictly between `def_stmt` and `final_use`
                // along the straight-line chain to ensure no read/write/call conflicts with `root`.
                if (ok) {
                    var cur = self.straightLineNext(def_s) orelse {
                        try rejected.put(self.allocator, v, {});
                        continue;
                    };
                    var reached_final = false;
                    var wsteps: u32 = 0;
                    while (wsteps < 64) : (wsteps += 1) {
                        if (cur == final_use) {
                            // At `final_use` (unless it is `set_local(root, ...)`), ensure no
                            // OTHER input of `final_use` reads `root` or an alias of `root`.
                            const fstmt = self.store.getCFStmtImmediate(final_use);
                            if (!root_is_sret and fstmt.* != .set_local) {
                                if (self.stmtReadsLocal(fstmt, root, true)) ok = false;
                            }
                            reached_final = true;
                            break;
                        }
                        if ((self.pred_counts.get(cur) orelse 0) != 1) {
                            ok = false;
                            break;
                        }
                        const cstmt = self.store.getCFStmtImmediate(cur);
                        if (stmtWriteTarget(cstmt)) |wt| {
                            if (wt == root or (root_is_sret and self.direct_sret_locals.contains(wt))) {
                                ok = false;
                                break;
                            }
                        }
                        if (!root_is_sret) {
                            if (self.stmtReadsLocal(cstmt, root, true)) {
                                ok = false;
                                break;
                            }
                            // For mutable `root`, avoid moving a write across calls/in-place stores.
                            if (!root_is_immutable) {
                                switch (cstmt.*) {
                                    .assign_call, .assign_call_erased, .store_struct, .store_tag => {
                                        ok = false;
                                        break;
                                    },
                                    .init_uninitialized,
                                    .assign_literal,
                                    .assign_ref,
                                    .set_local,
                                    .assign_struct,
                                    .assign_tag,
                                    .assign_list,
                                    .assign_low_level,
                                    .assign_packed_erased_fn,
                                    .incref,
                                    .decref,
                                    .decref_if_initialized,
                                    .free,
                                    .arena_enter,
                                    .arena_exit,
                                    .debug,
                                    .expect,
                                    .switch_stmt,
                                    .switch_initialized_payload,
                                    .str_match,
                                    .str_match_set,
                                    .join,
                                    .jump,
                                    .ret,
                                    .crash,
                                    .expect_err,
                                    .comptime_exhaustiveness_failed,
                                    .runtime_error,
                                    .dyn,
                                    => {},
                                }
                            }
                        }
                        cur = self.straightLineNext(cstmt) orelse {
                            ok = false;
                            break;
                        };
                    }
                    if (!reached_final) ok = false;
                }

                if (ok) {
                    try self.direct_dest.put(self.allocator, v, .{
                        .root = root,
                        .offset_bytes = total_off,
                        .parent = link.parent,
                    });
                    try root_use_stmt.put(self.allocator, v, final_use);
                    try self.direct_children_present.put(self.allocator, link.parent, {});
                } else {
                    try rejected.put(self.allocator, v, {});
                }
            }
            if (!progressed) break;
        }
    }

    /// Pre-count incoming CFG edges across the reachable LIR DAG so shared
    /// continuations (`pred_count > 1`) are emitted once as dedicated blocks.
    fn countPredecessors(self: *Builder, root: LIR.CFStmtId) Allocator.Error!void {
        var stack: std.ArrayList(LIR.CFStmtId) = .empty;
        defer stack.deinit(self.allocator);
        try stack.append(self.allocator, root);
        try self.pred_counts.put(self.allocator, root, 1);

        const pushEdge = struct {
            fn add(
                allocator: Allocator,
                preds: *collections.DenseMapUnmanaged(LIR.CFStmtId, u32),
                work: *std.ArrayList(LIR.CFStmtId),
                target: LIR.CFStmtId,
            ) Allocator.Error!void {
                const e = try preds.getOrPut(allocator, target);
                if (!e.found_existing) {
                    e.value_ptr.* = 1;
                    try work.append(allocator, target);
                } else {
                    e.value_ptr.* +|= 1;
                }
            }
        }.add;

        while (stack.pop()) |sid| {
            try self.reachable_stmts.append(self.allocator, sid);
            const stmt = self.store.getCFStmtImmediate(sid);
            switch (stmt.*) {
                .init_uninitialized => |s| {
                    try self.local_mutated.put(self.allocator, s.target, {});
                    try self.local_written.put(self.allocator, s.target, {});
                    try self.local_in_place_mutated.put(self.allocator, s.target, {});
                    try self.local_partial_mutated.put(self.allocator, s.target, {});
                    try self.disallowed_sret_locals.put(self.allocator, s.target, {});
                    try self.bumpLocalDef(s.target);
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.next);
                },
                .assign_literal => |s| {
                    try self.local_written.put(self.allocator, s.target, {});
                    try self.disallowed_sret_locals.put(self.allocator, s.target, {});
                    try self.bumpLocalDef(s.target);
                    if (s.value == .dec_literal) {
                        const e = try self.local_const_dec.getOrPut(self.allocator, s.target);
                        if (!e.found_existing) {
                            e.value_ptr.* = s.value.dec_literal;
                        } else if (e.value_ptr.* != s.value.dec_literal) {
                            try self.local_mutated.put(self.allocator, s.target, {});
                        }
                    } else {
                        if (s.value == .str_literal) {
                            try self.local_str_literal.put(self.allocator, s.target, s.value.str_literal);
                        }
                        try self.local_mutated.put(self.allocator, s.target, {});
                    }
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.next);
                },
                .assign_ref => |s| {
                    try self.local_mutated.put(self.allocator, s.target, {});
                    try self.local_written.put(self.allocator, s.target, {});
                    try self.disallowed_sret_locals.put(self.allocator, s.target, {});
                    try self.bumpLocalDef(s.target);
                    try self.bumpLocalRead(s.op.source);
                    const ref_extra = self.store.stmtRowOrDefault(s.extra);
                    if (s.op.kind != .discriminant and !ref_extra.releases_recursion_box and s.target != s.op.source) {
                        const pe = try self.pre_alias_parent.getOrPut(self.allocator, s.target);
                        if (!pe.found_existing) {
                            pe.value_ptr.* = s.op.source;
                        }
                    }
                    if (s.op.kind == .field and !ref_extra.releases_recursion_box) {
                        try self.field_extract_def.put(self.allocator, s.target, .{
                            .source = s.op.source,
                            .field_index = s.op.index,
                        });
                    }
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.next);
                },
                .set_local => |s| {
                    try self.local_mutated.put(self.allocator, s.target, {});
                    try self.local_written.put(self.allocator, s.target, {});
                    try self.local_in_place_mutated.put(self.allocator, s.target, {});
                    try self.bumpLocalDef(s.target);
                    try self.bumpLocalRead(s.value);
                    try self.local_copy_src.put(self.allocator, s.target, s.value);
                    if (self.runtimeLayout(self.store.getLocal(s.target).layout_idx) == self.proc_ret_layout) {
                        try self.ret_layout_writes.append(self.allocator, .{ .target = s.target, .next = s.next });
                    }
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.next);
                },
                .store_struct => |s| {
                    try self.local_written.put(self.allocator, s.dest, {});
                    try self.local_in_place_mutated.put(self.allocator, s.dest, {});
                    try self.local_partial_mutated.put(self.allocator, s.dest, {});
                    try self.disallowed_sret_locals.put(self.allocator, s.dest, {});
                    try self.bumpLocalRead(s.dest);
                    try self.bumpLocalSpanReads(s.fields);
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.next);
                },
                .store_tag => |s| {
                    try self.local_written.put(self.allocator, s.dest, {});
                    try self.local_in_place_mutated.put(self.allocator, s.dest, {});
                    try self.local_partial_mutated.put(self.allocator, s.dest, {});
                    try self.disallowed_sret_locals.put(self.allocator, s.dest, {});
                    try self.bumpLocalRead(s.dest);
                    if (s.payload) |p| try self.bumpLocalRead(p);
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.next);
                },
                .assign_struct => |s| {
                    try self.local_mutated.put(self.allocator, s.target, {});
                    try self.local_written.put(self.allocator, s.target, {});
                    try self.bumpLocalDef(s.target);
                    try self.bumpLocalSpanReads(s.fields);
                    if (self.runtimeLayout(self.store.getLocal(s.target).layout_idx) == self.proc_ret_layout) {
                        try self.ret_layout_writes.append(self.allocator, .{ .target = s.target, .next = s.next });
                    }
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.next);
                },
                .assign_tag => |s| {
                    try self.local_mutated.put(self.allocator, s.target, {});
                    try self.local_written.put(self.allocator, s.target, {});
                    try self.bumpLocalDef(s.target);
                    if (s.payload) |p| try self.bumpLocalRead(p);
                    if (self.runtimeLayout(self.store.getLocal(s.target).layout_idx) == self.proc_ret_layout) {
                        try self.ret_layout_writes.append(self.allocator, .{ .target = s.target, .next = s.next });
                    }
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.next);
                },
                .assign_list => |s| {
                    try self.local_mutated.put(self.allocator, s.target, {});
                    try self.local_written.put(self.allocator, s.target, {});
                    try self.disallowed_sret_locals.put(self.allocator, s.target, {});
                    try self.bumpLocalDef(s.target);
                    try self.bumpLocalSpanReads(s.elems);
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.next);
                },
                .assign_low_level => |s| {
                    try self.local_mutated.put(self.allocator, s.target, {});
                    try self.local_written.put(self.allocator, s.target, {});
                    try self.disallowed_sret_locals.put(self.allocator, s.target, {});
                    try self.bumpLocalDef(s.target);
                    try self.bumpLocalSpanReads(s.args);
                    const ll_args = self.store.getLocalSpan(s.args);
                    if (s.op == .str_get_utf8_byte_unsafe) {
                        if (ll_args.len >= 1) try self.bumpStrSliceUse(GuardedList.at(ll_args, 0));
                    }
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.next);
                },
                .assign_call => |s| {
                    try self.local_mutated.put(self.allocator, s.target, {});
                    try self.local_written.put(self.allocator, s.target, {});
                    try self.bumpLocalDef(s.target);
                    try self.bumpLocalSpanReads(s.args);
                    const call_extra = self.store.stmtRowOrDefault(s.extra);
                    if (call_extra.frame_call != .ordinary or call_extra.drive.canDriveHere()) {
                        try self.disallowed_sret_locals.put(self.allocator, s.target, {});
                    } else if (self.runtimeLayout(self.store.getLocal(s.target).layout_idx) == self.proc_ret_layout) {
                        const callee = self.store.getProcSpec(s.proc);
                        if (self.layoutByteSize(self.runtimeLayout(callee.ret_layout)) > self.max_in_reg_ret_bytes) {
                            try self.ret_layout_writes.append(self.allocator, .{ .target = s.target, .next = s.next });
                        } else {
                            try self.disallowed_sret_locals.put(self.allocator, s.target, {});
                        }
                    }
                    if (call_extra.frame_call == .ordinary) {
                        try pushEdge(self.allocator, &self.pred_counts, &stack, s.next);
                    }
                },
                .incref => |s| {
                    try self.bumpLocalRead(s.value);
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.next);
                },
                .decref => |s| {
                    try self.bumpLocalRead(s.value);
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.next);
                },
                .decref_if_initialized => |s| {
                    try self.bumpLocalRead(s.value);
                    try self.bumpLocalRead(s.cond);
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.next);
                },
                .free => |s| {
                    try self.bumpLocalRead(s.value);
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.next);
                },
                inline .arena_enter, .arena_exit => |s| {
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.next);
                },
                .debug => |s| {
                    try self.bumpLocalRead(s.message);
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.next);
                },
                .expect => |s| {
                    try self.bumpLocalRead(s.condition);
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.next);
                },
                .switch_stmt => |s| {
                    try self.bumpLocalRead(s.cond);
                    const branches = self.store.getCFSwitchBranches(s.branches);
                    for (0..branches.len) |i| {
                        try pushEdge(self.allocator, &self.pred_counts, &stack, GuardedList.at(branches, i).body);
                    }
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.default_branch);
                },
                .switch_initialized_payload => |s| {
                    try self.bumpLocalRead(s.cond);
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.initialized_branch);
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.uninitialized_branch);
                },
                .str_match => |s| {
                    try self.bumpLocalRead(s.source);
                    const data = self.store.stmtRow(s.data);
                    const steps = self.store.getStrMatchSteps(data.steps);
                    for (0..steps.len) |si| {
                        switch (GuardedList.at(steps, si).capture) {
                            .discard => {},
                            .view => |cap_local| {
                                try self.local_written.put(self.allocator, cap_local, {});
                                try self.local_in_place_mutated.put(self.allocator, cap_local, {});
                                try self.local_partial_mutated.put(self.allocator, cap_local, {});
                                try self.disallowed_sret_locals.put(self.allocator, cap_local, {});
                                try self.bumpLocalDef(cap_local);
                            },
                        }
                    }
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.on_match);
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.on_miss);
                },
                .str_match_set => |s| {
                    try self.bumpLocalRead(s.source);
                    const arms = self.store.getStrMatchArms(s.arms);
                    for (0..arms.len) |i| {
                        const arm = GuardedList.at(arms, i);
                        const steps = self.store.getStrMatchSteps(arm.steps);
                        for (0..steps.len) |si| {
                            switch (GuardedList.at(steps, si).capture) {
                                .discard => {},
                                .view => |cap_local| {
                                    try self.local_written.put(self.allocator, cap_local, {});
                                    try self.local_in_place_mutated.put(self.allocator, cap_local, {});
                                    try self.local_partial_mutated.put(self.allocator, cap_local, {});
                                    try self.disallowed_sret_locals.put(self.allocator, cap_local, {});
                                    try self.bumpLocalDef(cap_local);
                                },
                            }
                        }
                        try pushEdge(self.allocator, &self.pred_counts, &stack, arm.on_match);
                    }
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.on_miss);
                },
                .join => |s| {
                    try self.join_bodies.put(self.allocator, s.id, s.body);
                    const jparams = self.store.getLocalSpan(s.params);
                    for (0..jparams.len) |pi| {
                        const jp = GuardedList.at(jparams, pi);
                        try self.local_mutated.put(self.allocator, jp, {});
                        try self.local_written.put(self.allocator, jp, {});
                        try self.local_in_place_mutated.put(self.allocator, jp, {});
                        try self.bumpLocalDef(jp);
                    }
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.remainder);
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.body);
                },
                .assign_call_erased => |s| {
                    const assign = self.store.stmtRow(s.data);
                    try self.local_written.put(self.allocator, s.target, {});
                    try self.disallowed_sret_locals.put(self.allocator, s.target, {});
                    try self.bumpLocalDef(s.target);
                    try self.bumpLocalRead(assign.closure);
                    try self.bumpLocalSpanReads(assign.args);
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.next);
                },
                .assign_packed_erased_fn => |s| {
                    const assign = self.store.stmtRow(s.data);
                    try self.local_written.put(self.allocator, s.target, {});
                    try self.disallowed_sret_locals.put(self.allocator, s.target, {});
                    try self.bumpLocalDef(s.target);
                    if (assign.reuse.get()) |rl| try self.bumpLocalRead(rl);
                    if (assign.capture.get()) |cl| try self.bumpLocalRead(cl);
                    try pushEdge(self.allocator, &self.pred_counts, &stack, s.next);
                },
                .ret => |s| {
                    try self.bumpLocalRead(s.value);
                    try self.bumpLocalRetRead(s.value);
                },
                .crash => |s| switch (s.msg) {
                    .local => |l| try self.bumpLocalRead(l),
                    .literal => {},
                },
                .expect_err => |s| try self.bumpLocalRead(s.message),
                .jump,
                .comptime_exhaustiveness_failed,
                .runtime_error,
                .dyn,
                => {},
            }
        }
    }

    /// Lower `proc_id` from ARC-complete LIR into a standalone `MachIR.Func`.
    pub fn lowerProc(
        allocator: Allocator,
        store: *const LirStore,
        layouts: *const layout_mod.Store,
        proc_id: LIR.LirProcSpecId,
        cc: MachIR.CallingConv,
    ) LowerError!MachIR.Func {
        return lowerProcWithOptions(allocator, store, layouts, proc_id, cc, .{});
    }

    /// Lower `proc_id` from ARC-complete LIR with explicit ABI options (e.g. `sret` threshold).
    pub fn lowerProcWithOptions(
        allocator: Allocator,
        store: *const LirStore,
        layouts: *const layout_mod.Store,
        proc_id: LIR.LirProcSpecId,
        cc: MachIR.CallingConv,
        opts: LowerOptions,
    ) LowerError!MachIR.Func {
        const proc = store.getProcSpec(proc_id);
        const effective_cc: MachIR.CallingConv = if (proc.abi == .erased_callable or proc.abi == .erased_record) .c_abi else cc;
        var b = Builder.init(allocator, store, layouts, effective_cc);
        errdefer b.deinit();
        b.current_proc_id = proc_id;
        b.max_in_reg_ret_bytes = opts.max_in_reg_ret_bytes;
        b.align_128bit_params = opts.align_128bit_params;
        b.max_reg_args = opts.max_reg_args;
        b.max_c_gpr_args = opts.max_c_gpr_args;
        b.erased_capture_prefix = opts.erased_capture_prefix;
        b.is_baseline_v1 = opts.is_baseline_v1;
        b.is_aarch64 = opts.is_aarch64;
        b.static_data_words = opts.static_data_words;

        b.proc_ret_layout = b.runtimeLayout(proc.ret_layout);
        const body = proc.body.get() orelse return error.UnsupportedStmt;
        try b.countPredecessors(body);

        const entry_block = try b.func.newBlock(false);
        var invocation_vr: ?MachIR.VReg = null;

        if (proc.abi == .erased_callable or proc.abi == .erased_record) {
            // Erased C ABI: fn(roc_ops, ret_ptr, args_ptr, capture_ptr, reuse_ptr, invocation) -> void
            // Args 0..3 always fit in registers; args 4..5 arrive on the caller's stack on 4-reg ABIs (Win64).
            const roc_ops_param = b.func.newVReg();
            const ret_ptr_param = b.func.newVReg();
            const args_ptr_param = b.func.newVReg();
            const capture_ptr_param = b.func.newVReg();
            const reuse_ptr_param = b.func.newVReg();
            try b.func.params.append(allocator, roc_ops_param);
            try b.func.params.append(allocator, ret_ptr_param);
            try b.func.params.append(allocator, args_ptr_param);
            try b.func.params.append(allocator, capture_ptr_param);
            var stack_arg_off: u32 = 0;
            if (4 < b.max_reg_args) {
                try b.func.params.append(allocator, reuse_ptr_param);
            } else {
                try b.func.appendInst(entry_block, .{ .load_caller_arg = .{ .dst = reuse_ptr_param, .byte_offset = stack_arg_off } });
                stack_arg_off += 8;
            }
            if (proc.reads_caller_drives) {
                const inv_param = b.func.newVReg();
                if (5 < b.max_reg_args) {
                    try b.func.params.append(allocator, inv_param);
                } else {
                    try b.func.appendInst(entry_block, .{ .load_caller_arg = .{ .dst = inv_param, .byte_offset = stack_arg_off } });
                    stack_arg_off += 8;
                }
                invocation_vr = inv_param;
            }
            b.sret_ptr_vr = ret_ptr_param;
            b.func.ret_words = 0;

            const locals = store.getLocalSpan(proc.args);
            for (0..locals.len) |li| {
                const param_local = GuardedList.at(locals, li);
                try b.param_locals.put(allocator, param_local, {});
                try b.disallowed_sret_locals.put(allocator, param_local, {});
            }
            const adjusted_capture = if (b.erased_capture_prefix != 0)
                try b.emitPtrOffset(entry_block, capture_ptr_param, @intCast(b.erased_capture_prefix))
            else
                capture_ptr_param;

            if (proc.abi == .erased_callable) {
                if (locals.len < 2) return error.UnsupportedStmt;
                const arg_plan_id = proc.erased_call_args.get() orelse return error.UnsupportedStmt;
                const plan = store.getErasedCallArgsPlan(arg_plan_id);
                const arg_offsets = store.getErasedCallArgOffsets(plan);
                const explicit_count = locals.len - 2;
                if (arg_offsets.len != explicit_count) return error.UnsupportedStmt;
                for (0..explicit_count) |li| {
                    const local = GuardedList.at(locals, li);
                    const local_layout = b.runtimeLayout(store.getLocal(local).layout_idx);
                    try b.emitLoadLocalFromMem(entry_block, local, local_layout, args_ptr_param, GuardedList.at(arg_offsets, li));
                }
                const cap_local = GuardedList.at(locals, explicit_count);
                const cap_vr = try b.getOrCreateVReg(cap_local);
                try b.func.appendInst(entry_block, .{ .mov = .{ .dst = cap_vr, .src = adjusted_capture } });
                const reuse_local = GuardedList.at(locals, explicit_count + 1);
                const reuse_vr = try b.getOrCreateVReg(reuse_local);
                try b.func.appendInst(entry_block, .{ .mov = .{ .dst = reuse_vr, .src = reuse_ptr_param } });
            } else {
                const capture_param = proc.erased_capture_arg.get() orelse return error.UnsupportedStmt;
                for (0..locals.len) |li| {
                    const param = GuardedList.at(locals, li);
                    if (param == capture_param) {
                        const cap_vr = try b.getOrCreateVReg(param);
                        try b.func.appendInst(entry_block, .{ .mov = .{ .dst = cap_vr, .src = adjusted_capture } });
                    } else if (proc.erased_reuse_arg.get() != null and param == proc.erased_reuse_arg.get().?) {
                        const reuse_vr = try b.getOrCreateVReg(param);
                        try b.func.appendInst(entry_block, .{ .mov = .{ .dst = reuse_vr, .src = reuse_ptr_param } });
                    } else {
                        const param_layout = b.runtimeLayout(store.getLocal(param).layout_idx);
                        try b.emitLoadLocalFromMem(entry_block, param, param_layout, args_ptr_param, 0);
                    }
                }
            }

            if (b.erased_capture_prefix != 0) {
                const code_ref_vr = b.func.newVReg();
                try b.emitCallBuiltin(entry_block, .hot_reload_enter, &.{}, &.{code_ref_vr});
                b.hot_reload_code_ref_vr = code_ref_vr;
            }
        } else {
            // Hidden return-buffer pointer (`sret`) occupies `arg_regs[0]` when return exceeds register limit.
            const ret_size = b.layoutByteSize(b.proc_ret_layout);
            if (effective_cc == .roc_internal and ret_size > b.max_in_reg_ret_bytes) {
                const sret_vr = b.func.newVReg();
                try b.func.params.append(allocator, sret_vr);
                b.sret_ptr_vr = sret_vr;
                b.func.ret_words = 0;
            } else if (ret_size == 0) {
                b.func.ret_words = 0;
            } else {
                b.func.ret_words = @intCast((ret_size + 7) / 8);
            }

            const args = store.getLocalSpan(proc.args);
            const takes_pending = proc.takesPendingCell();
            const arena_info = store.procArenaInfo(proc_id);
            const takes_arena = arena_info.takes_caller_arena;
            const total_params = args.len + @intFromBool(takes_pending) + @intFromBool(takes_arena);
            const arg_layouts = try allocator.alloc(layout_mod.Idx, total_params);
            defer allocator.free(arg_layouts);
            const pass_by_ptr = try allocator.alloc(bool, total_params);
            defer allocator.free(pass_by_ptr);
            for (0..args.len) |i| {
                const arg_local = GuardedList.at(args, i);
                try b.param_locals.put(allocator, arg_local, {});
                try b.disallowed_sret_locals.put(allocator, arg_local, {});
                try b.bumpLocalDef(arg_local);
                arg_layouts[i] = b.runtimeLayout(store.getLocal(arg_local).layout_idx);
            }
            if (takes_pending) {
                arg_layouts[args.len] = .opaque_ptr;
            }
            if (takes_arena) {
                arg_layouts[args.len + @intFromBool(takes_pending)] = .opaque_ptr;
            }

            const initial_reg_idx: u8 = if (b.sret_ptr_vr != null) 1 else 0;
            const arg_block = if (effective_cc == .roc_internal)
                b.computeCallAbiPlan(arg_layouts, initial_reg_idx, pass_by_ptr)
            else blk_c: {
                @memset(pass_by_ptr, false);
                break :blk_c ArgBlockPlan{ .words_bytes = 0, .pointees_bytes = 0, .total_bytes = 0 };
            };
            b.func.callee_arg_pop_bytes = arg_block.total_bytes;

            var reg_idx: u8 = initial_reg_idx;
            var stack_arg_off: u32 = 0;
            for (0..total_params) |i| {
                const is_hidden_pending = takes_pending and i == args.len;
                const is_hidden_arena = takes_arena and i == args.len + @intFromBool(takes_pending);
                const arg_layout = arg_layouts[i];
                const nr = b.paramRegCount(arg_layout);
                if (is_hidden_pending or is_hidden_arena) {
                    const p_vr = b.func.newVReg();
                    if (effective_cc != .roc_internal or reg_idx < b.max_reg_args) {
                        try b.func.params.append(allocator, p_vr);
                        reg_idx += 1;
                    } else {
                        try b.func.appendInst(entry_block, .{ .load_caller_arg = .{ .dst = p_vr, .byte_offset = stack_arg_off } });
                        stack_arg_off += 8;
                        reg_idx = b.max_reg_args;
                    }
                    if (is_hidden_pending) {
                        b.pending_cell_vr = p_vr;
                    } else {
                        b.arena_ptr_vr = p_vr;
                    }
                    continue;
                }
                const arg_local = GuardedList.at(args, i);
                if (nr == 0) {
                    const zvr = try b.getOrCreateVReg(arg_local);
                    try b.func.appendInst(entry_block, .{ .const_i64 = .{ .dst = zvr, .value = 0 } });
                    continue;
                }
                if (effective_cc == .roc_internal and pass_by_ptr[i]) {
                    const ptr_vr = b.func.newVReg();
                    if (reg_idx < b.max_reg_args) {
                        try b.func.params.append(allocator, ptr_vr);
                        reg_idx += 1;
                    } else {
                        try b.func.appendInst(entry_block, .{ .load_caller_arg = .{ .dst = ptr_vr, .byte_offset = stack_arg_off } });
                        stack_arg_off += 8;
                        reg_idx = b.max_reg_args;
                    }
                    if (b.isAggregateLayout(arg_layout)) {
                        if (!b.local_written.contains(arg_local)) {
                            // Read-only by-ptr aggregate parameter: alias `arg_local` directly to
                            // the caller-provided pointer without copying bytes into a local slot.
                            const dst = try b.getOrCreateVReg(arg_local);
                            try b.func.appendInst(entry_block, .{ .mov = .{ .dst = dst, .src = ptr_vr } });
                            try b.readonly_ptr_params.put(allocator, arg_local, {});
                        } else if (!b.local_partial_mutated.contains(arg_local)) {
                            // Whole-value reassigned by-ptr aggregate parameter: point directly at
                            // the caller's read-only buffer on entry (zero prologue copy). Any later
                            // whole-value write switches `arg_local` to its own local stack slot.
                            const dst = try b.getOrCreateVReg(arg_local);
                            try b.func.appendInst(entry_block, .{ .mov = .{ .dst = dst, .src = ptr_vr } });
                        } else {
                            const sz = b.layoutByteSize(arg_layout);
                            const slot_ptr = try b.getOrCreateAggregateSlot(entry_block, arg_local);
                            try b.emitByteCopy(entry_block, slot_ptr, ptr_vr, sz);
                        }
                    } else if (is128BitLayout(arg_layout)) {
                        const lo = try b.getOrCreateVReg(arg_local);
                        const hi = try b.getOrCreateVRegHi(arg_local);
                        try b.func.appendInst(entry_block, .{ .load_mem = .{ .dst = lo, .base = ptr_vr, .offset_bytes = 0, .kind = .u64 } });
                        try b.func.appendInst(entry_block, .{ .load_mem = .{ .dst = hi, .base = ptr_vr, .offset_bytes = 8, .kind = .u64 } });
                    } else if (b.isVectorLayout(arg_layout)) {
                        const dst = try b.getOrCreateVReg(arg_local);
                        try b.func.appendInst(entry_block, .{ .vload128 = .{ .dst = dst, .base = ptr_vr, .offset_bytes = 0 } });
                    } else {
                        return error.UnsupportedStmt;
                    }
                    continue;
                }
                if (effective_cc == .roc_internal and b.align_128bit_params and is128BitLayout(arg_layout) and (reg_idx % 2) != 0) {
                    // AArch64 internal ABI aligns 128-bit register pairs to even arg registers.
                    try b.func.params.append(allocator, b.func.newVReg());
                    reg_idx += 1;
                }
                if (effective_cc != .roc_internal or reg_idx + nr <= b.max_reg_args) {
                    if (b.isAggregateLayout(arg_layout)) {
                        const sz = b.layoutByteSize(arg_layout);
                        const num_words = (sz + 7) / 8;
                        const slot_ptr = try b.getOrCreateAggregateSlot(entry_block, arg_local);
                        for (0..num_words) |w| {
                            const word_vr = b.func.newVReg();
                            try b.func.params.append(allocator, word_vr);
                            try b.func.appendInst(entry_block, .{ .store_mem = .{
                                .base = slot_ptr,
                                .offset_bytes = @intCast(w * 8),
                                .value = word_vr,
                                .kind = .u64,
                            } });
                        }
                    } else if (is128BitLayout(arg_layout)) {
                        const lo = try b.getOrCreateVReg(arg_local);
                        const hi = try b.getOrCreateVRegHi(arg_local);
                        try b.func.params.append(allocator, lo);
                        try b.func.params.append(allocator, hi);
                    } else if (b.isVectorLayout(arg_layout)) {
                        const lo_p = b.func.newVReg();
                        const hi_p = b.func.newVReg();
                        try b.func.params.append(allocator, lo_p);
                        try b.func.params.append(allocator, hi_p);
                        const dst = try b.getOrCreateVReg(arg_local);
                        try b.func.appendInst(entry_block, .{ .vfrom_u128 = .{ .dst = dst, .lo = lo_p, .hi = hi_p } });
                    } else {
                        const bits = b.intBitsOf(arg_layout);
                        if (!isFloatLayout(arg_layout) and bits < 64) {
                            const raw_param = b.func.newVReg();
                            const norm_vr = try b.getOrCreateVReg(arg_local);
                            try b.func.params.append(allocator, raw_param);
                            try b.normalizeNarrowValue(entry_block, norm_vr, raw_param, arg_layout);
                        } else {
                            const vr = try b.getOrCreateVReg(arg_local);
                            try b.func.params.append(allocator, vr);
                        }
                    }
                    reg_idx += nr;
                } else {
                    // Overflow single-word parameter on the caller's outgoing stack argument block.
                    std.debug.assert(nr == 1);
                    const word_vr = b.func.newVReg();
                    try b.func.appendInst(entry_block, .{ .load_caller_arg = .{ .dst = word_vr, .byte_offset = stack_arg_off } });
                    stack_arg_off += 8;
                    reg_idx = b.max_reg_args;
                    if (b.isAggregateLayout(arg_layout)) {
                        const slot_ptr = try b.getOrCreateAggregateSlot(entry_block, arg_local);
                        try b.func.appendInst(entry_block, .{ .store_mem = .{ .base = slot_ptr, .offset_bytes = 0, .value = word_vr, .kind = .u64 } });
                    } else if (isFloatLayout(arg_layout)) {
                        const fvr = try b.getOrCreateVReg(arg_local);
                        try b.func.appendInst(entry_block, .{ .bits_to_float = .{ .dst = fvr, .src = word_vr, .is_f32 = arg_layout == .f32 } });
                    } else if (b.intBitsOf(arg_layout) < 64) {
                        const norm_vr = try b.getOrCreateVReg(arg_local);
                        try b.normalizeNarrowValue(entry_block, norm_vr, word_vr, arg_layout);
                    } else {
                        const vr = try b.getOrCreateVReg(arg_local);
                        try b.func.appendInst(entry_block, .{ .mov = .{ .dst = vr, .src = word_vr } });
                    }
                }
            }
        }
        if (proc.uses_pending_cell and !proc.takesPendingCell()) {
            try b.emitOwnPendingCell(entry_block, invocation_vr);
        }
        {
            const proc_arena = store.procArenaInfo(proc_id);
            if (!proc_arena.takes_caller_arena and proc_arena.mark_count > 0) {
                const arena_slot = try b.func.allocStackSlot(32, 8);
                const arena_vr = b.func.newVReg();
                try b.func.appendInst(entry_block, .{ .stack_addr = .{ .dst = arena_vr, .slot_offset = arena_slot } });
                try b.emitZeroBytes(entry_block, arena_vr, 32);
                b.arena_ptr_vr = arena_vr;
            }
            if (proc_arena.mark_count > 0) {
                b.arena_mark_slots = try allocator.alloc(u32, proc_arena.mark_count);
                for (0..proc_arena.mark_count) |mi| {
                    b.arena_mark_slots[mi] = try b.func.allocStackSlot(24, 8);
                }
            }
        }
        try b.analyzeLoops();
        // Hoist `bytes` and `len` extraction to `entry_block` for immutable `Str`
        // parameters read by `str_get_utf8_byte_unsafe` (byte-scanning loops),
        // eliminating repeated stack reloads and small/heap `csel` checks on
        // every byte access without spilling call-spanning `Str` parameters in
        // multi-field dispatch procs (such as JSON object decoders).
        {
            const proc_args = store.getLocalSpan(proc.args);
            for (0..proc_args.len) |pi| {
                const param_local = GuardedList.at(proc_args, pi);
                const uses = b.str_slice_use_count.get(param_local) orelse 0;
                if (uses == 0) continue;
                if (!b.proc_has_loops and uses < 2) continue;
                if (b.runtimeLayout(store.getLocal(param_local).layout_idx) != .str) continue;
                if ((b.local_def_count.get(param_local) orelse 0) > 1) continue;
                if (b.local_partial_mutated.contains(param_local)) continue;
                if (b.local_written.contains(param_local)) continue;
                const param_ptr = try b.getOrCreateVReg(param_local);
                const slice = try b.emitLoadStrByteSlice(entry_block, param_ptr);
                try b.cached_str_slice.put(allocator, param_local, slice);
            }
        }
        try b.computeDirectSretLocals();
        try b.computeDirectDests();
        var sret_wave: u32 = 0;
        while (sret_wave < 4) : (sret_wave += 1) {
            if (!try b.promoteSretSubFieldJoins()) break;
            b.direct_dest.deinit(allocator);
            b.direct_dest = .{};
            b.direct_children_present.deinit(allocator);
            b.direct_children_present = .{};
            var sp_it = b.direct_sret_parent.iterator();
            while (sp_it.next()) |e| {
                try b.direct_children_present.put(allocator, e.value_ptr.*, {});
            }
            try b.computeDirectDests();
        }
        try b.lowerChain(entry_block, body, false);

        // Transfer ownership of `func` out of `Builder`.
        const finished = b.func;
        b.func = MachIR.Func.init(allocator, effective_cc);
        b.deinit();
        return finished;
    }

    const ProvenTrapStmt = struct {
        stmt: LIR.CFStmtId,
        trap_block: MachIR.BlockId,
    };

    const CrashOverflowFusion = struct {
        fused: OverflowFusion.Match,
        msg: []const u8,
    };

    const BranchOverflowFusion = struct {
        fused: OverflowFusion.Match,
        ov_arm: LIR.CFStmtId,
        false_arm: LIR.CFStmtId,
        join_stmt: ?LIR.CFStmtId = null,
    };

    fn findBranchOverflowFusion(self: *const Builder, pred_stmt: LIR.CFStmtId) ?BranchOverflowFusion {
        const pred_cf = self.store.getCFStmtImmediate(pred_stmt);
        if (std.meta.activeTag(pred_cf.*) != .assign_low_level) return null;
        const pred = pred_cf.assign_low_level;
        if ((self.pred_counts.get(pred.next) orelse 0) > 1) return null;

        var switch_stmt = pred.next;
        var join_stmt: ?LIR.CFStmtId = null;
        const next_cf = self.store.getCFStmtImmediate(pred.next);
        if (std.meta.activeTag(next_cf.*) == .join) {
            const jp = next_cf.join;
            if ((self.pred_counts.get(jp.remainder) orelse 0) > 1) return null;
            join_stmt = pred.next;
            switch_stmt = jp.remainder;
        }

        const fused = OverflowFusion.findResultConsumerInSwitch(self.store, pred_stmt, switch_stmt) orelse return null;
        const sw = self.store.getCFStmtImmediate(switch_stmt).switch_stmt;
        var true_arm: ?LIR.CFStmtId = null;
        var false_arm: ?LIR.CFStmtId = null;
        const branches = self.store.getCFSwitchBranches(sw.branches);
        for (0..GuardedList.borrowLen(branches)) |idx| {
            const br = GuardedList.at(branches, idx);
            if (br.value == 1) {
                true_arm = br.body;
            } else if (br.value == 0) {
                false_arm = br.body;
            }
        }
        const ov_arm = true_arm orelse (if (false_arm != null) sw.default_branch else return null);
        const ok_arm = false_arm orelse (if (true_arm != null) sw.default_branch else return null);

        // Every statement from `ok_arm` through `fused.consumer_stmt` must have at most
        // one predecessor so skipping directly to `fused.consumer_stmt.next` in `ok_blk`
        // cannot bypass any other incoming CFG edge.
        var cur = ok_arm;
        var remaining = self.store.cfStmtCount();
        while (remaining > 0) : (remaining -= 1) {
            if ((self.pred_counts.get(cur) orelse 0) > 1) return null;
            if (cur == fused.consumer_stmt) {
                return .{ .fused = fused, .ov_arm = ov_arm, .false_arm = ok_arm, .join_stmt = join_stmt };
            }
            const st = self.store.getCFStmtImmediate(cur);
            if (std.meta.activeTag(st.*) != .assign_ref) return null;
            cur = st.assign_ref.next;
        }
        return null;
    }

    /// Within a proven-overflowing arm `start`, walk straight-line single-pred statements
    /// (such as a cold trap-drain call) to find a matching `crash_on_overflow` on the exact
    /// same `(op_kind, lhs_local, rhs_local)`. That statement unconditionally traps, so the
    /// arm can terminate directly in `jump trap_block` with no dead edge back into a loop.
    fn findProvenOverflowTrapStmt(
        self: *const Builder,
        start: LIR.CFStmtId,
        op_kind: CheckedArithmetic.Operation,
        lhs_local: LIR.LocalId,
        rhs_local: LIR.LocalId,
    ) ?struct { stmt: LIR.CFStmtId, op: base.LowLevel } {
        var cur = start;
        var remaining = self.store.cfStmtCount();
        while (remaining > 0) : (remaining -= 1) {
            if ((self.pred_counts.get(cur) orelse 0) > 1) return null;
            switch (self.store.getCFStmtImmediate(cur).*) {
                .assign_low_level => |ll| {
                    if (CheckedArithmetic.classify(ll.op)) |c| {
                        if (c.operation == op_kind and c.mode == .crash_on_overflow) {
                            const args = self.store.getLocalSpan(ll.args);
                            if (GuardedList.borrowLen(args) == 2) {
                                const a0 = GuardedList.at(args, 0);
                                const a1 = GuardedList.at(args, 1);
                                const same = (a0 == lhs_local and a1 == rhs_local) or
                                    (op_kind != .sub and a0 == rhs_local and a1 == lhs_local);
                                if (same) return .{ .stmt = cur, .op = ll.op };
                            }
                        }
                    }
                    if (ll.target == lhs_local or ll.target == rhs_local) return null;
                    cur = ll.next;
                },
                .assign_call => |ac| {
                    if (ac.target == lhs_local or ac.target == rhs_local) return null;
                    cur = ac.next;
                },
                .assign_call_erased => |ace| {
                    if (ace.target == lhs_local or ace.target == rhs_local) return null;
                    cur = ace.next;
                },
                .assign_packed_erased_fn => |ap| {
                    if (ap.target == lhs_local or ap.target == rhs_local) return null;
                    cur = ap.next;
                },
                .assign_literal => |al| {
                    if (al.target == lhs_local or al.target == rhs_local) return null;
                    cur = al.next;
                },
                .assign_ref => |ar| {
                    if (ar.target == lhs_local or ar.target == rhs_local) return null;
                    cur = ar.next;
                },
                .init_uninitialized => |iu| {
                    if (iu.target == lhs_local or iu.target == rhs_local) return null;
                    cur = iu.next;
                },
                .assign_struct => |as| {
                    if (as.target == lhs_local or as.target == rhs_local) return null;
                    cur = as.next;
                },
                .assign_tag => |at| {
                    if (at.target == lhs_local or at.target == rhs_local) return null;
                    cur = at.next;
                },
                .assign_list => |al| {
                    if (al.target == lhs_local or al.target == rhs_local) return null;
                    cur = al.next;
                },
                .set_local => |sl| {
                    if (sl.target == lhs_local or sl.target == rhs_local) return null;
                    cur = sl.next;
                },
                .store_struct => |ss| {
                    if (ss.dest == lhs_local or ss.dest == rhs_local) return null;
                    cur = ss.next;
                },
                .store_tag => |st| {
                    if (st.dest == lhs_local or st.dest == rhs_local) return null;
                    cur = st.next;
                },
                .dyn => |dy| {
                    if (dy.target) |t| {
                        if (t == lhs_local or t == rhs_local) return null;
                    }
                    cur = dy.next;
                },
                .incref => |ic| cur = ic.next,
                .decref => |dc| cur = dc.next,
                .decref_if_initialized => |di| cur = di.next,
                .free => |fr| cur = fr.next,
                .arena_enter => |ae| cur = ae.next,
                .arena_exit => |ae| cur = ae.next,
                .debug => |db| cur = db.next,
                .expect => |ex| cur = ex.next,
                .expect_err,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .join,
                .jump,
                .ret,
                .crash,
                => return null,
            }
        }
        return null;
    }

    fn findCrashOnOverflowFusion(self: *const Builder, pred_stmt: LIR.CFStmtId) ?CrashOverflowFusion {
        const fused = OverflowFusion.findResultConsumer(self.store, pred_stmt) orelse return null;
        const pred = self.store.getCFStmtImmediate(pred_stmt).assign_low_level;
        if ((self.pred_counts.get(pred.next) orelse 0) > 1) return null;
        const sw = self.store.getCFStmtImmediate(pred.next).switch_stmt;
        var true_arm: ?LIR.CFStmtId = null;
        var has_false_branch = false;
        const branches = self.store.getCFSwitchBranches(sw.branches);
        for (0..GuardedList.borrowLen(branches)) |idx| {
            const br = GuardedList.at(branches, idx);
            if (br.value == 1) {
                true_arm = br.body;
            } else if (br.value == 0) {
                has_false_branch = true;
            }
        }
        const ov_arm = true_arm orelse (if (has_false_branch) sw.default_branch else return null);
        const ov_stmt = self.store.getCFStmtImmediate(ov_arm);
        if (std.meta.activeTag(ov_stmt.*) == .crash) {
            const c = ov_stmt.crash;
            if (c.checked_error) return null;
            switch (c.msg) {
                .literal => |lit| return .{ .fused = fused, .msg = self.store.getString(lit) },
                .local => return null,
            }
        }
        if (std.meta.activeTag(ov_stmt.*) == .runtime_error) {
            return .{ .fused = fused, .msg = "runtime error" };
        }
        return null;
    }

    fn lowerChain(
        self: *Builder,
        start_block: MachIR.BlockId,
        start_stmt: LIR.CFStmtId,
        started_shared_block: bool,
    ) LowerError!void {
        var block = start_block;
        var current = start_stmt;
        var at_shared_entry = started_shared_block;
        var block_extracts: std.ArrayList(BlockFieldExtract) = .empty;
        defer block_extracts.deinit(self.allocator);

        const invalidateBlockLocal = struct {
            fn run(list: *std.ArrayList(BlockFieldExtract), local: LIR.LocalId) void {
                var wi: usize = 0;
                for (list.items) |e| {
                    if (e.target != local and e.source != local) {
                        list.items[wi] = e;
                        wi += 1;
                    }
                }
                list.items.len = wi;
            }
        }.run;

        const lookupFieldExtract = struct {
            fn run(
                list: []const BlockFieldExtract,
                builder: *const Builder,
                f_local: LIR.LocalId,
            ) ?FieldExtractInfo {
                for (list) |e| {
                    if (e.target == f_local) {
                        return .{ .source = e.source, .field_index = e.field_index };
                    }
                }
                if (builder.isImmutableLocal(f_local)) {
                    if (builder.field_extract_def.get(f_local)) |info| {
                        if (builder.isImmutableLocal(info.source)) return info;
                    }
                }
                return null;
            }
        }.run;

        while (true) {
            if (self.proven_trap_stmt) |pt| {
                if (current == pt.stmt) {
                    self.func.setTerm(block, .{ .jump = pt.trap_block });
                    return;
                }
            }
            if (!at_shared_entry) {
                if ((self.pred_counts.get(current) orelse 0) > 1) {
                    if (self.shared_stmt_to_block.get(current)) |existing| {
                        self.func.setTerm(block, .{ .jump = existing });
                        return;
                    }
                    const shared_blk = try self.func.newBlock(false);
                    try self.shared_stmt_to_block.put(self.allocator, current, shared_blk);
                    self.func.setTerm(block, .{ .jump = shared_blk });
                    block = shared_blk;
                    block_extracts.clearRetainingCapacity();
                }
            }
            at_shared_entry = false;

            const stmt = self.store.getCFStmtImmediate(current);
            const written_local: ?LIR.LocalId = switch (stmt.*) {
                .init_uninitialized => |s| s.target,
                .assign_literal => |s| s.target,
                .assign_ref => |s| s.target,
                .set_local => |s| s.target,
                .store_struct => |s| s.dest,
                .store_tag => |s| s.dest,
                .assign_struct => |s| s.target,
                .assign_tag => |s| s.target,
                .assign_list => |s| s.target,
                .assign_low_level => |s| s.target,
                .assign_call => |s| s.target,
                .assign_call_erased => |s| s.target,
                .assign_packed_erased_fn => |s| s.target,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .arena_enter,
                .arena_exit,
                .debug,
                .expect,
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .join,
                .jump,
                .ret,
                .crash,
                .expect_err,
                .comptime_exhaustiveness_failed,
                .runtime_error,
                .dyn,
                => null,
            };
            if (written_local) |wl| invalidateBlockLocal(&block_extracts, wl);
            switch (stmt.*) {
                .init_uninitialized => |s| {
                    const tl = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                    if (self.isAggregateLayout(tl)) {
                        _ = try self.getOrCreateAggregateSlot(block, s.target);
                    } else {
                        _ = try self.getOrCreateVReg(s.target);
                        if (is128BitLayout(tl)) {
                            _ = try self.getOrCreateVRegHi(s.target);
                        }
                    }
                    current = s.next;
                },
                .assign_literal => |s| {
                    const dst = try self.getOrCreateVReg(s.target);
                    const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                    switch (s.value) {
                        .i64_literal => |l| {
                            try self.func.appendInst(block, .{ .const_i64 = .{
                                .dst = dst,
                                .value = normalizeConstForLayout(l.value, target_layout),
                            } });
                        },
                        .i128_literal => |lit_id| {
                            const lit = self.store.stmtRow(lit_id);
                            if (self.isVectorLayout(target_layout)) {
                                const u: u128 = @bitCast(lit.value);
                                const lo_bits: u64 = @truncate(u);
                                const hi_bits: u64 = @truncate(u >> 64);
                                try self.func.appendInst(block, .{ .vconst = .{ .dst = dst, .lo = lo_bits, .hi = hi_bits } });
                            } else if (is128BitLayout(target_layout)) {
                                const u: u128 = @bitCast(lit.value);
                                const lo_bits: u64 = @truncate(u);
                                const hi_bits: u64 = @truncate(u >> 64);
                                const dst_hi = try self.getOrCreateVRegHi(s.target);
                                try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst, .value = @bitCast(lo_bits) } });
                                try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst_hi, .value = @bitCast(hi_bits) } });
                            } else if (lit.value >= std.math.minInt(i64) and lit.value <= std.math.maxInt(u64)) {
                                const raw_lo: u64 = @truncate(@as(u128, @bitCast(lit.value)));
                                try self.func.appendInst(block, .{ .const_i64 = .{
                                    .dst = dst,
                                    .value = normalizeConstForLayout(@bitCast(raw_lo), target_layout),
                                } });
                            } else {
                                return error.UnsupportedStmt;
                            }
                        },
                        .dec_literal => |lit_val| {
                            if (!is128BitLayout(target_layout)) return error.UnsupportedStmt;
                            const u: u128 = @bitCast(lit_val);
                            const lo_bits: u64 = @truncate(u);
                            const hi_bits: u64 = @truncate(u >> 64);
                            const dst_hi = try self.getOrCreateVRegHi(s.target);
                            try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst, .value = @bitCast(lo_bits) } });
                            try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst_hi, .value = @bitCast(hi_bits) } });
                        },
                        .f64_literal => |f| {
                            if (self.func.vregClass(dst) == .fpr) {
                                try self.func.appendInst(block, .{ .const_f64 = .{ .dst = dst, .bits = @bitCast(f) } });
                            } else {
                                try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst, .value = @bitCast(f) } });
                            }
                        },
                        .f32_literal => |f| {
                            if (self.func.vregClass(dst) == .fpr) {
                                try self.func.appendInst(block, .{ .const_f32 = .{ .dst = dst, .bits = @bitCast(f) } });
                            } else {
                                try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst, .value = @as(i64, @as(u32, @bitCast(f))) } });
                            }
                        },
                        .static_data => |sd| {
                            const sz = self.layoutByteSize(target_layout);
                            if (sz == 0) {
                                try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst, .value = 0 } });
                            } else {
                                const addr_vr = self.func.newVReg();
                                try self.func.appendInst(block, .{ .load_addr = .{ .dst = addr_vr, .target = .{ .static_data = sd.id } } });
                                if (self.isAggregateLayout(target_layout)) {
                                    const frozen_words: StaticDataConstWords = if (sz == 24)
                                        if (self.static_data_words) |cb| cb.lookupFn(cb.ctx, sd.id) else .{}
                                    else
                                        .{};
                                    const known_w1: ?u64 = self.store.literalExtra(s.value).list_len orelse frozen_words.word1;
                                    const known_w2: ?u64 = frozen_words.word2;
                                    if (sz == 24 and (known_w1 != null or known_w2 != null)) {
                                        const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                                        const w0 = self.func.newVReg();
                                        const w1 = self.func.newVReg();
                                        const w2 = self.func.newVReg();
                                        try self.func.appendInst(block, .{ .load_mem = .{ .dst = w0, .base = addr_vr, .offset_bytes = 0, .kind = .u64 } });
                                        if (known_w1) |kv1| {
                                            try self.func.appendInst(block, .{ .const_i64 = .{ .dst = w1, .value = @bitCast(kv1) } });
                                        } else {
                                            try self.func.appendInst(block, .{ .load_mem = .{ .dst = w1, .base = addr_vr, .offset_bytes = 8, .kind = .u64 } });
                                        }
                                        if (known_w2) |kv2| {
                                            try self.func.appendInst(block, .{ .const_i64 = .{ .dst = w2, .value = @bitCast(kv2) } });
                                        } else {
                                            try self.func.appendInst(block, .{ .load_mem = .{ .dst = w2, .base = addr_vr, .offset_bytes = 16, .kind = .u64 } });
                                        }
                                        try self.emitStoreListWords(block, dst_ptr, w0, w1, w2);
                                    } else if (self.isImmutableLocal(s.target) and sz > self.max_in_reg_ret_bytes) {
                                        // Zero-copy read-only alias directly to `.rodata` static aggregate.
                                        try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = addr_vr } });
                                        try self.readonly_ptr_params.put(self.allocator, s.target, {});
                                        try self.static_data_ro_locals.put(self.allocator, s.target, {});
                                    } else {
                                        const dst_ptr = try self.emitFreshAggregateSlotPtr(block, s.target);
                                        try self.emitByteCopy(block, dst_ptr, addr_vr, sz);
                                        if (!self.direct_sret_locals.contains(s.target)) {
                                            try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = dst_ptr } });
                                        }
                                    }
                                } else if (is128BitLayout(target_layout)) {
                                    const dst_hi = try self.getOrCreateVRegHi(s.target);
                                    try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst, .base = addr_vr, .offset_bytes = 0, .kind = .u64 } });
                                    try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst_hi, .base = addr_vr, .offset_bytes = 8, .kind = .u64 } });
                                } else if (self.isVectorLayout(target_layout)) {
                                    try self.func.appendInst(block, .{ .vload128 = .{ .dst = dst, .base = addr_vr, .offset_bytes = 0 } });
                                } else if (self.memKindForLayout(target_layout)) |mk| {
                                    try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst, .base = addr_vr, .offset_bytes = 0, .kind = mk } });
                                } else {
                                    return error.UnsupportedStmt;
                                }
                            }
                        },
                        .proc_ref => |p| {
                            try self.func.appendInst(block, .{ .load_addr = .{ .dst = dst, .target = .{ .proc = p } } });
                        },
                        .str_literal => |lit| {
                            const str_bytes = self.store.getStringLiteral(lit);
                            const backing_bytes = self.store.getStringLiteralBacking(lit);
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            if (backing_bytes.len <= 23 and str_bytes.len <= 23) {
                                var bytes: [24]u8 = @splat(0);
                                @memcpy(bytes[0..str_bytes.len], str_bytes);
                                bytes[23] = @intCast(str_bytes.len | RocStr.small_str_flag);
                                inline for (0..3) |w| {
                                    const chunk: u64 = @bitCast(bytes[w * 8 ..][0..8].*);
                                    const w_vr = try self.emitConstI64(block, @bitCast(chunk));
                                    try self.func.appendInst(block, .{ .store_mem = .{
                                        .base = dst_ptr,
                                        .offset_bytes = @intCast(w * 8),
                                        .value = w_vr,
                                        .kind = .u64,
                                    } });
                                }
                            } else {
                                const whole_backing = lit.offset == 0 and @as(usize, lit.len) == backing_bytes.len;
                                const base_vr = self.func.newVReg();
                                try self.func.appendInst(block, .{ .load_addr = .{ .dst = base_vr, .target = .{ .static_str = lit.backing } } });
                                const bytes_vr = if (lit.offset == 0) base_vr else blk_off: {
                                    const off_vr = try self.emitConstI64(block, @intCast(lit.offset));
                                    const ptr_vr = self.func.newVReg();
                                    try self.func.appendInst(block, .{ .add_wrap = .{ .dst = ptr_vr, .lhs = base_vr, .rhs = off_vr } });
                                    break :blk_off ptr_vr;
                                };
                                const len_vr = try self.emitConstI64(block, @intCast(str_bytes.len));
                                const cap_vr = if (whole_backing)
                                    try self.emitConstI64(block, @bitCast(@as(u64, str_bytes.len) << RocStr.capacity_shift))
                                else blk_cap: {
                                    const tag_vr = try self.emitConstI64(block, builtins.list.SEAMLESS_SLICE_TAG);
                                    const c_vr = self.func.newVReg();
                                    try self.func.appendInst(block, .{ .bit_or = .{ .dst = c_vr, .lhs = base_vr, .rhs = tag_vr } });
                                    break :blk_cap c_vr;
                                };
                                try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = str_bytes_offset, .value = bytes_vr, .kind = .u64 } });
                                try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = str_len_offset, .value = len_vr, .kind = .u64 } });
                                try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = str_cap_offset, .value = cap_vr, .kind = .u64 } });
                            }
                        },
                        .bytes_literal => |lit| {
                            const bytes = self.store.getStringLiteral(lit.bytes);
                            const backing_bytes = self.store.getStringLiteralBacking(lit.bytes);
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            if (bytes.len == 0) {
                                const zero = try self.emitConstI64(block, 0);
                                const len_vr = try self.emitConstI64(block, @intCast(lit.len));
                                const cap_vr = try self.emitConstI64(block, @bitCast(@as(u64, lit.len) << RocList.capacity_shift));
                                try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = list_bytes_offset, .value = zero, .kind = .u64 } });
                                try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = list_len_offset, .value = len_vr, .kind = .u64 } });
                                try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = list_cap_offset, .value = cap_vr, .kind = .u64 } });
                            } else {
                                const whole_backing = lit.bytes.offset == 0 and @as(usize, lit.bytes.len) == backing_bytes.len;
                                const base_vr = self.func.newVReg();
                                try self.func.appendInst(block, .{ .load_addr = .{ .dst = base_vr, .target = .{ .static_str = lit.bytes.backing } } });
                                const bytes_vr = if (lit.bytes.offset == 0) base_vr else blk_off: {
                                    const off_vr = try self.emitConstI64(block, @intCast(lit.bytes.offset));
                                    const ptr_vr = self.func.newVReg();
                                    try self.func.appendInst(block, .{ .add_wrap = .{ .dst = ptr_vr, .lhs = base_vr, .rhs = off_vr } });
                                    break :blk_off ptr_vr;
                                };
                                const len_vr = try self.emitConstI64(block, @intCast(lit.len));
                                const cap_vr = if (whole_backing)
                                    try self.emitConstI64(block, @bitCast(@as(u64, lit.len) << RocList.capacity_shift))
                                else blk_cap: {
                                    const tag_vr = try self.emitConstI64(block, builtins.list.SEAMLESS_SLICE_TAG);
                                    const c_vr = self.func.newVReg();
                                    try self.func.appendInst(block, .{ .bit_or = .{ .dst = c_vr, .lhs = base_vr, .rhs = tag_vr } });
                                    break :blk_cap c_vr;
                                };
                                try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = list_bytes_offset, .value = bytes_vr, .kind = .u64 } });
                                try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = list_len_offset, .value = len_vr, .kind = .u64 } });
                                try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = list_cap_offset, .value = cap_vr, .kind = .u64 } });
                            }
                        },
                    }
                    current = s.next;
                },
                .assign_ref => |s| {
                    const ref_extra = self.store.stmtRowOrDefault(s.extra);
                    if (ref_extra.releases_recursion_box) return error.UnsupportedStmt;
                    const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                    const src_layout_idx = self.runtimeLayout(self.store.getLocal(s.op.source).layout_idx);
                    const src = try self.getOrCreateVReg(s.op.source);
                    switch (s.op.kind) {
                        .local, .nominal, .list_reinterpret => {
                            const src_size = self.layoutByteSize(src_layout_idx);
                            const dst_size = self.layoutByteSize(target_layout);
                            if (dst_size == 0) {
                                const dst = try self.getOrCreateVReg(s.target);
                                try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst, .value = 0 } });
                            } else if (self.isAggregateLayout(target_layout)) {
                                if (self.isAggregateLayout(src_layout_idx) and dst_size <= src_size and src_size > 0 and
                                    self.isImmutableLocal(s.target) and self.isImmutableLocal(s.op.source) and
                                    !self.ephemeral_alias_locals.contains(s.op.source))
                                {
                                    // Zero-copy read-only aggregate alias (`local`/`nominal`/`list_reinterpret`).
                                    const dst = try self.getOrCreateVReg(s.target);
                                    try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = src } });
                                    try self.readonly_ptr_params.put(self.allocator, s.target, {});
                                    try self.alias_root.put(self.allocator, s.target, self.aliasRoot(s.op.source));
                                } else if (self.isAggregateLayout(src_layout_idx) and dst_size <= src_size and src_size > 0 and
                                    self.canZeroCopyAliasSource(s.target, s.op.source))
                                {
                                    const dst = try self.getOrCreateVReg(s.target);
                                    try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = src } });
                                } else if (self.isAggregateLayout(src_layout_idx) and dst_size <= src_size and src_size > 0 and
                                    self.canEphemerallyAliasBeforeSourceWrite(s.next, s.target, s.op.source))
                                {
                                    const dst = try self.getOrCreateVReg(s.target);
                                    try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = src } });
                                    try self.readonly_ptr_params.put(self.allocator, s.target, {});
                                    try self.ephemeral_alias_locals.put(self.allocator, s.target, {});
                                    try self.alias_root.put(self.allocator, s.target, self.aliasRoot(s.op.source));
                                } else {
                                    const dst_ptr = try self.emitFreshAggregateSlotPtr(block, s.target);
                                    if (dst_size > src_size) {
                                        try self.emitZeroBytes(block, dst_ptr, dst_size);
                                    }
                                    if (src_size > 0) {
                                        if (self.isAggregateLayout(src_layout_idx)) {
                                            try self.emitByteCopy(block, dst_ptr, src, @min(src_size, dst_size));
                                        } else if (is128BitLayout(src_layout_idx)) {
                                            const src_hi = try self.getOrCreateVRegHi(s.op.source);
                                            try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = 0, .value = src, .kind = .u64 } });
                                            try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = 8, .value = src_hi, .kind = .u64 } });
                                        } else if (self.isVectorLayout(src_layout_idx)) {
                                            try self.func.appendInst(block, .{ .vstore128 = .{ .base = dst_ptr, .offset_bytes = 0, .value = src } });
                                        } else if (self.memKindForLayout(src_layout_idx)) |mk| {
                                            try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = 0, .value = src, .kind = mk } });
                                        } else {
                                            return error.UnsupportedStmt;
                                        }
                                    }
                                    if (!self.direct_sret_locals.contains(s.target)) {
                                        const dst = try self.getOrCreateVReg(s.target);
                                        try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = dst_ptr } });
                                    }
                                }
                            } else if (self.isAggregateLayout(src_layout_idx)) {
                                const dst = try self.getOrCreateVReg(s.target);
                                if (is128BitLayout(target_layout)) {
                                    const dst_hi = try self.getOrCreateVRegHi(s.target);
                                    try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst, .base = src, .offset_bytes = 0, .kind = .u64 } });
                                    try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst_hi, .base = src, .offset_bytes = 8, .kind = .u64 } });
                                } else if (self.isVectorLayout(target_layout)) {
                                    try self.func.appendInst(block, .{ .vload128 = .{ .dst = dst, .base = src, .offset_bytes = 0 } });
                                } else if (self.memKindForLayout(target_layout)) |mk| {
                                    try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst, .base = src, .offset_bytes = 0, .kind = mk } });
                                } else {
                                    return error.UnsupportedStmt;
                                }
                            } else if (is128BitLayout(target_layout)) {
                                if (!is128BitLayout(src_layout_idx)) return error.UnsupportedStmt;
                                const dst = try self.getOrCreateVReg(s.target);
                                const dst_hi = try self.getOrCreateVRegHi(s.target);
                                const src_hi = try self.getOrCreateVRegHi(s.op.source);
                                try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = src } });
                                try self.func.appendInst(block, .{ .mov = .{ .dst = dst_hi, .src = src_hi } });
                            } else if (self.isVectorLayout(target_layout)) {
                                if (!self.isVectorLayout(src_layout_idx)) return error.UnsupportedStmt;
                                const dst = try self.getOrCreateVReg(s.target);
                                try self.func.appendInst(block, .{ .vmov = .{ .dst = dst, .src = src } });
                            } else {
                                const dst = try self.getOrCreateVReg(s.target);
                                if (self.func.vregClass(dst) != self.func.vregClass(src)) return error.UnsupportedStmt;
                                if (self.func.vregClass(dst) == .fpr) {
                                    try self.func.appendInst(block, .{ .fmov = .{ .dst = dst, .src = src } });
                                } else {
                                    try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = src } });
                                }
                            }
                        },
                        .field => {
                            const dst = try self.getOrCreateVReg(s.target);
                            const src_layout = self.layouts.getLayout(src_layout_idx);
                            if (src_layout.tag != .struct_) return error.UnsupportedStmt;
                            const struct_idx = src_layout.getStruct().idx;
                            const field_offset: i32 = @intCast(self.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, s.op.index));
                            const field_layout = self.runtimeLayout(self.layouts.getStructFieldLayoutByOriginalIndex(struct_idx, s.op.index));
                            const field_size = self.layouts.getStructFieldSizeByOriginalIndex(struct_idx, s.op.index);
                            try block_extracts.append(self.allocator, .{
                                .target = s.target,
                                .source = s.op.source,
                                .field_index = s.op.index,
                            });
                            if (field_size == 0) {
                                try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst, .value = 0 } });
                            } else if (self.isAggregateLayout(field_layout)) {
                                if (self.isImmutableLocal(s.target) and self.isImmutableLocal(s.op.source) and
                                    !self.ephemeral_alias_locals.contains(s.op.source))
                                {
                                    // Zero-copy read-only sub-aggregate field projection (`src + field_offset`).
                                    const src_field_ptr = try self.emitPtrOffset(block, src, field_offset);
                                    try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = src_field_ptr } });
                                    try self.readonly_ptr_params.put(self.allocator, s.target, {});
                                    try self.alias_root.put(self.allocator, s.target, self.aliasRoot(s.op.source));
                                } else if (self.canZeroCopyAliasSource(s.target, s.op.source)) {
                                    const src_field_ptr = try self.emitPtrOffset(block, src, field_offset);
                                    try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = src_field_ptr } });
                                } else if (self.canEphemerallyAliasBeforeSourceWrite(s.next, s.target, s.op.source)) {
                                    const src_field_ptr = try self.emitPtrOffset(block, src, field_offset);
                                    try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = src_field_ptr } });
                                    try self.readonly_ptr_params.put(self.allocator, s.target, {});
                                    try self.ephemeral_alias_locals.put(self.allocator, s.target, {});
                                    try self.alias_root.put(self.allocator, s.target, self.aliasRoot(s.op.source));
                                } else {
                                    const dst_ptr = try self.emitFreshAggregateSlotPtr(block, s.target);
                                    const src_field_ptr = try self.emitPtrOffset(block, src, field_offset);
                                    try self.emitByteCopy(block, dst_ptr, src_field_ptr, field_size);
                                    if (!self.direct_sret_locals.contains(s.target)) {
                                        try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = dst_ptr } });
                                    }
                                }
                            } else if (is128BitLayout(field_layout)) {
                                const dst_hi = try self.getOrCreateVRegHi(s.target);
                                try self.func.appendInst(block, .{ .load_mem = .{
                                    .dst = dst,
                                    .base = src,
                                    .offset_bytes = field_offset,
                                    .kind = .u64,
                                } });
                                try self.func.appendInst(block, .{ .load_mem = .{
                                    .dst = dst_hi,
                                    .base = src,
                                    .offset_bytes = field_offset + 8,
                                    .kind = .u64,
                                } });
                            } else if (self.isVectorLayout(field_layout)) {
                                try self.func.appendInst(block, .{ .vload128 = .{
                                    .dst = dst,
                                    .base = src,
                                    .offset_bytes = field_offset,
                                } });
                            } else if (self.memKindForLayout(field_layout)) |mk| {
                                try self.func.appendInst(block, .{ .load_mem = .{
                                    .dst = dst,
                                    .base = src,
                                    .offset_bytes = field_offset,
                                    .kind = mk,
                                } });
                            } else {
                                return error.UnsupportedStmt;
                            }
                        },
                        .discriminant => {
                            const dst = try self.getOrCreateVReg(s.target);
                            const src_layout = self.layouts.getLayout(src_layout_idx);
                            if (self.discOnlyTagUnionSize(src_layout_idx) != null or src_layout.tag == .scalar) {
                                try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = src } });
                            } else if (src_layout.tag == .tag_union) {
                                const tu = self.layouts.getTagUnionData(src_layout.getTagUnion().idx);
                                if (tu.discriminant_size == 0) {
                                    try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst, .value = 0 } });
                                } else {
                                    const mk = memKindForDiscSize(tu.discriminant_size) orelse return error.UnsupportedStmt;
                                    const disc_off: i32 = @intCast(tu.discriminant_offset.get(self.layouts.targetUsize()));
                                    try self.func.appendInst(block, .{ .load_mem = .{
                                        .dst = dst,
                                        .base = src,
                                        .offset_bytes = disc_off,
                                        .kind = mk,
                                    } });
                                }
                            } else {
                                return error.UnsupportedStmt;
                            }
                        },
                        .tag_payload => {
                            const dst = try self.getOrCreateVReg(s.target);
                            const src_layout = self.layouts.getLayout(src_layout_idx);
                            const payload_layout_idx: layout_mod.Idx = switch (src_layout.tag) {
                                .tag_union => blk_pl: {
                                    const variants = self.layouts.getTagUnionVariants(self.layouts.getTagUnionData(src_layout.getTagUnion().idx));
                                    break :blk_pl variants.get(s.op.variant_index).payload_layout;
                                },
                                .box => blk_pl: {
                                    const inner = self.layouts.getLayout(src_layout.getIdx());
                                    if (inner.tag != .tag_union) break :blk_pl target_layout;
                                    const variants = self.layouts.getTagUnionVariants(self.layouts.getTagUnionData(inner.getTagUnion().idx));
                                    break :blk_pl variants.get(s.op.variant_index).payload_layout;
                                },
                                .scalar, .box_of_zst, .list, .list_of_zst, .struct_, .closure, .erased_callable, .zst, .hole, .ptr, .dynamic => target_layout,
                            };
                            const payload_layout = self.layouts.getLayout(payload_layout_idx);
                            const payload_offset: i32 = switch (payload_layout.tag) {
                                .struct_ => @intCast(self.layouts.getStructFieldOffsetByOriginalIndex(payload_layout.getStruct().idx, s.op.index)),
                                .scalar, .box, .box_of_zst, .list, .list_of_zst, .closure, .erased_callable, .zst, .hole, .tag_union, .ptr, .dynamic => 0,
                            };
                            const t_size = self.layouts.layoutSizeAlign(self.layouts.getLayout(target_layout)).size;
                            if (t_size == 0) {
                                try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst, .value = 0 } });
                            } else if (self.isAggregateLayout(target_layout)) {
                                if (src_layout.tag != .box and self.isImmutableLocal(s.target) and self.isImmutableLocal(s.op.source) and
                                    !self.ephemeral_alias_locals.contains(s.op.source))
                                {
                                    const src_field_ptr = try self.emitPtrOffset(block, src, payload_offset);
                                    try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = src_field_ptr } });
                                    try self.readonly_ptr_params.put(self.allocator, s.target, {});
                                    try self.alias_root.put(self.allocator, s.target, self.aliasRoot(s.op.source));
                                } else if (src_layout.tag != .box and self.canZeroCopyAliasSource(s.target, s.op.source)) {
                                    const src_field_ptr = try self.emitPtrOffset(block, src, payload_offset);
                                    try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = src_field_ptr } });
                                } else if (src_layout.tag != .box and self.canEphemerallyAliasBeforeSourceWrite(s.next, s.target, s.op.source)) {
                                    const src_field_ptr = try self.emitPtrOffset(block, src, payload_offset);
                                    try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = src_field_ptr } });
                                    try self.readonly_ptr_params.put(self.allocator, s.target, {});
                                    try self.ephemeral_alias_locals.put(self.allocator, s.target, {});
                                    try self.alias_root.put(self.allocator, s.target, self.aliasRoot(s.op.source));
                                } else {
                                    const dst_ptr = try self.emitFreshAggregateSlotPtr(block, s.target);
                                    const src_field_ptr = try self.emitPtrOffset(block, src, payload_offset);
                                    try self.emitByteCopy(block, dst_ptr, src_field_ptr, t_size);
                                    if (!self.direct_sret_locals.contains(s.target)) {
                                        try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = dst_ptr } });
                                    }
                                }
                            } else if (is128BitLayout(target_layout)) {
                                const dst_hi = try self.getOrCreateVRegHi(s.target);
                                try self.func.appendInst(block, .{ .load_mem = .{
                                    .dst = dst,
                                    .base = src,
                                    .offset_bytes = payload_offset,
                                    .kind = .u64,
                                } });
                                try self.func.appendInst(block, .{ .load_mem = .{
                                    .dst = dst_hi,
                                    .base = src,
                                    .offset_bytes = payload_offset + 8,
                                    .kind = .u64,
                                } });
                            } else if (self.isVectorLayout(target_layout)) {
                                try self.func.appendInst(block, .{ .vload128 = .{
                                    .dst = dst,
                                    .base = src,
                                    .offset_bytes = payload_offset,
                                } });
                            } else if (self.memKindForLayout(target_layout)) |mk| {
                                try self.func.appendInst(block, .{ .load_mem = .{
                                    .dst = dst,
                                    .base = src,
                                    .offset_bytes = payload_offset,
                                    .kind = mk,
                                } });
                            } else {
                                return error.UnsupportedStmt;
                            }
                        },
                        .tag_payload_struct => {
                            const src_layout = self.layouts.getLayout(src_layout_idx);
                            const dst = try self.getOrCreateVReg(s.target);
                            const t_size = self.layoutByteSize(target_layout);
                            if (t_size == 0) {
                                try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst, .value = 0 } });
                            } else if (self.discOnlyTagUnionSize(src_layout_idx) != null or src_layout.tag == .scalar or src_layout.tag == .zst) {
                                if (self.func.vregClass(dst) != self.func.vregClass(src)) return error.UnsupportedStmt;
                                if (self.func.vregClass(dst) == .vec128) {
                                    try self.func.appendInst(block, .{ .vmov = .{ .dst = dst, .src = src } });
                                } else if (self.func.vregClass(dst) == .fpr) {
                                    try self.func.appendInst(block, .{ .fmov = .{ .dst = dst, .src = src } });
                                } else {
                                    try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = src } });
                                }
                            } else if (src_layout.tag == .tag_union or
                                (src_layout.tag == .box and self.layouts.getLayout(self.runtimeLayout(src_layout.getIdx())).tag == .tag_union))
                            {
                                if (self.isAggregateLayout(target_layout)) {
                                    if (src_layout.tag != .box and self.isImmutableLocal(s.target) and self.isImmutableLocal(s.op.source) and
                                        !self.ephemeral_alias_locals.contains(s.op.source))
                                    {
                                        try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = src } });
                                        try self.readonly_ptr_params.put(self.allocator, s.target, {});
                                        try self.alias_root.put(self.allocator, s.target, self.aliasRoot(s.op.source));
                                    } else if (src_layout.tag != .box and self.canZeroCopyAliasSource(s.target, s.op.source)) {
                                        try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = src } });
                                    } else if (src_layout.tag != .box and self.canEphemerallyAliasBeforeSourceWrite(s.next, s.target, s.op.source)) {
                                        try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = src } });
                                        try self.readonly_ptr_params.put(self.allocator, s.target, {});
                                        try self.ephemeral_alias_locals.put(self.allocator, s.target, {});
                                        try self.alias_root.put(self.allocator, s.target, self.aliasRoot(s.op.source));
                                    } else {
                                        const dst_ptr = try self.emitFreshAggregateSlotPtr(block, s.target);
                                        try self.emitByteCopy(block, dst_ptr, src, t_size);
                                        if (!self.direct_sret_locals.contains(s.target)) {
                                            try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = dst_ptr } });
                                        }
                                    }
                                } else if (is128BitLayout(target_layout)) {
                                    const dst_hi = try self.getOrCreateVRegHi(s.target);
                                    try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst, .base = src, .offset_bytes = 0, .kind = .u64 } });
                                    try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst_hi, .base = src, .offset_bytes = 8, .kind = .u64 } });
                                } else if (self.isVectorLayout(target_layout)) {
                                    try self.func.appendInst(block, .{ .vload128 = .{ .dst = dst, .base = src, .offset_bytes = 0 } });
                                } else if (self.memKindForLayout(target_layout)) |mk| {
                                    try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst, .base = src, .offset_bytes = 0, .kind = mk } });
                                } else {
                                    return error.UnsupportedStmt;
                                }
                            } else if (src_layout.tag == .box) {
                                // Box of non-tag-union passes through unchanged.
                                try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = src } });
                            } else {
                                return error.UnsupportedStmt;
                            }
                        },
                    }
                    current = s.next;
                },
                .assign_struct => |s| {
                    const target_layout_idx = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                    if (self.isZstLayout(target_layout_idx)) {
                        const zvr = try self.getOrCreateVReg(s.target);
                        try self.func.appendInst(block, .{ .const_i64 = .{ .dst = zvr, .value = 0 } });
                        current = s.next;
                        continue;
                    }
                    const target_layout = self.layouts.getLayout(target_layout_idx);
                    if (target_layout.tag != .struct_) return error.UnsupportedStmt;
                    const struct_idx = target_layout.getStruct().idx;
                    const total_sz = self.layoutByteSize(target_layout_idx);
                    const fields = self.store.getLocalSpan(s.fields);
                    // Record-update bulk-copy reconstruction: when >= 4 fields (>= 32B) of a >= 64B struct
                    // come unchanged from the same live base local of identical struct layout at matching
                    // field indices (including `join` params in the same block!), bulk-copy the base once
                    // and only overwrite the changed fields.
                    var update_base: ?LIR.LocalId = null;
                    if (total_sz >= 64 and fields.len >= 4) {
                        const Cand = struct { base: LIR.LocalId, count: u32, bytes: u32 };
                        var cands: [4]Cand = undefined;
                        var cand_len: usize = 0;
                        for (0..fields.len) |i| {
                            const fi: u32 = @intCast(i);
                            const fsz = self.layouts.getStructFieldSizeByOriginalIndex(struct_idx, fi);
                            if (fsz == 0) continue;
                            const f_local = GuardedList.at(fields, i);
                            const info = lookupFieldExtract(block_extracts.items, self, f_local) orelse continue;
                            if (info.field_index != fi) continue;
                            if (info.source == s.target) continue;
                            if (self.runtimeLayout(self.store.getLocal(info.source).layout_idx) != target_layout_idx) continue;
                            if (!self.local_to_vreg.contains(info.source)) continue;
                            var found = false;
                            for (cands[0..cand_len]) |*c| {
                                if (c.base == info.source) {
                                    c.count += 1;
                                    c.bytes += fsz;
                                    found = true;
                                    break;
                                }
                            }
                            if (!found and cand_len < cands.len) {
                                cands[cand_len] = .{ .base = info.source, .count = 1, .bytes = fsz };
                                cand_len += 1;
                            }
                        }
                        var best_bytes: u32 = 31;
                        for (cands[0..cand_len]) |c| {
                            if (c.count >= 4 and c.bytes > best_bytes) {
                                best_bytes = c.bytes;
                                update_base = c.base;
                            }
                        }
                    }

                    const dd = self.direct_dest.get(s.target);
                    const is_direct_sret = self.direct_sret_locals.contains(s.target);
                    const writes_into_parent = dd != null or is_direct_sret;
                    const base_vr = if (dd) |dest| blk_dd: {
                        if (!self.direct_sret_locals.contains(dest.root)) {
                            invalidateBlockLocal(&block_extracts, dest.root);
                        }
                        break :blk_dd try self.emitDirectDestPtr(block, dest);
                    } else try self.getOrCreateAggregateSlot(block, s.target);

                    if (!writes_into_parent) {
                        try self.emitZeroTailPadding(block, base_vr, total_sz, self.direct_children_present.contains(s.target));
                    }
                    if (update_base) |ub| {
                        const ub_vr = try self.getOrCreateVReg(ub);
                        if (self.direct_children_present.contains(s.target)) {
                            var excl: std.ArrayList(ByteRange) = .empty;
                            defer excl.deinit(self.allocator);
                            for (0..fields.len) |i| {
                                const f_local = GuardedList.at(fields, i);
                                if (self.isDirectChildOf(f_local, s.target)) {
                                    const fi: u32 = @intCast(i);
                                    const fsz = self.layouts.getStructFieldSizeByOriginalIndex(struct_idx, fi);
                                    if (fsz > 0) {
                                        const foff = self.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, fi);
                                        try excl.append(self.allocator, .{ .start = foff, .end = foff + fsz });
                                    }
                                }
                            }
                            try self.emitByteCopyExcluding(block, base_vr, ub_vr, total_sz, excl.items);
                        } else {
                            try self.emitByteCopy(block, base_vr, ub_vr, total_sz);
                        }
                    }
                    for (0..fields.len) |i| {
                        const fi: u32 = @intCast(i);
                        const field_size = self.layouts.getStructFieldSizeByOriginalIndex(struct_idx, fi);
                        if (field_size == 0) continue;
                        const field_layout = self.runtimeLayout(self.layouts.getStructFieldLayoutByOriginalIndex(struct_idx, fi));
                        const field_offset: i32 = @intCast(self.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, fi));
                        const f_local = GuardedList.at(fields, i);
                        if (self.isDirectChildOf(f_local, s.target)) continue;
                        if (update_base) |ub| {
                            if (lookupFieldExtract(block_extracts.items, self, f_local)) |info| {
                                if (info.source == ub and info.field_index == fi) continue;
                            }
                        }
                        if (self.isAggregateLayout(field_layout)) {
                            const dst_field_ptr = try self.emitPtrOffset(block, base_vr, field_offset);
                            const fv_ptr = try self.getOrCreateVReg(f_local);
                            try self.emitByteCopy(block, dst_field_ptr, fv_ptr, field_size);
                        } else if (is128BitLayout(field_layout)) {
                            const fv_lo = try self.getOrCreateVReg(f_local);
                            const fv_hi = try self.getOrCreateVRegHi(f_local);
                            try self.func.appendInst(block, .{ .store_mem = .{ .base = base_vr, .offset_bytes = field_offset, .value = fv_lo, .kind = .u64 } });
                            try self.func.appendInst(block, .{ .store_mem = .{ .base = base_vr, .offset_bytes = field_offset + 8, .value = fv_hi, .kind = .u64 } });
                        } else if (self.isVectorLayout(field_layout)) {
                            const fv = try self.getOrCreateVReg(f_local);
                            try self.func.appendInst(block, .{ .vstore128 = .{ .base = base_vr, .offset_bytes = field_offset, .value = fv } });
                        } else {
                            const orig_mk = self.memKindForLayout(field_layout) orelse return error.UnsupportedStmt;
                            const field_off_u: u32 = @intCast(field_offset);
                            // Z3 #304: Widen trailing/isolated unsigned scalar struct fields (`u8`/`u16`/`u32`)
                            // at 8-byte aligned offsets when no other field overlaps `[off, off+8)` and
                            // `off + 8 <= total_sz`, eliminating 14-cycle store-forwarding stalls when copying
                            // the struct in 8-byte words (`closure_pipe`, `dict_100k`).
                            const widen_u64 = blk_w: {
                                if ((orig_mk != .u8 and orig_mk != .u16 and orig_mk != .u32) or
                                    (field_off_u & 7) != 0 or field_off_u + 8 > total_sz)
                                {
                                    break :blk_w false;
                                }
                                for (0..fields.len) |j| {
                                    if (j == i) continue;
                                    const fj: u32 = @intCast(j);
                                    const fjsz = self.layouts.getStructFieldSizeByOriginalIndex(struct_idx, fj);
                                    if (fjsz == 0) continue;
                                    const fjoff = self.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, fj);
                                    if (fjoff < field_off_u + 8 and fjoff + fjsz > field_off_u) {
                                        break :blk_w false;
                                    }
                                }
                                break :blk_w true;
                            };
                            const mk: MachIR.MemKind = if (widen_u64) .u64 else orig_mk;
                            const fv = try self.getOrCreateVReg(f_local);
                            try self.func.appendInst(block, .{ .store_mem = .{
                                .base = base_vr,
                                .offset_bytes = field_offset,
                                .value = fv,
                                .kind = mk,
                            } });
                        }
                    }
                    current = s.next;
                },
                .assign_tag => |s| {
                    const target_layout_idx = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                    if (self.isZstLayout(target_layout_idx)) {
                        const zvr = try self.getOrCreateVReg(s.target);
                        try self.func.appendInst(block, .{ .const_i64 = .{ .dst = zvr, .value = 0 } });
                        current = s.next;
                        continue;
                    }
                    const target_layout = self.layouts.getLayout(target_layout_idx);
                    if (self.discOnlyTagUnionSize(target_layout_idx) != null or target_layout.tag == .scalar) {
                        const dst = try self.getOrCreateVReg(s.target);
                        try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst, .value = @intCast(s.discriminant) } });
                    } else if (target_layout.tag == .tag_union) {
                        const tu = self.layouts.getTagUnionData(target_layout.getTagUnion().idx);
                        const dd = self.direct_dest.get(s.target);
                        const is_direct_sret = self.direct_sret_locals.contains(s.target);
                        const writes_into_parent = dd != null or is_direct_sret;
                        const base_vr = if (dd) |dest| blk_dd: {
                            if (!self.direct_sret_locals.contains(dest.root)) {
                                invalidateBlockLocal(&block_extracts, dest.root);
                            }
                            break :blk_dd try self.emitDirectDestPtr(block, dest);
                        } else try self.getOrCreateAggregateSlot(block, s.target);
                        const total_sz = self.layoutByteSize(target_layout_idx);
                        if (!writes_into_parent) {
                            try self.emitZeroTailPadding(block, base_vr, total_sz, self.direct_children_present.contains(s.target));
                        }
                        if (s.payload) |p| {
                            const payload_in_place = self.isDirectChildOf(p, s.target);
                            const p_layout = self.runtimeLayout(self.store.getLocal(p).layout_idx);
                            const p_size = self.layoutByteSize(p_layout);
                            if (!payload_in_place and p_size > 0) {
                                if (self.isAggregateLayout(p_layout)) {
                                    const pv_ptr = try self.getOrCreateVReg(p);
                                    try self.emitByteCopy(block, base_vr, pv_ptr, p_size);
                                } else if (is128BitLayout(p_layout)) {
                                    const pv_lo = try self.getOrCreateVReg(p);
                                    const pv_hi = try self.getOrCreateVRegHi(p);
                                    try self.func.appendInst(block, .{ .store_mem = .{ .base = base_vr, .offset_bytes = 0, .value = pv_lo, .kind = .u64 } });
                                    try self.func.appendInst(block, .{ .store_mem = .{ .base = base_vr, .offset_bytes = 8, .value = pv_hi, .kind = .u64 } });
                                } else if (self.isVectorLayout(p_layout)) {
                                    const pv = try self.getOrCreateVReg(p);
                                    try self.func.appendInst(block, .{ .vstore128 = .{ .base = base_vr, .offset_bytes = 0, .value = pv } });
                                } else {
                                    const orig_mk = self.memKindForLayout(p_layout) orelse return error.UnsupportedStmt;
                                    const disc_off_u: u32 = tu.discriminant_offset.get(self.layouts.targetUsize());
                                    // Z3 #303: Widen unsigned scalar payload stores (`u8`/`u16`/`u32`, already zero-extended
                                    // in 64-bit VRegs) to `.u64` when `disc_off >= 8` and `total_sz >= 8` so subsequent
                                    // 8-byte aggregate copies forward cleanly without a store-forwarding stall.
                                    const mk: MachIR.MemKind = if ((orig_mk == .u8 or orig_mk == .u16 or orig_mk == .u32) and
                                        disc_off_u >= 8 and total_sz >= 8)
                                        .u64
                                    else
                                        orig_mk;
                                    const pv = try self.getOrCreateVReg(p);
                                    try self.func.appendInst(block, .{ .store_mem = .{
                                        .base = base_vr,
                                        .offset_bytes = 0,
                                        .value = pv,
                                        .kind = mk,
                                    } });
                                }
                            }
                        }
                        if (tu.discriminant_size > 0) {
                            const disc_off_u: u32 = tu.discriminant_offset.get(self.layouts.targetUsize());
                            const mk: MachIR.MemKind = if ((disc_off_u & 7) == 0 and disc_off_u + 8 <= total_sz)
                                .u64
                            else
                                memKindForDiscSize(tu.discriminant_size) orelse return error.UnsupportedStmt;
                            const disc_off: i32 = @intCast(disc_off_u);
                            const disc_vr = self.func.newVReg();
                            try self.func.appendInst(block, .{ .const_i64 = .{ .dst = disc_vr, .value = @intCast(s.discriminant) } });
                            try self.func.appendInst(block, .{ .store_mem = .{
                                .base = base_vr,
                                .offset_bytes = disc_off,
                                .value = disc_vr,
                                .kind = mk,
                            } });
                        }
                    } else {
                        return error.UnsupportedStmt;
                    }
                    current = s.next;
                },
                .set_local => |s| {
                    const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                    if (self.isZstLayout(target_layout)) {
                        const dst = try self.getOrCreateVReg(s.target);
                        try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst, .value = 0 } });
                        current = s.next;
                        continue;
                    }
                    if (self.isAggregateLayout(target_layout)) {
                        if (s.target == s.value) {
                            current = s.next;
                            continue;
                        }
                        if (self.direct_dest.get(s.value)) |vdd| {
                            if (vdd.parent == s.target) {
                                current = s.next;
                                continue;
                            }
                        }
                        if (self.canZeroCopyAliasSource(s.target, s.value)) {
                            const src = try self.getOrCreateVReg(s.value);
                            const dst = try self.getOrCreateVReg(s.target);
                            try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = src } });
                            current = s.next;
                            continue;
                        }
                        const src = try self.getOrCreateVReg(s.value);
                        const dst_ptr = try self.emitFreshAggregateSlotPtr(block, s.target);
                        const sa = self.layouts.layoutSizeAlign(self.layouts.getLayout(target_layout));
                        try self.emitByteCopy(block, dst_ptr, src, sa.size);
                        if (!self.direct_sret_locals.contains(s.target)) {
                            const dst = try self.getOrCreateVReg(s.target);
                            try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = dst_ptr } });
                        }
                    } else if (is128BitLayout(target_layout)) {
                        const src = try self.getOrCreateVReg(s.value);
                        const dst = try self.getOrCreateVReg(s.target);
                        const dst_hi = try self.getOrCreateVRegHi(s.target);
                        const src_hi = try self.getOrCreateVRegHi(s.value);
                        try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = src } });
                        try self.func.appendInst(block, .{ .mov = .{ .dst = dst_hi, .src = src_hi } });
                    } else {
                        const src = try self.getOrCreateVReg(s.value);
                        const dst = try self.getOrCreateVReg(s.target);
                        if (self.func.vregClass(dst) != self.func.vregClass(src)) return error.UnsupportedStmt;
                        if (self.func.vregClass(dst) == .vec128) {
                            try self.func.appendInst(block, .{ .vmov = .{ .dst = dst, .src = src } });
                        } else if (self.func.vregClass(dst) == .fpr) {
                            try self.func.appendInst(block, .{ .fmov = .{ .dst = dst, .src = src } });
                        } else {
                            try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = src } });
                        }
                    }
                    current = s.next;
                },
                .store_struct => |s| {
                    const base_vr = try self.getOrCreateVReg(s.dest);
                    const sl_idx = self.runtimeLayout(s.struct_layout);
                    const sl = self.layouts.getLayout(sl_idx);
                    if (sl.tag != .struct_) return error.UnsupportedStmt;
                    const struct_idx = sl.getStruct().idx;
                    const fields = self.store.getLocalSpan(s.fields);
                    for (0..fields.len) |i| {
                        const fi: u32 = @intCast(i);
                        const fsz = self.layouts.getStructFieldSizeByOriginalIndex(struct_idx, fi);
                        if (fsz == 0) continue;
                        const fl = self.runtimeLayout(self.layouts.getStructFieldLayoutByOriginalIndex(struct_idx, fi));
                        const foff: i32 = @intCast(self.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, fi));
                        const f_local = GuardedList.at(fields, i);
                        if (self.isAggregateLayout(fl)) {
                            const dst_field_ptr = try self.emitPtrOffset(block, base_vr, foff);
                            const fv_ptr = try self.getOrCreateVReg(f_local);
                            try self.emitByteCopy(block, dst_field_ptr, fv_ptr, fsz);
                        } else if (is128BitLayout(fl)) {
                            const fv_lo = try self.getOrCreateVReg(f_local);
                            const fv_hi = try self.getOrCreateVRegHi(f_local);
                            try self.func.appendInst(block, .{ .store_mem = .{ .base = base_vr, .offset_bytes = foff, .value = fv_lo, .kind = .u64 } });
                            try self.func.appendInst(block, .{ .store_mem = .{ .base = base_vr, .offset_bytes = foff + 8, .value = fv_hi, .kind = .u64 } });
                        } else if (self.isVectorLayout(fl)) {
                            const fv = try self.getOrCreateVReg(f_local);
                            try self.func.appendInst(block, .{ .vstore128 = .{ .base = base_vr, .offset_bytes = foff, .value = fv } });
                        } else {
                            const mk = self.memKindForLayout(fl) orelse return error.UnsupportedStmt;
                            const fv = try self.getOrCreateVReg(f_local);
                            try self.func.appendInst(block, .{ .store_mem = .{
                                .base = base_vr,
                                .offset_bytes = foff,
                                .value = fv,
                                .kind = mk,
                            } });
                        }
                    }
                    current = s.next;
                },
                .store_tag => |s| {
                    const base_vr = try self.getOrCreateVReg(s.dest);
                    const tl_idx = self.runtimeLayout(s.tag_layout);
                    const tl = self.layouts.getLayout(tl_idx);
                    if (self.discOnlyTagUnionSize(tl_idx) != null or tl.tag == .scalar) {
                        const mk = self.memKindForLayout(tl_idx) orelse return error.UnsupportedStmt;
                        const disc_vr = self.func.newVReg();
                        try self.func.appendInst(block, .{ .const_i64 = .{ .dst = disc_vr, .value = @intCast(s.discriminant) } });
                        try self.func.appendInst(block, .{ .store_mem = .{ .base = base_vr, .offset_bytes = 0, .value = disc_vr, .kind = mk } });
                    } else if (tl.tag == .tag_union) {
                        const tu = self.layouts.getTagUnionData(tl.getTagUnion().idx);
                        if (s.payload) |p| {
                            const pl = self.runtimeLayout(self.store.getLocal(p).layout_idx);
                            if (self.layoutByteSize(pl) > 0) {
                                if (self.isAggregateLayout(pl)) {
                                    const pv_ptr = try self.getOrCreateVReg(p);
                                    try self.emitByteCopy(block, base_vr, pv_ptr, self.layoutByteSize(pl));
                                } else if (is128BitLayout(pl)) {
                                    const pv_lo = try self.getOrCreateVReg(p);
                                    const pv_hi = try self.getOrCreateVRegHi(p);
                                    try self.func.appendInst(block, .{ .store_mem = .{ .base = base_vr, .offset_bytes = 0, .value = pv_lo, .kind = .u64 } });
                                    try self.func.appendInst(block, .{ .store_mem = .{ .base = base_vr, .offset_bytes = 8, .value = pv_hi, .kind = .u64 } });
                                } else if (self.isVectorLayout(pl)) {
                                    const pv = try self.getOrCreateVReg(p);
                                    try self.func.appendInst(block, .{ .vstore128 = .{ .base = base_vr, .offset_bytes = 0, .value = pv } });
                                } else {
                                    const mk = self.memKindForLayout(pl) orelse return error.UnsupportedStmt;
                                    const pv = try self.getOrCreateVReg(p);
                                    try self.func.appendInst(block, .{ .store_mem = .{ .base = base_vr, .offset_bytes = 0, .value = pv, .kind = mk } });
                                }
                            }
                        }
                        if (tu.discriminant_size > 0) {
                            const disc_off_u: u32 = tu.discriminant_offset.get(self.layouts.targetUsize());
                            const total_sz = self.layoutByteSize(tl_idx);
                            const mk: MachIR.MemKind = if ((disc_off_u & 7) == 0 and disc_off_u + 8 <= total_sz)
                                .u64
                            else
                                memKindForDiscSize(tu.discriminant_size) orelse return error.UnsupportedStmt;
                            const disc_off: i32 = @intCast(disc_off_u);
                            const disc_vr = self.func.newVReg();
                            try self.func.appendInst(block, .{ .const_i64 = .{ .dst = disc_vr, .value = @intCast(s.discriminant) } });
                            try self.func.appendInst(block, .{ .store_mem = .{ .base = base_vr, .offset_bytes = disc_off, .value = disc_vr, .kind = mk } });
                        }
                    } else {
                        return error.UnsupportedStmt;
                    }
                    current = s.next;
                },
                .assign_list => |s| {
                    const elems = self.store.getLocalSpan(s.elems);
                    const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                    const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                    if (elems.len == 0) {
                        const zero = try self.emitConstI64(block, 0);
                        try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = list_bytes_offset, .value = zero, .kind = .u64 } });
                        try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = list_len_offset, .value = zero, .kind = .u64 } });
                        try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = list_cap_offset, .value = zero, .kind = .u64 } });
                        current = s.next;
                        continue;
                    }
                    const list_abi = self.layouts.builtinListAbi(target_layout);
                    const elem_size = list_abi.elem_size;
                    const num_elems: u64 = elems.len;
                    const len_vr = try self.emitConstI64(block, @intCast(num_elems));
                    const cap_vr = try self.emitConstI64(block, @bitCast(num_elems << RocList.capacity_shift));
                    if (elem_size == 0) {
                        const zero = try self.emitConstI64(block, 0);
                        try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = list_bytes_offset, .value = zero, .kind = .u64 } });
                        try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = list_len_offset, .value = len_vr, .kind = .u64 } });
                        try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = list_cap_offset, .value = cap_vr, .kind = .u64 } });
                    } else {
                        const total_bytes: u64 = @as(u64, elem_size) * num_elems;
                        const heap_ptr = self.func.newVReg();
                        switch (s.storage) {
                            .heap => {
                                const sz_vr = try self.emitConstI64(block, @intCast(total_bytes));
                                const al_vr = try self.emitConstI64(block, @intCast(list_abi.elem_alignment));
                                const rc_vr = try self.emitConstI64(block, if (list_abi.contains_refcounted) 1 else 0);
                                try self.emitCallBuiltin(block, .allocate_with_refcount, &.{ sz_vr, al_vr, rc_vr }, &.{heap_ptr});
                            },
                            .scoped_arena => {
                                try self.emitScopedArenaAllocConst(&block, total_bytes, @max(@as(u64, list_abi.elem_alignment), 8), heap_ptr);
                            },
                            .stack_frame => unreachable, // ArenaLower.verifyLowered rejects stack_frame on assign_list
                        }
                        for (0..elems.len) |i| {
                            const elem_local = GuardedList.at(elems, i);
                            const elem_layout = self.runtimeLayout(self.store.getLocal(elem_local).layout_idx);
                            const elem_vr = try self.getOrCreateVReg(elem_local);
                            const byte_off: i32 = @intCast(i * elem_size);
                            if (self.isAggregateLayout(elem_layout)) {
                                const elem_dst = try self.emitPtrOffset(block, heap_ptr, byte_off);
                                try self.emitByteCopy(block, elem_dst, elem_vr, elem_size);
                            } else if (is128BitLayout(elem_layout)) {
                                const elem_hi = try self.getOrCreateVRegHi(elem_local);
                                try self.func.appendInst(block, .{ .store_mem = .{ .base = heap_ptr, .offset_bytes = byte_off, .value = elem_vr, .kind = .u64 } });
                                try self.func.appendInst(block, .{ .store_mem = .{ .base = heap_ptr, .offset_bytes = byte_off + 8, .value = elem_hi, .kind = .u64 } });
                            } else if (self.isVectorLayout(elem_layout)) {
                                try self.func.appendInst(block, .{ .vstore128 = .{ .base = heap_ptr, .offset_bytes = byte_off, .value = elem_vr } });
                            } else if (self.memKindForLayout(elem_layout)) |mk| {
                                try self.func.appendInst(block, .{ .store_mem = .{ .base = heap_ptr, .offset_bytes = byte_off, .value = elem_vr, .kind = mk } });
                            } else {
                                return error.UnsupportedStmt;
                            }
                        }
                        try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = list_bytes_offset, .value = heap_ptr, .kind = .u64 } });
                        try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = list_len_offset, .value = len_vr, .kind = .u64 } });
                        try self.func.appendInst(block, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = list_cap_offset, .value = cap_vr, .kind = .u64 } });
                    }
                    current = s.next;
                },
                .assign_low_level => |s| {
                    const extra = self.store.stmtRowOrDefault(s.extra);
                    if (extra.dyn_elem_desc) {
                        return error.UnsupportedStmt;
                    }
                    const args = self.store.getLocalSpan(s.args);
                    if (try self.lowerSimdLowLevel(block, s.target, s.op, args, extra)) |next_blk| {
                        block = next_blk;
                        current = s.next;
                        continue;
                    }
                    const dst = try self.getOrCreateVReg(s.target);
                    if (s.op == .list_prefetch) {
                        try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst, .value = 0 } });
                        current = s.next;
                        continue;
                    }
                    if (s.op == .str_from_parts) {
                        block = try self.emitStrFromParts(block, s.target, s.args);
                        current = s.next;
                        continue;
                    }
                    if (args.len == 0) {
                        const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                        if (s.op == .ptr_alloca) {
                            const lv = self.layouts.getLayout(target_layout);
                            if (lv.tag != .ptr) return error.UnsupportedStmt;
                            const elem_idx = self.runtimeLayout(lv.getIdx());
                            const elem_sa = self.layouts.layoutSizeAlign(self.layouts.getLayout(elem_idx));
                            const entry = try self.local_to_stack_slot.getOrPut(self.allocator, s.target);
                            if (!entry.found_existing) {
                                const slot_bytes = @max((elem_sa.size + 7) & ~@as(u32, 7), 8);
                                const slot_align = @max(@as(u32, @intCast(elem_sa.alignment.toByteUnits())), 8);
                                entry.value_ptr.* = try self.func.allocStackSlot(slot_bytes, slot_align);
                            }
                            try self.func.appendInst(block, .{ .stack_addr = .{ .dst = dst, .slot_offset = entry.value_ptr.* } });
                            try self.emitZeroBytes(block, dst, elem_sa.size);
                            current = s.next;
                            continue;
                        } else if (s.op == .box_alloc_zeroed) {
                            const lv = self.layouts.getLayout(target_layout);
                            if (lv.tag == .box_of_zst or (lv.tag == .box and self.layoutByteSize(lv.getIdx()) == 0)) {
                                try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst, .value = 0 } });
                                current = s.next;
                                continue;
                            } else if (lv.tag == .box) {
                                const box_abi = self.layouts.builtinBoxAbi(target_layout);
                                switch (extra.alloc_storage) {
                                    .heap => try self.emitAllocWithRefcountConst(block, box_abi.elem_size, box_abi.elem_alignment, box_abi.contains_refcounted, dst),
                                    .stack_frame => try self.emitStackFrameBoxSlot(block, current, box_abi.elem_size, box_abi.elem_alignment, dst),
                                    .scoped_arena => try self.emitScopedArenaAllocConst(&block, box_abi.elem_size, box_abi.elem_alignment, dst),
                                }
                                try self.emitZeroBytes(block, dst, box_abi.elem_size);
                                current = s.next;
                                continue;
                            }
                        } else if (s.op == .dict_pseudo_seed) {
                            // Inline `dictPseudoSeed()`: `&roc_builtins_dict_pseudo_seed | (1 << 63)` (pure, LICM-hoistable!).
                            const fn_addr = self.func.newVReg();
                            try self.func.appendInst(block, .{ .load_addr = .{ .dst = fn_addr, .target = .{ .builtin = .dict_pseudo_seed } } });
                            try self.func.appendInst(block, .{ .bit_or_imm = .{ .dst = dst, .lhs = fn_addr, .imm = @as(u64, 1) << 63 } });
                            current = s.next;
                            continue;
                        } else if (s.op == .crypto_sha256_hasher_empty or s.op == .crypto_blake3_hasher_empty) {
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            try self.emitCallBuiltin(block, LowLevelBuiltins.cryptoOp(s.op), &.{dst_ptr}, &.{});
                            current = s.next;
                            continue;
                        }
                        return error.UnsupportedStmt;
                    }
                    if ((s.op == .erased_capture_load_borrowed and (args.len == 1 or args.len == 2)) or
                        (s.op == .erased_capture_take and args.len == 2))
                    {
                        const a0_local = GuardedList.at(args, 0);
                        const a0 = try self.getOrCreateVReg(a0_local);
                        const semantic_target_layout = self.store.getLocal(s.target).layout_idx;
                        const target_layout = self.runtimeLayout(semantic_target_layout);
                        const elem_size = self.layoutByteSize(target_layout);
                        const capture_ptr = if (s.op == .erased_capture_take and elem_size > 0) take: {
                            const owner = try self.getOrCreateVReg(GuardedList.at(args, 1));
                            const retain_fn = try self.emitRcCallbackAddr(
                                block,
                                .incref,
                                semantic_target_layout,
                                true,
                            );
                            const hot_reload = try self.emitConstI64(block, @intFromBool(self.erased_capture_prefix != 0));
                            const ret_ptr = self.func.newVReg();
                            try self.emitCallBuiltin(block, .erased_capture_take, &.{ a0, owner, retain_fn, hot_reload }, &.{ret_ptr});
                            break :take ret_ptr;
                        } else a0;
                        try self.emitLoadLocalFromMem(block, s.target, target_layout, capture_ptr, 0);
                        current = s.next;
                        continue;
                    }
                    if (args.len == 1) {
                        const a0_local = GuardedList.at(args, 0);
                        const a0_layout = self.runtimeLayout(self.store.getLocal(a0_local).layout_idx);
                        const a0 = try self.getOrCreateVReg(a0_local);
                        if (s.op == .ptr_cast) {
                            try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = a0 } });
                            current = s.next;
                            continue;
                        } else if (s.op == .ptr_load or s.op == .box_unbox_borrowed or s.op == .erased_capture_load_borrowed) {
                            const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                            const elem_size = self.layoutByteSize(target_layout);
                            if (elem_size == 0) {
                                try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst, .value = 0 } });
                            } else if (self.isAggregateLayout(target_layout)) {
                                const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                                if (self.is_aarch64 and elem_size >= 32) {
                                    try self.emitByteCopySimd(block, dst_ptr, a0, elem_size);
                                } else {
                                    try self.emitByteCopy(block, dst_ptr, a0, elem_size);
                                }
                            } else if (is128BitLayout(target_layout)) {
                                const dst_hi = try self.getOrCreateVRegHi(s.target);
                                try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst, .base = a0, .offset_bytes = 0, .kind = .u64 } });
                                try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst_hi, .base = a0, .offset_bytes = 8, .kind = .u64 } });
                            } else if (self.isVectorLayout(target_layout)) {
                                try self.func.appendInst(block, .{ .vload128 = .{ .dst = dst, .base = a0, .offset_bytes = 0 } });
                            } else if (self.memKindForLayout(target_layout)) |mk| {
                                try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst, .base = a0, .offset_bytes = 0, .kind = mk } });
                            } else {
                                return error.UnsupportedStmt;
                            }
                            current = s.next;
                            continue;
                        } else if (s.op == .box_box) {
                            const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                            const lv = self.layouts.getLayout(target_layout);
                            if (lv.tag == .box_of_zst or (lv.tag == .box and self.layoutByteSize(lv.getIdx()) == 0)) {
                                try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst, .value = 0 } });
                                current = s.next;
                                continue;
                            } else if (lv.tag == .box) {
                                const box_abi = self.layouts.builtinBoxAbi(target_layout);
                                switch (extra.alloc_storage) {
                                    .heap => try self.emitAllocWithRefcountConst(block, box_abi.elem_size, box_abi.elem_alignment, box_abi.contains_refcounted, dst),
                                    .stack_frame => try self.emitStackFrameBoxSlot(block, current, box_abi.elem_size, box_abi.elem_alignment, dst),
                                    .scoped_arena => try self.emitScopedArenaAllocConst(&block, box_abi.elem_size, box_abi.elem_alignment, dst),
                                }
                                if (self.isAggregateLayout(a0_layout)) {
                                    if (self.is_aarch64 and box_abi.elem_size >= 32) {
                                        try self.emitByteCopySimd(block, dst, a0, box_abi.elem_size);
                                    } else {
                                        try self.emitByteCopy(block, dst, a0, box_abi.elem_size);
                                    }
                                } else if (is128BitLayout(a0_layout)) {
                                    const a0_hi = try self.getOrCreateVRegHi(a0_local);
                                    try self.func.appendInst(block, .{ .store_mem = .{ .base = dst, .offset_bytes = 0, .value = a0, .kind = .u64 } });
                                    try self.func.appendInst(block, .{ .store_mem = .{ .base = dst, .offset_bytes = 8, .value = a0_hi, .kind = .u64 } });
                                } else if (self.isVectorLayout(a0_layout)) {
                                    try self.func.appendInst(block, .{ .vstore128 = .{ .base = dst, .offset_bytes = 0, .value = a0 } });
                                } else if (self.memKindForLayout(a0_layout)) |mk| {
                                    try self.func.appendInst(block, .{ .store_mem = .{ .base = dst, .offset_bytes = 0, .value = a0, .kind = mk } });
                                } else {
                                    return error.UnsupportedStmt;
                                }
                                current = s.next;
                                continue;
                            }
                            return error.UnsupportedStmt;
                        } else if (s.op == .list_with_capacity) {
                            const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                            const list_abi = self.layouts.builtinListAbi(target_layout);
                            if (extra.alloc_storage == .scoped_arena) {
                                const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                                const arena_ptr = self.arena_ptr_vr orelse return error.UnsupportedStmt;
                                const al_vr = try self.emitConstI64(block, @intCast(list_abi.elem_alignment));
                                const sz_vr = try self.emitConstI64(block, @intCast(list_abi.elem_size));
                                try self.emitCallBuiltin24BOut(block, .scoped_arena_list_with_capacity, dst_ptr, &.{ arena_ptr, a0, al_vr, sz_vr });
                                current = s.next;
                                continue;
                            } else if (extra.alloc_storage == .stack_frame) {
                                unreachable; // ArenaLower.verifyLowered rejects stack_frame on list_with_capacity
                            }
                            if (list_abi.elem_size == 0) {
                                const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                                const zero = try self.emitConstI64(block, 0);
                                const max_cap = try self.emitConstI64(block, @intCast(RocList.max_zero_sized_capacity));
                                const bounded = self.func.newVReg();
                                try self.func.appendInst(block, .{ .select = .{
                                    .dst = bounded,
                                    .cond = .lt_u,
                                    .lhs = a0,
                                    .rhs = max_cap,
                                    .true_val = a0,
                                    .false_val = max_cap,
                                } });
                                try self.emitZstListStore(block, dst_ptr, zero, bounded);
                            } else if (!list_abi.contains_refcounted and list_abi.elem_alignment <= 8 and
                                (list_abi.elem_size == 1 or list_abi.elem_size == 2 or list_abi.elem_size == 4 or
                                    list_abi.elem_size == 8 or list_abi.elem_size == 16))
                            {
                                // Z3 #347(b): Exact inline lowering of `listWithCapacity` for non-refcounted
                                // power-of-2 elements (matching LLVM's direct `roc_alloc` lowering; isolates
                                // the cold overflow fallback into a separate stack slot so `s.target` stays
                                // non-escaping on the fast path and `len=0` & `cap<<1` fold!).
                                const shift: u6 = @intCast(@ctz(@as(u32, list_abi.elem_size)));
                                const extra_bytes: u64 = 8;
                                const max_safe_cap: u64 = (0x7FFF_FFFF_FFFF_FFFF - extra_bytes) >> shift;
                                const non_zero_blk = try self.func.newBlock(false);
                                const zero_blk = try self.func.newBlock(false);
                                const alloc_blk = try self.func.newBlock(false);
                                const cold_blk = try self.func.newBlock(true);
                                const done_blk = try self.func.newBlock(false);

                                const ptr_res = self.func.newVReg();
                                const cap_res = self.func.newVReg();
                                self.func.setTerm(block, .{ .branch_nz = .{
                                    .cond = a0,
                                    .if_nonzero = non_zero_blk,
                                    .if_zero = zero_blk,
                                } });

                                const z0 = try self.emitConstI64(zero_blk, 0);
                                try self.func.appendInst(zero_blk, .{ .mov = .{ .dst = ptr_res, .src = z0 } });
                                try self.func.appendInst(zero_blk, .{ .mov = .{ .dst = cap_res, .src = z0 } });
                                self.func.setTerm(zero_blk, .{ .jump = done_blk });

                                const max_safe_vr = try self.emitConstI64(non_zero_blk, @bitCast(max_safe_cap));
                                self.func.setTerm(non_zero_blk, .{ .branch_cmp = .{
                                    .cond = .gt_u,
                                    .lhs = a0,
                                    .rhs = max_safe_vr,
                                    .if_true = cold_blk,
                                    .if_false = alloc_blk,
                                } });

                                const data_bytes = if (shift == 0) a0 else blk_sh: {
                                    const sh = self.func.newVReg();
                                    try self.func.appendInst(alloc_blk, .{ .shl_imm = .{ .dst = sh, .lhs = a0, .shift = shift } });
                                    break :blk_sh sh;
                                };
                                const total_bytes = self.func.newVReg();
                                try self.func.appendInst(alloc_blk, .{ .add_imm = .{ .dst = total_bytes, .lhs = data_bytes, .imm = 8 } });
                                const al8 = try self.emitConstI64(alloc_blk, 8);
                                const raw_ptr = self.func.newVReg();
                                try self.emitCallRuntimeSymbol(alloc_blk, .roc_alloc, &.{ total_bytes, al8 }, &.{raw_ptr});
                                const rc_one = try self.emitConstI64(alloc_blk, 1);
                                try self.func.appendInst(alloc_blk, .{ .store_mem = .{
                                    .base = raw_ptr,
                                    .offset_bytes = 0,
                                    .value = rc_one,
                                    .kind = .u64,
                                } });
                                try self.func.appendInst(alloc_blk, .{ .add_imm = .{ .dst = ptr_res, .lhs = raw_ptr, .imm = 8 } });
                                try self.func.appendInst(alloc_blk, .{ .shl_imm = .{ .dst = cap_res, .lhs = a0, .shift = 1 } });
                                self.func.setTerm(alloc_blk, .{ .jump = done_blk });

                                const cold_slot = try self.getOrAlloc24BScratchSlot();
                                const cold_ptr = self.func.newVReg();
                                try self.func.appendInst(cold_blk, .{ .stack_addr = .{ .dst = cold_ptr, .slot_offset = cold_slot } });
                                const al_vr = try self.emitConstI64(cold_blk, @intCast(list_abi.elem_alignment));
                                const sz_vr = try self.emitConstI64(cold_blk, @intCast(list_abi.elem_size));
                                const rc_vr = try self.emitConstI64(cold_blk, 0);
                                try self.emitCallBuiltin(cold_blk, LowLevelBuiltins.listOp(.list_with_capacity), &.{ cold_ptr, a0, al_vr, sz_vr, rc_vr }, &.{});
                                try self.func.appendInst(cold_blk, .{ .load_stack = .{ .dst = ptr_res, .slot_offset = cold_slot, .kind = .u64 } });
                                try self.func.appendInst(cold_blk, .{ .load_stack = .{ .dst = cap_res, .slot_offset = cold_slot + 16, .kind = .u64 } });
                                self.func.setTerm(cold_blk, .{ .jump = done_blk });

                                const dst_ptr = try self.getOrCreateAggregateSlot(done_blk, s.target);
                                const len_zero = try self.emitConstI64(done_blk, 0);
                                try self.func.appendInst(done_blk, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = 0, .value = ptr_res, .kind = .u64 } });
                                try self.func.appendInst(done_blk, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = 8, .value = len_zero, .kind = .u64 } });
                                try self.func.appendInst(done_blk, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = 16, .value = cap_res, .kind = .u64 } });
                                block = done_blk;
                            } else {
                                const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                                const al_vr = try self.emitConstI64(block, @intCast(list_abi.elem_alignment));
                                const sz_vr = try self.emitConstI64(block, @intCast(list_abi.elem_size));
                                const rc_vr = try self.emitConstI64(block, if (list_abi.contains_refcounted) 1 else 0);
                                try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.listOp(.list_with_capacity), dst_ptr, &.{ a0, al_vr, sz_vr, rc_vr });
                            }
                            current = s.next;
                            continue;
                        } else if (s.op == .box_prepare_update or s.op == .box_prepare_overwrite) {
                            const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                            const lv = self.layouts.getLayout(target_layout);
                            if (lv.tag == .box_of_zst or (lv.tag == .box and self.layoutByteSize(lv.getIdx()) == 0)) {
                                try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst, .value = 0 } });
                                current = s.next;
                                continue;
                            }
                            if (lv.tag != .box) return error.UnsupportedStmt;
                            const box_abi = self.layouts.builtinBoxAbi(target_layout);
                            const sz_vr = try self.emitConstI64(block, @intCast(box_abi.elem_size));
                            const al_vr = try self.emitConstI64(block, @intCast(box_abi.elem_alignment));
                            const rc_vr = try self.emitConstI64(block, if (box_abi.contains_refcounted) 1 else 0);
                            const dec_vr = try self.emitRcCallbackAddr(block, .decref, box_abi.elem_layout_idx, box_abi.contains_refcounted);
                            const um_vr = try self.emitConstI64(block, updateModeImm(extra.unique_args));
                            if (s.op == .box_prepare_update) {
                                const inc_vr = try self.emitRcCallbackAddr(block, .incref, box_abi.elem_layout_idx, box_abi.contains_refcounted);
                                try self.emitCallBuiltin(block, .box_prepare_update, &.{ a0, sz_vr, al_vr, rc_vr, inc_vr, dec_vr, um_vr }, &.{dst});
                            } else {
                                try self.emitCallBuiltin(block, .box_prepare_overwrite, &.{ a0, sz_vr, al_vr, rc_vr, dec_vr, um_vr }, &.{dst});
                            }
                            current = s.next;
                            continue;
                        } else if (s.op == .list_release_excess_capacity or s.op == .list_reverse) {
                            const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                            const list_abi = self.layouts.builtinListAbi(target_layout);
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            if (list_abi.elem_size == 0) {
                                try self.emitByteCopy(block, dst_ptr, a0, 24);
                            } else {
                                const lw = try self.loadListWords(block, a0);
                                const al_vr = try self.emitConstI64(block, @intCast(list_abi.elem_alignment));
                                const sz_vr = try self.emitConstI64(block, @intCast(list_abi.elem_size));
                                const rc_vr = try self.emitConstI64(block, if (list_abi.contains_refcounted) 1 else 0);
                                const inc_vr = try self.emitRcCallbackAddr(block, .incref, list_abi.elem_layout_idx, list_abi.contains_refcounted);
                                const dec_vr = try self.emitRcCallbackAddr(block, .decref, list_abi.elem_layout_idx, list_abi.contains_refcounted);
                                const um_vr = try self.emitConstI64(block, updateModeImm(extra.unique_args));
                                try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.listOp(s.op), dst_ptr, &.{ lw[0], lw[1], lw[2], al_vr, sz_vr, rc_vr, inc_vr, dec_vr, um_vr });
                            }
                            current = s.next;
                            continue;
                        } else if (s.op == .list_clear) {
                            const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                            const list_abi = self.layouts.builtinListAbi(target_layout);
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            if (list_abi.elem_size == 0) {
                                const zero = try self.emitConstI64(block, 0);
                                try self.emitZstListKeeping(block, dst_ptr, a0, zero);
                            } else {
                                const lw = try self.loadListWords(block, a0);
                                const al_vr = try self.emitConstI64(block, @intCast(list_abi.elem_alignment));
                                const sz_vr = try self.emitConstI64(block, @intCast(list_abi.elem_size));
                                const rc_vr = try self.emitConstI64(block, if (list_abi.contains_refcounted) 1 else 0);
                                const dec_vr = try self.emitRcCallbackAddr(block, .decref, list_abi.elem_layout_idx, list_abi.contains_refcounted);
                                const um_vr = try self.emitConstI64(block, updateModeImm(extra.unique_args));
                                try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.listOp(.list_clear), dst_ptr, &.{ lw[0], lw[1], lw[2], al_vr, sz_vr, rc_vr, dec_vr, um_vr });
                            }
                            current = s.next;
                            continue;
                        } else if (s.op == .list_map_prepare_reuse or s.op == .list_map_cast_unsafe) {
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            try self.emitByteCopy(block, dst_ptr, a0, 24);
                            current = s.next;
                            continue;
                        } else if (s.op == .list_owned_unique) {
                            // Z3 #264: Inline `listOwnedUnique` (`bytes != 0 && (cap & 1) == 0 && (cap == 0 || *(bytes - 8) == 1)`).
                            if ((extra.unique_args & 1) != 0) {
                                try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst, .value = 1 } });
                            } else {
                                const bytes_vr = self.func.newVReg();
                                const cap_vr = self.func.newVReg();
                                try self.func.appendInst(block, .{ .load_mem = .{ .dst = bytes_vr, .base = a0, .offset_bytes = list_bytes_offset, .kind = .u64 } });
                                try self.func.appendInst(block, .{ .load_mem = .{ .dst = cap_vr, .base = a0, .offset_bytes = list_cap_offset, .kind = .u64 } });
                                const chk_slice_blk = try self.func.newBlock(false);
                                const chk_cap_blk = try self.func.newBlock(false);
                                const chk_rc_blk = try self.func.newBlock(false);
                                const one_blk = try self.func.newBlock(false);
                                const zero_blk = try self.func.newBlock(false);
                                const done_blk = try self.func.newBlock(false);
                                self.func.setTerm(block, .{ .branch_nz = .{ .cond = bytes_vr, .if_nonzero = chk_slice_blk, .if_zero = zero_blk } });
                                self.func.setTerm(chk_slice_blk, .{ .branch_bit = .{ .lhs = cap_vr, .bit = 0, .if_set = zero_blk, .if_clear = chk_cap_blk } });
                                self.func.setTerm(chk_cap_blk, .{ .branch_nz = .{ .cond = cap_vr, .if_nonzero = chk_rc_blk, .if_zero = one_blk } });
                                const rc_vr = self.func.newVReg();
                                try self.func.appendInst(chk_rc_blk, .{ .load_mem = .{ .dst = rc_vr, .base = bytes_vr, .offset_bytes = -8, .kind = .u64 } });
                                try self.func.appendInst(chk_rc_blk, .{ .cmp_imm = .{ .dst = dst, .cond = .eq, .lhs = rc_vr, .imm = 1 } });
                                self.func.setTerm(chk_rc_blk, .{ .jump = done_blk });
                                try self.func.appendInst(one_blk, .{ .const_i64 = .{ .dst = dst, .value = 1 } });
                                self.func.setTerm(one_blk, .{ .jump = done_blk });
                                try self.func.appendInst(zero_blk, .{ .const_i64 = .{ .dst = dst, .value = 0 } });
                                self.func.setTerm(zero_blk, .{ .jump = done_blk });
                                block = done_blk;
                            }
                            current = s.next;
                            continue;
                        } else if (s.op == .list_slack_unique) {
                            // Z3 #265: Inline `listSlackUnique` (`bytes != 0 && (cap & 1) == 0 && cap != 0 && *(bytes - 8) == 1 ? (cap >> 1) - len : 0`).
                            if ((extra.unique_args & 1) != 0) {
                                const zero = try self.emitConstI64(block, 0);
                                const one = try self.emitConstI64(block, 1);
                                const bytes_vr = self.func.newVReg();
                                const len_vr = self.func.newVReg();
                                const cap_vr = self.func.newVReg();
                                const cap_elems = self.func.newVReg();
                                const diff = self.func.newVReg();
                                const is_slice = self.func.newVReg();
                                const s1 = self.func.newVReg();
                                try self.func.appendInst(block, .{ .load_mem = .{ .dst = bytes_vr, .base = a0, .offset_bytes = list_bytes_offset, .kind = .u64 } });
                                try self.func.appendInst(block, .{ .load_mem = .{ .dst = len_vr, .base = a0, .offset_bytes = list_len_offset, .kind = .u64 } });
                                try self.func.appendInst(block, .{ .load_mem = .{ .dst = cap_vr, .base = a0, .offset_bytes = list_cap_offset, .kind = .u64 } });
                                try self.func.appendInst(block, .{ .lsr_imm = .{ .dst = cap_elems, .lhs = cap_vr, .shift = RocList.capacity_shift } });
                                try self.func.appendInst(block, .{ .sub_wrap = .{ .dst = diff, .lhs = cap_elems, .rhs = len_vr } });
                                try self.func.appendInst(block, .{ .bit_and = .{ .dst = is_slice, .lhs = cap_vr, .rhs = one } });
                                try self.func.appendInst(block, .{ .select_imm = .{ .dst = s1, .cond = .ne, .lhs = is_slice, .imm = 0, .true_val = zero, .false_val = diff } });
                                try self.func.appendInst(block, .{ .select_imm = .{ .dst = dst, .cond = .eq, .lhs = bytes_vr, .imm = 0, .true_val = zero, .false_val = s1 } });
                            } else {
                                const bytes_vr = self.func.newVReg();
                                const len_vr = self.func.newVReg();
                                const cap_vr = self.func.newVReg();
                                try self.func.appendInst(block, .{ .load_mem = .{ .dst = bytes_vr, .base = a0, .offset_bytes = list_bytes_offset, .kind = .u64 } });
                                try self.func.appendInst(block, .{ .load_mem = .{ .dst = len_vr, .base = a0, .offset_bytes = list_len_offset, .kind = .u64 } });
                                try self.func.appendInst(block, .{ .load_mem = .{ .dst = cap_vr, .base = a0, .offset_bytes = list_cap_offset, .kind = .u64 } });
                                const chk_slice_blk = try self.func.newBlock(false);
                                const chk_cap_blk = try self.func.newBlock(false);
                                const chk_rc_blk = try self.func.newBlock(false);
                                const zero_blk = try self.func.newBlock(false);
                                const done_blk = try self.func.newBlock(false);
                                self.func.setTerm(block, .{ .branch_nz = .{ .cond = bytes_vr, .if_nonzero = chk_slice_blk, .if_zero = zero_blk } });
                                self.func.setTerm(chk_slice_blk, .{ .branch_bit = .{ .lhs = cap_vr, .bit = 0, .if_set = zero_blk, .if_clear = chk_cap_blk } });
                                self.func.setTerm(chk_cap_blk, .{ .branch_nz = .{ .cond = cap_vr, .if_nonzero = chk_rc_blk, .if_zero = zero_blk } });
                                const rc_vr = self.func.newVReg();
                                const cap_elems = self.func.newVReg();
                                const diff = self.func.newVReg();
                                const zero_fast = try self.emitConstI64(chk_rc_blk, 0);
                                try self.func.appendInst(chk_rc_blk, .{ .load_mem = .{ .dst = rc_vr, .base = bytes_vr, .offset_bytes = -8, .kind = .u64 } });
                                try self.func.appendInst(chk_rc_blk, .{ .lsr_imm = .{ .dst = cap_elems, .lhs = cap_vr, .shift = RocList.capacity_shift } });
                                try self.func.appendInst(chk_rc_blk, .{ .sub_wrap = .{ .dst = diff, .lhs = cap_elems, .rhs = len_vr } });
                                try self.func.appendInst(chk_rc_blk, .{ .select_imm = .{ .dst = dst, .cond = .eq, .lhs = rc_vr, .imm = 1, .true_val = diff, .false_val = zero_fast } });
                                self.func.setTerm(chk_rc_blk, .{ .jump = done_blk });
                                try self.func.appendInst(zero_blk, .{ .const_i64 = .{ .dst = dst, .value = 0 } });
                                self.func.setTerm(zero_blk, .{ .jump = done_blk });
                                block = done_blk;
                            }
                            current = s.next;
                            continue;
                        } else if (s.op == .str_inspect) {
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            const sw = try self.loadStrWords(block, a0);
                            try self.emitCallBuiltin(block, LowLevelBuiltins.strOp(.str_inspect), &.{ dst_ptr, sw[0], sw[1], sw[2] }, &.{});
                            current = s.next;
                            continue;
                        } else if (s.op == .str_from_utf8) {
                            const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                            const ret_lv = self.layouts.getLayout(target_layout);
                            if (ret_lv.tag != .tag_union) return error.UnsupportedStmt;
                            const tu_data = self.layouts.getTagUnionData(ret_lv.getTagUnion().idx);
                            const target_usize = self.layouts.targetUsize();
                            const err_payload = self.layouts.getTagUnionVariants(tu_data).get(0).payload_layout;
                            const err_lv = self.layouts.getLayout(self.unwrapSingleFieldPayloadLayout(err_payload) orelse err_payload);
                            if (err_lv.tag != .struct_) return error.UnsupportedStmt;
                            const rec_idx = err_lv.getStruct().idx;
                            const tag_size = tu_data.size.get(target_usize);
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            try self.emitZeroBytes(block, dst_ptr, tag_size);

                            const ResultLayout = builtins.dev_wrappers.StrFromUtf8Layout;
                            const layout_slot = try self.func.allocStackSlot(@sizeOf(ResultLayout), 8);
                            const layout_ptr = self.func.newVReg();
                            try self.func.appendInst(block, .{ .stack_addr = .{ .dst = layout_ptr, .slot_offset = layout_slot } });
                            const d_off = try self.emitConstI64(block, @intCast(tu_data.discriminant_offset.get(target_usize)));
                            const d_sz = try self.emitConstI64(block, @intCast(tu_data.discriminant_size));
                            const e_idx = try self.emitConstI64(block, @intCast(self.layouts.getStructFieldOffsetByOriginalIndex(rec_idx, 0)));
                            const e_prob = try self.emitConstI64(block, @intCast(self.layouts.getStructFieldOffsetByOriginalIndex(rec_idx, 1)));
                            try self.func.appendInst(block, .{ .store_mem = .{ .base = layout_ptr, .offset_bytes = @offsetOf(ResultLayout, "disc_offset"), .value = d_off, .kind = .u32 } });
                            try self.func.appendInst(block, .{ .store_mem = .{ .base = layout_ptr, .offset_bytes = @offsetOf(ResultLayout, "disc_size"), .value = d_sz, .kind = .u32 } });
                            try self.func.appendInst(block, .{ .store_mem = .{ .base = layout_ptr, .offset_bytes = @offsetOf(ResultLayout, "err_index_offset"), .value = e_idx, .kind = .u32 } });
                            try self.func.appendInst(block, .{ .store_mem = .{ .base = layout_ptr, .offset_bytes = @offsetOf(ResultLayout, "err_problem_offset"), .value = e_prob, .kind = .u32 } });

                            const lw = try self.loadListWords(block, a0);
                            try self.emitCallBuiltin(block, LowLevelBuiltins.strOp(.str_from_utf8), &.{ dst_ptr, lw[0], lw[1], lw[2], layout_ptr }, &.{});
                            current = s.next;
                            continue;
                        } else if (numeric_conversion.getNumericParseSpec(s.op)) |parse_spec| {
                            try self.emitNumFromStr(&block, s.target, a0, parse_spec);
                            current = s.next;
                            continue;
                        } else if (numeric_conversion.getNumericPrefixParseSpec(s.op)) |prefix_spec| {
                            try self.emitNumFromStrPrefix(block, s.target, a0, prefix_spec);
                            current = s.next;
                            continue;
                        } else if (s.op == .str_with_capacity) {
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            switch (extra.alloc_storage) {
                                .heap => try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.strOp(.str_with_capacity), dst_ptr, &.{a0}),
                                .scoped_arena => {
                                    const arena_ptr = self.arena_ptr_vr orelse return error.UnsupportedStmt;
                                    try self.emitCallBuiltin24BOut(block, .scoped_arena_str_with_capacity, dst_ptr, &.{ arena_ptr, a0 });
                                },
                                .stack_frame => unreachable, // ArenaLower.verifyLowered rejects stack_frame on str_with_capacity
                            }
                            current = s.next;
                            continue;
                        } else if (s.op == .str_to_utf8) {
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            const sw = try self.loadStrWords(block, a0);
                            try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.strOp(.str_to_utf8), dst_ptr, &.{ sw[0], sw[1], sw[2] });
                            current = s.next;
                            continue;
                        } else if (s.op == .str_from_utf8_validated or
                            s.op == .str_from_utf8_lossy or
                            s.op == .str_from_utf16_le_short or
                            s.op == .str_from_utf16_be_short or
                            s.op == .str_from_utf32_le_short or
                            s.op == .str_from_utf32_be_short)
                        {
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            const lw = try self.loadListWords(block, a0);
                            try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.strOp(s.op), dst_ptr, &.{ lw[0], lw[1], lw[2] });
                            current = s.next;
                            continue;
                        } else if (s.op == .str_trim or
                            s.op == .str_trim_start or
                            s.op == .str_trim_end or
                            s.op == .str_release_excess_capacity or
                            s.op == .str_with_ascii_lowercased or
                            s.op == .str_with_ascii_uppercased)
                        {
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            const sw = try self.loadStrWords(block, a0);
                            const um = try self.emitConstI64(block, updateModeImm(extra.unique_args));
                            try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.strOp(s.op), dst_ptr, &.{ sw[0], sw[1], sw[2], um });
                            current = s.next;
                            continue;
                        } else if (s.op == .list_len) {
                            try self.func.appendInst(block, .{ .load_mem = .{
                                .dst = dst,
                                .base = a0,
                                .offset_bytes = list_len_offset,
                                .kind = .u64,
                            } });
                            current = s.next;
                            continue;
                        } else if (s.op == .list_capacity) {
                            const len_vr = self.func.newVReg();
                            const cap_vr = self.func.newVReg();
                            const normal_cap = self.func.newVReg();
                            const tag_vr = self.func.newVReg();
                            const is_slice = self.func.newVReg();
                            try self.func.appendInst(block, .{ .load_mem = .{ .dst = len_vr, .base = a0, .offset_bytes = list_len_offset, .kind = .u64 } });
                            try self.func.appendInst(block, .{ .load_mem = .{ .dst = cap_vr, .base = a0, .offset_bytes = list_cap_offset, .kind = .u64 } });
                            try self.func.appendInst(block, .{ .lsr_imm = .{ .dst = normal_cap, .lhs = cap_vr, .shift = RocList.capacity_shift } });
                            try self.func.appendInst(block, .{ .const_i64 = .{ .dst = tag_vr, .value = builtins.list.SEAMLESS_SLICE_TAG } });
                            try self.func.appendInst(block, .{ .bit_and = .{ .dst = is_slice, .lhs = cap_vr, .rhs = tag_vr } });
                            try self.func.appendInst(block, .{ .select_imm = .{
                                .dst = dst,
                                .cond = .ne,
                                .lhs = is_slice,
                                .imm = 0,
                                .true_val = len_vr,
                                .false_val = normal_cap,
                            } });
                            current = s.next;
                            continue;
                        } else if (s.op == .list_prefetched) {
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            try self.emitByteCopy(block, dst_ptr, a0, 24);
                            current = s.next;
                            continue;
                        } else if (s.op == .str_count_utf8_bytes) {
                            if (self.cached_str_slice.get(a0_local)) |cached| {
                                try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = cached.len } });
                            } else {
                                // Z3-proven branchless `RocStr.len()`: `(w2 <s 0) ? ((w2 >> 56) & 0x7F) : w2`.
                                const w2 = self.func.newVReg();
                                const small_len = self.func.newVReg();
                                try self.func.appendInst(block, .{ .load_mem = .{ .dst = w2, .base = a0, .offset_bytes = str_len_offset, .kind = .u64 } });
                                try self.func.appendInst(block, .{ .small_str_len = .{ .dst = small_len, .word2 = w2 } });
                                try self.func.appendInst(block, .{ .select_imm = .{
                                    .dst = dst,
                                    .cond = .lt_s,
                                    .lhs = w2,
                                    .imm = 0,
                                    .true_val = small_len,
                                    .false_val = w2,
                                } });
                            }
                            current = s.next;
                            continue;
                        } else if (s.op == .hasher_finish) {
                            const seed = try self.loadHasherSeed(block, a0, a0_layout);
                            try self.emitWyHashFinish(block, seed, dst);
                            current = s.next;
                            continue;
                        } else if (s.op == .crypto_sha256_hash_bytes or
                            s.op == .crypto_sha256_hasher_finish or
                            s.op == .crypto_blake3_hash_bytes or
                            s.op == .crypto_blake3_hasher_finish)
                        {
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            const lw = try self.loadListWords(block, a0);
                            try self.emitCallBuiltin(block, LowLevelBuiltins.cryptoOp(s.op), &.{ dst_ptr, lw[0], lw[1], lw[2] }, &.{});
                            current = s.next;
                            continue;
                        } else if (s.op == .u8_to_str or s.op == .i8_to_str or
                            s.op == .u16_to_str or s.op == .i16_to_str or
                            s.op == .u32_to_str or s.op == .i32_to_str or
                            s.op == .u64_to_str or s.op == .i64_to_str)
                        {
                            // Z3 #291: Every <= 64-bit signed/unsigned integer formats to <= 20 ASCII bytes,
                            // which always fits inline in a 23-byte small `RocStr` without heap allocation
                            // or a C-ABI builtin call.
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            const signed = isSignedLayout(a0_layout);
                            const width_bytes = self.layoutByteSize(a0_layout);
                            const val_ext: MachIR.VReg = if (width_bytes < 8) blk_ext: {
                                const e = self.func.newVReg();
                                const from_bits: u8 = @intCast(width_bytes * 8);
                                if (signed) {
                                    try self.func.appendInst(block, .{ .sext = .{ .dst = e, .src = a0, .from_bits = from_bits } });
                                } else {
                                    try self.func.appendInst(block, .{ .zext = .{ .dst = e, .src = a0, .from_bits = from_bits } });
                                }
                                break :blk_ext e;
                            } else a0;
                            const mag_vr: MachIR.VReg = if (signed) blk_mag: {
                                const neg_v = self.func.newVReg();
                                const m = self.func.newVReg();
                                try self.func.appendInst(block, .{ .neg_wrap = .{ .dst = neg_v, .src = val_ext } });
                                try self.func.appendInst(block, .{ .select_imm = .{
                                    .dst = m,
                                    .cond = .lt_s,
                                    .lhs = val_ext,
                                    .imm = 0,
                                    .true_val = neg_v,
                                    .false_val = val_ext,
                                } });
                                break :blk_mag m;
                            } else val_ext;

                            // 48-byte scratch: digits written backwards into `[4..23]`, trailing `[24..47]`
                            // zeroed so 3 unaligned `u64` loads at `buf + final_pos` yield exact zero-padded
                            // small `RocStr` words with no second copy loop.
                            const buf_slot = try self.func.allocStackSlot(48, 8);
                            const buf_ptr = self.func.newVReg();
                            try self.func.appendInst(block, .{ .stack_addr = .{ .dst = buf_ptr, .slot_offset = buf_slot } });
                            const zero_v = try self.emitConstI64(block, 0);
                            try self.func.appendInst(block, .{ .store_mem = .{ .base = buf_ptr, .offset_bytes = 24, .value = zero_v, .kind = .u64 } });
                            try self.func.appendInst(block, .{ .store_mem = .{ .base = buf_ptr, .offset_bytes = 32, .value = zero_v, .kind = .u64 } });
                            try self.func.appendInst(block, .{ .store_mem = .{ .base = buf_ptr, .offset_bytes = 40, .value = zero_v, .kind = .u64 } });
                            const mul_magic_100 = try self.emitConstI64(block, @bitCast(@as(u64, 0x28F5C28F5C28F5C3)));
                            const c103 = try self.emitConstI64(block, 103);
                            const pos_vr = self.func.newVReg();
                            const cur_vr = self.func.newVReg();
                            try self.func.appendInst(block, .{ .const_i64 = .{ .dst = pos_vr, .value = 24 } });
                            try self.func.appendInst(block, .{ .mov = .{ .dst = cur_vr, .src = mag_vr } });

                            const loop_100 = try self.func.newBlock(false);
                            const tail_lt100 = try self.func.newBlock(false);
                            const two_digits = try self.func.newBlock(false);
                            const one_digit = try self.func.newBlock(false);
                            const done_blk = try self.func.newBlock(false);
                            self.func.setTerm(block, .{ .branch_cmp_imm = .{
                                .cond = .ge_u,
                                .lhs = cur_vr,
                                .imm = 100,
                                .if_true = loop_100,
                                .if_false = tail_lt100,
                            } });

                            // Emit 2 decimal digits per iteration:
                            //   q = umulh(cur >> 2, 0x28F5C28F5C28F5C3) >> 2  (exact floor(cur / 100) for all u64)
                            //   rem = cur - q * 100                           (0..99)
                            //   d_hi = (rem * 103) >> 10; d_lo = rem - d_hi * 10
                            const shr2 = self.func.newVReg();
                            const hi_vr = self.func.newVReg();
                            const q_vr = self.func.newVReg();
                            const q5_vr = self.func.newVReg();
                            const q25_vr = self.func.newVReg();
                            const q100_vr = self.func.newVReg();
                            const rem_vr = self.func.newVReg();
                            const rem103 = self.func.newVReg();
                            const d_hi = self.func.newVReg();
                            const d_hi5 = self.func.newVReg();
                            const d_hi10 = self.func.newVReg();
                            const d_lo = self.func.newVReg();
                            const ch_hi = self.func.newVReg();
                            const ch_lo = self.func.newVReg();
                            const pair_vr = self.func.newVReg();
                            const pos_next = self.func.newVReg();
                            try self.func.appendInst(loop_100, .{ .lsr_imm = .{ .dst = shr2, .lhs = cur_vr, .shift = 2 } });
                            try self.func.appendInst(loop_100, .{ .umulh = .{ .dst = hi_vr, .lhs = shr2, .rhs = mul_magic_100 } });
                            try self.func.appendInst(loop_100, .{ .lsr_imm = .{ .dst = q_vr, .lhs = hi_vr, .shift = 2 } });
                            try self.func.appendInst(loop_100, .{ .add_shl_imm = .{ .dst = q5_vr, .lhs = q_vr, .rhs = q_vr, .shift = 2 } });
                            try self.func.appendInst(loop_100, .{ .add_shl_imm = .{ .dst = q25_vr, .lhs = q5_vr, .rhs = q5_vr, .shift = 2 } });
                            try self.func.appendInst(loop_100, .{ .shl_imm = .{ .dst = q100_vr, .lhs = q25_vr, .shift = 2 } });
                            try self.func.appendInst(loop_100, .{ .sub_wrap = .{ .dst = rem_vr, .lhs = cur_vr, .rhs = q100_vr } });
                            try self.func.appendInst(loop_100, .{ .mul_wrap = .{ .dst = rem103, .lhs = rem_vr, .rhs = c103 } });
                            try self.func.appendInst(loop_100, .{ .lsr_imm = .{ .dst = d_hi, .lhs = rem103, .shift = 10 } });
                            try self.func.appendInst(loop_100, .{ .add_shl_imm = .{ .dst = d_hi5, .lhs = d_hi, .rhs = d_hi, .shift = 2 } });
                            try self.func.appendInst(loop_100, .{ .shl_imm = .{ .dst = d_hi10, .lhs = d_hi5, .shift = 1 } });
                            try self.func.appendInst(loop_100, .{ .sub_wrap = .{ .dst = d_lo, .lhs = rem_vr, .rhs = d_hi10 } });
                            try self.func.appendInst(loop_100, .{ .add_imm = .{ .dst = ch_hi, .lhs = d_hi, .imm = '0' } });
                            try self.func.appendInst(loop_100, .{ .add_imm = .{ .dst = ch_lo, .lhs = d_lo, .imm = '0' } });
                            try self.func.appendInst(loop_100, .{ .add_shl_imm = .{ .dst = pair_vr, .lhs = ch_hi, .rhs = ch_lo, .shift = 8 } });
                            try self.func.appendInst(loop_100, .{ .sub_imm = .{ .dst = pos_next, .lhs = pos_vr, .imm = 2 } });
                            try self.func.appendInst(loop_100, .{ .store_mem_idx = .{ .base = buf_ptr, .index = pos_next, .scale = 0, .value = pair_vr, .kind = .u16 } });
                            try self.func.appendInst(loop_100, .{ .mov = .{ .dst = pos_vr, .src = pos_next } });
                            try self.func.appendInst(loop_100, .{ .mov = .{ .dst = cur_vr, .src = q_vr } });
                            self.func.setTerm(loop_100, .{ .branch_cmp_imm = .{
                                .cond = .ge_u,
                                .lhs = q_vr,
                                .imm = 100,
                                .if_true = loop_100,
                                .if_false = tail_lt100,
                            } });

                            // Final 1 or 2 digits (`cur_vr` is guaranteed in `0..99`).
                            self.func.setTerm(tail_lt100, .{ .branch_cmp_imm = .{
                                .cond = .ge_u,
                                .lhs = cur_vr,
                                .imm = 10,
                                .if_true = two_digits,
                                .if_false = one_digit,
                            } });

                            const t103 = self.func.newVReg();
                            const td_hi = self.func.newVReg();
                            const td_hi5 = self.func.newVReg();
                            const td_hi10 = self.func.newVReg();
                            const td_lo = self.func.newVReg();
                            const tch_hi = self.func.newVReg();
                            const tch_lo = self.func.newVReg();
                            const tpair = self.func.newVReg();
                            const tpos = self.func.newVReg();
                            try self.func.appendInst(two_digits, .{ .mul_wrap = .{ .dst = t103, .lhs = cur_vr, .rhs = c103 } });
                            try self.func.appendInst(two_digits, .{ .lsr_imm = .{ .dst = td_hi, .lhs = t103, .shift = 10 } });
                            try self.func.appendInst(two_digits, .{ .add_shl_imm = .{ .dst = td_hi5, .lhs = td_hi, .rhs = td_hi, .shift = 2 } });
                            try self.func.appendInst(two_digits, .{ .shl_imm = .{ .dst = td_hi10, .lhs = td_hi5, .shift = 1 } });
                            try self.func.appendInst(two_digits, .{ .sub_wrap = .{ .dst = td_lo, .lhs = cur_vr, .rhs = td_hi10 } });
                            try self.func.appendInst(two_digits, .{ .add_imm = .{ .dst = tch_hi, .lhs = td_hi, .imm = '0' } });
                            try self.func.appendInst(two_digits, .{ .add_imm = .{ .dst = tch_lo, .lhs = td_lo, .imm = '0' } });
                            try self.func.appendInst(two_digits, .{ .add_shl_imm = .{ .dst = tpair, .lhs = tch_hi, .rhs = tch_lo, .shift = 8 } });
                            try self.func.appendInst(two_digits, .{ .sub_imm = .{ .dst = tpos, .lhs = pos_vr, .imm = 2 } });
                            try self.func.appendInst(two_digits, .{ .store_mem_idx = .{ .base = buf_ptr, .index = tpos, .scale = 0, .value = tpair, .kind = .u16 } });
                            try self.func.appendInst(two_digits, .{ .mov = .{ .dst = pos_vr, .src = tpos } });
                            self.func.setTerm(two_digits, .{ .jump = done_blk });

                            const och = self.func.newVReg();
                            const opos = self.func.newVReg();
                            try self.func.appendInst(one_digit, .{ .add_imm = .{ .dst = och, .lhs = cur_vr, .imm = '0' } });
                            try self.func.appendInst(one_digit, .{ .sub_imm = .{ .dst = opos, .lhs = pos_vr, .imm = 1 } });
                            try self.func.appendInst(one_digit, .{ .store_mem_idx = .{ .base = buf_ptr, .index = opos, .scale = 0, .value = och, .kind = .u8 } });
                            try self.func.appendInst(one_digit, .{ .mov = .{ .dst = pos_vr, .src = opos } });
                            self.func.setTerm(one_digit, .{ .jump = done_blk });

                            const final_pos: MachIR.VReg = if (signed) blk_sign: {
                                const minus_pos = self.func.newVReg();
                                const minus_ch = try self.emitConstI64(done_blk, '-');
                                const fp = self.func.newVReg();
                                try self.func.appendInst(done_blk, .{ .sub_imm = .{ .dst = minus_pos, .lhs = pos_vr, .imm = 1 } });
                                try self.func.appendInst(done_blk, .{ .store_mem_idx = .{ .base = buf_ptr, .index = minus_pos, .scale = 0, .value = minus_ch, .kind = .u8 } });
                                try self.func.appendInst(done_blk, .{ .select_imm = .{
                                    .dst = fp,
                                    .cond = .lt_s,
                                    .lhs = val_ext,
                                    .imm = 0,
                                    .true_val = minus_pos,
                                    .false_val = pos_vr,
                                } });
                                break :blk_sign fp;
                            } else pos_vr;

                            const c24 = try self.emitConstI64(done_blk, 24);
                            const len_vr = self.func.newVReg();
                            const src_ptr = self.func.newVReg();
                            const w0 = self.func.newVReg();
                            const w1 = self.func.newVReg();
                            const w2_raw = self.func.newVReg();
                            const flag_vr = self.func.newVReg();
                            const flag_hi = self.func.newVReg();
                            const w2 = self.func.newVReg();
                            try self.func.appendInst(done_blk, .{ .sub_wrap = .{ .dst = len_vr, .lhs = c24, .rhs = final_pos } });
                            try self.func.appendInst(done_blk, .{ .add_wrap = .{ .dst = src_ptr, .lhs = buf_ptr, .rhs = final_pos } });
                            try self.func.appendInst(done_blk, .{ .load_mem = .{ .dst = w0, .base = src_ptr, .offset_bytes = 0, .kind = .u64 } });
                            try self.func.appendInst(done_blk, .{ .load_mem = .{ .dst = w1, .base = src_ptr, .offset_bytes = 8, .kind = .u64 } });
                            try self.func.appendInst(done_blk, .{ .load_mem = .{ .dst = w2_raw, .base = src_ptr, .offset_bytes = 16, .kind = .u64 } });
                            try self.func.appendInst(done_blk, .{ .bit_or_imm = .{ .dst = flag_vr, .lhs = len_vr, .imm = 0x80 } });
                            try self.func.appendInst(done_blk, .{ .shl_imm = .{ .dst = flag_hi, .lhs = flag_vr, .shift = 56 } });
                            try self.func.appendInst(done_blk, .{ .bit_or = .{ .dst = w2, .lhs = w2_raw, .rhs = flag_hi } });
                            try self.func.appendInst(done_blk, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = str_bytes_offset, .value = w0, .kind = .u64 } });
                            try self.func.appendInst(done_blk, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = str_cap_offset, .value = w1, .kind = .u64 } });
                            try self.func.appendInst(done_blk, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = str_len_offset, .value = w2, .kind = .u64 } });

                            block = done_blk;
                            current = s.next;
                            continue;
                        } else if (s.op == .u128_to_str or s.op == .i128_to_str) {
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            const signed = isSignedLayout(a0_layout);
                            const hi = try self.getOrCreateVRegHi(a0_local);
                            const w_vr = try self.emitConstI64(block, @intCast(self.layoutByteSize(a0_layout)));
                            const s_vr = try self.emitConstI64(block, if (signed) 1 else 0);
                            try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.numToStr(.int), dst_ptr, &.{ a0, hi, w_vr, s_vr });
                            current = s.next;
                            continue;
                        } else if (s.op == .dec_to_str) {
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            const a0_hi = try self.getOrCreateVRegHi(a0_local);
                            try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.numToStr(.dec), dst_ptr, &.{ a0, a0_hi });
                            current = s.next;
                            continue;
                        } else if (s.op == .f32_to_str or s.op == .f64_to_str) {
                            const is_f32 = s.op == .f32_to_str;
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            const bits_vr = self.func.newVReg();
                            try self.func.appendInst(block, .{ .float_to_bits = .{ .dst = bits_vr, .src = a0, .is_f32 = is_f32 } });
                            const f_vr = try self.emitConstI64(block, if (is_f32) 1 else 0);
                            try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.numToStr(.float), dst_ptr, &.{ bits_vr, f_vr });
                            current = s.next;
                            continue;
                        } else if (s.op == .u8_to_dec or s.op == .u16_to_dec or s.op == .u32_to_dec or s.op == .u64_to_dec) {
                            const dst_hi = try self.getOrCreateVRegHi(s.target);
                            try self.emitCallI128OutBuiltin(block, .u64_to_dec, &.{a0}, dst, dst_hi, null);
                            current = s.next;
                            continue;
                        } else if (s.op == .i8_to_dec or s.op == .i16_to_dec or s.op == .i32_to_dec or s.op == .i64_to_dec) {
                            const dst_hi = try self.getOrCreateVRegHi(s.target);
                            try self.emitCallI128OutBuiltin(block, .i64_to_dec, &.{a0}, dst, dst_hi, null);
                            current = s.next;
                            continue;
                        }
                        if (is128BitLayout(a0_layout)) {
                            const a0_hi = try self.getOrCreateVRegHi(a0_local);
                            if (s.op == .num_bitwise_not) {
                                const dst_hi = try self.getOrCreateVRegHi(s.target);
                                try self.func.appendInst(block, .{ .bit_not = .{ .dst = dst, .src = a0 } });
                                try self.func.appendInst(block, .{ .bit_not = .{ .dst = dst_hi, .src = a0_hi } });
                                current = s.next;
                                continue;
                            } else if (s.op == .num_negate) {
                                const dst_hi = try self.getOrCreateVRegHi(s.target);
                                const zero = self.func.newVReg();
                                try self.func.appendInst(block, .{ .const_i64 = .{ .dst = zero, .value = 0 } });
                                try self.func.appendInst(block, .{ .sub_wrap128 = .{
                                    .dst_lo = dst,
                                    .dst_hi = dst_hi,
                                    .a_lo = zero,
                                    .a_hi = zero,
                                    .b_lo = a0,
                                    .b_hi = a0_hi,
                                } });
                                current = s.next;
                                continue;
                            } else if (s.op == .num_negate_checked and isSignedLayout(a0_layout)) {
                                const msg = CheckedArithmetic.overflowMessageForLayout(s.op, a0_layout) orelse "Integer negation overflowed!";
                                const trap_b = try self.getOrCreateTrapBlock(msg);
                                const dst_hi = try self.getOrCreateVRegHi(s.target);
                                const zero = self.func.newVReg();
                                try self.func.appendInst(block, .{ .const_i64 = .{ .dst = zero, .value = 0 } });
                                try self.func.appendInst(block, .{ .ssub_trap128 = .{
                                    .dst_lo = dst,
                                    .dst_hi = dst_hi,
                                    .a_lo = zero,
                                    .a_hi = zero,
                                    .b_lo = a0,
                                    .b_hi = a0_hi,
                                    .trap_block = trap_b,
                                } });
                                current = s.next;
                                continue;
                            } else if (s.op == .num_abs or (s.op == .num_abs_checked and isSignedLayout(a0_layout))) {
                                const dst_hi = try self.getOrCreateVRegHi(s.target);
                                if (!isSignedLayout(a0_layout)) {
                                    try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = a0 } });
                                    try self.func.appendInst(block, .{ .mov = .{ .dst = dst_hi, .src = a0_hi } });
                                } else {
                                    const zero = try self.emitConstI64(block, 0);
                                    const neg_lo = self.func.newVReg();
                                    const neg_hi = self.func.newVReg();
                                    if (s.op == .num_abs_checked) {
                                        const msg = CheckedArithmetic.overflowMessageForLayout(s.op, a0_layout) orelse "Integer abs overflowed!";
                                        const trap_b = try self.getOrCreateTrapBlock(msg);
                                        try self.func.appendInst(block, .{ .ssub_trap128 = .{
                                            .dst_lo = neg_lo,
                                            .dst_hi = neg_hi,
                                            .a_lo = zero,
                                            .a_hi = zero,
                                            .b_lo = a0,
                                            .b_hi = a0_hi,
                                            .trap_block = trap_b,
                                        } });
                                    } else {
                                        try self.func.appendInst(block, .{ .sub_wrap128 = .{
                                            .dst_lo = neg_lo,
                                            .dst_hi = neg_hi,
                                            .a_lo = zero,
                                            .a_hi = zero,
                                            .b_lo = a0,
                                            .b_hi = a0_hi,
                                        } });
                                    }
                                    try self.func.appendInst(block, .{ .select_imm = .{ .dst = dst, .cond = .lt_s, .lhs = a0_hi, .imm = 0, .true_val = neg_lo, .false_val = a0 } });
                                    try self.func.appendInst(block, .{ .select_imm = .{ .dst = dst_hi, .cond = .lt_s, .lhs = a0_hi, .imm = 0, .true_val = neg_hi, .false_val = a0_hi } });
                                }
                                current = s.next;
                                continue;
                            } else if (s.op == .num_count_one_bits) {
                                const c_lo = self.func.newVReg();
                                const c_hi = self.func.newVReg();
                                try self.emitPopcount64(block, c_lo, a0);
                                try self.emitPopcount64(block, c_hi, a0_hi);
                                try self.func.appendInst(block, .{ .add_wrap = .{ .dst = dst, .lhs = c_lo, .rhs = c_hi } });
                                current = s.next;
                                continue;
                            } else if (s.op == .num_count_leading_zero_bits) {
                                const lz_hi = self.func.newVReg();
                                const lz_lo = self.func.newVReg();
                                const zero = try self.emitConstI64(block, 0);
                                const add_lo = self.func.newVReg();
                                try self.func.appendInst(block, .{ .clz = .{ .dst = lz_hi, .src = a0_hi } });
                                try self.func.appendInst(block, .{ .clz = .{ .dst = lz_lo, .src = a0 } });
                                try self.func.appendInst(block, .{ .select_imm = .{ .dst = add_lo, .cond = .eq, .lhs = a0_hi, .imm = 0, .true_val = lz_lo, .false_val = zero } });
                                try self.func.appendInst(block, .{ .add_wrap = .{ .dst = dst, .lhs = lz_hi, .rhs = add_lo } });
                                current = s.next;
                                continue;
                            } else if (s.op == .num_count_trailing_zero_bits) {
                                const tz_lo = self.func.newVReg();
                                const tz_hi = self.func.newVReg();
                                const zero = try self.emitConstI64(block, 0);
                                const add_hi = self.func.newVReg();
                                try self.func.appendInst(block, .{ .ctz = .{ .dst = tz_lo, .src = a0 } });
                                try self.func.appendInst(block, .{ .ctz = .{ .dst = tz_hi, .src = a0_hi } });
                                try self.func.appendInst(block, .{ .select_imm = .{ .dst = add_hi, .cond = .eq, .lhs = a0, .imm = 0, .true_val = tz_hi, .false_val = zero } });
                                try self.func.appendInst(block, .{ .add_wrap = .{ .dst = dst, .lhs = tz_lo, .rhs = add_hi } });
                                current = s.next;
                                continue;
                            } else if (s.op == .dec_to_attos or s.op == .dec_from_attos) {
                                const dst_hi = try self.getOrCreateVRegHi(s.target);
                                try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = a0 } });
                                try self.func.appendInst(block, .{ .mov = .{ .dst = dst_hi, .src = a0_hi } });
                                current = s.next;
                                continue;
                            } else if (s.op == .dec_to_f64 or s.op == .dec_to_f32_wrap) {
                                try self.emitCallBuiltin(block, LowLevelBuiltins.decToFloat(s.op == .dec_to_f32_wrap), &.{ a0, a0_hi }, &.{dst});
                                current = s.next;
                                continue;
                            } else if (s.op == .i128_to_f32 or s.op == .i128_to_f64) {
                                try self.emitCallBuiltin(block, LowLevelBuiltins.int128ToFloat(true, s.op == .i128_to_f32), &.{ a0, a0_hi }, &.{dst});
                                current = s.next;
                                continue;
                            } else if (s.op == .u128_to_f32 or s.op == .u128_to_f64) {
                                try self.emitCallBuiltin(block, LowLevelBuiltins.int128ToFloat(false, s.op == .u128_to_f32), &.{ a0, a0_hi }, &.{dst});
                                current = s.next;
                                continue;
                            } else if (a0_layout == .dec and (s.op == .num_sqrt or s.op == .num_sin or s.op == .num_cos or s.op == .num_tan or s.op == .num_asin or s.op == .num_acos or s.op == .num_atan)) {
                                const dst_hi = try self.getOrCreateVRegHi(s.target);
                                try self.emitCallI128OutBuiltin(block, LowLevelBuiltins.unaryMathDec(s.op), &.{ a0, a0_hi }, dst, dst_hi, null);
                                current = s.next;
                                continue;
                            } else if (s.op == .dec_to_i8_trunc or s.op == .dec_to_i16_trunc or s.op == .dec_to_i32_trunc or s.op == .dec_to_i64_trunc or s.op == .dec_to_i128_trunc or
                                s.op == .dec_to_u8_trunc or s.op == .dec_to_u16_trunc or s.op == .dec_to_u32_trunc or s.op == .dec_to_u64_trunc or s.op == .dec_to_u128_trunc)
                            {
                                const scale_lo = try self.emitConstI64(block, 1_000_000_000_000_000_000);
                                const scale_hi = try self.emitConstI64(block, 0);
                                const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                                if (is128BitLayout(target_layout)) {
                                    const dst_hi = try self.getOrCreateVRegHi(s.target);
                                    try self.emitCallI128OutBuiltin(block, LowLevelBuiltins.i128DivRem(false, false), &.{ a0, a0_hi, scale_lo, scale_hi }, dst, dst_hi, null);
                                } else {
                                    const q_lo = self.func.newVReg();
                                    const q_hi = self.func.newVReg();
                                    try self.emitCallI128OutBuiltin(block, LowLevelBuiltins.i128DivRem(false, false), &.{ a0, a0_hi, scale_lo, scale_hi }, q_lo, q_hi, null);
                                    try self.normalizeNarrowValue(block, dst, q_lo, target_layout);
                                }
                                current = s.next;
                                continue;
                            } else if (numeric_conversion.getConversionSpec(s.op)) |conv| {
                                if (conv.mode == .@"try" and conv.src.class() == .int and conv.dst.class() == .int) {
                                    try self.emitIntTryConversion(block, s.target, a0_local, a0, conv);
                                    current = s.next;
                                    continue;
                                } else if (conv.mode == .try_unsafe) {
                                    try self.emitFloatDecTryUnsafeConversion(block, s.target, a0_local, a0, conv);
                                    current = s.next;
                                    continue;
                                } else if (conv.src.class() == .int and conv.dst.class() == .int and conv.src.bits() == 128) {
                                    if (conv.dst.bits() == 128 and (conv.mode == .wrap or conv.mode == .exact)) {
                                        const dst_hi = try self.getOrCreateVRegHi(s.target);
                                        try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = a0 } });
                                        try self.func.appendInst(block, .{ .mov = .{ .dst = dst_hi, .src = a0_hi } });
                                        current = s.next;
                                        continue;
                                    } else if (conv.dst.bits() <= 64 and conv.mode == .wrap) {
                                        if (conv.dst.bits() == 64) {
                                            try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = a0 } });
                                        } else if (conv.dst.isSigned()) {
                                            try self.func.appendInst(block, .{ .sext = .{ .dst = dst, .src = a0, .from_bits = conv.dst.bits() } });
                                        } else {
                                            try self.func.appendInst(block, .{ .zext = .{ .dst = dst, .src = a0, .from_bits = conv.dst.bits() } });
                                        }
                                        current = s.next;
                                        continue;
                                    }
                                }
                            }
                            return error.UnsupportedStmt;
                        }
                        if (isFloatLayout(a0_layout)) {
                            const is_f32 = a0_layout == .f32;
                            if (s.op == .num_negate) {
                                try self.func.appendInst(block, .{ .fneg = .{ .dst = dst, .src = a0, .is_f32 = is_f32 } });
                                current = s.next;
                                continue;
                            } else if (s.op == .num_abs) {
                                try self.func.appendInst(block, .{ .fabs = .{ .dst = dst, .src = a0, .is_f32 = is_f32 } });
                                current = s.next;
                                continue;
                            } else if (s.op == .num_sqrt) {
                                try self.func.appendInst(block, .{ .fsqrt = .{ .dst = dst, .src = a0, .is_f32 = is_f32 } });
                                current = s.next;
                                continue;
                            } else if (s.op == .f32_to_bits or s.op == .f64_to_bits) {
                                try self.func.appendInst(block, .{ .float_to_bits = .{ .dst = dst, .src = a0, .is_f32 = s.op == .f32_to_bits } });
                                current = s.next;
                                continue;
                            } else if (s.op == .num_sin or
                                s.op == .num_cos or
                                s.op == .num_tan or
                                s.op == .num_asin or
                                s.op == .num_acos or
                                s.op == .num_atan)
                            {
                                try self.emitCallBuiltin(block, LowLevelBuiltins.unaryMathFloat(s.op, is_f32), &.{a0}, &.{dst});
                                current = s.next;
                                continue;
                            } else if (s.op == .num_floor or s.op == .num_ceiling) {
                                try self.emitCallBuiltin(block, LowLevelBuiltins.floatRounding(s.op, is_f32), &.{a0}, &.{dst});
                                current = s.next;
                                continue;
                            } else if (s.op == .f32_to_i8_trunc or s.op == .f32_to_i16_trunc or s.op == .f32_to_i32_trunc or s.op == .f32_to_i64_trunc or s.op == .f32_to_i128_trunc or
                                s.op == .f32_to_u8_trunc or s.op == .f32_to_u16_trunc or s.op == .f32_to_u32_trunc or s.op == .f32_to_u64_trunc or s.op == .f32_to_u128_trunc or
                                s.op == .f64_to_i8_trunc or s.op == .f64_to_i16_trunc or s.op == .f64_to_i32_trunc or s.op == .f64_to_i64_trunc or s.op == .f64_to_i128_trunc or
                                s.op == .f64_to_u8_trunc or s.op == .f64_to_u16_trunc or s.op == .f64_to_u32_trunc or s.op == .f64_to_u64_trunc or s.op == .f64_to_u128_trunc)
                            {
                                const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                                const res_sz = self.layoutByteSize(target_layout);
                                const slot_off = try self.func.allocStackSlot(@max(res_sz, 8), 8);
                                const slot_ptr = self.func.newVReg();
                                try self.func.appendInst(block, .{ .stack_addr = .{ .dst = slot_ptr, .slot_offset = slot_off } });
                                const bits_arg = try self.emitConstI64(block, @intCast(res_sz * 8));
                                const bytes_arg = try self.emitConstI64(block, @intCast(res_sz));
                                try self.emitCallBuiltin(block, if (is_f32) .f32_to_int_wrap else .f64_to_int_wrap, &.{ slot_ptr, a0, bits_arg, bytes_arg }, &.{});
                                if (is128BitLayout(target_layout)) {
                                    const dst_hi = try self.getOrCreateVRegHi(s.target);
                                    try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst, .base = slot_ptr, .offset_bytes = 0, .kind = .u64 } });
                                    try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst_hi, .base = slot_ptr, .offset_bytes = 8, .kind = .u64 } });
                                } else if (self.memKindForLayout(target_layout)) |mk| {
                                    try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst, .base = slot_ptr, .offset_bytes = 0, .kind = mk } });
                                } else {
                                    return error.UnsupportedStmt;
                                }
                                current = s.next;
                                continue;
                            }
                        }
                        if (s.op == .f32_from_bits or s.op == .f64_from_bits) {
                            try self.func.appendInst(block, .{ .bits_to_float = .{ .dst = dst, .src = a0, .is_f32 = s.op == .f32_from_bits } });
                            current = s.next;
                            continue;
                        } else if (s.op == .bool_likely) {
                            try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = a0 } });
                            current = s.next;
                            continue;
                        } else if (s.op == .bool_not) {
                            const one_vr = self.func.newVReg();
                            try self.func.appendInst(block, .{ .const_i64 = .{ .dst = one_vr, .value = 1 } });
                            try self.func.appendInst(block, .{ .bit_xor = .{ .dst = dst, .lhs = a0, .rhs = one_vr } });
                            current = s.next;
                            continue;
                        } else if (s.op == .num_bitwise_not) {
                            const bits = self.intBitsOf(a0_layout);
                            if (bits < 64) {
                                const tmp = self.func.newVReg();
                                try self.func.appendInst(block, .{ .bit_not = .{ .dst = tmp, .src = a0 } });
                                try self.normalizeNarrowValue(block, dst, tmp, a0_layout);
                            } else {
                                try self.func.appendInst(block, .{ .bit_not = .{ .dst = dst, .src = a0 } });
                            }
                            current = s.next;
                            continue;
                        } else if (s.op == .num_negate) {
                            const bits = self.intBitsOf(a0_layout);
                            if (bits < 64) {
                                const tmp = self.func.newVReg();
                                try self.func.appendInst(block, .{ .neg_wrap = .{ .dst = tmp, .src = a0 } });
                                try self.normalizeNarrowValue(block, dst, tmp, a0_layout);
                            } else {
                                try self.func.appendInst(block, .{ .neg_wrap = .{ .dst = dst, .src = a0 } });
                            }
                            current = s.next;
                            continue;
                        } else if (s.op == .num_negate_checked) {
                            const msg = CheckedArithmetic.overflowMessageForLayout(s.op, a0_layout) orelse "Integer negation overflowed!";
                            const trap_b = try self.getOrCreateTrapBlock(msg);
                            const bits = self.intBitsOf(a0_layout);
                            if (bits < 64) {
                                const tmp = self.func.newVReg();
                                try self.func.appendInst(block, .{ .neg_wrap = .{ .dst = tmp, .src = a0 } });
                                try self.func.appendInst(block, .{ .check_narrow = .{ .dst = dst, .src = tmp, .bits = bits, .is_signed = true, .trap_block = trap_b } });
                            } else {
                                try self.func.appendInst(block, .{ .sneg_trap = .{ .dst = dst, .src = a0, .trap_block = trap_b } });
                            }
                            current = s.next;
                            continue;
                        } else if (s.op == .num_abs) {
                            if (!isSignedLayout(a0_layout)) {
                                try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = a0 } });
                            } else {
                                const neg_vr = self.func.newVReg();
                                try self.func.appendInst(block, .{ .neg_wrap = .{ .dst = neg_vr, .src = a0 } });
                                const abs_vr = if (self.intBitsOf(a0_layout) < 64) self.func.newVReg() else dst;
                                try self.func.appendInst(block, .{ .select_imm = .{
                                    .dst = abs_vr,
                                    .cond = .lt_s,
                                    .lhs = a0,
                                    .imm = 0,
                                    .true_val = neg_vr,
                                    .false_val = a0,
                                } });
                                if (self.intBitsOf(a0_layout) < 64) {
                                    try self.normalizeNarrowValue(block, dst, abs_vr, a0_layout);
                                }
                            }
                            current = s.next;
                            continue;
                        } else if (s.op == .num_abs_checked) {
                            const msg = CheckedArithmetic.overflowMessageForLayout(s.op, a0_layout) orelse "Integer abs overflowed!";
                            const trap_b = try self.getOrCreateTrapBlock(msg);
                            const bits = self.intBitsOf(a0_layout);
                            if (bits < 64) {
                                const tmp = self.func.newVReg();
                                try self.func.appendInst(block, .{ .sabs_trap = .{ .dst = tmp, .src = a0, .trap_block = trap_b } });
                                try self.func.appendInst(block, .{ .check_narrow = .{ .dst = dst, .src = tmp, .bits = bits, .is_signed = true, .trap_block = trap_b } });
                            } else {
                                try self.func.appendInst(block, .{ .sabs_trap = .{ .dst = dst, .src = a0, .trap_block = trap_b } });
                            }
                            current = s.next;
                            continue;
                        } else if (s.op == .num_count_one_bits) {
                            const bits = self.intBitsOf(a0_layout);
                            var work = a0;
                            if (bits < 64) {
                                work = self.func.newVReg();
                                try self.func.appendInst(block, .{ .zext = .{ .dst = work, .src = a0, .from_bits = bits } });
                            }
                            try self.emitPopcount64(block, dst, work);
                            current = s.next;
                            continue;
                        } else if (s.op == .num_count_leading_zero_bits) {
                            const bits = self.intBitsOf(a0_layout);
                            if (bits < 64) {
                                const masked = self.func.newVReg();
                                const raw_clz = self.func.newVReg();
                                const adj = try self.emitConstI64(block, @intCast(64 - @as(u32, bits)));
                                try self.func.appendInst(block, .{ .zext = .{ .dst = masked, .src = a0, .from_bits = bits } });
                                try self.func.appendInst(block, .{ .clz = .{ .dst = raw_clz, .src = masked } });
                                try self.func.appendInst(block, .{ .sub_wrap = .{ .dst = dst, .lhs = raw_clz, .rhs = adj } });
                            } else {
                                try self.func.appendInst(block, .{ .clz = .{ .dst = dst, .src = a0 } });
                            }
                            current = s.next;
                            continue;
                        } else if (s.op == .num_count_trailing_zero_bits) {
                            const bits = self.intBitsOf(a0_layout);
                            if (bits < 64) {
                                const masked = self.func.newVReg();
                                const sent = try self.emitConstI64(block, @bitCast(@as(u64, 1) << @intCast(bits)));
                                const with_sent = self.func.newVReg();
                                try self.func.appendInst(block, .{ .zext = .{ .dst = masked, .src = a0, .from_bits = bits } });
                                try self.func.appendInst(block, .{ .bit_or = .{ .dst = with_sent, .lhs = masked, .rhs = sent } });
                                try self.func.appendInst(block, .{ .ctz = .{ .dst = dst, .src = with_sent } });
                            } else {
                                try self.func.appendInst(block, .{ .ctz = .{ .dst = dst, .src = a0 } });
                            }
                            current = s.next;
                            continue;
                        } else if (numeric_conversion.getConversionSpec(s.op)) |conv| {
                            if (conv.mode == .@"try" and conv.src.class() == .int and conv.dst.class() == .int) {
                                try self.emitIntTryConversion(block, s.target, a0_local, a0, conv);
                                current = s.next;
                                continue;
                            } else if (conv.mode == .try_unsafe) {
                                try self.emitFloatDecTryUnsafeConversion(block, s.target, a0_local, a0, conv);
                                current = s.next;
                                continue;
                            } else if (conv.mode == .exact or conv.mode == .wrap) {
                                if (conv.src.class() == .int and conv.dst.class() == .int and
                                    conv.src.bits() <= 64 and conv.dst.bits() <= 64)
                                {
                                    if (conv.dst.bits() == 64 or conv.mode == .exact) {
                                        // Source is already canonically extended to 64 bits.
                                        try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = a0 } });
                                    } else if (conv.dst.isSigned()) {
                                        try self.func.appendInst(block, .{ .sext = .{ .dst = dst, .src = a0, .from_bits = conv.dst.bits() } });
                                    } else {
                                        try self.func.appendInst(block, .{ .zext = .{ .dst = dst, .src = a0, .from_bits = conv.dst.bits() } });
                                    }
                                    current = s.next;
                                    continue;
                                } else if ((conv.mode == .exact or conv.mode == .wrap) and conv.src.class() == .int and conv.dst.class() == .int and
                                    conv.src.bits() <= 64 and conv.dst.bits() == 128)
                                {
                                    // Source is canonically extended to 64 bits; widen to 128-bit pair.
                                    const dst_hi = try self.getOrCreateVRegHi(s.target);
                                    try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = a0 } });
                                    if (conv.src.isSigned()) {
                                        try self.func.appendInst(block, .{ .asr_imm = .{ .dst = dst_hi, .lhs = a0, .shift = 63 } });
                                    } else {
                                        try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst_hi, .value = 0 } });
                                    }
                                    current = s.next;
                                    continue;
                                } else if (conv.src.class() == .int and conv.dst.class() == .float and conv.src.bits() <= 64) {
                                    // Source is already canonically extended to 64 bits.
                                    try self.func.appendInst(block, .{ .int_to_float = .{
                                        .dst = dst,
                                        .src = a0,
                                        .is_signed = conv.src.isSigned(),
                                        .dst_is_f32 = conv.dst == .f32,
                                    } });
                                    current = s.next;
                                    continue;
                                } else if (conv.src.class() == .float and conv.dst.class() == .float) {
                                    if (conv.src == conv.dst) {
                                        try self.func.appendInst(block, .{ .fmov = .{ .dst = dst, .src = a0 } });
                                    } else {
                                        try self.func.appendInst(block, .{ .float_to_float = .{
                                            .dst = dst,
                                            .src = a0,
                                            .dst_is_f32 = conv.dst == .f32,
                                        } });
                                    }
                                    current = s.next;
                                    continue;
                                }
                            }
                        }
                        return error.UnsupportedStmt;
                    }
                    if (args.len == 3) {
                        if (s.op == .str_substring_unsafe) {
                            const src_local = GuardedList.at(args, 0);
                            const a0 = try self.getOrCreateVReg(src_local);
                            const a1 = try self.getOrCreateVReg(GuardedList.at(args, 1));
                            const a2 = try self.getOrCreateVReg(GuardedList.at(args, 2));
                            block = try self.emitStrSubstringUnsafe(block, s.target, src_local, a0, a1, a2);
                            current = s.next;
                            continue;
                        } else if (s.op == .list_map_write_unsafe) {
                            const list_local = GuardedList.at(args, 0);
                            const idx_local = GuardedList.at(args, 1);
                            const elem_local = GuardedList.at(args, 2);
                            const list_ptr = try self.getOrCreateVReg(list_local);
                            const idx_vr = try self.getOrCreateVReg(idx_local);
                            const elem_vr = try self.getOrCreateVReg(elem_local);
                            const elem_layout = self.runtimeLayout(self.store.getLocal(elem_local).layout_idx);
                            const elem_size = self.layoutByteSize(elem_layout);
                            if (elem_size > 0) {
                                const bytes_ptr = self.func.newVReg();
                                try self.func.appendInst(block, .{ .load_mem = .{ .dst = bytes_ptr, .base = list_ptr, .offset_bytes = list_bytes_offset, .kind = .u64 } });
                                const off_vr = if (elem_size == 1) idx_vr else blk_off: {
                                    const sz_vr = try self.emitConstI64(block, @intCast(elem_size));
                                    const prod_vr = self.func.newVReg();
                                    try self.func.appendInst(block, .{ .mul_wrap = .{ .dst = prod_vr, .lhs = idx_vr, .rhs = sz_vr } });
                                    break :blk_off prod_vr;
                                };
                                const elem_dst = self.func.newVReg();
                                try self.func.appendInst(block, .{ .add_wrap = .{ .dst = elem_dst, .lhs = bytes_ptr, .rhs = off_vr } });
                                if (self.isAggregateLayout(elem_layout)) {
                                    try self.emitByteCopy(block, elem_dst, elem_vr, elem_size);
                                } else if (is128BitLayout(elem_layout)) {
                                    const elem_hi = try self.getOrCreateVRegHi(elem_local);
                                    try self.func.appendInst(block, .{ .store_mem = .{ .base = elem_dst, .offset_bytes = 0, .value = elem_vr, .kind = .u64 } });
                                    try self.func.appendInst(block, .{ .store_mem = .{ .base = elem_dst, .offset_bytes = 8, .value = elem_hi, .kind = .u64 } });
                                } else if (self.isVectorLayout(elem_layout)) {
                                    try self.func.appendInst(block, .{ .vstore128 = .{ .base = elem_dst, .offset_bytes = 0, .value = elem_vr } });
                                } else if (self.memKindForLayout(elem_layout)) |mk| {
                                    try self.func.appendInst(block, .{ .store_mem = .{ .base = elem_dst, .offset_bytes = 0, .value = elem_vr, .kind = mk } });
                                } else {
                                    return error.UnsupportedStmt;
                                }
                            }
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            try self.emitByteCopy(block, dst_ptr, list_ptr, 24);
                            current = s.next;
                            continue;
                        } else if (s.op == .list_set or s.op == .list_set_in_place_unsafe) {
                            const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                            const list_abi = self.layouts.builtinListAbi(target_layout);
                            const list_ptr = try self.getOrCreateVReg(GuardedList.at(args, 0));
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            if (list_abi.elem_size == 0) {
                                try self.emitByteCopy(block, dst_ptr, list_ptr, 24);
                            } else if (!list_abi.contains_refcounted) {
                                // Z3 #267: Inline non-RC `list_set` / `list_set_in_place_unsafe` fast path.
                                const idx_vr = try self.getOrCreateVReg(GuardedList.at(args, 1));
                                const elem_local = GuardedList.at(args, 2);
                                const elem_layout = self.runtimeLayout(self.store.getLocal(elem_local).layout_idx);
                                const lw = try self.loadListWords(block, list_ptr);
                                const is_in_place = s.op == .list_set_in_place_unsafe or (extra.unique_args & 1) != 0;
                                if (is_in_place) {
                                    const elem_dst = try self.emitElemAddr(block, lw[0], idx_vr, list_abi.elem_size);
                                    try self.emitStoreLocalAtPtr(block, elem_dst, elem_local, elem_layout, list_abi.elem_size);
                                    try self.emitStoreListWords(block, dst_ptr, lw[0], lw[1], lw[2]);
                                } else {
                                    const chk_ptr_blk = try self.func.newBlock(false);
                                    const chk_cap_blk = try self.func.newBlock(false);
                                    const chk_rc_blk = try self.func.newBlock(false);
                                    const fast_blk = try self.func.newBlock(false);
                                    const slow_blk = try self.func.newBlock(true);
                                    const done_blk = try self.func.newBlock(false);
                                    self.func.setTerm(block, .{ .branch_bit = .{ .lhs = lw[2], .bit = 0, .if_set = slow_blk, .if_clear = chk_ptr_blk } });
                                    self.func.setTerm(chk_ptr_blk, .{ .branch_nz = .{ .cond = lw[0], .if_nonzero = chk_cap_blk, .if_zero = slow_blk } });
                                    self.func.setTerm(chk_cap_blk, .{ .branch_nz = .{ .cond = lw[2], .if_nonzero = chk_rc_blk, .if_zero = slow_blk } });
                                    const rc_vr = self.func.newVReg();
                                    try self.func.appendInst(chk_rc_blk, .{ .load_mem = .{ .dst = rc_vr, .base = lw[0], .offset_bytes = -8, .kind = .u64 } });
                                    self.func.setTerm(chk_rc_blk, .{ .branch_cmp_imm = .{ .cond = .eq, .lhs = rc_vr, .imm = 1, .if_true = fast_blk, .if_false = slow_blk } });

                                    const elem_dst = try self.emitElemAddr(fast_blk, lw[0], idx_vr, list_abi.elem_size);
                                    try self.emitStoreLocalAtPtr(fast_blk, elem_dst, elem_local, elem_layout, list_abi.elem_size);
                                    try self.emitStoreListWords(fast_blk, dst_ptr, lw[0], lw[1], lw[2]);
                                    self.func.setTerm(fast_blk, .{ .jump = done_blk });

                                    const elem_ptr = try self.materializeLocalAddr(slow_blk, elem_local, elem_layout);
                                    const al_vr = try self.emitConstI64(slow_blk, @intCast(list_abi.elem_alignment));
                                    const sz_vr = try self.emitConstI64(slow_blk, @intCast(list_abi.elem_size));
                                    const rc_flag = try self.emitConstI64(slow_blk, 0);
                                    const null_cb = try self.emitConstI64(slow_blk, 0);
                                    const um_vr = try self.emitConstI64(slow_blk, @backingInt(builtins.utils.UpdateMode.Immutable));
                                    // Write the slow-path `list_set` result into a dedicated call scratch slot so `dst_ptr`
                                    // does not escape, and preserve exact input length `lw[1]` (Z3 #341 invariant of `List.set`).
                                    const call_out_off = try self.getOrAlloc24BScratchSlot();
                                    const call_out_ptr = self.func.newVReg();
                                    try self.func.appendInst(slow_blk, .{ .stack_addr = .{ .dst = call_out_ptr, .slot_offset = call_out_off } });
                                    try self.emitCallBuiltin(slow_blk, LowLevelBuiltins.listOp(.list_set), &.{ call_out_ptr, lw[0], lw[1], lw[2], al_vr, idx_vr, elem_ptr, sz_vr, rc_flag, null_cb, null_cb, um_vr }, &.{});
                                    const new_ptr = self.func.newVReg();
                                    const new_cap = self.func.newVReg();
                                    try self.func.appendInst(slow_blk, .{ .load_stack = .{ .dst = new_ptr, .slot_offset = call_out_off, .kind = .u64 } });
                                    try self.func.appendInst(slow_blk, .{ .load_stack = .{ .dst = new_cap, .slot_offset = call_out_off + 16, .kind = .u64 } });
                                    try self.emitStoreListWords(slow_blk, dst_ptr, new_ptr, lw[1], new_cap);
                                    self.func.setTerm(slow_blk, .{ .jump = done_blk });

                                    block = done_blk;
                                }
                            } else {
                                const idx_vr = try self.getOrCreateVReg(GuardedList.at(args, 1));
                                const elem_local = GuardedList.at(args, 2);
                                const elem_layout = self.runtimeLayout(self.store.getLocal(elem_local).layout_idx);
                                const elem_ptr = try self.materializeLocalAddr(block, elem_local, elem_layout);
                                const lw = try self.loadListWords(block, list_ptr);
                                const al_vr = try self.emitConstI64(block, @intCast(list_abi.elem_alignment));
                                const sz_vr = try self.emitConstI64(block, @intCast(list_abi.elem_size));
                                const rc_vr = try self.emitConstI64(block, 1);
                                const inc_vr = try self.emitRcCallbackAddr(block, .incref, list_abi.elem_layout_idx, true);
                                const dec_vr = try self.emitRcCallbackAddr(block, .decref, list_abi.elem_layout_idx, true);
                                const um_val: i64 = if (s.op == .list_set_in_place_unsafe)
                                    @backingInt(builtins.utils.UpdateMode.InPlace)
                                else
                                    updateModeImm(extra.unique_args);
                                const um_vr = try self.emitConstI64(block, um_val);
                                try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.listOp(.list_set), dst_ptr, &.{ lw[0], lw[1], lw[2], al_vr, idx_vr, elem_ptr, sz_vr, rc_vr, inc_vr, dec_vr, um_vr });
                            }
                            current = s.next;
                            continue;
                        } else if (s.op == .list_replace_unsafe) {
                            const list_local = GuardedList.at(args, 0);
                            const list_layout = self.runtimeLayout(self.store.getLocal(list_local).layout_idx);
                            const list_abi = self.layouts.builtinListAbi(list_layout);
                            const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                            const ret_lv = self.layouts.getLayout(target_layout);
                            if (ret_lv.tag != .struct_) return error.UnsupportedStmt;
                            const rec_idx = ret_lv.getStruct().idx;
                            const f0_lv = self.layouts.getLayout(self.runtimeLayout(self.layouts.getStructFieldLayoutByOriginalIndex(rec_idx, 0)));
                            const f0_off: i32 = @intCast(self.layouts.getStructFieldOffsetByOriginalIndex(rec_idx, 0));
                            const f1_off: i32 = @intCast(self.layouts.getStructFieldOffsetByOriginalIndex(rec_idx, 1));
                            const f0_is_list = f0_lv.tag == .list or f0_lv.tag == .list_of_zst;
                            const list_field_off = if (f0_is_list) f0_off else f1_off;
                            const val_field_off = if (f0_is_list) f1_off else f0_off;
                            const list_ptr = try self.getOrCreateVReg(list_local);
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            const out_list_ptr = try self.emitPtrOffset(block, dst_ptr, list_field_off);
                            if (list_abi.elem_size == 0) {
                                try self.emitByteCopy(block, out_list_ptr, list_ptr, 24);
                            } else {
                                const out_val_ptr = try self.emitPtrOffset(block, dst_ptr, val_field_off);
                                const idx_vr = try self.getOrCreateVReg(GuardedList.at(args, 1));
                                const elem_local = GuardedList.at(args, 2);
                                const elem_layout = self.runtimeLayout(self.store.getLocal(elem_local).layout_idx);
                                const elem_ptr = try self.materializeLocalAddr(block, elem_local, elem_layout);
                                const lw = try self.loadListWords(block, list_ptr);
                                const al_vr = try self.emitConstI64(block, @intCast(list_abi.elem_alignment));
                                const sz_vr = try self.emitConstI64(block, @intCast(list_abi.elem_size));
                                const rc_vr = try self.emitConstI64(block, if (list_abi.contains_refcounted) 1 else 0);
                                const inc_vr = try self.emitRcCallbackAddr(block, .incref, list_abi.elem_layout_idx, list_abi.contains_refcounted);
                                const dec_vr = try self.emitRcCallbackAddr(block, .decref, list_abi.elem_layout_idx, list_abi.contains_refcounted);
                                const um_vr = try self.emitConstI64(block, updateModeImm(extra.unique_args));
                                try self.emitCallBuiltin(block, LowLevelBuiltins.listOp(.list_replace_unsafe), &.{ out_list_ptr, lw[0], lw[1], lw[2], al_vr, idx_vr, elem_ptr, sz_vr, out_val_ptr, rc_vr, inc_vr, dec_vr, um_vr }, &.{});
                            }
                            current = s.next;
                            continue;
                        } else if (s.op == .list_swap) {
                            const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                            const list_abi = self.layouts.builtinListAbi(target_layout);
                            const list_ptr = try self.getOrCreateVReg(GuardedList.at(args, 0));
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            if (list_abi.elem_size == 0) {
                                try self.emitByteCopy(block, dst_ptr, list_ptr, 24);
                            } else if (list_abi.elem_size <= 64) {
                                // Z3 #268: Inline `list_swap` fast path (valid for both scalar and RC elements).
                                const i1_vr = try self.getOrCreateVReg(GuardedList.at(args, 1));
                                const i2_vr = try self.getOrCreateVReg(GuardedList.at(args, 2));
                                const lw = try self.loadListWords(block, list_ptr);
                                const chk1_blk = try self.func.newBlock(false);
                                const chk2_blk = try self.func.newBlock(false);
                                const uniq_blk = try self.func.newBlock(false);
                                const fast_blk = try self.func.newBlock(false);
                                const noop_blk = try self.func.newBlock(false);
                                const done_blk = try self.func.newBlock(false);

                                self.func.setTerm(block, .{ .branch_cmp = .{ .cond = .eq, .lhs = i1_vr, .rhs = i2_vr, .if_true = noop_blk, .if_false = chk1_blk } });
                                self.func.setTerm(chk1_blk, .{ .branch_cmp = .{ .cond = .ge_u, .lhs = i1_vr, .rhs = lw[1], .if_true = noop_blk, .if_false = chk2_blk } });
                                self.func.setTerm(chk2_blk, .{ .branch_cmp = .{ .cond = .ge_u, .lhs = i2_vr, .rhs = lw[1], .if_true = noop_blk, .if_false = uniq_blk } });

                                if ((extra.unique_args & 1) != 0) {
                                    self.func.setTerm(uniq_blk, .{ .jump = fast_blk });
                                } else {
                                    const chk_ptr_blk = try self.func.newBlock(false);
                                    const chk_cap_blk = try self.func.newBlock(false);
                                    const chk_rc_blk = try self.func.newBlock(false);
                                    const slow_blk = try self.func.newBlock(true);
                                    self.func.setTerm(uniq_blk, .{ .branch_bit = .{ .lhs = lw[2], .bit = 0, .if_set = slow_blk, .if_clear = chk_ptr_blk } });
                                    self.func.setTerm(chk_ptr_blk, .{ .branch_nz = .{ .cond = lw[0], .if_nonzero = chk_cap_blk, .if_zero = slow_blk } });
                                    self.func.setTerm(chk_cap_blk, .{ .branch_nz = .{ .cond = lw[2], .if_nonzero = chk_rc_blk, .if_zero = slow_blk } });
                                    const rc_vr = self.func.newVReg();
                                    try self.func.appendInst(chk_rc_blk, .{ .load_mem = .{ .dst = rc_vr, .base = lw[0], .offset_bytes = -8, .kind = .u64 } });
                                    self.func.setTerm(chk_rc_blk, .{ .branch_cmp_imm = .{ .cond = .eq, .lhs = rc_vr, .imm = 1, .if_true = fast_blk, .if_false = slow_blk } });

                                    const al_vr = try self.emitConstI64(slow_blk, @intCast(list_abi.elem_alignment));
                                    const sz_vr = try self.emitConstI64(slow_blk, @intCast(list_abi.elem_size));
                                    const rc_flag = try self.emitConstI64(slow_blk, if (list_abi.contains_refcounted) 1 else 0);
                                    const inc_vr = try self.emitRcCallbackAddr(slow_blk, .incref, list_abi.elem_layout_idx, list_abi.contains_refcounted);
                                    const dec_vr = try self.emitRcCallbackAddr(slow_blk, .decref, list_abi.elem_layout_idx, list_abi.contains_refcounted);
                                    const um_vr = try self.emitConstI64(slow_blk, @backingInt(builtins.utils.UpdateMode.Immutable));
                                    try self.emitCallBuiltin24BOut(slow_blk, LowLevelBuiltins.listOp(.list_swap), dst_ptr, &.{ lw[0], lw[1], lw[2], al_vr, sz_vr, i1_vr, i2_vr, rc_flag, inc_vr, dec_vr, um_vr });
                                    self.func.setTerm(slow_blk, .{ .jump = done_blk });
                                }

                                const p1 = try self.emitElemAddr(fast_blk, lw[0], i1_vr, list_abi.elem_size);
                                const p2 = try self.emitElemAddr(fast_blk, lw[0], i2_vr, list_abi.elem_size);
                                try self.emitByteSwap(fast_blk, p1, p2, list_abi.elem_size);
                                try self.emitStoreListWords(fast_blk, dst_ptr, lw[0], lw[1], lw[2]);
                                self.func.setTerm(fast_blk, .{ .jump = done_blk });

                                try self.emitStoreListWords(noop_blk, dst_ptr, lw[0], lw[1], lw[2]);
                                self.func.setTerm(noop_blk, .{ .jump = done_blk });

                                block = done_blk;
                            } else {
                                const i1_vr = try self.getOrCreateVReg(GuardedList.at(args, 1));
                                const i2_vr = try self.getOrCreateVReg(GuardedList.at(args, 2));
                                const lw = try self.loadListWords(block, list_ptr);
                                const al_vr = try self.emitConstI64(block, @intCast(list_abi.elem_alignment));
                                const sz_vr = try self.emitConstI64(block, @intCast(list_abi.elem_size));
                                const rc_vr = try self.emitConstI64(block, if (list_abi.contains_refcounted) 1 else 0);
                                const inc_vr = try self.emitRcCallbackAddr(block, .incref, list_abi.elem_layout_idx, list_abi.contains_refcounted);
                                const dec_vr = try self.emitRcCallbackAddr(block, .decref, list_abi.elem_layout_idx, list_abi.contains_refcounted);
                                const um_vr = try self.emitConstI64(block, updateModeImm(extra.unique_args));
                                try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.listOp(.list_swap), dst_ptr, &.{ lw[0], lw[1], lw[2], al_vr, sz_vr, i1_vr, i2_vr, rc_vr, inc_vr, dec_vr, um_vr });
                            }
                            current = s.next;
                            continue;
                        } else if (s.op == .list_append_range_within or s.op == .list_append_range_within_unsafe) {
                            const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                            const list_abi = self.layouts.builtinListAbi(target_layout);
                            const list_ptr = try self.getOrCreateVReg(GuardedList.at(args, 0));
                            const start_vr = try self.getOrCreateVReg(GuardedList.at(args, 1));
                            const count_vr = try self.getOrCreateVReg(GuardedList.at(args, 2));
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            if (list_abi.elem_size == 0) {
                                try self.emitZstListGrownBy(block, dst_ptr, list_ptr, count_vr);
                            } else {
                                const lw = try self.loadListWords(block, list_ptr);
                                const sz_vr = try self.emitConstI64(block, @intCast(list_abi.elem_size));
                                const rc_vr = try self.emitConstI64(block, if (list_abi.contains_refcounted) 1 else 0);
                                const inc_vr = try self.emitRcCallbackAddr(block, .incref, list_abi.elem_layout_idx, list_abi.contains_refcounted);
                                if (s.op == .list_append_range_within_unsafe) {
                                    try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.listOp(.list_append_range_within_unsafe), dst_ptr, &.{ lw[0], lw[1], lw[2], start_vr, count_vr, sz_vr, rc_vr, inc_vr });
                                } else {
                                    const al_vr = try self.emitConstI64(block, @intCast(list_abi.elem_alignment));
                                    const dec_vr = try self.emitRcCallbackAddr(block, .decref, list_abi.elem_layout_idx, list_abi.contains_refcounted);
                                    const um_vr = try self.emitConstI64(block, updateModeImm(extra.unique_args));
                                    try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.listOp(.list_append_range_within), dst_ptr, &.{ lw[0], lw[1], lw[2], start_vr, count_vr, al_vr, sz_vr, rc_vr, inc_vr, dec_vr, um_vr });
                                }
                            }
                            current = s.next;
                            continue;
                        } else if (s.op == .list_append_le_bytes or s.op == .list_append_le_bytes_unsafe) {
                            const list_ptr = try self.getOrCreateVReg(GuardedList.at(args, 0));
                            const val_vr = try self.getOrCreateVReg(GuardedList.at(args, 1));
                            const count_vr = try self.getOrCreateVReg(GuardedList.at(args, 2));
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            const lw = try self.loadListWords(block, list_ptr);
                            const al_vr = try self.emitConstI64(block, 1);
                            const um_vr = try self.emitConstI64(block, if (s.op == .list_append_le_bytes_unsafe or (extra.unique_args & 1) != 0) 1 else 0);
                            try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.listOp(.list_append_le_bytes), dst_ptr, &.{ lw[0], lw[1], lw[2], val_vr, count_vr, al_vr, um_vr });
                            current = s.next;
                            continue;
                        }
                        return error.UnsupportedStmt;
                    }
                    if (args.len == 4) {
                        if (s.op == .list_copy_range_within) {
                            const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                            const list_abi = self.layouts.builtinListAbi(target_layout);
                            const list_ptr = try self.getOrCreateVReg(GuardedList.at(args, 0));
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            if (list_abi.elem_size == 0) {
                                try self.emitByteCopy(block, dst_ptr, list_ptr, 24);
                            } else {
                                const dest_idx = try self.getOrCreateVReg(GuardedList.at(args, 1));
                                const src_idx = try self.getOrCreateVReg(GuardedList.at(args, 2));
                                const count_vr = try self.getOrCreateVReg(GuardedList.at(args, 3));
                                const lw = try self.loadListWords(block, list_ptr);
                                const al_vr = try self.emitConstI64(block, @intCast(list_abi.elem_alignment));
                                const sz_vr = try self.emitConstI64(block, @intCast(list_abi.elem_size));
                                const rc_vr = try self.emitConstI64(block, if (list_abi.contains_refcounted) 1 else 0);
                                const inc_vr = try self.emitRcCallbackAddr(block, .incref, list_abi.elem_layout_idx, list_abi.contains_refcounted);
                                const dec_vr = try self.emitRcCallbackAddr(block, .decref, list_abi.elem_layout_idx, list_abi.contains_refcounted);
                                try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.listOp(.list_copy_range_within), dst_ptr, &.{ lw[0], lw[1], lw[2], dest_idx, src_idx, count_vr, al_vr, sz_vr, rc_vr, inc_vr, dec_vr });
                            }
                            current = s.next;
                            continue;
                        } else if (s.op == .list_append_sublist) {
                            const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                            const list_abi = self.layouts.builtinListAbi(target_layout);
                            const list_ptr = try self.getOrCreateVReg(GuardedList.at(args, 0));
                            const src_ptr = try self.getOrCreateVReg(GuardedList.at(args, 1));
                            const start_vr = try self.getOrCreateVReg(GuardedList.at(args, 2));
                            const len_vr = try self.getOrCreateVReg(GuardedList.at(args, 3));
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            if (list_abi.elem_size == 0) {
                                try self.emitZstListGrownBy(block, dst_ptr, list_ptr, len_vr);
                            } else {
                                const lw = try self.loadListWords(block, list_ptr);
                                const sw = try self.loadListWords(block, src_ptr);
                                const al_vr = try self.emitConstI64(block, @intCast(list_abi.elem_alignment));
                                const sz_vr = try self.emitConstI64(block, @intCast(list_abi.elem_size));
                                const rc_vr = try self.emitConstI64(block, if (list_abi.contains_refcounted) 1 else 0);
                                const inc_vr = try self.emitRcCallbackAddr(block, .incref, list_abi.elem_layout_idx, list_abi.contains_refcounted);
                                const dec_vr = try self.emitRcCallbackAddr(block, .decref, list_abi.elem_layout_idx, list_abi.contains_refcounted);
                                const um_vr = try self.emitConstI64(block, updateModeImm(extra.unique_args));
                                try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.listOp(.list_append_sublist), dst_ptr, &.{ lw[0], lw[1], lw[2], sw[0], sw[1], sw[2], start_vr, len_vr, al_vr, sz_vr, rc_vr, inc_vr, dec_vr, um_vr });
                            }
                            current = s.next;
                            continue;
                        } else if (s.op == .str_static_small_word_eq or s.op == .str_static_small_word_caseless_eq) {
                            const str_ptr = try self.getOrCreateVReg(GuardedList.at(args, 0));
                            const off_vr = try self.getOrCreateVReg(GuardedList.at(args, 1));
                            const alen_vr = try self.getOrCreateVReg(GuardedList.at(args, 2));
                            const word_vr = try self.getOrCreateVReg(GuardedList.at(args, 3));
                            const sw = try self.loadStrWords(block, str_ptr);
                            const raw = self.func.newVReg();
                            try self.emitCallBuiltin(block, LowLevelBuiltins.strOp(s.op), &.{ sw[0], sw[1], sw[2], off_vr, alen_vr, word_vr }, &.{raw});
                            const one = try self.emitConstI64(block, 1);
                            try self.func.appendInst(block, .{ .bit_and = .{ .dst = dst, .lhs = raw, .rhs = one } });
                            current = s.next;
                            continue;
                        }
                        return error.UnsupportedStmt;
                    }
                    if (args.len == 5) {
                        if (s.op == .str_is_eq_static_small) {
                            const str_ptr = try self.getOrCreateVReg(GuardedList.at(args, 0));
                            const len_vr = try self.getOrCreateVReg(GuardedList.at(args, 1));
                            const w0_vr = try self.getOrCreateVReg(GuardedList.at(args, 2));
                            const w1_vr = try self.getOrCreateVReg(GuardedList.at(args, 3));
                            const w2_vr = try self.getOrCreateVReg(GuardedList.at(args, 4));
                            const sw = try self.loadStrWords(block, str_ptr);
                            const raw = self.func.newVReg();
                            try self.emitCallBuiltin(block, LowLevelBuiltins.strOp(.str_is_eq_static_small), &.{ sw[0], sw[1], sw[2], len_vr, w0_vr, w1_vr, w2_vr }, &.{raw});
                            const one = try self.emitConstI64(block, 1);
                            try self.func.appendInst(block, .{ .bit_and = .{ .dst = dst, .lhs = raw, .rhs = one } });
                            current = s.next;
                            continue;
                        }
                        return error.UnsupportedStmt;
                    }
                    if (args.len != 2) return error.UnsupportedStmt;
                    const lhs_local = GuardedList.at(args, 0);
                    const rhs_local = GuardedList.at(args, 1);
                    const lhs_layout = self.runtimeLayout(self.store.getLocal(lhs_local).layout_idx);
                    const lhs = try self.getOrCreateVReg(lhs_local);
                    if (s.op == .list_map_can_reuse) {
                        if (!extra.interchangeable.get(self.layouts.targetUsize())) {
                            try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst, .value = 0 } });
                        } else {
                            const lw = try self.loadListWords(block, lhs);
                            const raw = self.func.newVReg();
                            try self.emitCallBuiltin(block, LowLevelBuiltins.listOp(.list_map_can_reuse), &.{ lw[0], lw[1], lw[2] }, &.{raw});
                            const one = try self.emitConstI64(block, 1);
                            try self.func.appendInst(block, .{ .bit_and = .{ .dst = dst, .lhs = raw, .rhs = one } });
                        }
                        current = s.next;
                        continue;
                    }
                    const rhs = try self.getOrCreateVReg(rhs_local);

                    if (s.op == .ptr_store) {
                        const val_layout = self.runtimeLayout(self.store.getLocal(rhs_local).layout_idx);
                        const elem_size = self.layoutByteSize(val_layout);
                        if (elem_size > 0) {
                            if (self.isAggregateLayout(val_layout)) {
                                try self.emitByteCopy(block, lhs, rhs, elem_size);
                            } else if (is128BitLayout(val_layout)) {
                                const rhs_hi = try self.getOrCreateVRegHi(rhs_local);
                                try self.func.appendInst(block, .{ .store_mem = .{ .base = lhs, .offset_bytes = 0, .value = rhs, .kind = .u64 } });
                                try self.func.appendInst(block, .{ .store_mem = .{ .base = lhs, .offset_bytes = 8, .value = rhs_hi, .kind = .u64 } });
                            } else if (self.isVectorLayout(val_layout)) {
                                try self.func.appendInst(block, .{ .vstore128 = .{ .base = lhs, .offset_bytes = 0, .value = rhs } });
                            } else if (self.memKindForLayout(val_layout)) |mk| {
                                try self.func.appendInst(block, .{ .store_mem = .{ .base = lhs, .offset_bytes = 0, .value = rhs, .kind = mk } });
                            } else {
                                return error.UnsupportedStmt;
                            }
                        }
                        try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst, .value = 0 } });
                        current = s.next;
                        continue;
                    } else if (s.op == .list_get_unsafe or s.op == .list_map_extract_unsafe or s.op == .list_move_out_unsafe) {
                        const list_lv = self.layouts.getLayout(lhs_layout);
                        const elem_layout = if (s.op == .list_get_unsafe and list_lv.tag == .list)
                            self.runtimeLayout(list_lv.getIdx())
                        else
                            self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                        const elem_size = self.layoutByteSize(elem_layout);
                        if (elem_size == 0) {
                            try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst, .value = 0 } });
                        } else {
                            const bytes_ptr = self.func.newVReg();
                            try self.func.appendInst(block, .{ .load_mem = .{ .dst = bytes_ptr, .base = lhs, .offset_bytes = list_bytes_offset, .kind = .u64 } });
                            const off_vr = if (elem_size == 1) rhs else blk_off: {
                                const sz_vr = self.func.newVReg();
                                const prod_vr = self.func.newVReg();
                                try self.func.appendInst(block, .{ .const_i64 = .{ .dst = sz_vr, .value = @intCast(elem_size) } });
                                try self.func.appendInst(block, .{ .mul_wrap = .{ .dst = prod_vr, .lhs = rhs, .rhs = sz_vr } });
                                break :blk_off prod_vr;
                            };
                            const elem_ptr = self.func.newVReg();
                            try self.func.appendInst(block, .{ .add_wrap = .{ .dst = elem_ptr, .lhs = bytes_ptr, .rhs = off_vr } });
                            if (self.isAggregateLayout(elem_layout)) {
                                const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                                try self.emitByteCopy(block, dst_ptr, elem_ptr, elem_size);
                            } else if (is128BitLayout(elem_layout)) {
                                const dst_hi = try self.getOrCreateVRegHi(s.target);
                                try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst, .base = elem_ptr, .offset_bytes = 0, .kind = .u64 } });
                                try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst_hi, .base = elem_ptr, .offset_bytes = 8, .kind = .u64 } });
                            } else if (self.isVectorLayout(elem_layout)) {
                                try self.func.appendInst(block, .{ .vload128 = .{ .dst = dst, .base = elem_ptr, .offset_bytes = 0 } });
                            } else if (self.memKindForLayout(elem_layout)) |mk| {
                                try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst, .base = elem_ptr, .offset_bytes = 0, .kind = mk } });
                            } else {
                                return error.UnsupportedStmt;
                            }
                        }
                        current = s.next;
                        continue;
                    } else if (s.op == .list_item_size_at_most) {
                        const list_lv = self.layouts.getLayout(lhs_layout);
                        const elem_size: u32 = if (list_lv.tag == .list_of_zst)
                            0
                        else
                            self.layouts.layoutSizeAlign(self.layouts.getLayout(list_lv.getIdx())).size;
                        const sz_vr = try self.emitConstI64(block, @intCast(elem_size));
                        try self.func.appendInst(block, .{ .cmp = .{ .dst = dst, .cond = .le_u, .lhs = sz_vr, .rhs = rhs } });
                        current = s.next;
                        continue;
                    } else if (s.op == .str_split_first or s.op == .str_split_last) {
                        const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                        const ret_lv = self.layouts.getLayout(target_layout);
                        if (ret_lv.tag != .struct_) return error.UnsupportedStmt;
                        const rec_idx = ret_lv.getStruct().idx;
                        const rec_size = self.layoutByteSize(target_layout);
                        const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                        try self.emitZeroBytes(block, dst_ptr, rec_size);

                        const layout_slot = try self.func.allocStackSlot(@sizeOf(builtins.dev_wrappers.StrSplitFirstLayout), 8);
                        const layout_ptr = self.func.newVReg();
                        try self.func.appendInst(block, .{ .stack_addr = .{ .dst = layout_ptr, .slot_offset = layout_slot } });
                        const f0 = try self.emitConstI64(block, @intCast(self.layouts.getStructFieldOffsetByOriginalIndex(rec_idx, 0)));
                        const f1 = try self.emitConstI64(block, @intCast(self.layouts.getStructFieldOffsetByOriginalIndex(rec_idx, 1)));
                        const f2 = try self.emitConstI64(block, @intCast(self.layouts.getStructFieldOffsetByOriginalIndex(rec_idx, 2)));
                        try self.func.appendInst(block, .{ .store_mem = .{ .base = layout_ptr, .offset_bytes = 0, .value = f0, .kind = .u32 } });
                        try self.func.appendInst(block, .{ .store_mem = .{ .base = layout_ptr, .offset_bytes = 4, .value = f1, .kind = .u32 } });
                        try self.func.appendInst(block, .{ .store_mem = .{ .base = layout_ptr, .offset_bytes = 8, .value = f2, .kind = .u32 } });

                        const aw = try self.loadStrWords(block, lhs);
                        const bw = try self.loadStrWords(block, rhs);
                        try self.emitCallBuiltin(block, LowLevelBuiltins.strOp(s.op), &.{ dst_ptr, aw[0], aw[1], aw[2], bw[0], bw[1], bw[2], layout_ptr }, &.{});
                        current = s.next;
                        continue;
                    } else if (s.op == .str_drop_prefix_caseless_ascii) {
                        const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                        const ret_lv = self.layouts.getLayout(target_layout);
                        if (ret_lv.tag != .struct_) return error.UnsupportedStmt;
                        const rec_idx = ret_lv.getStruct().idx;
                        const rec_size = self.layoutByteSize(target_layout);
                        const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                        try self.emitZeroBytes(block, dst_ptr, rec_size);

                        const layout_slot = try self.func.allocStackSlot(@sizeOf(builtins.dev_wrappers.StrDropPrefixCaselessAsciiLayout), 8);
                        const layout_ptr = self.func.newVReg();
                        try self.func.appendInst(block, .{ .stack_addr = .{ .dst = layout_ptr, .slot_offset = layout_slot } });
                        const f0 = try self.emitConstI64(block, @intCast(self.layouts.getStructFieldOffsetByOriginalIndex(rec_idx, 0)));
                        const f1 = try self.emitConstI64(block, @intCast(self.layouts.getStructFieldOffsetByOriginalIndex(rec_idx, 1)));
                        try self.func.appendInst(block, .{ .store_mem = .{ .base = layout_ptr, .offset_bytes = 0, .value = f0, .kind = .u32 } });
                        try self.func.appendInst(block, .{ .store_mem = .{ .base = layout_ptr, .offset_bytes = 4, .value = f1, .kind = .u32 } });

                        const aw = try self.loadStrWords(block, lhs);
                        const bw = try self.loadStrWords(block, rhs);
                        try self.emitCallBuiltin(block, LowLevelBuiltins.strOp(.str_drop_prefix_caseless_ascii), &.{ dst_ptr, aw[0], aw[1], aw[2], bw[0], bw[1], bw[2], layout_ptr }, &.{});
                        current = s.next;
                        continue;
                    } else if (s.op == .str_get_utf8_byte_unsafe) {
                        const base_ptr = if (self.cached_str_slice.get(lhs_local)) |cached|
                            cached.bytes
                        else blk_base: {
                            // Z3-proven branchless `RocStr.getUnchecked()`:
                            // `base = (w2 <s 0) ? &str : str.bytes; return base[idx]`.
                            const w2 = self.func.newVReg();
                            const heap_ptr = self.func.newVReg();
                            const bp = self.func.newVReg();
                            try self.func.appendInst(block, .{ .load_mem = .{ .dst = w2, .base = lhs, .offset_bytes = str_len_offset, .kind = .u64 } });
                            try self.func.appendInst(block, .{ .load_mem = .{ .dst = heap_ptr, .base = lhs, .offset_bytes = str_bytes_offset, .kind = .u64 } });
                            try self.func.appendInst(block, .{ .select_imm = .{
                                .dst = bp,
                                .cond = .lt_s,
                                .lhs = w2,
                                .imm = 0,
                                .true_val = lhs,
                                .false_val = heap_ptr,
                            } });
                            break :blk_base bp;
                        };
                        const byte_ptr = self.func.newVReg();
                        try self.func.appendInst(block, .{ .add_wrap = .{ .dst = byte_ptr, .lhs = base_ptr, .rhs = rhs } });
                        try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst, .base = byte_ptr, .offset_bytes = 0, .kind = .u8 } });
                        current = s.next;
                        continue;
                    } else if (s.op == .str_is_eq) {
                        block = try self.emitStrIsEq(block, dst, lhs_local, lhs, rhs_local, rhs);
                        current = s.next;
                        continue;
                    } else if (s.op == .str_starts_with or s.op == .str_ends_with) {
                        block = try self.emitStrAffixMatch(block, dst, lhs_local, lhs, rhs_local, rhs, s.op == .str_ends_with);
                        current = s.next;
                        continue;
                    } else if (s.op == .str_contains or
                        s.op == .str_caseless_ascii_equals)
                    {
                        const aw = try self.loadStrWords(block, lhs);
                        const bw = try self.loadStrWords(block, rhs);
                        const raw = self.func.newVReg();
                        try self.emitCallBuiltin(block, LowLevelBuiltins.strOp(s.op), &.{ aw[0], aw[1], aw[2], bw[0], bw[1], bw[2] }, &.{raw});
                        const one = try self.emitConstI64(block, 1);
                        try self.func.appendInst(block, .{ .bit_and = .{ .dst = dst, .lhs = raw, .rhs = one } });
                        current = s.next;
                        continue;
                    } else if (s.op == .str_repeat) {
                        const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                        const sw = try self.loadStrWords(block, lhs);
                        try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.strOp(.str_repeat), dst_ptr, &.{ sw[0], sw[1], sw[2], rhs });
                        current = s.next;
                        continue;
                    } else if (s.op == .str_reserve) {
                        const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                        const sw = try self.loadStrWords(block, lhs);
                        if (extra.alloc_storage == .scoped_arena) {
                            const arena_ptr = self.arena_ptr_vr orelse unreachable; // ArenaLower.verifyLowered guarantees active arena for scoped_arena str_reserve
                            const um = try self.emitConstI64(block, @intCast(extra.unique_args & 1));
                            try self.emitCallBuiltin24BOut(block, .scoped_arena_str_reserve, dst_ptr, &.{ arena_ptr, sw[0], sw[1], sw[2], rhs, um });
                        } else if (extra.alloc_storage == .stack_frame) {
                            unreachable; // ArenaLower.verifyLowered rejects stack_frame on str_reserve
                        } else {
                            const um = try self.emitConstI64(block, updateModeImm(extra.unique_args));
                            try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.strOp(.str_reserve), dst_ptr, &.{ sw[0], sw[1], sw[2], rhs, um });
                        }
                        current = s.next;
                        continue;
                    } else if (s.op == .str_drop_prefix or s.op == .str_drop_suffix) {
                        block = try self.emitStrDropAffix(block, s.target, lhs_local, lhs, rhs_local, rhs, s.op == .str_drop_suffix);
                        current = s.next;
                        continue;
                    } else if (s.op == .str_split_on) {
                        const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                        const aw = try self.loadStrWords(block, lhs);
                        const bw = try self.loadStrWords(block, rhs);
                        try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.strOp(s.op), dst_ptr, &.{ aw[0], aw[1], aw[2], bw[0], bw[1], bw[2] });
                        current = s.next;
                        continue;
                    } else if (s.op == .str_join_with) {
                        const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                        const lw = try self.loadListWords(block, lhs);
                        const sw = try self.loadStrWords(block, rhs);
                        try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.strOp(.str_join_with), dst_ptr, &.{ lw[0], lw[1], lw[2], sw[0], sw[1], sw[2] });
                        current = s.next;
                        continue;
                    } else if (s.op == .str_concat or s.op == .str_append) {
                        const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                        const aw = try self.loadStrWords(block, lhs);
                        const bw = try self.loadStrWords(block, rhs);
                        if (extra.alloc_storage == .scoped_arena) {
                            const arena_ptr = self.arena_ptr_vr orelse unreachable; // ArenaLower.verifyLowered guarantees active arena for scoped_arena str_concat/str_append
                            const flags_imm: i64 = @intCast((extra.unique_args & 1) | (if (s.op == .str_append) @as(u64, 2) else 0));
                            const flags_vr = try self.emitConstI64(block, flags_imm);
                            try self.emitCallBuiltin24BOut(block, .scoped_arena_str_concat, dst_ptr, &.{ arena_ptr, aw[0], aw[1], aw[2], bw[0], bw[1], bw[2], flags_vr });
                        } else if (extra.alloc_storage == .stack_frame) {
                            unreachable; // ArenaLower.verifyLowered rejects stack_frame on str_concat/str_append
                        } else if (s.op == .str_append and (extra.unique_args & 1) != 0) {
                            // Inline fast path for ARC-proved unique heap `str_append(a, b)`:
                            // when `a` is a mutable big string (non-small, non-slice), `b` is
                            // a small string, and `a_cap - a_len >= 24`, write `b`'s 3 inline
                            // words directly at `a_bytes + a_len` and advance `length`.
                            const slow_b = try self.func.newBlock(true);
                            const chk_slice_b = try self.func.newBlock(false);
                            const chk_bsmall_b = try self.func.newBlock(false);
                            const chk_cap_b = try self.func.newBlock(false);
                            const fast_b = try self.func.newBlock(false);
                            const merge_b = try self.func.newBlock(false);

                            // `!a.isSmallStr()`: bit 63 of `aw[1]` (length) is 0 (`aw[1] >=s 0`).
                            self.func.setTerm(block, .{ .branch_cmp_imm = .{
                                .cond = .lt_s,
                                .lhs = aw[1],
                                .imm = 0,
                                .if_true = slow_b,
                                .if_false = chk_slice_b,
                            } });

                            // `!a.isSeamlessSlice()`: bit 0 of `aw[2]` (cap) is 0.
                            const slice_bit = self.func.newVReg();
                            try self.func.appendInst(chk_slice_b, .{ .bit_and_imm = .{ .dst = slice_bit, .lhs = aw[2], .imm = builtins.list.SEAMLESS_SLICE_TAG } });
                            self.func.setTerm(chk_slice_b, .{ .branch_nz = .{
                                .cond = slice_bit,
                                .if_nonzero = slow_b,
                                .if_zero = chk_bsmall_b,
                            } });

                            // `b.isSmallStr()`: bit 63 of `bw[1]` (length) is 1 (`bw[1] <s 0`).
                            self.func.setTerm(chk_bsmall_b, .{ .branch_cmp_imm = .{
                                .cond = .lt_s,
                                .lhs = bw[1],
                                .imm = 0,
                                .if_true = chk_cap_b,
                                .if_false = slow_b,
                            } });

                            // `a_cap - a_len >= 24` (`a_cap = aw[2] >> 1`; invariant `a_len <= a_cap`).
                            const a_cap = self.func.newVReg();
                            const slack = self.func.newVReg();
                            try self.func.appendInst(chk_cap_b, .{ .lsr_imm = .{ .dst = a_cap, .lhs = aw[2], .shift = RocStr.capacity_shift } });
                            try self.func.appendInst(chk_cap_b, .{ .sub_wrap = .{ .dst = slack, .lhs = a_cap, .rhs = aw[1] } });
                            self.func.setTerm(chk_cap_b, .{ .branch_cmp_imm = .{
                                .cond = .lt_u,
                                .lhs = slack,
                                .imm = 24,
                                .if_true = slow_b,
                                .if_false = fast_b,
                            } });

                            // Fast path: store `b`'s 24 inline bytes at `a_bytes + a_len` and bump `length`.
                            const write_ptr = self.func.newVReg();
                            const b_len = self.func.newVReg();
                            const new_len = self.func.newVReg();
                            try self.func.appendInst(fast_b, .{ .add_wrap = .{ .dst = write_ptr, .lhs = aw[0], .rhs = aw[1] } });
                            try self.func.appendInst(fast_b, .{ .store_mem = .{ .base = write_ptr, .offset_bytes = str_bytes_offset, .value = bw[0], .kind = .u64 } });
                            try self.func.appendInst(fast_b, .{ .store_mem = .{ .base = write_ptr, .offset_bytes = str_cap_offset, .value = bw[2], .kind = .u64 } });
                            try self.func.appendInst(fast_b, .{ .store_mem = .{ .base = write_ptr, .offset_bytes = str_len_offset, .value = bw[1], .kind = .u64 } });
                            try self.func.appendInst(fast_b, .{ .small_str_len = .{ .dst = b_len, .word2 = bw[1] } });
                            try self.func.appendInst(fast_b, .{ .add_wrap = .{ .dst = new_len, .lhs = aw[1], .rhs = b_len } });
                            try self.func.appendInst(fast_b, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = str_bytes_offset, .value = aw[0], .kind = .u64 } });
                            try self.func.appendInst(fast_b, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = str_len_offset, .value = new_len, .kind = .u64 } });
                            try self.func.appendInst(fast_b, .{ .store_mem = .{ .base = dst_ptr, .offset_bytes = str_cap_offset, .value = aw[2], .kind = .u64 } });
                            self.func.setTerm(fast_b, .{ .jump = merge_b });

                            // Cold slow path: handle small `a`, seamless slices, big `b`, or reallocation.
                            const um = try self.emitConstI64(slow_b, updateModeImm(extra.unique_args));
                            try self.emitCallBuiltin24BOut(slow_b, LowLevelBuiltins.strOp(.str_append), dst_ptr, &.{ aw[0], aw[1], aw[2], bw[0], bw[1], bw[2], um });
                            self.func.setTerm(slow_b, .{ .jump = merge_b });

                            block = merge_b;
                        } else {
                            const um = try self.emitConstI64(block, updateModeImm(extra.unique_args));
                            try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.strOp(s.op), dst_ptr, &.{ aw[0], aw[1], aw[2], bw[0], bw[1], bw[2], um });
                        }
                        current = s.next;
                        continue;
                    } else if (s.op == .hasher_write_bool or s.op == .hasher_write_u8 or s.op == .hasher_write_u16 or
                        s.op == .hasher_write_u32 or s.op == .hasher_write_u64 or
                        s.op == .hasher_write_i8 or s.op == .hasher_write_i16 or
                        s.op == .hasher_write_i32 or s.op == .hasher_write_i64)
                    {
                        const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                        const seed = try self.loadHasherSeed(block, lhs, lhs_layout);
                        const dom: u8 = @intCast(@backingInt(lir.hasherDomain(s.op)));
                        const wid: u8 = @intCast(lir.hasherU64Width(s.op));
                        const res = self.func.newVReg();
                        try self.emitWyHashWriteU64(block, seed, dom, rhs, wid, res);
                        try self.storeHasherSeed(block, s.target, target_layout, res);
                        current = s.next;
                        continue;
                    } else if (s.op == .hasher_write_f32 or s.op == .hasher_write_f64) {
                        const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                        const seed = try self.loadHasherSeed(block, lhs, lhs_layout);
                        const bits_vr = self.func.newVReg();
                        try self.func.appendInst(block, .{ .float_to_bits = .{ .dst = bits_vr, .src = rhs, .is_f32 = s.op == .hasher_write_f32 } });
                        const res = self.func.newVReg();
                        try self.emitCallBuiltin(block, LowLevelBuiltins.hasherOp(s.op), &.{ seed, bits_vr }, &.{res});
                        try self.storeHasherSeed(block, s.target, target_layout, res);
                        current = s.next;
                        continue;
                    } else if (s.op == .hasher_write_u128 or s.op == .hasher_write_i128 or s.op == .hasher_write_dec) {
                        const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                        const seed = try self.loadHasherSeed(block, lhs, lhs_layout);
                        const dom = try self.emitConstI64(block, @intCast(@backingInt(lir.hasherDomain(s.op))));
                        const rhs_hi = try self.getOrCreateVRegHi(rhs_local);
                        const res = self.func.newVReg();
                        try self.emitCallBuiltin(block, LowLevelBuiltins.hasherOp(.hasher_write_u128), &.{ seed, dom, rhs, rhs_hi }, &.{res});
                        try self.storeHasherSeed(block, s.target, target_layout, res);
                        current = s.next;
                        continue;
                    } else if (s.op == .hasher_write_bytes) {
                        const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                        const seed = try self.loadHasherSeed(block, lhs, lhs_layout);
                        const dom = try self.emitConstI64(block, @intCast(@backingInt(builtins.hash.HasherDomain.bytes)));
                        const lw = try self.loadListWords(block, rhs);
                        const res = self.func.newVReg();
                        try self.emitCallBuiltin(block, LowLevelBuiltins.hasherOp(.hasher_write_bytes), &.{ seed, dom, lw[0], lw[1] }, &.{res});
                        try self.storeHasherSeed(block, s.target, target_layout, res);
                        current = s.next;
                        continue;
                    } else if (s.op == .hasher_write_str) {
                        const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                        const seed = try self.loadHasherSeed(block, lhs, lhs_layout);
                        const sw = try self.loadStrWords(block, rhs);
                        const res = self.func.newVReg();
                        try self.emitCallBuiltin(block, LowLevelBuiltins.hasherOp(.hasher_write_str), &.{ seed, sw[0], sw[1], sw[2] }, &.{res});
                        try self.storeHasherSeed(block, s.target, target_layout, res);
                        current = s.next;
                        continue;
                    } else if (s.op == .crypto_sha256_hasher_write or s.op == .crypto_blake3_hasher_write) {
                        const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                        const lw1 = try self.loadListWords(block, lhs);
                        const lw2 = try self.loadListWords(block, rhs);
                        try self.emitCallBuiltin(block, LowLevelBuiltins.cryptoOp(s.op), &.{ dst_ptr, lw1[0], lw1[1], lw1[2], lw2[0], lw2[1], lw2[2] }, &.{});
                        current = s.next;
                        continue;
                    } else if (s.op == .list_append_unsafe) {
                        // Z3 #266: Inline `listAppendUnsafe` (unique allocation with spare slot guaranteed).
                        const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                        const list_abi = self.layouts.builtinListAbi(target_layout);
                        const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                        if (list_abi.elem_size == 0) {
                            const one = try self.emitConstI64(block, 1);
                            try self.emitZstListGrownBy(block, dst_ptr, lhs, one);
                        } else {
                            const lw = try self.loadListWords(block, lhs);
                            const rhs_layout = self.runtimeLayout(self.store.getLocal(rhs_local).layout_idx);
                            const elem_dst = try self.emitElemAddr(block, lw[0], lw[1], list_abi.elem_size);
                            try self.emitStoreLocalAtPtr(block, elem_dst, rhs_local, rhs_layout, list_abi.elem_size);
                            const new_len = self.func.newVReg();
                            try self.func.appendInst(block, .{ .add_imm = .{ .dst = new_len, .lhs = lw[1], .imm = 1 } });
                            try self.emitStoreListWords(block, dst_ptr, lw[0], new_len, lw[2]);
                        }
                        current = s.next;
                        continue;
                    } else if (s.op == .list_prepend) {
                        const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                        const list_abi = self.layouts.builtinListAbi(target_layout);
                        const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                        if (list_abi.elem_size == 0) {
                            const one = try self.emitConstI64(block, 1);
                            try self.emitZstListGrownBy(block, dst_ptr, lhs, one);
                        } else {
                            const lw = try self.loadListWords(block, lhs);
                            const rhs_layout = self.runtimeLayout(self.store.getLocal(rhs_local).layout_idx);
                            const elem_ptr = try self.materializeLocalAddr(block, rhs_local, rhs_layout);
                            const al_vr = try self.emitConstI64(block, @intCast(list_abi.elem_alignment));
                            const sz_vr = try self.emitConstI64(block, @intCast(list_abi.elem_size));
                            const rc_vr = try self.emitConstI64(block, if (list_abi.contains_refcounted) 1 else 0);
                            const inc_vr = try self.emitRcCallbackAddr(block, .incref, list_abi.elem_layout_idx, list_abi.contains_refcounted);
                            const dec_vr = try self.emitRcCallbackAddr(block, .decref, list_abi.elem_layout_idx, list_abi.contains_refcounted);
                            const um_vr = try self.emitConstI64(block, updateModeImm(extra.unique_args));
                            try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.listOp(.list_prepend), dst_ptr, &.{ lw[0], lw[1], lw[2], al_vr, elem_ptr, sz_vr, rc_vr, inc_vr, dec_vr, um_vr });
                        }
                        current = s.next;
                        continue;
                    } else if (s.op == .list_reserve or s.op == .list_reserve_for_append) {
                        const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                        const list_abi = self.layouts.builtinListAbi(target_layout);
                        const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                        if (list_abi.elem_size == 0) {
                            const len_vr = self.func.newVReg();
                            const cap_raw = self.func.newVReg();
                            const held = self.func.newVReg();
                            const max_u64 = try self.emitConstI64(block, -1);
                            const max_cap = try self.emitConstI64(block, @intCast(RocList.max_zero_sized_capacity));
                            const sum = self.func.newVReg();
                            const sat_sum = self.func.newVReg();
                            const bounded = self.func.newVReg();
                            const final_cap = self.func.newVReg();
                            try self.func.appendInst(block, .{ .load_mem = .{ .dst = len_vr, .base = lhs, .offset_bytes = list_len_offset, .kind = .u64 } });
                            try self.func.appendInst(block, .{ .load_mem = .{ .dst = cap_raw, .base = lhs, .offset_bytes = list_cap_offset, .kind = .u64 } });
                            try self.func.appendInst(block, .{ .lsr_imm = .{ .dst = held, .lhs = cap_raw, .shift = RocList.capacity_shift } });
                            try self.func.appendInst(block, .{ .add_wrap = .{ .dst = sum, .lhs = len_vr, .rhs = rhs } });
                            try self.func.appendInst(block, .{ .select = .{ .dst = sat_sum, .cond = .lt_u, .lhs = sum, .rhs = len_vr, .true_val = max_u64, .false_val = sum } });
                            try self.func.appendInst(block, .{ .select = .{ .dst = bounded, .cond = .lt_u, .lhs = sat_sum, .rhs = max_cap, .true_val = sat_sum, .false_val = max_cap } });
                            try self.func.appendInst(block, .{ .select = .{ .dst = final_cap, .cond = .gt_u, .lhs = held, .rhs = bounded, .true_val = held, .false_val = bounded } });
                            try self.emitZstListStore(block, dst_ptr, len_vr, final_cap);
                        } else if (extra.alloc_storage == .scoped_arena) {
                            const arena_ptr = self.arena_ptr_vr orelse unreachable; // ArenaLower.verifyLowered guarantees active arena for scoped_arena list_reserve
                            const lw = try self.loadListWords(block, lhs);
                            const flags_imm: i64 = @intCast((extra.unique_args & 1) | (if (s.op == .list_reserve_for_append) @as(u64, 2) else 0));
                            if ((extra.unique_args & 1) != 0) {
                                // Fast path: statically unique non-slice arena list with sufficient slack.
                                const chk_ptr_blk = try self.func.newBlock(false);
                                const chk_slack_blk = try self.func.newBlock(false);
                                const fast_blk = try self.func.newBlock(false);
                                const slow_blk = try self.func.newBlock(true);
                                const done_blk = try self.func.newBlock(false);

                                self.func.setTerm(block, .{ .branch_bit = .{ .lhs = lw[2], .bit = 0, .if_set = slow_blk, .if_clear = chk_ptr_blk } });
                                self.func.setTerm(chk_ptr_blk, .{ .branch_nz = .{ .cond = lw[0], .if_nonzero = chk_slack_blk, .if_zero = slow_blk } });

                                const cap_elems = self.func.newVReg();
                                const slack_vr = self.func.newVReg();
                                try self.func.appendInst(chk_slack_blk, .{ .lsr_imm = .{ .dst = cap_elems, .lhs = lw[2], .shift = RocList.capacity_shift } });
                                try self.func.appendInst(chk_slack_blk, .{ .sub_wrap = .{ .dst = slack_vr, .lhs = cap_elems, .rhs = lw[1] } });
                                self.func.setTerm(chk_slack_blk, .{ .branch_cmp = .{ .cond = .ge_u, .lhs = slack_vr, .rhs = rhs, .if_true = fast_blk, .if_false = slow_blk } });

                                try self.emitStoreListWords(fast_blk, dst_ptr, lw[0], lw[1], lw[2]);
                                self.func.setTerm(fast_blk, .{ .jump = done_blk });

                                const al_vr = try self.emitConstI64(slow_blk, @intCast(list_abi.elem_alignment));
                                const sz_vr = try self.emitConstI64(slow_blk, @intCast(list_abi.elem_size));
                                const fl_vr = try self.emitConstI64(slow_blk, flags_imm);
                                try self.emitCallBuiltin24BOut(slow_blk, .scoped_arena_list_reserve, dst_ptr, &.{ arena_ptr, lw[0], lw[1], lw[2], al_vr, sz_vr, rhs, fl_vr });
                                self.func.setTerm(slow_blk, .{ .jump = done_blk });

                                block = done_blk;
                            } else {
                                const al_vr = try self.emitConstI64(block, @intCast(list_abi.elem_alignment));
                                const sz_vr = try self.emitConstI64(block, @intCast(list_abi.elem_size));
                                const fl_vr = try self.emitConstI64(block, flags_imm);
                                try self.emitCallBuiltin24BOut(block, .scoped_arena_list_reserve, dst_ptr, &.{ arena_ptr, lw[0], lw[1], lw[2], al_vr, sz_vr, rhs, fl_vr });
                            }
                        } else if (extra.alloc_storage == .stack_frame) {
                            unreachable; // ArenaLower.verifyLowered rejects stack_frame on list_reserve
                        } else {
                            // Z3 #269: Inline `list_reserve` / `list_reserve_for_append` fast path when
                            // already unique non-slice with `(cap >> 1) - len >= spare`.
                            const lw = try self.loadListWords(block, lhs);
                            const chk_slack_blk = try self.func.newBlock(false);
                            const fast_blk = try self.func.newBlock(false);
                            const slow_blk = try self.func.newBlock(true);
                            const done_blk = try self.func.newBlock(false);

                            if ((extra.unique_args & 1) != 0) {
                                const chk_ptr_blk = try self.func.newBlock(false);
                                self.func.setTerm(block, .{ .branch_bit = .{ .lhs = lw[2], .bit = 0, .if_set = slow_blk, .if_clear = chk_ptr_blk } });
                                self.func.setTerm(chk_ptr_blk, .{ .branch_nz = .{ .cond = lw[0], .if_nonzero = chk_slack_blk, .if_zero = slow_blk } });
                            } else {
                                const chk_ptr_blk = try self.func.newBlock(false);
                                const chk_cap_blk = try self.func.newBlock(false);
                                const chk_rc_blk = try self.func.newBlock(false);
                                self.func.setTerm(block, .{ .branch_bit = .{ .lhs = lw[2], .bit = 0, .if_set = slow_blk, .if_clear = chk_ptr_blk } });
                                self.func.setTerm(chk_ptr_blk, .{ .branch_nz = .{ .cond = lw[0], .if_nonzero = chk_cap_blk, .if_zero = slow_blk } });
                                self.func.setTerm(chk_cap_blk, .{ .branch_nz = .{ .cond = lw[2], .if_nonzero = chk_rc_blk, .if_zero = slow_blk } });
                                const rc_vr = self.func.newVReg();
                                try self.func.appendInst(chk_rc_blk, .{ .load_mem = .{ .dst = rc_vr, .base = lw[0], .offset_bytes = -8, .kind = .u64 } });
                                self.func.setTerm(chk_rc_blk, .{ .branch_cmp_imm = .{ .cond = .eq, .lhs = rc_vr, .imm = 1, .if_true = chk_slack_blk, .if_false = slow_blk } });
                            }

                            const cap_elems = self.func.newVReg();
                            const slack_vr = self.func.newVReg();
                            try self.func.appendInst(chk_slack_blk, .{ .lsr_imm = .{ .dst = cap_elems, .lhs = lw[2], .shift = RocList.capacity_shift } });
                            try self.func.appendInst(chk_slack_blk, .{ .sub_wrap = .{ .dst = slack_vr, .lhs = cap_elems, .rhs = lw[1] } });
                            self.func.setTerm(chk_slack_blk, .{ .branch_cmp = .{ .cond = .ge_u, .lhs = slack_vr, .rhs = rhs, .if_true = fast_blk, .if_false = slow_blk } });

                            try self.emitStoreListWords(fast_blk, dst_ptr, lw[0], lw[1], lw[2]);
                            self.func.setTerm(fast_blk, .{ .jump = done_blk });

                            const al_vr = try self.emitConstI64(slow_blk, @intCast(list_abi.elem_alignment));
                            const sz_vr = try self.emitConstI64(slow_blk, @intCast(list_abi.elem_size));
                            const rc_vr = try self.emitConstI64(slow_blk, if (list_abi.contains_refcounted) 1 else 0);
                            const inc_vr = try self.emitRcCallbackAddr(slow_blk, .incref, list_abi.elem_layout_idx, list_abi.contains_refcounted);
                            const dec_vr = try self.emitRcCallbackAddr(slow_blk, .decref, list_abi.elem_layout_idx, list_abi.contains_refcounted);
                            const um_vr = try self.emitConstI64(slow_blk, updateModeImm(extra.unique_args));
                            try self.emitCallBuiltin24BOut(slow_blk, LowLevelBuiltins.listOp(s.op), dst_ptr, &.{ lw[0], lw[1], lw[2], al_vr, rhs, sz_vr, rc_vr, inc_vr, dec_vr, um_vr });
                            self.func.setTerm(slow_blk, .{ .jump = done_blk });

                            block = done_blk;
                        }
                        current = s.next;
                        continue;
                    } else if (s.op == .list_drop_at) {
                        const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                        const list_abi = self.layouts.builtinListAbi(target_layout);
                        const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                        if (list_abi.elem_size == 0) {
                            const len_vr = self.func.newVReg();
                            const one = try self.emitConstI64(block, 1);
                            const dec_len = self.func.newVReg();
                            const new_len = self.func.newVReg();
                            try self.func.appendInst(block, .{ .load_mem = .{ .dst = len_vr, .base = lhs, .offset_bytes = list_len_offset, .kind = .u64 } });
                            try self.func.appendInst(block, .{ .sub_wrap = .{ .dst = dec_len, .lhs = len_vr, .rhs = one } });
                            try self.func.appendInst(block, .{ .select = .{ .dst = new_len, .cond = .lt_u, .lhs = rhs, .rhs = len_vr, .true_val = dec_len, .false_val = len_vr } });
                            try self.emitZstListKeeping(block, dst_ptr, lhs, new_len);
                        } else {
                            const lw = try self.loadListWords(block, lhs);
                            const al_vr = try self.emitConstI64(block, @intCast(list_abi.elem_alignment));
                            const sz_vr = try self.emitConstI64(block, @intCast(list_abi.elem_size));
                            const rc_vr = try self.emitConstI64(block, if (list_abi.contains_refcounted) 1 else 0);
                            const inc_vr = try self.emitRcCallbackAddr(block, .incref, list_abi.elem_layout_idx, list_abi.contains_refcounted);
                            const dec_vr = try self.emitRcCallbackAddr(block, .decref, list_abi.elem_layout_idx, list_abi.contains_refcounted);
                            const um_vr = try self.emitConstI64(block, updateModeImm(extra.unique_args));
                            try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.listOp(.list_drop_at), dst_ptr, &.{ lw[0], lw[1], lw[2], al_vr, sz_vr, rhs, rc_vr, inc_vr, dec_vr, um_vr });
                        }
                        current = s.next;
                        continue;
                    } else if (s.op == .list_concat) {
                        const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                        const list_abi = self.layouts.builtinListAbi(target_layout);
                        const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                        if (list_abi.elem_size == 0) {
                            const rhs_len = self.func.newVReg();
                            try self.func.appendInst(block, .{ .load_mem = .{ .dst = rhs_len, .base = rhs, .offset_bytes = list_len_offset, .kind = .u64 } });
                            try self.emitZstListGrownBy(block, dst_ptr, lhs, rhs_len);
                        } else if (extra.alloc_storage == .scoped_arena) {
                            const arena_ptr = self.arena_ptr_vr orelse unreachable; // ArenaLower.verifyLowered guarantees active arena for scoped_arena list_concat
                            const aw = try self.loadListWords(block, lhs);
                            const bw = try self.loadListWords(block, rhs);
                            const al_vr = try self.emitConstI64(block, @intCast(list_abi.elem_alignment));
                            const sz_vr = try self.emitConstI64(block, @intCast(list_abi.elem_size));
                            const um_vr = try self.emitConstI64(block, @intCast(extra.unique_args & 0b11));
                            try self.emitCallBuiltin24BOut(block, .scoped_arena_list_concat, dst_ptr, &.{ arena_ptr, aw[0], aw[1], aw[2], bw[0], bw[1], bw[2], al_vr, sz_vr, um_vr });
                        } else if (extra.alloc_storage == .stack_frame) {
                            unreachable; // ArenaLower.verifyLowered rejects stack_frame on list_concat
                        } else {
                            const aw = try self.loadListWords(block, lhs);
                            const bw = try self.loadListWords(block, rhs);
                            const al_vr = try self.emitConstI64(block, @intCast(list_abi.elem_alignment));
                            const sz_vr = try self.emitConstI64(block, @intCast(list_abi.elem_size));
                            const rc_vr = try self.emitConstI64(block, if (list_abi.contains_refcounted) 1 else 0);
                            const inc_vr = try self.emitRcCallbackAddr(block, .incref, list_abi.elem_layout_idx, list_abi.contains_refcounted);
                            const dec_vr = try self.emitRcCallbackAddr(block, .decref, list_abi.elem_layout_idx, list_abi.contains_refcounted);
                            const um_vr = try self.emitConstI64(block, @intCast(extra.unique_args & 0b11));
                            try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.listOp(.list_concat), dst_ptr, &.{ aw[0], aw[1], aw[2], bw[0], bw[1], bw[2], al_vr, sz_vr, rc_vr, inc_vr, dec_vr, um_vr });
                        }
                        current = s.next;
                        continue;
                    } else if (s.op == .list_sublist or s.op == .list_sublist_borrowed) {
                        const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                        const list_abi = self.layouts.builtinListAbi(target_layout);
                        const rec_layout = self.runtimeLayout(self.store.getLocal(rhs_local).layout_idx);
                        const rec_lv = self.layouts.getLayout(rec_layout);
                        if (rec_lv.tag != .struct_) return error.UnsupportedStmt;
                        const rec_idx = rec_lv.getStruct().idx;
                        const len_off: i32 = @intCast(self.layouts.getStructFieldOffsetByOriginalIndex(rec_idx, 0));
                        const start_off: i32 = @intCast(self.layouts.getStructFieldOffsetByOriginalIndex(rec_idx, 1));
                        const len_vr = self.func.newVReg();
                        const start_vr = self.func.newVReg();
                        try self.func.appendInst(block, .{ .load_mem = .{ .dst = len_vr, .base = rhs, .offset_bytes = len_off, .kind = .u64 } });
                        try self.func.appendInst(block, .{ .load_mem = .{ .dst = start_vr, .base = rhs, .offset_bytes = start_off, .kind = .u64 } });
                        const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                        if (list_abi.elem_size == 0) {
                            const cur_len = self.func.newVReg();
                            const zero = try self.emitConstI64(block, 0);
                            const diff = self.func.newVReg();
                            const avail = self.func.newVReg();
                            const out_len = self.func.newVReg();
                            try self.func.appendInst(block, .{ .load_mem = .{ .dst = cur_len, .base = lhs, .offset_bytes = list_len_offset, .kind = .u64 } });
                            try self.func.appendInst(block, .{ .sub_wrap = .{ .dst = diff, .lhs = cur_len, .rhs = start_vr } });
                            try self.func.appendInst(block, .{ .select = .{ .dst = avail, .cond = .gt_u, .lhs = cur_len, .rhs = start_vr, .true_val = diff, .false_val = zero } });
                            try self.func.appendInst(block, .{ .select = .{ .dst = out_len, .cond = .lt_u, .lhs = len_vr, .rhs = avail, .true_val = len_vr, .false_val = avail } });
                            try self.emitZstListStore(block, dst_ptr, out_len, out_len);
                        } else {
                            const lw = try self.loadListWords(block, lhs);
                            const sz_vr = try self.emitConstI64(block, @intCast(list_abi.elem_size));
                            const rc_vr = try self.emitConstI64(block, if (list_abi.contains_refcounted) 1 else 0);
                            if (s.op == .list_sublist_borrowed) {
                                try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.listOp(.list_sublist_borrowed), dst_ptr, &.{ lw[0], lw[1], lw[2], sz_vr, start_vr, len_vr, rc_vr });
                            } else {
                                const al_vr = try self.emitConstI64(block, @intCast(list_abi.elem_alignment));
                                const dec_vr = try self.emitRcCallbackAddr(block, .decref, list_abi.elem_layout_idx, list_abi.contains_refcounted);
                                const um_vr = try self.emitConstI64(block, updateModeImm(extra.unique_args));
                                try self.emitCallBuiltin24BOut(block, LowLevelBuiltins.listOp(.list_sublist), dst_ptr, &.{ lw[0], lw[1], lw[2], al_vr, sz_vr, start_vr, len_vr, rc_vr, dec_vr, um_vr });
                            }
                        }
                        current = s.next;
                        continue;
                    } else if (s.op == .num_from_le_bytes_unchecked) {
                        const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                        const bytes_ptr = self.func.newVReg();
                        const elem_ptr = self.func.newVReg();
                        try self.func.appendInst(block, .{ .load_mem = .{ .dst = bytes_ptr, .base = lhs, .offset_bytes = list_bytes_offset, .kind = .u64 } });
                        try self.func.appendInst(block, .{ .add_wrap = .{ .dst = elem_ptr, .lhs = bytes_ptr, .rhs = rhs } });
                        if (is128BitLayout(target_layout)) {
                            const dst_hi = try self.getOrCreateVRegHi(s.target);
                            try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst, .base = elem_ptr, .offset_bytes = 0, .kind = .u64 } });
                            try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst_hi, .base = elem_ptr, .offset_bytes = 8, .kind = .u64 } });
                        } else if (self.memKindForLayout(target_layout)) |mk| {
                            try self.func.appendInst(block, .{ .load_mem = .{ .dst = dst, .base = elem_ptr, .offset_bytes = 0, .kind = mk } });
                        } else {
                            return error.UnsupportedStmt;
                        }
                        current = s.next;
                        continue;
                    }

                    if (is128BitLayout(lhs_layout)) {
                        const lhs_hi = try self.getOrCreateVRegHi(lhs_local);
                        const signed = isSignedLayout(lhs_layout);

                        if (s.op == .num_shift_left_by or s.op == .num_shift_right_by or s.op == .num_shift_right_zf_by) {
                            const dst_hi = try self.getOrCreateVRegHi(s.target);
                            const bfn: BuiltinFn = if (s.op == .num_shift_left_by)
                                .num_shl_u128
                            else if (s.op == .num_shift_right_by and signed)
                                .num_shr_i128
                            else
                                .num_shr_u128;
                            try self.emitCallI128OutBuiltin(block, bfn, &.{ lhs, lhs_hi, rhs }, dst, dst_hi, null);
                            current = s.next;
                            continue;
                        }

                        const rhs_hi = try self.getOrCreateVRegHi(rhs_local);

                        if (self.findCrashOnOverflowFusion(current)) |crash_fused| {
                            const fused = crash_fused.fused;
                            const entry = CheckedArithmetic.classify(s.op).?;
                            const trap_b = try self.getOrCreateTrapBlock(crash_fused.msg);
                            const res_lo = try self.getOrCreateVReg(fused.result_target);
                            const res_hi = try self.getOrCreateVRegHi(fused.result_target);
                            try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst, .value = 0 } });
                            switch (entry.operation) {
                                .add => try self.func.appendInst(block, if (signed)
                                    .{ .sadd_trap128 = .{ .dst_lo = res_lo, .dst_hi = res_hi, .a_lo = lhs, .a_hi = lhs_hi, .b_lo = rhs, .b_hi = rhs_hi, .trap_block = trap_b } }
                                else
                                    .{ .uadd_trap128 = .{ .dst_lo = res_lo, .dst_hi = res_hi, .a_lo = lhs, .a_hi = lhs_hi, .b_lo = rhs, .b_hi = rhs_hi, .trap_block = trap_b } }),
                                .sub => try self.func.appendInst(block, if (signed)
                                    .{ .ssub_trap128 = .{ .dst_lo = res_lo, .dst_hi = res_hi, .a_lo = lhs, .a_hi = lhs_hi, .b_lo = rhs, .b_hi = rhs_hi, .trap_block = trap_b } }
                                else
                                    .{ .usub_trap128 = .{ .dst_lo = res_lo, .dst_hi = res_hi, .a_lo = lhs, .a_hi = lhs_hi, .b_lo = rhs, .b_hi = rhs_hi, .trap_block = trap_b } }),
                                .mul => {
                                    const ov = self.func.newVReg();
                                    try self.emitCallI128OutBuiltin(block, LowLevelBuiltins.checkedMul128(!signed), &.{ lhs, lhs_hi, rhs, rhs_hi }, res_lo, res_hi, ov);
                                    const cont_b = try self.func.newBlock(false);
                                    self.func.setTerm(block, .{ .branch_cmp_imm = .{
                                        .cond = .ne,
                                        .lhs = ov,
                                        .imm = 0,
                                        .if_true = trap_b,
                                        .if_false = cont_b,
                                    } });
                                    block = cont_b;
                                },
                            }
                            const consumer_stmt = self.store.getCFStmtImmediate(fused.consumer_stmt).assign_low_level;
                            current = consumer_stmt.next;
                            continue;
                        }

                        if (s.op == .num_int_add_wrap or s.op == .num_int_add_proven_cannot_overflow) {
                            const dst_hi = try self.getOrCreateVRegHi(s.target);
                            try self.func.appendInst(block, .{ .add_wrap128 = .{ .dst_lo = dst, .dst_hi = dst_hi, .a_lo = lhs, .a_hi = lhs_hi, .b_lo = rhs, .b_hi = rhs_hi } });
                        } else if (s.op == .num_int_sub_wrap or s.op == .num_int_sub_proven_cannot_overflow) {
                            const dst_hi = try self.getOrCreateVRegHi(s.target);
                            try self.func.appendInst(block, .{ .sub_wrap128 = .{ .dst_lo = dst, .dst_hi = dst_hi, .a_lo = lhs, .a_hi = lhs_hi, .b_lo = rhs, .b_hi = rhs_hi } });
                        } else if (s.op == .num_int_add_overflows) {
                            const sum_lo = self.func.newVReg();
                            const sum_hi = self.func.newVReg();
                            try self.func.appendInst(block, .{ .add_wrap128 = .{ .dst_lo = sum_lo, .dst_hi = sum_hi, .a_lo = lhs, .a_hi = lhs_hi, .b_lo = rhs, .b_hi = rhs_hi } });
                            if (!signed) {
                                try self.func.appendInst(block, .{ .cmp128 = .{ .dst = dst, .cond = .lt_u, .a_lo = sum_lo, .a_hi = sum_hi, .b_lo = lhs, .b_hi = lhs_hi } });
                            } else {
                                const x1 = self.func.newVReg();
                                const x2 = self.func.newVReg();
                                const both = self.func.newVReg();
                                const zero = try self.emitConstI64(block, 0);
                                try self.func.appendInst(block, .{ .bit_xor = .{ .dst = x1, .lhs = lhs_hi, .rhs = sum_hi } });
                                try self.func.appendInst(block, .{ .bit_xor = .{ .dst = x2, .lhs = rhs_hi, .rhs = sum_hi } });
                                try self.func.appendInst(block, .{ .bit_and = .{ .dst = both, .lhs = x1, .rhs = x2 } });
                                try self.func.appendInst(block, .{ .cmp = .{ .dst = dst, .cond = .lt_s, .lhs = both, .rhs = zero } });
                            }
                        } else if (s.op == .num_int_sub_overflows) {
                            if (!signed) {
                                try self.func.appendInst(block, .{ .cmp128 = .{ .dst = dst, .cond = .lt_u, .a_lo = lhs, .a_hi = lhs_hi, .b_lo = rhs, .b_hi = rhs_hi } });
                            } else {
                                const diff_lo = self.func.newVReg();
                                const diff_hi = self.func.newVReg();
                                const x1 = self.func.newVReg();
                                const x2 = self.func.newVReg();
                                const both = self.func.newVReg();
                                const zero = try self.emitConstI64(block, 0);
                                try self.func.appendInst(block, .{ .sub_wrap128 = .{ .dst_lo = diff_lo, .dst_hi = diff_hi, .a_lo = lhs, .a_hi = lhs_hi, .b_lo = rhs, .b_hi = rhs_hi } });
                                try self.func.appendInst(block, .{ .bit_xor = .{ .dst = x1, .lhs = lhs_hi, .rhs = rhs_hi } });
                                try self.func.appendInst(block, .{ .bit_xor = .{ .dst = x2, .lhs = lhs_hi, .rhs = diff_hi } });
                                try self.func.appendInst(block, .{ .bit_and = .{ .dst = both, .lhs = x1, .rhs = x2 } });
                                try self.func.appendInst(block, .{ .cmp = .{ .dst = dst, .cond = .lt_s, .lhs = both, .rhs = zero } });
                            }
                        } else if (s.op == .num_int_mul_overflows) {
                            const tmp_lo = self.func.newVReg();
                            const tmp_hi = self.func.newVReg();
                            try self.emitCallI128OutBuiltin(block, LowLevelBuiltins.checkedMul128(!signed), &.{ lhs, lhs_hi, rhs, rhs_hi }, tmp_lo, tmp_hi, dst);
                        } else if (s.op == .num_int_add_crash_on_overflow or s.op == .num_plus) {
                            const msg = CheckedArithmetic.overflowMessageForLayout(s.op, lhs_layout) orelse CheckedArithmetic.overflowMessage(s.op) orelse "Integer addition overflowed!";
                            const trap_b = try self.getOrCreateTrapBlock(msg);
                            const dst_hi = try self.getOrCreateVRegHi(s.target);
                            try self.func.appendInst(block, if (signed)
                                .{ .sadd_trap128 = .{ .dst_lo = dst, .dst_hi = dst_hi, .a_lo = lhs, .a_hi = lhs_hi, .b_lo = rhs, .b_hi = rhs_hi, .trap_block = trap_b } }
                            else
                                .{ .uadd_trap128 = .{ .dst_lo = dst, .dst_hi = dst_hi, .a_lo = lhs, .a_hi = lhs_hi, .b_lo = rhs, .b_hi = rhs_hi, .trap_block = trap_b } });
                        } else if (s.op == .num_int_sub_crash_on_overflow or s.op == .num_minus) {
                            const msg = CheckedArithmetic.overflowMessageForLayout(s.op, lhs_layout) orelse CheckedArithmetic.overflowMessage(s.op) orelse "Integer subtraction overflowed!";
                            const trap_b = try self.getOrCreateTrapBlock(msg);
                            const dst_hi = try self.getOrCreateVRegHi(s.target);
                            try self.func.appendInst(block, if (signed)
                                .{ .ssub_trap128 = .{ .dst_lo = dst, .dst_hi = dst_hi, .a_lo = lhs, .a_hi = lhs_hi, .b_lo = rhs, .b_hi = rhs_hi, .trap_block = trap_b } }
                            else
                                .{ .usub_trap128 = .{ .dst_lo = dst, .dst_hi = dst_hi, .a_lo = lhs, .a_hi = lhs_hi, .b_lo = rhs, .b_hi = rhs_hi, .trap_block = trap_b } });
                        } else if (s.op == .num_bitwise_and) {
                            const dst_hi = try self.getOrCreateVRegHi(s.target);
                            try self.func.appendInst(block, .{ .bit_and = .{ .dst = dst, .lhs = lhs, .rhs = rhs } });
                            try self.func.appendInst(block, .{ .bit_and = .{ .dst = dst_hi, .lhs = lhs_hi, .rhs = rhs_hi } });
                        } else if (s.op == .num_bitwise_or) {
                            const dst_hi = try self.getOrCreateVRegHi(s.target);
                            try self.func.appendInst(block, .{ .bit_or = .{ .dst = dst, .lhs = lhs, .rhs = rhs } });
                            try self.func.appendInst(block, .{ .bit_or = .{ .dst = dst_hi, .lhs = lhs_hi, .rhs = rhs_hi } });
                        } else if (s.op == .num_bitwise_xor) {
                            const dst_hi = try self.getOrCreateVRegHi(s.target);
                            try self.func.appendInst(block, .{ .bit_xor = .{ .dst = dst, .lhs = lhs, .rhs = rhs } });
                            try self.func.appendInst(block, .{ .bit_xor = .{ .dst = dst_hi, .lhs = lhs_hi, .rhs = rhs_hi } });
                        } else if (s.op == .num_is_lt) {
                            try self.func.appendInst(block, .{ .cmp128 = .{ .dst = dst, .cond = if (signed) .lt_s else .lt_u, .a_lo = lhs, .a_hi = lhs_hi, .b_lo = rhs, .b_hi = rhs_hi } });
                        } else if (s.op == .num_is_lte) {
                            try self.func.appendInst(block, .{ .cmp128 = .{ .dst = dst, .cond = if (signed) .le_s else .le_u, .a_lo = lhs, .a_hi = lhs_hi, .b_lo = rhs, .b_hi = rhs_hi } });
                        } else if (s.op == .num_is_gt) {
                            try self.func.appendInst(block, .{ .cmp128 = .{ .dst = dst, .cond = if (signed) .gt_s else .gt_u, .a_lo = lhs, .a_hi = lhs_hi, .b_lo = rhs, .b_hi = rhs_hi } });
                        } else if (s.op == .num_is_gte) {
                            try self.func.appendInst(block, .{ .cmp128 = .{ .dst = dst, .cond = if (signed) .ge_s else .ge_u, .a_lo = lhs, .a_hi = lhs_hi, .b_lo = rhs, .b_hi = rhs_hi } });
                        } else if (s.op == .num_is_eq) {
                            try self.func.appendInst(block, .{ .cmp128 = .{ .dst = dst, .cond = .eq, .a_lo = lhs, .a_hi = lhs_hi, .b_lo = rhs, .b_hi = rhs_hi } });
                        } else if (s.op == .compare) {
                            const eq_vr = self.func.newVReg();
                            const lt_vr = self.func.newVReg();
                            const eq_sh = self.func.newVReg();
                            try self.func.appendInst(block, .{ .cmp128 = .{ .dst = eq_vr, .cond = .eq, .a_lo = lhs, .a_hi = lhs_hi, .b_lo = rhs, .b_hi = rhs_hi } });
                            try self.func.appendInst(block, .{ .cmp128 = .{ .dst = lt_vr, .cond = if (signed) .lt_s else .lt_u, .a_lo = lhs, .a_hi = lhs_hi, .b_lo = rhs, .b_hi = rhs_hi } });
                            try self.func.appendInst(block, .{ .shl_imm = .{ .dst = eq_sh, .lhs = eq_vr, .shift = 1 } });
                            try self.func.appendInst(block, .{ .add_wrap = .{ .dst = dst, .lhs = eq_sh, .rhs = lt_vr } });
                        } else if (s.op == .num_abs_diff) {
                            const dst_hi = try self.getOrCreateVRegHi(s.target);
                            const d1_lo = self.func.newVReg();
                            const d1_hi = self.func.newVReg();
                            const d2_lo = self.func.newVReg();
                            const d2_hi = self.func.newVReg();
                            const ge_vr = self.func.newVReg();
                            try self.func.appendInst(block, .{ .sub_wrap128 = .{ .dst_lo = d1_lo, .dst_hi = d1_hi, .a_lo = lhs, .a_hi = lhs_hi, .b_lo = rhs, .b_hi = rhs_hi } });
                            try self.func.appendInst(block, .{ .sub_wrap128 = .{ .dst_lo = d2_lo, .dst_hi = d2_hi, .a_lo = rhs, .a_hi = rhs_hi, .b_lo = lhs, .b_hi = lhs_hi } });
                            try self.func.appendInst(block, .{ .cmp128 = .{ .dst = ge_vr, .cond = if (signed) .ge_s else .ge_u, .a_lo = lhs, .a_hi = lhs_hi, .b_lo = rhs, .b_hi = rhs_hi } });
                            try self.func.appendInst(block, .{ .select_imm = .{ .dst = dst, .cond = .ne, .lhs = ge_vr, .imm = 0, .true_val = d1_lo, .false_val = d2_lo } });
                            try self.func.appendInst(block, .{ .select_imm = .{ .dst = dst_hi, .cond = .ne, .lhs = ge_vr, .imm = 0, .true_val = d1_hi, .false_val = d2_hi } });
                        } else if (lhs_layout == .dec and (s.op == .dec_mul or s.op == .dec_mul_saturated or s.op == .num_div_by or s.op == .num_div_trunc_by or s.op == .num_pow or s.op == .num_atan2)) {
                            const dst_hi = try self.getOrCreateVRegHi(s.target);
                            const dec_bfn = LowLevelBuiltins.decBinaryArith(s.op);
                            if (s.op == .dec_mul) {
                                if (self.constDecOf(rhs_local)) |c| {
                                    if (decReducedFraction(c, false)) |frac| {
                                        try self.emitDecConstReducedMulDiv(&block, lhs, lhs_hi, rhs, rhs_hi, dst, dst_hi, frac.num, frac.den, dec_bfn, false);
                                    } else {
                                        try self.emitCallI128OutBuiltin(block, dec_bfn, &.{ lhs, lhs_hi, rhs, rhs_hi }, dst, dst_hi, null);
                                    }
                                } else if (self.constDecOf(lhs_local)) |c| {
                                    if (decReducedFraction(c, false)) |frac| {
                                        try self.emitDecConstReducedMulDiv(&block, rhs, rhs_hi, lhs, lhs_hi, dst, dst_hi, frac.num, frac.den, dec_bfn, true);
                                    } else {
                                        try self.emitCallI128OutBuiltin(block, dec_bfn, &.{ lhs, lhs_hi, rhs, rhs_hi }, dst, dst_hi, null);
                                    }
                                } else {
                                    try self.emitCallI128OutBuiltin(block, dec_bfn, &.{ lhs, lhs_hi, rhs, rhs_hi }, dst, dst_hi, null);
                                }
                            } else if (s.op == .num_div_by) {
                                if (self.constDecOf(rhs_local)) |c| {
                                    if (decReducedFraction(c, true)) |frac| {
                                        try self.emitDecConstReducedMulDiv(&block, lhs, lhs_hi, rhs, rhs_hi, dst, dst_hi, frac.num, frac.den, dec_bfn, false);
                                    } else {
                                        try self.emitCallI128OutBuiltin(block, dec_bfn, &.{ lhs, lhs_hi, rhs, rhs_hi }, dst, dst_hi, null);
                                    }
                                } else {
                                    try self.emitCallI128OutBuiltin(block, dec_bfn, &.{ lhs, lhs_hi, rhs, rhs_hi }, dst, dst_hi, null);
                                }
                            } else {
                                try self.emitCallI128OutBuiltin(block, dec_bfn, &.{ lhs, lhs_hi, rhs, rhs_hi }, dst, dst_hi, null);
                            }
                        } else if (lhs_layout != .dec and (s.op == .num_div_by or s.op == .num_div_by_checked or s.op == .num_div_trunc_by or s.op == .num_div_trunc_by_checked or s.op == .num_rem_by or s.op == .num_rem_by_checked)) {
                            const is_checked = s.op == .num_div_by_checked or s.op == .num_div_trunc_by_checked or s.op == .num_rem_by_checked;
                            const is_rem = s.op == .num_rem_by or s.op == .num_rem_by_checked;
                            const dst_hi = try self.getOrCreateVRegHi(s.target);
                            if (is_checked) {
                                const z_msg = CheckedArithmetic.zeroDenominatorMessage(s.op, lhs_layout) orelse "Integer division by 0!";
                                const zero_trap = try self.getOrCreateTrapBlock(z_msg);
                                try self.emitI128ZeroCheck(&block, rhs, rhs_hi, zero_trap);
                            }
                            if (is_checked and signed) {
                                const diff_all = try self.emitI128SignedMinNegOneFlag(block, lhs, lhs_hi, rhs, rhs_hi);
                                if (!is_rem) {
                                    const ov_msg = CheckedArithmetic.overflowMessageForLayout(s.op, lhs_layout) orelse CheckedArithmetic.overflowMessage(s.op) orelse "Integer division overflowed!";
                                    const ov_trap = try self.getOrCreateTrapBlock(ov_msg);
                                    const cont_b = try self.func.newBlock(false);
                                    self.func.setTerm(block, .{ .branch_nz = .{ .cond = diff_all, .if_nonzero = cont_b, .if_zero = ov_trap } });
                                    block = cont_b;
                                    try self.emitCallI128OutBuiltin(block, LowLevelBuiltins.i128DivRem(false, false), &.{ lhs, lhs_hi, rhs, rhs_hi }, dst, dst_hi, null);
                                } else {
                                    const normal_b = try self.func.newBlock(false);
                                    const min_b = try self.func.newBlock(false);
                                    const merge_b = try self.func.newBlock(false);
                                    self.func.setTerm(block, .{ .branch_nz = .{ .cond = diff_all, .if_nonzero = normal_b, .if_zero = min_b } });
                                    try self.emitCallI128OutBuiltin(normal_b, LowLevelBuiltins.i128DivRem(true, false), &.{ lhs, lhs_hi, rhs, rhs_hi }, dst, dst_hi, null);
                                    self.func.setTerm(normal_b, .{ .jump = merge_b });
                                    try self.func.appendInst(min_b, .{ .const_i64 = .{ .dst = dst, .value = 0 } });
                                    try self.func.appendInst(min_b, .{ .const_i64 = .{ .dst = dst_hi, .value = 0 } });
                                    self.func.setTerm(min_b, .{ .jump = merge_b });
                                    block = merge_b;
                                }
                            } else {
                                try self.emitCallI128OutBuiltin(block, LowLevelBuiltins.i128DivRem(is_rem, !signed), &.{ lhs, lhs_hi, rhs, rhs_hi }, dst, dst_hi, null);
                            }
                        } else if (s.op == .num_mod_by or s.op == .num_mod_by_checked) {
                            const is_checked = s.op == .num_mod_by_checked;
                            const dst_hi = try self.getOrCreateVRegHi(s.target);
                            if (is_checked) {
                                const z_msg = CheckedArithmetic.zeroDenominatorMessage(s.op, lhs_layout) orelse "Division by zero!";
                                const zero_trap = try self.getOrCreateTrapBlock(z_msg);
                                try self.emitI128ZeroCheck(&block, rhs, rhs_hi, zero_trap);
                            }
                            const bfn = if (!signed) LowLevelBuiltins.i128DivRem(true, true) else LowLevelBuiltins.i128Mod(false);
                            if (is_checked and signed) {
                                const diff_all = try self.emitI128SignedMinNegOneFlag(block, lhs, lhs_hi, rhs, rhs_hi);
                                const normal_b = try self.func.newBlock(false);
                                const min_b = try self.func.newBlock(false);
                                const merge_b = try self.func.newBlock(false);
                                self.func.setTerm(block, .{ .branch_nz = .{ .cond = diff_all, .if_nonzero = normal_b, .if_zero = min_b } });
                                try self.emitCallI128OutBuiltin(normal_b, bfn, &.{ lhs, lhs_hi, rhs, rhs_hi }, dst, dst_hi, null);
                                self.func.setTerm(normal_b, .{ .jump = merge_b });
                                try self.func.appendInst(min_b, .{ .const_i64 = .{ .dst = dst, .value = 0 } });
                                try self.func.appendInst(min_b, .{ .const_i64 = .{ .dst = dst_hi, .value = 0 } });
                                self.func.setTerm(min_b, .{ .jump = merge_b });
                                block = merge_b;
                            } else {
                                try self.emitCallI128OutBuiltin(block, bfn, &.{ lhs, lhs_hi, rhs, rhs_hi }, dst, dst_hi, null);
                            }
                        } else if (lhs_layout != .dec and (s.op == .num_int_mul_wrap or s.op == .num_int_mul_proven_cannot_overflow)) {
                            const dst_hi = try self.getOrCreateVRegHi(s.target);
                            const ov = self.func.newVReg();
                            try self.emitCallI128OutBuiltin(block, LowLevelBuiltins.checkedMul128(!signed), &.{ lhs, lhs_hi, rhs, rhs_hi }, dst, dst_hi, ov);
                        } else if (lhs_layout != .dec and (s.op == .num_int_mul_crash_on_overflow or s.op == .num_times)) {
                            const msg = CheckedArithmetic.overflowMessageForLayout(s.op, lhs_layout) orelse CheckedArithmetic.overflowMessage(s.op) orelse "Integer multiplication overflowed!";
                            const trap_b = try self.getOrCreateTrapBlock(msg);
                            const dst_hi = try self.getOrCreateVRegHi(s.target);
                            const ov = self.func.newVReg();
                            try self.emitCallI128OutBuiltin(block, LowLevelBuiltins.checkedMul128(!signed), &.{ lhs, lhs_hi, rhs, rhs_hi }, dst, dst_hi, ov);
                            const cont_b = try self.func.newBlock(false);
                            self.func.setTerm(block, .{ .branch_cmp_imm = .{
                                .cond = .ne,
                                .lhs = ov,
                                .imm = 0,
                                .if_true = trap_b,
                                .if_false = cont_b,
                            } });
                            block = cont_b;
                        } else {
                            return error.UnsupportedStmt;
                        }
                        current = s.next;
                        continue;
                    }

                    if (isFloatLayout(lhs_layout)) {
                        const is_f32 = lhs_layout == .f32;
                        if (s.op == .num_plus or s.op == .num_float_add) {
                            try self.func.appendInst(block, .{ .fadd = .{ .dst = dst, .lhs = lhs, .rhs = rhs, .is_f32 = is_f32 } });
                        } else if (s.op == .num_minus or s.op == .num_float_sub) {
                            try self.func.appendInst(block, .{ .fsub = .{ .dst = dst, .lhs = lhs, .rhs = rhs, .is_f32 = is_f32 } });
                        } else if (s.op == .num_times or s.op == .num_float_mul) {
                            try self.func.appendInst(block, .{ .fmul = .{ .dst = dst, .lhs = lhs, .rhs = rhs, .is_f32 = is_f32 } });
                        } else if (s.op == .num_div_by) {
                            try self.func.appendInst(block, .{ .fdiv = .{ .dst = dst, .lhs = lhs, .rhs = rhs, .is_f32 = is_f32 } });
                        } else if (s.op == .num_div_trunc_by or s.op == .num_rem_by) {
                            try self.emitCallBuiltin(block, LowLevelBuiltins.floatBinaryArith(s.op, is_f32), &.{ lhs, rhs }, &.{dst});
                        } else if (s.op == .num_is_lt) {
                            try self.func.appendInst(block, .{ .fcmp = .{ .dst = dst, .cond = .lt_s, .lhs = lhs, .rhs = rhs, .is_f32 = is_f32 } });
                        } else if (s.op == .num_is_lte) {
                            try self.func.appendInst(block, .{ .fcmp = .{ .dst = dst, .cond = .le_s, .lhs = lhs, .rhs = rhs, .is_f32 = is_f32 } });
                        } else if (s.op == .num_is_gt) {
                            try self.func.appendInst(block, .{ .fcmp = .{ .dst = dst, .cond = .gt_s, .lhs = lhs, .rhs = rhs, .is_f32 = is_f32 } });
                        } else if (s.op == .num_is_gte) {
                            try self.func.appendInst(block, .{ .fcmp = .{ .dst = dst, .cond = .ge_s, .lhs = lhs, .rhs = rhs, .is_f32 = is_f32 } });
                        } else if (s.op == .num_is_eq) {
                            try self.func.appendInst(block, .{ .fcmp = .{ .dst = dst, .cond = .eq, .lhs = lhs, .rhs = rhs, .is_f32 = is_f32 } });
                        } else if (s.op == .compare) {
                            const eq_vr = self.func.newVReg();
                            const lt_vr = self.func.newVReg();
                            const eq_sh = self.func.newVReg();
                            try self.func.appendInst(block, .{ .fcmp = .{ .dst = eq_vr, .cond = .eq, .lhs = lhs, .rhs = rhs, .is_f32 = is_f32 } });
                            try self.func.appendInst(block, .{ .fcmp = .{ .dst = lt_vr, .cond = .lt_s, .lhs = lhs, .rhs = rhs, .is_f32 = is_f32 } });
                            try self.func.appendInst(block, .{ .shl_imm = .{ .dst = eq_sh, .lhs = eq_vr, .shift = 1 } });
                            try self.func.appendInst(block, .{ .add_wrap = .{ .dst = dst, .lhs = eq_sh, .rhs = lt_vr } });
                        } else if (s.op == .num_pow) {
                            try self.emitCallBuiltin(block, LowLevelBuiltins.floatPow(is_f32), &.{ lhs, rhs }, &.{dst});
                        } else if (s.op == .num_atan2) {
                            try self.emitCallBuiltin(block, LowLevelBuiltins.floatAtan2(is_f32), &.{ lhs, rhs }, &.{dst});
                        } else if (s.op == .num_abs_diff) {
                            const diff_vr = try self.func.newFReg();
                            try self.func.appendInst(block, .{ .fsub = .{ .dst = diff_vr, .lhs = lhs, .rhs = rhs, .is_f32 = is_f32 } });
                            try self.func.appendInst(block, .{ .fabs = .{ .dst = dst, .src = diff_vr, .is_f32 = is_f32 } });
                        } else {
                            return error.UnsupportedStmt;
                        }
                        current = s.next;
                        continue;
                    }

                    const signed = isSignedLayout(lhs_layout);
                    const bits = self.intBitsOf(lhs_layout);

                    // Fuse overflow-predicate + Bool switch + wrapping op into a hardware trap
                    // ONLY when the overflow arm immediately crashes/traps with a literal message.
                    if (self.findCrashOnOverflowFusion(current)) |crash_fused| {
                        const fused = crash_fused.fused;
                        const trap_b = try self.getOrCreateTrapBlock(crash_fused.msg);
                        const res_vr = try self.getOrCreateVReg(fused.result_target);
                        const entry = CheckedArithmetic.classify(s.op).?;
                        try self.func.appendInst(block, .{ .const_i64 = .{ .dst = dst, .value = 0 } });
                        if (bits < 64) {
                            switch (entry.operation) {
                                .add => {
                                    const tmp = self.func.newVReg();
                                    try self.func.appendInst(block, .{ .add_wrap = .{ .dst = tmp, .lhs = lhs, .rhs = rhs } });
                                    try self.func.appendInst(block, .{ .check_narrow = .{ .dst = res_vr, .src = tmp, .bits = bits, .is_signed = signed, .trap_block = trap_b } });
                                },
                                .sub => {
                                    if (!signed) {
                                        try self.func.appendInst(block, .{ .usub_trap = .{ .dst = res_vr, .lhs = lhs, .rhs = rhs, .trap_block = trap_b } });
                                    } else {
                                        const tmp = self.func.newVReg();
                                        try self.func.appendInst(block, .{ .sub_wrap = .{ .dst = tmp, .lhs = lhs, .rhs = rhs } });
                                        try self.func.appendInst(block, .{ .check_narrow = .{ .dst = res_vr, .src = tmp, .bits = bits, .is_signed = true, .trap_block = trap_b } });
                                    }
                                },
                                .mul => {
                                    const tmp = self.func.newVReg();
                                    try self.func.appendInst(block, .{ .mul_wrap = .{ .dst = tmp, .lhs = lhs, .rhs = rhs } });
                                    try self.func.appendInst(block, .{ .check_narrow = .{ .dst = res_vr, .src = tmp, .bits = bits, .is_signed = signed, .trap_block = trap_b } });
                                },
                            }
                        } else {
                            switch (entry.operation) {
                                .add => try self.func.appendInst(block, if (signed)
                                    .{ .sadd_trap = .{ .dst = res_vr, .lhs = lhs, .rhs = rhs, .trap_block = trap_b } }
                                else
                                    .{ .uadd_trap = .{ .dst = res_vr, .lhs = lhs, .rhs = rhs, .trap_block = trap_b } }),
                                .sub => try self.func.appendInst(block, if (signed)
                                    .{ .ssub_trap = .{ .dst = res_vr, .lhs = lhs, .rhs = rhs, .trap_block = trap_b } }
                                else
                                    .{ .usub_trap = .{ .dst = res_vr, .lhs = lhs, .rhs = rhs, .trap_block = trap_b } }),
                                .mul => try self.func.appendInst(block, if (signed)
                                    .{ .smul_trap = .{ .dst = res_vr, .lhs = lhs, .rhs = rhs, .trap_block = trap_b } }
                                else
                                    .{ .umul_trap = .{ .dst = res_vr, .lhs = lhs, .rhs = rhs, .trap_block = trap_b } }),
                            }
                        }
                        const consumer_stmt = self.store.getCFStmtImmediate(fused.consumer_stmt).assign_low_level;
                        current = consumer_stmt.next;
                        continue;
                    }

                    // Fuse overflow-predicate + Bool switch + wrapping op when the overflow arm
                    // is a general CFG block (e.g. cold drain + crash, saturating arithmetic):
                    // computes the wrapping result once, branches to a cold `ov_blk` on overflow,
                    // and reuses the result in `ok_blk` without recomputing the arithmetic.
                    if (self.findBranchOverflowFusion(current)) |br_fused| {
                        const fused = br_fused.fused;
                        const entry = CheckedArithmetic.classify(s.op).?;
                        const ov_blk = try self.func.newBlock(true);
                        const ok_blk = try self.func.newBlock(false);

                        const tmp = self.func.newVReg();
                        switch (entry.operation) {
                            .add => try self.func.appendInst(block, .{ .add_wrap = .{ .dst = tmp, .lhs = lhs, .rhs = rhs } }),
                            .sub => try self.func.appendInst(block, .{ .sub_wrap = .{ .dst = tmp, .lhs = lhs, .rhs = rhs } }),
                            .mul => try self.func.appendInst(block, .{ .mul_wrap = .{ .dst = tmp, .lhs = lhs, .rhs = rhs } }),
                        }

                        var ok_val = tmp;
                        if (bits < 64) {
                            const norm = self.func.newVReg();
                            try self.normalizeNarrowValue(block, norm, tmp, lhs_layout);
                            ok_val = norm;
                            self.func.setTerm(block, .{ .branch_cmp = .{
                                .cond = .ne,
                                .lhs = norm,
                                .rhs = tmp,
                                .if_true = ov_blk,
                                .if_false = ok_blk,
                            } });
                        } else {
                            switch (entry.operation) {
                                .add => if (!signed) {
                                    self.func.setTerm(block, .{ .branch_cmp = .{
                                        .cond = .lt_u,
                                        .lhs = tmp,
                                        .rhs = lhs,
                                        .if_true = ov_blk,
                                        .if_false = ok_blk,
                                    } });
                                } else {
                                    const x1 = self.func.newVReg();
                                    const x2 = self.func.newVReg();
                                    const both = self.func.newVReg();
                                    try self.func.appendInst(block, .{ .bit_xor = .{ .dst = x1, .lhs = lhs, .rhs = tmp } });
                                    try self.func.appendInst(block, .{ .bit_xor = .{ .dst = x2, .lhs = rhs, .rhs = tmp } });
                                    try self.func.appendInst(block, .{ .bit_and = .{ .dst = both, .lhs = x1, .rhs = x2 } });
                                    self.func.setTerm(block, .{ .branch_bit = .{
                                        .lhs = both,
                                        .bit = 63,
                                        .if_set = ov_blk,
                                        .if_clear = ok_blk,
                                    } });
                                },
                                .sub => if (!signed) {
                                    self.func.setTerm(block, .{ .branch_cmp = .{
                                        .cond = .lt_u,
                                        .lhs = lhs,
                                        .rhs = rhs,
                                        .if_true = ov_blk,
                                        .if_false = ok_blk,
                                    } });
                                } else {
                                    const x1 = self.func.newVReg();
                                    const x2 = self.func.newVReg();
                                    const both = self.func.newVReg();
                                    try self.func.appendInst(block, .{ .bit_xor = .{ .dst = x1, .lhs = lhs, .rhs = rhs } });
                                    try self.func.appendInst(block, .{ .bit_xor = .{ .dst = x2, .lhs = lhs, .rhs = tmp } });
                                    try self.func.appendInst(block, .{ .bit_and = .{ .dst = both, .lhs = x1, .rhs = x2 } });
                                    self.func.setTerm(block, .{ .branch_bit = .{
                                        .lhs = both,
                                        .bit = 63,
                                        .if_set = ov_blk,
                                        .if_clear = ok_blk,
                                    } });
                                },
                                .mul => if (!signed) {
                                    const hi = self.func.newVReg();
                                    try self.func.appendInst(block, .{ .umulh = .{ .dst = hi, .lhs = lhs, .rhs = rhs } });
                                    self.func.setTerm(block, .{ .branch_cmp_imm = .{
                                        .cond = .ne,
                                        .lhs = hi,
                                        .imm = 0,
                                        .if_true = ov_blk,
                                        .if_false = ok_blk,
                                    } });
                                } else {
                                    const hi = self.func.newVReg();
                                    const sign = self.func.newVReg();
                                    try self.func.appendInst(block, .{ .smulh = .{ .dst = hi, .lhs = lhs, .rhs = rhs } });
                                    try self.func.appendInst(block, .{ .asr_imm = .{ .dst = sign, .lhs = tmp, .shift = 63 } });
                                    self.func.setTerm(block, .{ .branch_cmp = .{
                                        .cond = .ne,
                                        .lhs = hi,
                                        .rhs = sign,
                                        .if_true = ov_blk,
                                        .if_false = ok_blk,
                                    } });
                                },
                            }
                        }

                        const join_block: ?MachIR.BlockId = if (br_fused.join_stmt) |js| blk_j: {
                            const jp = self.store.getCFStmtImmediate(js).join;
                            const jb = try self.func.newBlock(false);
                            try self.join_to_block.put(self.allocator, jp.id, jb);
                            break :blk_j jb;
                        } else null;

                        try self.func.appendInst(ov_blk, .{ .const_i64 = .{ .dst = dst, .value = 1 } });
                        {
                            const prev_proven = self.proven_trap_stmt;
                            defer self.proven_trap_stmt = prev_proven;
                            if (self.findProvenOverflowTrapStmt(br_fused.ov_arm, entry.operation, lhs_local, rhs_local)) |pt| {
                                const default_msg = switch (entry.operation) {
                                    .add => "Integer addition overflowed!",
                                    .sub => "Integer subtraction overflowed!",
                                    .mul => "Integer multiplication overflowed!",
                                };
                                const msg = CheckedArithmetic.overflowMessageForLayout(pt.op, lhs_layout) orelse
                                    CheckedArithmetic.overflowMessage(pt.op) orelse default_msg;
                                const trap_b = try self.getOrCreateTrapBlock(msg);
                                self.proven_trap_stmt = .{ .stmt = pt.stmt, .trap_block = trap_b };
                            } else {
                                self.proven_trap_stmt = null;
                            }
                            try self.lowerChain(ov_blk, br_fused.ov_arm, false);
                        }

                        try self.func.appendInst(ok_blk, .{ .const_i64 = .{ .dst = dst, .value = 0 } });
                        var alias_cur = br_fused.false_arm;
                        while (alias_cur != fused.consumer_stmt) {
                            const aref = self.store.getCFStmtImmediate(alias_cur).assign_ref;
                            const src_vr = try self.getOrCreateVReg(aref.op.source);
                            const tgt_vr = try self.getOrCreateVReg(aref.target);
                            try self.func.appendInst(ok_blk, .{ .mov = .{ .dst = tgt_vr, .src = src_vr } });
                            alias_cur = aref.next;
                        }
                        const res_vr = try self.getOrCreateVReg(fused.result_target);
                        try self.func.appendInst(ok_blk, .{ .mov = .{ .dst = res_vr, .src = ok_val } });
                        const consumer_stmt = self.store.getCFStmtImmediate(fused.consumer_stmt).assign_low_level;
                        if (br_fused.join_stmt) |js| {
                            try self.lowerChain(ok_blk, consumer_stmt.next, false);
                            const jp = self.store.getCFStmtImmediate(js).join;
                            try self.lowerChain(join_block.?, jp.body, true);
                            return;
                        }
                        block_extracts.clearRetainingCapacity();
                        block = ok_blk;
                        current = consumer_stmt.next;
                        continue;
                    }

                    if (s.op == .num_int_add_proven_cannot_overflow) {
                        try self.func.appendInst(block, .{ .add_wrap = .{ .dst = dst, .lhs = lhs, .rhs = rhs } });
                    } else if (s.op == .num_int_add_wrap) {
                        if (bits < 64) {
                            const tmp = self.func.newVReg();
                            try self.func.appendInst(block, .{ .add_wrap = .{ .dst = tmp, .lhs = lhs, .rhs = rhs } });
                            try self.normalizeNarrowValue(block, dst, tmp, lhs_layout);
                        } else {
                            try self.func.appendInst(block, .{ .add_wrap = .{ .dst = dst, .lhs = lhs, .rhs = rhs } });
                        }
                    } else if (s.op == .num_int_sub_proven_cannot_overflow) {
                        try self.func.appendInst(block, .{ .sub_wrap = .{ .dst = dst, .lhs = lhs, .rhs = rhs } });
                    } else if (s.op == .num_int_sub_wrap) {
                        if (bits < 64) {
                            const tmp = self.func.newVReg();
                            try self.func.appendInst(block, .{ .sub_wrap = .{ .dst = tmp, .lhs = lhs, .rhs = rhs } });
                            try self.normalizeNarrowValue(block, dst, tmp, lhs_layout);
                        } else {
                            try self.func.appendInst(block, .{ .sub_wrap = .{ .dst = dst, .lhs = lhs, .rhs = rhs } });
                        }
                    } else if (s.op == .num_int_mul_proven_cannot_overflow) {
                        try self.func.appendInst(block, .{ .mul_wrap = .{ .dst = dst, .lhs = lhs, .rhs = rhs } });
                    } else if (s.op == .num_int_mul_wrap) {
                        if (bits < 64) {
                            const tmp = self.func.newVReg();
                            try self.func.appendInst(block, .{ .mul_wrap = .{ .dst = tmp, .lhs = lhs, .rhs = rhs } });
                            try self.normalizeNarrowValue(block, dst, tmp, lhs_layout);
                        } else {
                            try self.func.appendInst(block, .{ .mul_wrap = .{ .dst = dst, .lhs = lhs, .rhs = rhs } });
                        }
                    } else if (s.op == .num_int_add_crash_on_overflow or s.op == .num_plus) {
                        const msg = CheckedArithmetic.overflowMessageForLayout(s.op, lhs_layout) orelse CheckedArithmetic.overflowMessage(s.op) orelse "Integer addition overflowed!";
                        const trap_b = try self.getOrCreateTrapBlock(msg);
                        if (bits < 64) {
                            const tmp = self.func.newVReg();
                            try self.func.appendInst(block, .{ .add_wrap = .{ .dst = tmp, .lhs = lhs, .rhs = rhs } });
                            try self.func.appendInst(block, .{ .check_narrow = .{ .dst = dst, .src = tmp, .bits = bits, .is_signed = signed, .trap_block = trap_b } });
                        } else {
                            try self.func.appendInst(block, if (signed)
                                .{ .sadd_trap = .{ .dst = dst, .lhs = lhs, .rhs = rhs, .trap_block = trap_b } }
                            else
                                .{ .uadd_trap = .{ .dst = dst, .lhs = lhs, .rhs = rhs, .trap_block = trap_b } });
                        }
                    } else if (s.op == .num_int_sub_crash_on_overflow or s.op == .num_minus) {
                        const msg = CheckedArithmetic.overflowMessageForLayout(s.op, lhs_layout) orelse CheckedArithmetic.overflowMessage(s.op) orelse "Integer subtraction overflowed!";
                        const trap_b = try self.getOrCreateTrapBlock(msg);
                        if (bits < 64) {
                            if (!signed) {
                                try self.func.appendInst(block, .{ .usub_trap = .{ .dst = dst, .lhs = lhs, .rhs = rhs, .trap_block = trap_b } });
                            } else {
                                const tmp = self.func.newVReg();
                                try self.func.appendInst(block, .{ .sub_wrap = .{ .dst = tmp, .lhs = lhs, .rhs = rhs } });
                                try self.func.appendInst(block, .{ .check_narrow = .{ .dst = dst, .src = tmp, .bits = bits, .is_signed = true, .trap_block = trap_b } });
                            }
                        } else {
                            try self.func.appendInst(block, if (signed)
                                .{ .ssub_trap = .{ .dst = dst, .lhs = lhs, .rhs = rhs, .trap_block = trap_b } }
                            else
                                .{ .usub_trap = .{ .dst = dst, .lhs = lhs, .rhs = rhs, .trap_block = trap_b } });
                        }
                    } else if (s.op == .num_int_mul_crash_on_overflow or s.op == .num_times) {
                        const msg = CheckedArithmetic.overflowMessageForLayout(s.op, lhs_layout) orelse CheckedArithmetic.overflowMessage(s.op) orelse "Integer multiplication overflowed!";
                        const trap_b = try self.getOrCreateTrapBlock(msg);
                        if (bits < 64) {
                            const tmp = self.func.newVReg();
                            try self.func.appendInst(block, .{ .mul_wrap = .{ .dst = tmp, .lhs = lhs, .rhs = rhs } });
                            try self.func.appendInst(block, .{ .check_narrow = .{ .dst = dst, .src = tmp, .bits = bits, .is_signed = signed, .trap_block = trap_b } });
                        } else {
                            try self.func.appendInst(block, if (signed)
                                .{ .smul_trap = .{ .dst = dst, .lhs = lhs, .rhs = rhs, .trap_block = trap_b } }
                            else
                                .{ .umul_trap = .{ .dst = dst, .lhs = lhs, .rhs = rhs, .trap_block = trap_b } });
                        }
                    } else if (s.op == .num_int_add_overflows) {
                        const tmp = self.func.newVReg();
                        try self.func.appendInst(block, .{ .add_wrap = .{ .dst = tmp, .lhs = lhs, .rhs = rhs } });
                        if (bits < 64) {
                            const norm = self.func.newVReg();
                            try self.normalizeNarrowValue(block, norm, tmp, lhs_layout);
                            try self.func.appendInst(block, .{ .cmp = .{ .dst = dst, .cond = .ne, .lhs = norm, .rhs = tmp } });
                        } else if (!signed) {
                            try self.func.appendInst(block, .{ .cmp = .{ .dst = dst, .cond = .lt_u, .lhs = tmp, .rhs = lhs } });
                        } else {
                            const x1 = self.func.newVReg();
                            const x2 = self.func.newVReg();
                            const both = self.func.newVReg();
                            const zero = try self.emitConstI64(block, 0);
                            try self.func.appendInst(block, .{ .bit_xor = .{ .dst = x1, .lhs = lhs, .rhs = tmp } });
                            try self.func.appendInst(block, .{ .bit_xor = .{ .dst = x2, .lhs = rhs, .rhs = tmp } });
                            try self.func.appendInst(block, .{ .bit_and = .{ .dst = both, .lhs = x1, .rhs = x2 } });
                            try self.func.appendInst(block, .{ .cmp = .{ .dst = dst, .cond = .lt_s, .lhs = both, .rhs = zero } });
                        }
                    } else if (s.op == .num_int_sub_overflows) {
                        if (bits < 64) {
                            const tmp = self.func.newVReg();
                            const norm = self.func.newVReg();
                            try self.func.appendInst(block, .{ .sub_wrap = .{ .dst = tmp, .lhs = lhs, .rhs = rhs } });
                            try self.normalizeNarrowValue(block, norm, tmp, lhs_layout);
                            try self.func.appendInst(block, .{ .cmp = .{ .dst = dst, .cond = .ne, .lhs = norm, .rhs = tmp } });
                        } else if (!signed) {
                            try self.func.appendInst(block, .{ .cmp = .{ .dst = dst, .cond = .lt_u, .lhs = lhs, .rhs = rhs } });
                        } else {
                            const tmp = self.func.newVReg();
                            const x1 = self.func.newVReg();
                            const x2 = self.func.newVReg();
                            const both = self.func.newVReg();
                            const zero = try self.emitConstI64(block, 0);
                            try self.func.appendInst(block, .{ .sub_wrap = .{ .dst = tmp, .lhs = lhs, .rhs = rhs } });
                            try self.func.appendInst(block, .{ .bit_xor = .{ .dst = x1, .lhs = lhs, .rhs = rhs } });
                            try self.func.appendInst(block, .{ .bit_xor = .{ .dst = x2, .lhs = lhs, .rhs = tmp } });
                            try self.func.appendInst(block, .{ .bit_and = .{ .dst = both, .lhs = x1, .rhs = x2 } });
                            try self.func.appendInst(block, .{ .cmp = .{ .dst = dst, .cond = .lt_s, .lhs = both, .rhs = zero } });
                        }
                    } else if (s.op == .num_int_mul_overflows) {
                        if (bits < 64) {
                            const tmp = self.func.newVReg();
                            const norm = self.func.newVReg();
                            try self.func.appendInst(block, .{ .mul_wrap = .{ .dst = tmp, .lhs = lhs, .rhs = rhs } });
                            try self.normalizeNarrowValue(block, norm, tmp, lhs_layout);
                            try self.func.appendInst(block, .{ .cmp = .{ .dst = dst, .cond = .ne, .lhs = norm, .rhs = tmp } });
                        } else if (!signed) {
                            const hi = self.func.newVReg();
                            try self.func.appendInst(block, .{ .umulh = .{ .dst = hi, .lhs = lhs, .rhs = rhs } });
                            try self.func.appendInst(block, .{ .cmp_imm = .{ .dst = dst, .cond = .ne, .lhs = hi, .imm = 0 } });
                        } else {
                            const tmp = self.func.newVReg();
                            const hi = self.func.newVReg();
                            const sign = self.func.newVReg();
                            try self.func.appendInst(block, .{ .mul_wrap = .{ .dst = tmp, .lhs = lhs, .rhs = rhs } });
                            try self.func.appendInst(block, .{ .smulh = .{ .dst = hi, .lhs = lhs, .rhs = rhs } });
                            try self.func.appendInst(block, .{ .asr_imm = .{ .dst = sign, .lhs = tmp, .shift = 63 } });
                            try self.func.appendInst(block, .{ .cmp = .{ .dst = dst, .cond = .ne, .lhs = hi, .rhs = sign } });
                        }
                    } else if (s.op == .num_div_by or s.op == .num_div_by_checked or s.op == .num_div_trunc_by or s.op == .num_div_trunc_by_checked) {
                        const z_msg = CheckedArithmetic.zeroDenominatorMessage(s.op, lhs_layout) orelse "Integer division by 0!";
                        const zero_trap = try self.getOrCreateTrapBlock(z_msg);
                        if (signed) {
                            const ov_msg = CheckedArithmetic.overflowMessageForLayout(s.op, lhs_layout) orelse CheckedArithmetic.overflowMessage(s.op) orelse "Integer division overflowed!";
                            const ov_trap = try self.getOrCreateTrapBlock(ov_msg);
                            if (bits < 64) {
                                const q = self.func.newVReg();
                                try self.func.appendInst(block, .{ .sdiv_trap = .{
                                    .dst = q,
                                    .lhs = lhs,
                                    .rhs = rhs,
                                    .zero_trap = zero_trap,
                                    .overflow_trap = ov_trap,
                                } });
                                try self.func.appendInst(block, .{ .check_narrow = .{ .dst = dst, .src = q, .bits = bits, .is_signed = true, .trap_block = ov_trap } });
                            } else {
                                try self.func.appendInst(block, .{ .sdiv_trap = .{
                                    .dst = dst,
                                    .lhs = lhs,
                                    .rhs = rhs,
                                    .zero_trap = zero_trap,
                                    .overflow_trap = ov_trap,
                                } });
                            }
                        } else {
                            try self.func.appendInst(block, .{ .udiv_trap = .{
                                .dst = dst,
                                .lhs = lhs,
                                .rhs = rhs,
                                .trap_block = zero_trap,
                            } });
                        }
                    } else if (s.op == .num_rem_by or s.op == .num_rem_by_checked) {
                        const z_msg = CheckedArithmetic.zeroDenominatorMessage(s.op, lhs_layout) orelse "Integer remainder by 0!";
                        const zero_trap = try self.getOrCreateTrapBlock(z_msg);
                        try self.func.appendInst(block, if (signed)
                            .{ .srem_trap = .{ .dst = dst, .lhs = lhs, .rhs = rhs, .trap_block = zero_trap } }
                        else
                            .{ .urem_trap = .{ .dst = dst, .lhs = lhs, .rhs = rhs, .trap_block = zero_trap } });
                    } else if (s.op == .num_bitwise_and) {
                        try self.func.appendInst(block, .{ .bit_and = .{ .dst = dst, .lhs = lhs, .rhs = rhs } });
                    } else if (s.op == .num_bitwise_or) {
                        try self.func.appendInst(block, .{ .bit_or = .{ .dst = dst, .lhs = lhs, .rhs = rhs } });
                    } else if (s.op == .num_bitwise_xor) {
                        try self.func.appendInst(block, .{ .bit_xor = .{ .dst = dst, .lhs = lhs, .rhs = rhs } });
                    } else if (s.op == .num_shift_left_by) {
                        if (bits < 64) {
                            const mask_vr = self.func.newVReg();
                            const cnt_vr = self.func.newVReg();
                            const tmp = self.func.newVReg();
                            try self.func.appendInst(block, .{ .const_i64 = .{ .dst = mask_vr, .value = @as(i64, bits - 1) } });
                            try self.func.appendInst(block, .{ .bit_and = .{ .dst = cnt_vr, .lhs = rhs, .rhs = mask_vr } });
                            try self.func.appendInst(block, .{ .shl = .{ .dst = tmp, .lhs = lhs, .rhs = cnt_vr } });
                            try self.normalizeNarrowValue(block, dst, tmp, lhs_layout);
                        } else {
                            try self.func.appendInst(block, .{ .shl = .{ .dst = dst, .lhs = lhs, .rhs = rhs } });
                        }
                    } else if (s.op == .num_shift_right_by) {
                        var shift_rhs = rhs;
                        if (bits < 64) {
                            const mask_vr = self.func.newVReg();
                            shift_rhs = self.func.newVReg();
                            try self.func.appendInst(block, .{ .const_i64 = .{ .dst = mask_vr, .value = @as(i64, bits - 1) } });
                            try self.func.appendInst(block, .{ .bit_and = .{ .dst = shift_rhs, .lhs = rhs, .rhs = mask_vr } });
                        }
                        try self.func.appendInst(block, if (signed)
                            .{ .asr = .{ .dst = dst, .lhs = lhs, .rhs = shift_rhs } }
                        else
                            .{ .lsr = .{ .dst = dst, .lhs = lhs, .rhs = shift_rhs } });
                    } else if (s.op == .num_shift_right_zf_by) {
                        if (bits < 64) {
                            const mask_vr = self.func.newVReg();
                            const cnt_vr = self.func.newVReg();
                            try self.func.appendInst(block, .{ .const_i64 = .{ .dst = mask_vr, .value = @as(i64, bits - 1) } });
                            try self.func.appendInst(block, .{ .bit_and = .{ .dst = cnt_vr, .lhs = rhs, .rhs = mask_vr } });
                            if (signed) {
                                const u_lhs = self.func.newVReg();
                                const tmp = self.func.newVReg();
                                try self.func.appendInst(block, .{ .zext = .{ .dst = u_lhs, .src = lhs, .from_bits = bits } });
                                try self.func.appendInst(block, .{ .lsr = .{ .dst = tmp, .lhs = u_lhs, .rhs = cnt_vr } });
                                try self.func.appendInst(block, .{ .sext = .{ .dst = dst, .src = tmp, .from_bits = bits } });
                            } else {
                                try self.func.appendInst(block, .{ .lsr = .{ .dst = dst, .lhs = lhs, .rhs = cnt_vr } });
                            }
                        } else {
                            try self.func.appendInst(block, .{ .lsr = .{ .dst = dst, .lhs = lhs, .rhs = rhs } });
                        }
                    } else if (s.op == .num_is_lt) {
                        try self.func.appendInst(block, .{ .cmp = .{ .dst = dst, .cond = if (signed) .lt_s else .lt_u, .lhs = lhs, .rhs = rhs } });
                    } else if (s.op == .num_is_lte) {
                        try self.func.appendInst(block, .{ .cmp = .{ .dst = dst, .cond = if (signed) .le_s else .le_u, .lhs = lhs, .rhs = rhs } });
                    } else if (s.op == .num_is_gt) {
                        try self.func.appendInst(block, .{ .cmp = .{ .dst = dst, .cond = if (signed) .gt_s else .gt_u, .lhs = lhs, .rhs = rhs } });
                    } else if (s.op == .num_is_gte) {
                        try self.func.appendInst(block, .{ .cmp = .{ .dst = dst, .cond = if (signed) .ge_s else .ge_u, .lhs = lhs, .rhs = rhs } });
                    } else if (s.op == .num_is_eq) {
                        try self.func.appendInst(block, .{ .cmp = .{ .dst = dst, .cond = .eq, .lhs = lhs, .rhs = rhs } });
                    } else if (s.op == .compare) {
                        const eq_vr = self.func.newVReg();
                        const lt_vr = self.func.newVReg();
                        const eq_sh = self.func.newVReg();
                        try self.func.appendInst(block, .{ .cmp = .{ .dst = eq_vr, .cond = .eq, .lhs = lhs, .rhs = rhs } });
                        try self.func.appendInst(block, .{ .cmp = .{ .dst = lt_vr, .cond = if (signed) .lt_s else .lt_u, .lhs = lhs, .rhs = rhs } });
                        try self.func.appendInst(block, .{ .shl_imm = .{ .dst = eq_sh, .lhs = eq_vr, .shift = 1 } });
                        try self.func.appendInst(block, .{ .add_wrap = .{ .dst = dst, .lhs = eq_sh, .rhs = lt_vr } });
                    } else if (s.op == .num_abs_diff) {
                        const d1 = self.func.newVReg();
                        const d2 = self.func.newVReg();
                        try self.func.appendInst(block, .{ .sub_wrap = .{ .dst = d1, .lhs = lhs, .rhs = rhs } });
                        try self.func.appendInst(block, .{ .sub_wrap = .{ .dst = d2, .lhs = rhs, .rhs = lhs } });
                        try self.func.appendInst(block, .{ .select = .{
                            .dst = dst,
                            .cond = if (signed) .ge_s else .ge_u,
                            .lhs = lhs,
                            .rhs = rhs,
                            .true_val = d1,
                            .false_val = d2,
                        } });
                    } else if (s.op == .num_mod_by or s.op == .num_mod_by_checked) {
                        const z_msg = CheckedArithmetic.zeroDenominatorMessage(s.op, lhs_layout) orelse "Division by zero!";
                        const zero_trap = try self.getOrCreateTrapBlock(z_msg);
                        if (!signed) {
                            try self.func.appendInst(block, .{ .urem_trap = .{ .dst = dst, .lhs = lhs, .rhs = rhs, .trap_block = zero_trap } });
                        } else {
                            const rem_vr = self.func.newVReg();
                            const xr_vr = self.func.newVReg();
                            const sum_vr = self.func.newVReg();
                            const adj_vr = self.func.newVReg();
                            try self.func.appendInst(block, .{ .srem_trap = .{ .dst = rem_vr, .lhs = lhs, .rhs = rhs, .trap_block = zero_trap } });
                            try self.func.appendInst(block, .{ .bit_xor = .{ .dst = xr_vr, .lhs = rem_vr, .rhs = rhs } });
                            try self.func.appendInst(block, .{ .add_wrap = .{ .dst = sum_vr, .lhs = rem_vr, .rhs = rhs } });
                            try self.func.appendInst(block, .{ .select_imm = .{
                                .dst = adj_vr,
                                .cond = .lt_s,
                                .lhs = xr_vr,
                                .imm = 0,
                                .true_val = sum_vr,
                                .false_val = rem_vr,
                            } });
                            try self.func.appendInst(block, .{ .select_imm = .{
                                .dst = dst,
                                .cond = .ne,
                                .lhs = rem_vr,
                                .imm = 0,
                                .true_val = adj_vr,
                                .false_val = rem_vr,
                            } });
                        }
                    } else {
                        return error.UnsupportedStmt;
                    }
                    current = s.next;
                },
                .assign_call => |s| {
                    const extra = self.store.stmtRowOrDefault(s.extra);
                    const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                    const callee = self.store.getProcSpec(s.proc);
                    const callee_ret_layout = self.runtimeLayout(callee.ret_layout);
                    const ret_size = self.layoutByteSize(callee_ret_layout);
                    const use_sret = ret_size > self.max_in_reg_ret_bytes;
                    const args = self.store.getLocalSpan(s.args);
                    const callee_params = self.store.getLocalSpan(callee.args);
                    if (args.len != callee_params.len) return error.UnsupportedStmt;
                    const takes_pending = callee.takesPendingCell();
                    const takes_arena = self.store.procArenaInfo(s.proc).takes_caller_arena;
                    std.debug.assert(extra.pass_arena == takes_arena);
                    const total_args = args.len + @intFromBool(takes_pending) + @intFromBool(takes_arena);

                    const arg_layouts = try self.allocator.alloc(layout_mod.Idx, total_args);
                    defer self.allocator.free(arg_layouts);
                    const pass_by_ptr = try self.allocator.alloc(bool, total_args);
                    defer self.allocator.free(pass_by_ptr);
                    for (0..args.len) |i| {
                        arg_layouts[i] = self.runtimeLayout(self.store.getLocal(GuardedList.at(callee_params, i)).layout_idx);
                    }
                    if (takes_pending) {
                        arg_layouts[args.len] = .opaque_ptr;
                    }
                    if (takes_arena) {
                        arg_layouts[args.len + @intFromBool(takes_pending)] = .opaque_ptr;
                    }

                    const initial_reg_idx: u8 = if (use_sret) 1 else 0;
                    const arg_block = self.computeCallAbiPlan(arg_layouts, initial_reg_idx, pass_by_ptr);

                    if (extra.frame_call != .ordinary) {
                        // Frame-replacing tail call in the internal Roc ABI.
                        var tc_args: [8]MachIR.VReg = @splat(.none);
                        var tc_arg_count: u8 = 0;
                        if (use_sret) {
                            tc_args[0] = self.sret_ptr_vr orelse return error.UnsupportedStmt;
                            tc_arg_count = 1;
                        }
                        const copy_bytes: u32 = arg_block.words_bytes + arg_block.pointees_bytes;
                        const staging_slot_off: u32 = if (copy_bytes > 0) try self.func.allocStackSlot(copy_bytes, 16) else 0;
                        const staging_ptr: ?MachIR.VReg = if (copy_bytes > 0) blk_st: {
                            const sp = self.func.newVReg();
                            try self.func.appendInst(block, .{ .stack_addr = .{ .dst = sp, .slot_offset = staging_slot_off } });
                            break :blk_st sp;
                        } else null;
                        const delta: i32 = @as(i32, @intCast(self.func.callee_arg_pop_bytes)) - @as(i32, @intCast(arg_block.total_bytes));
                        var word_off: u32 = 0;
                        var pointee_off: u32 = arg_block.words_bytes;

                        for (0..total_args) |i| {
                            const is_hidden_pending = takes_pending and i == args.len;
                            const is_hidden_arena = takes_arena and i == args.len + @intFromBool(takes_pending);
                            if (is_hidden_pending or is_hidden_arena) {
                                const p_vr = (if (is_hidden_pending) self.pending_cell_vr else self.arena_ptr_vr) orelse return error.UnsupportedStmt;
                                if (tc_arg_count < self.max_reg_args) {
                                    tc_args[tc_arg_count] = p_vr;
                                    tc_arg_count += 1;
                                } else {
                                    try self.func.appendInst(block, .{ .store_mem = .{
                                        .base = staging_ptr.?,
                                        .offset_bytes = @intCast(word_off),
                                        .value = p_vr,
                                        .kind = .u64,
                                    } });
                                    word_off += 8;
                                    tc_arg_count = self.max_reg_args;
                                }
                                continue;
                            }
                            const arg_local = GuardedList.at(args, i);
                            const arg_layout = arg_layouts[i];
                            const nr = self.paramRegCount(arg_layout);
                            if (nr == 0) continue;
                            if (pass_by_ptr[i]) {
                                const src_ptr = try self.materializeLocalAddr(block, arg_local, arg_layout);
                                const sz = self.layoutByteSize(arg_layout);
                                const dst_pt = try self.emitPtrOffset(block, staging_ptr.?, @intCast(pointee_off));
                                try self.emitByteCopy(block, dst_pt, src_ptr, sz);
                                const callee_pt_addr = self.func.newVReg();
                                try self.func.appendInst(block, .{ .caller_arg_addr = .{
                                    .dst = callee_pt_addr,
                                    .byte_offset = delta + @as(i32, @intCast(pointee_off)),
                                } });
                                if (tc_arg_count < self.max_reg_args) {
                                    tc_args[tc_arg_count] = callee_pt_addr;
                                    tc_arg_count += 1;
                                } else {
                                    try self.func.appendInst(block, .{ .store_mem = .{
                                        .base = staging_ptr.?,
                                        .offset_bytes = @intCast(word_off),
                                        .value = callee_pt_addr,
                                        .kind = .u64,
                                    } });
                                    word_off += 8;
                                }
                                pointee_off += self.pointeeBlockBytes(arg_layout);
                                continue;
                            }
                            if (self.align_128bit_params and is128BitLayout(arg_layout) and tc_arg_count < self.max_reg_args and (tc_arg_count % 2) != 0) {
                                tc_args[tc_arg_count] = try self.emitConstI64(block, 0);
                                tc_arg_count += 1;
                            }
                            if (tc_arg_count + nr <= self.max_reg_args) {
                                const arg_vr = try self.getOrCreateVReg(arg_local);
                                if (self.isAggregateLayout(arg_layout)) {
                                    const num_words = (self.layoutByteSize(arg_layout) + 7) / 8;
                                    for (0..num_words) |w| {
                                        const w_vr = self.func.newVReg();
                                        try self.func.appendInst(block, .{ .load_mem = .{
                                            .dst = w_vr,
                                            .base = arg_vr,
                                            .offset_bytes = @intCast(w * 8),
                                            .kind = .u64,
                                        } });
                                        tc_args[tc_arg_count] = w_vr;
                                        tc_arg_count += 1;
                                    }
                                } else if (is128BitLayout(arg_layout)) {
                                    tc_args[tc_arg_count] = arg_vr;
                                    tc_args[tc_arg_count + 1] = try self.getOrCreateVRegHi(arg_local);
                                    tc_arg_count += 2;
                                } else if (self.isVectorLayout(arg_layout)) {
                                    const vlo = self.func.newVReg();
                                    const vhi = self.func.newVReg();
                                    try self.func.appendInst(block, .{ .vto_u128 = .{ .dst_lo = vlo, .dst_hi = vhi, .src = arg_vr } });
                                    tc_args[tc_arg_count] = vlo;
                                    tc_args[tc_arg_count + 1] = vhi;
                                    tc_arg_count += 2;
                                } else {
                                    tc_args[tc_arg_count] = arg_vr;
                                    tc_arg_count += 1;
                                }
                            } else {
                                std.debug.assert(nr == 1);
                                const arg_vr = try self.getOrCreateVReg(arg_local);
                                const word_val: MachIR.VReg = if (self.isAggregateLayout(arg_layout)) blk_ld: {
                                    const w_vr = self.func.newVReg();
                                    try self.func.appendInst(block, .{ .load_mem = .{ .dst = w_vr, .base = arg_vr, .offset_bytes = 0, .kind = .u64 } });
                                    break :blk_ld w_vr;
                                } else if (isFloatLayout(arg_layout)) blk_fb: {
                                    const b_vr = self.func.newVReg();
                                    try self.func.appendInst(block, .{ .float_to_bits = .{ .dst = b_vr, .src = arg_vr, .is_f32 = arg_layout == .f32 } });
                                    break :blk_fb b_vr;
                                } else arg_vr;
                                try self.func.appendInst(block, .{ .store_mem = .{
                                    .base = staging_ptr.?,
                                    .offset_bytes = @intCast(word_off),
                                    .value = word_val,
                                    .kind = .u64,
                                } });
                                word_off += 8;
                                tc_arg_count = self.max_reg_args;
                            }
                        }

                        self.func.setTerm(block, .{ .tail_call = .{
                            .target_symbol_id = @backingInt(s.proc),
                            .is_self_call = self.current_proc_id != null and self.current_proc_id.? == s.proc,
                            .args = tc_args,
                            .arg_count = tc_arg_count,
                            .callee_arg_block_bytes = arg_block.total_bytes,
                            .staging_slot_offset = staging_slot_off,
                            .copy_bytes = copy_bytes,
                        } });
                        return;
                    }

                    const stack_words_count: u16 = @intCast(arg_block.words_bytes / 8);
                    const stack_args_slot_off: u32 = if (arg_block.words_bytes > 0) try self.func.allocStackSlot(arg_block.words_bytes, 8) else 0;
                    const stack_args_ptr: ?MachIR.VReg = if (arg_block.words_bytes > 0) blk_sa: {
                        const sp = self.func.newVReg();
                        try self.func.appendInst(block, .{ .stack_addr = .{ .dst = sp, .slot_offset = stack_args_slot_off } });
                        break :blk_sa sp;
                    } else null;

                    var call_inst = MachIR.Inst{ .call_direct = .{
                        .target_symbol_id = @backingInt(s.proc),
                        .is_internal_roc_abi = true,
                        .arg_count = 0,
                        .ret_count = 0,
                        .callee_arg_block_bytes = arg_block.total_bytes,
                        .stack_args_slot_offset = stack_args_slot_off,
                        .stack_args_word_count = stack_words_count,
                    } };

                    var sret_staged_ptr: ?MachIR.VReg = null;
                    if (use_sret) {
                        const dd = if (!extra.drive.canDriveHere()) self.direct_dest.get(s.target) else null;
                        var sret_aliases_arg = false;
                        if (dd == null) {
                            for (0..args.len) |i| {
                                if (self.aliasRoot(GuardedList.at(args, i)) == s.target) {
                                    sret_aliases_arg = true;
                                    break;
                                }
                            }
                        }
                        if (dd) |dest| {
                            if (!self.direct_sret_locals.contains(dest.root)) {
                                invalidateBlockLocal(&block_extracts, dest.root);
                            }
                            call_inst.call_direct.args[0] = try self.emitDirectDestPtr(block, dest);
                        } else if (sret_aliases_arg) {
                            // `s.target` is also passed as an argument to this call: stage `sret` in a
                            // disjoint scratch slot and copy into `s.target` after the call so the
                            // callee's read-only by-ptr parameter never aliases its `sret` output.
                            const tmp_slot = try self.func.allocStackSlot(@max((ret_size + 7) & ~@as(u32, 7), 8), 16);
                            const tmp_ptr = self.func.newVReg();
                            try self.func.appendInst(block, .{ .stack_addr = .{ .dst = tmp_ptr, .slot_offset = tmp_slot } });
                            call_inst.call_direct.args[0] = tmp_ptr;
                            sret_staged_ptr = tmp_ptr;
                        } else {
                            const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                            call_inst.call_direct.args[0] = dst_ptr;
                        }
                        call_inst.call_direct.arg_count = 1;
                    }

                    var stack_word_off: u32 = 0;
                    for (0..total_args) |i| {
                        const is_hidden_pending = takes_pending and i == args.len;
                        const is_hidden_arena = takes_arena and i == args.len + @intFromBool(takes_pending);
                        if (is_hidden_pending or is_hidden_arena) {
                            const p_vr = (if (is_hidden_pending) self.pending_cell_vr else self.arena_ptr_vr) orelse return error.UnsupportedStmt;
                            if (call_inst.call_direct.arg_count < self.max_reg_args) {
                                call_inst.call_direct.args[call_inst.call_direct.arg_count] = p_vr;
                                call_inst.call_direct.arg_count += 1;
                            } else {
                                try self.func.appendInst(block, .{ .store_mem = .{
                                    .base = stack_args_ptr.?,
                                    .offset_bytes = @intCast(stack_word_off),
                                    .value = p_vr,
                                    .kind = .u64,
                                } });
                                stack_word_off += 8;
                                call_inst.call_direct.arg_count = self.max_reg_args;
                            }
                            continue;
                        }
                        const arg_local = GuardedList.at(args, i);
                        const arg_layout = arg_layouts[i];
                        const nr = self.paramRegCount(arg_layout);
                        if (nr == 0) continue;
                        if (pass_by_ptr[i]) {
                            const ptr_vr = try self.materializeLocalAddr(block, arg_local, arg_layout);
                            if (call_inst.call_direct.arg_count < self.max_reg_args) {
                                call_inst.call_direct.args[call_inst.call_direct.arg_count] = ptr_vr;
                                call_inst.call_direct.arg_count += 1;
                            } else {
                                try self.func.appendInst(block, .{ .store_mem = .{
                                    .base = stack_args_ptr.?,
                                    .offset_bytes = @intCast(stack_word_off),
                                    .value = ptr_vr,
                                    .kind = .u64,
                                } });
                                stack_word_off += 8;
                            }
                            continue;
                        }
                        if (self.align_128bit_params and is128BitLayout(arg_layout) and call_inst.call_direct.arg_count < self.max_reg_args and (call_inst.call_direct.arg_count % 2) != 0) {
                            call_inst.call_direct.args[call_inst.call_direct.arg_count] = try self.emitConstI64(block, 0);
                            call_inst.call_direct.arg_count += 1;
                        }
                        if (call_inst.call_direct.arg_count + nr <= self.max_reg_args) {
                            const arg_vr = try self.getOrCreateVReg(arg_local);
                            if (self.isAggregateLayout(arg_layout)) {
                                const num_words = (self.layoutByteSize(arg_layout) + 7) / 8;
                                for (0..num_words) |w| {
                                    const w_vr = self.func.newVReg();
                                    try self.func.appendInst(block, .{ .load_mem = .{
                                        .dst = w_vr,
                                        .base = arg_vr,
                                        .offset_bytes = @intCast(w * 8),
                                        .kind = .u64,
                                    } });
                                    call_inst.call_direct.args[call_inst.call_direct.arg_count] = w_vr;
                                    call_inst.call_direct.arg_count += 1;
                                }
                            } else if (is128BitLayout(arg_layout)) {
                                call_inst.call_direct.args[call_inst.call_direct.arg_count] = arg_vr;
                                call_inst.call_direct.args[call_inst.call_direct.arg_count + 1] = try self.getOrCreateVRegHi(arg_local);
                                call_inst.call_direct.arg_count += 2;
                            } else if (self.isVectorLayout(arg_layout)) {
                                const vlo = self.func.newVReg();
                                const vhi = self.func.newVReg();
                                try self.func.appendInst(block, .{ .vto_u128 = .{ .dst_lo = vlo, .dst_hi = vhi, .src = arg_vr } });
                                call_inst.call_direct.args[call_inst.call_direct.arg_count] = vlo;
                                call_inst.call_direct.args[call_inst.call_direct.arg_count + 1] = vhi;
                                call_inst.call_direct.arg_count += 2;
                            } else {
                                call_inst.call_direct.args[call_inst.call_direct.arg_count] = arg_vr;
                                call_inst.call_direct.arg_count += 1;
                            }
                        } else {
                            std.debug.assert(nr == 1);
                            const arg_vr = try self.getOrCreateVReg(arg_local);
                            const word_val: MachIR.VReg = if (self.isAggregateLayout(arg_layout)) blk_ld: {
                                const w_vr = self.func.newVReg();
                                try self.func.appendInst(block, .{ .load_mem = .{ .dst = w_vr, .base = arg_vr, .offset_bytes = 0, .kind = .u64 } });
                                break :blk_ld w_vr;
                            } else if (isFloatLayout(arg_layout)) blk_fb: {
                                const b_vr = self.func.newVReg();
                                try self.func.appendInst(block, .{ .float_to_bits = .{ .dst = b_vr, .src = arg_vr, .is_f32 = arg_layout == .f32 } });
                                break :blk_fb b_vr;
                            } else arg_vr;
                            try self.func.appendInst(block, .{ .store_mem = .{
                                .base = stack_args_ptr.?,
                                .offset_bytes = @intCast(stack_word_off),
                                .value = word_val,
                                .kind = .u64,
                            } });
                            stack_word_off += 8;
                            call_inst.call_direct.arg_count = self.max_reg_args;
                        }
                    }

                    if (use_sret) {
                        try self.func.appendInst(block, call_inst);
                        if (sret_staged_ptr) |tmp_ptr| {
                            const dst_ptr = try self.emitFreshAggregateSlotPtr(block, s.target);
                            try self.emitByteCopy(block, dst_ptr, tmp_ptr, ret_size);
                            if (!self.direct_sret_locals.contains(s.target)) {
                                const dst = try self.getOrCreateVReg(s.target);
                                try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = dst_ptr } });
                            }
                        }
                    } else if (self.isZstLayout(target_layout)) {
                        try self.func.appendInst(block, call_inst);
                        const zvr = try self.getOrCreateVReg(s.target);
                        try self.func.appendInst(block, .{ .const_i64 = .{ .dst = zvr, .value = 0 } });
                    } else if (self.isAggregateLayout(target_layout)) {
                        const num_words = (ret_size + 7) / 8;
                        if (num_words > 3) return error.UnsupportedStmt;
                        call_inst.call_direct.ret_count = @intCast(num_words);
                        for (0..num_words) |w| {
                            call_inst.call_direct.rets[w] = self.func.newVReg();
                        }
                        try self.func.appendInst(block, call_inst);
                        const dst_ptr = try self.getOrCreateAggregateSlot(block, s.target);
                        for (0..num_words) |w| {
                            try self.func.appendInst(block, .{ .store_mem = .{
                                .base = dst_ptr,
                                .offset_bytes = @intCast(w * 8),
                                .value = call_inst.call_direct.rets[w],
                                .kind = .u64,
                            } });
                        }
                    } else if (is128BitLayout(target_layout)) {
                        const dst = try self.getOrCreateVReg(s.target);
                        const dst_hi = try self.getOrCreateVRegHi(s.target);
                        call_inst.call_direct.ret_count = 2;
                        call_inst.call_direct.rets[0] = dst;
                        call_inst.call_direct.rets[1] = dst_hi;
                        try self.func.appendInst(block, call_inst);
                    } else if (self.isVectorLayout(target_layout)) {
                        const dst = try self.getOrCreateVReg(s.target);
                        const rlo = self.func.newVReg();
                        const rhi = self.func.newVReg();
                        call_inst.call_direct.ret_count = 2;
                        call_inst.call_direct.rets[0] = rlo;
                        call_inst.call_direct.rets[1] = rhi;
                        try self.func.appendInst(block, call_inst);
                        try self.func.appendInst(block, .{ .vfrom_u128 = .{ .dst = dst, .lo = rlo, .hi = rhi } });
                    } else {
                        const dst = try self.getOrCreateVReg(s.target);
                        const needs_norm = !isFloatLayout(target_layout) and self.intBitsOf(target_layout) < 64;
                        const raw_dst = if (needs_norm) self.func.newVReg() else dst;
                        call_inst.call_direct.ret_count = 1;
                        call_inst.call_direct.rets[0] = raw_dst;
                        try self.func.appendInst(block, call_inst);
                        if (needs_norm) {
                            try self.normalizeNarrowValue(block, dst, raw_dst, target_layout);
                        }
                    }
                    if (extra.drive.canDriveHere()) {
                        block = try self.emitDrivePending(block, extra.drive, s.target, target_layout);
                    }
                    current = s.next;
                },
                // Explicit ARC statements lowered mechanically with zero backend RC policy.
                .incref => |s| {
                    block = try self.emitRcHelperCall(block, s.value, s.rc, s.atomicity, s.count, true);
                    current = s.next;
                },
                .decref => |s| {
                    block = try self.emitRcHelperCall(block, s.value, s.rc, s.atomicity, 1, false);
                    current = s.next;
                },
                .decref_if_initialized => |s| {
                    const data = self.store.stmtRow(s.data);
                    const cond_vr = try self.getOrCreateVReg(s.cond);
                    const mask_vr = self.func.newVReg();
                    const masked_vr = self.func.newVReg();
                    try self.func.appendInst(block, .{ .const_i64 = .{ .dst = mask_vr, .value = @bitCast(data.cond_mask) } });
                    try self.func.appendInst(block, .{ .bit_and = .{ .dst = masked_vr, .lhs = cond_vr, .rhs = mask_vr } });
                    const do_decref_blk = try self.func.newBlock(false);
                    const cont_blk = try self.func.newBlock(false);
                    self.func.setTerm(block, .{ .branch_cmp = .{
                        .cond = .eq,
                        .lhs = masked_vr,
                        .rhs = mask_vr,
                        .if_true = do_decref_blk,
                        .if_false = cont_blk,
                    } });
                    const after_decref_blk = try self.emitRcHelperCallDirect(do_decref_blk, s.value, data.rc, data.atomicity, 1, false);
                    self.func.setTerm(after_decref_blk, .{ .jump = cont_blk });
                    block = cont_blk;
                    current = s.next;
                },
                .free => |s| {
                    block = try self.emitRcHelperCall(block, s.value, s.rc, s.atomicity, 1, false);
                    current = s.next;
                },
                .arena_enter => |s| {
                    const arena_ptr = self.arena_ptr_vr orelse return error.UnsupportedStmt;
                    std.debug.assert(s.mark_slot < self.arena_mark_slots.len);
                    const mark_off = self.arena_mark_slots[s.mark_slot];
                    const c_vr = self.func.newVReg();
                    const l_vr = self.func.newVReg();
                    const s_vr = self.func.newVReg();
                    try self.func.appendInst(block, .{ .load_mem = .{ .dst = c_vr, .base = arena_ptr, .offset_bytes = 0, .kind = .u64 } });
                    try self.func.appendInst(block, .{ .load_mem = .{ .dst = l_vr, .base = arena_ptr, .offset_bytes = 8, .kind = .u64 } });
                    try self.func.appendInst(block, .{ .load_mem = .{ .dst = s_vr, .base = arena_ptr, .offset_bytes = 16, .kind = .u64 } });
                    try self.func.appendInst(block, .{ .store_stack = .{ .slot_offset = mark_off, .value = c_vr, .kind = .u64 } });
                    try self.func.appendInst(block, .{ .store_stack = .{ .slot_offset = mark_off + 8, .value = l_vr, .kind = .u64 } });
                    try self.func.appendInst(block, .{ .store_stack = .{ .slot_offset = mark_off + 16, .value = s_vr, .kind = .u64 } });
                    current = s.next;
                },
                .arena_exit => |s| {
                    const arena_ptr = self.arena_ptr_vr orelse return error.UnsupportedStmt;
                    std.debug.assert(s.mark_slot < self.arena_mark_slots.len);
                    const mark_off = self.arena_mark_slots[s.mark_slot];
                    switch (s.mode) {
                        .reset => {
                            const cur_slab = self.func.newVReg();
                            const mark_slab = self.func.newVReg();
                            try self.func.appendInst(block, .{ .load_mem = .{ .dst = cur_slab, .base = arena_ptr, .offset_bytes = 16, .kind = .u64 } });
                            try self.func.appendInst(block, .{ .load_stack = .{ .dst = mark_slab, .slot_offset = mark_off + 16, .kind = .u64 } });
                            const fast_blk = try self.func.newBlock(false);
                            const cold_blk = try self.func.newBlock(true);
                            const done_blk = try self.func.newBlock(false);
                            self.func.setTerm(block, .{ .branch_cmp = .{
                                .cond = .eq,
                                .lhs = cur_slab,
                                .rhs = mark_slab,
                                .if_true = fast_blk,
                                .if_false = cold_blk,
                            } });
                            const mc = self.func.newVReg();
                            const ml = self.func.newVReg();
                            try self.func.appendInst(fast_blk, .{ .load_stack = .{ .dst = mc, .slot_offset = mark_off, .kind = .u64 } });
                            try self.func.appendInst(fast_blk, .{ .load_stack = .{ .dst = ml, .slot_offset = mark_off + 8, .kind = .u64 } });
                            try self.func.appendInst(fast_blk, .{ .store_mem = .{ .base = arena_ptr, .offset_bytes = 0, .value = mc, .kind = .u64 } });
                            try self.func.appendInst(fast_blk, .{ .store_mem = .{ .base = arena_ptr, .offset_bytes = 8, .value = ml, .kind = .u64 } });
                            self.func.setTerm(fast_blk, .{ .jump = done_blk });

                            const mark_ptr = self.func.newVReg();
                            try self.func.appendInst(cold_blk, .{ .stack_addr = .{ .dst = mark_ptr, .slot_offset = mark_off } });
                            try self.emitCallBuiltin(cold_blk, .scoped_arena_reset, &.{ arena_ptr, mark_ptr }, &.{});
                            self.func.setTerm(cold_blk, .{ .jump = done_blk });
                            block = done_blk;
                        },
                        .reset_retaining_first_slab => {
                            const mark_ptr = self.func.newVReg();
                            try self.func.appendInst(block, .{ .stack_addr = .{ .dst = mark_ptr, .slot_offset = mark_off } });
                            try self.emitCallBuiltin(block, .scoped_arena_reset_retaining_first_slab, &.{ arena_ptr, mark_ptr }, &.{});
                        },
                        .deinit => {
                            const cur_slab = self.func.newVReg();
                            const spare_slab = self.func.newVReg();
                            const any_slab = self.func.newVReg();
                            try self.func.appendInst(block, .{ .load_mem = .{ .dst = cur_slab, .base = arena_ptr, .offset_bytes = 16, .kind = .u64 } });
                            try self.func.appendInst(block, .{ .load_mem = .{ .dst = spare_slab, .base = arena_ptr, .offset_bytes = 24, .kind = .u64 } });
                            try self.func.appendInst(block, .{ .bit_or = .{ .dst = any_slab, .lhs = cur_slab, .rhs = spare_slab } });
                            const cold_blk = try self.func.newBlock(true);
                            const done_blk = try self.func.newBlock(false);
                            self.func.setTerm(block, .{ .branch_nz = .{
                                .cond = any_slab,
                                .if_nonzero = cold_blk,
                                .if_zero = done_blk,
                            } });
                            try self.emitCallBuiltin(cold_blk, .scoped_arena_deinit, &.{arena_ptr}, &.{});
                            self.func.setTerm(cold_blk, .{ .jump = done_blk });
                            block = done_blk;
                        },
                    }
                    current = s.next;
                },
                .switch_initialized_payload => |s| {
                    const cond_vr = try self.getOrCreateVReg(s.cond);
                    const mask_vr = self.func.newVReg();
                    const masked_vr = self.func.newVReg();
                    try self.func.appendInst(block, .{ .const_i64 = .{ .dst = mask_vr, .value = @bitCast(s.cond_mask) } });
                    try self.func.appendInst(block, .{ .bit_and = .{ .dst = masked_vr, .lhs = cond_vr, .rhs = mask_vr } });
                    const init_blk = try self.func.newBlock(false);
                    const uninit_blk = try self.func.newBlock(s.uninitialized_is_cold);
                    self.func.setTerm(block, .{ .branch_cmp = .{
                        .cond = .eq,
                        .lhs = masked_vr,
                        .rhs = mask_vr,
                        .if_true = init_blk,
                        .if_false = uninit_blk,
                    } });
                    try self.lowerChain(init_blk, s.initialized_branch, false);
                    try self.lowerChain(uninit_blk, s.uninitialized_branch, false);
                    return;
                },
                .switch_stmt => |s| {
                    const cond_vr = try self.getOrCreateVReg(s.cond);
                    const cond_layout = self.store.getLocal(s.cond).layout_idx;
                    const cond_is_bool = cond_layout == .bool;
                    const branches = self.store.getCFSwitchBranches(s.branches);
                    const default_block = try self.func.newBlock(s.default_is_cold);

                    // Z3 #270: Emit an O(1) dense `Terminator.jump_table` when `branches` has >= 4 arms
                    // covering a dense integer range `[min_val .. max_val]` of length <= 256.
                    if (branches.len >= 4 and !cond_is_bool) {
                        var min_val: i64 = std.math.maxInt(i64);
                        var max_val: i64 = std.math.minInt(i64);
                        for (0..branches.len) |i| {
                            const br = GuardedList.at(branches, i);
                            const v = normalizeConstForLayout(@bitCast(br.value), cond_layout);
                            if (v < min_val) min_val = v;
                            if (v > max_val) max_val = v;
                        }
                        if (min_val >= std.math.minInt(i32) and max_val <= std.math.maxInt(i32)) {
                            const span_u: u64 = @as(u64, @bitCast(max_val)) -% @as(u64, @bitCast(min_val));
                            if (span_u <= 255) {
                                const table_len: usize = @as(usize, @intCast(span_u)) + 1;
                                if (branches.len * 2 >= table_len) {
                                    var targets: [256]MachIR.BlockId = @splat(default_block);
                                    var seen: [256]bool = @splat(false);
                                    var duplicate = false;
                                    for (0..branches.len) |i| {
                                        const br = GuardedList.at(branches, i);
                                        const v = normalizeConstForLayout(@bitCast(br.value), cond_layout);
                                        const slot: usize = @intCast(@as(u64, @bitCast(v)) -% @as(u64, @bitCast(min_val)));
                                        if (seen[slot]) {
                                            duplicate = true;
                                            break;
                                        }
                                        seen[slot] = true;
                                    }
                                    if (!duplicate) {
                                        var arm_blocks: [256]MachIR.BlockId = undefined;
                                        for (0..branches.len) |i| {
                                            const br = GuardedList.at(branches, i);
                                            const v = normalizeConstForLayout(@bitCast(br.value), cond_layout);
                                            const slot: usize = @intCast(@as(u64, @bitCast(v)) -% @as(u64, @bitCast(min_val)));
                                            const arm_blk = try self.func.newBlock(false);
                                            targets[slot] = arm_blk;
                                            arm_blocks[i] = arm_blk;
                                        }
                                        const t_start = try self.func.addJumpTable(targets[0..table_len], default_block);
                                        self.func.setTerm(block, .{ .jump_table = .{
                                            .lhs = cond_vr,
                                            .min_val = min_val,
                                            .targets_start = t_start,
                                            .targets_len = @intCast(table_len),
                                            .default_block = default_block,
                                        } });
                                        for (0..branches.len) |i| {
                                            const br = GuardedList.at(branches, i);
                                            try self.lowerChain(arm_blocks[i], br.body, false);
                                        }
                                        try self.lowerChain(default_block, s.default_branch, false);
                                        return;
                                    }
                                }
                            }
                        }
                    }

                    var cur_block = block;
                    for (0..branches.len) |i| {
                        const br = GuardedList.at(branches, i);
                        const br_imm = normalizeConstForLayout(@bitCast(br.value), cond_layout);
                        const arm_block = try self.func.newBlock(false);
                        const next_test = if (i + 1 == branches.len)
                            default_block
                        else
                            try self.func.newBlock(false);

                        if (br_imm == 0) {
                            self.func.setTerm(cur_block, .{ .branch_nz = .{
                                .cond = cond_vr,
                                .if_nonzero = next_test,
                                .if_zero = arm_block,
                            } });
                        } else if (cond_is_bool and br_imm == 1) {
                            self.func.setTerm(cur_block, .{ .branch_nz = .{
                                .cond = cond_vr,
                                .if_nonzero = arm_block,
                                .if_zero = next_test,
                            } });
                        } else {
                            self.func.setTerm(cur_block, .{ .branch_cmp_imm = .{
                                .cond = .eq,
                                .lhs = cond_vr,
                                .imm = br_imm,
                                .if_true = arm_block,
                                .if_false = next_test,
                            } });
                        }
                        try self.lowerChain(arm_block, br.body, false);
                        cur_block = next_test;
                    }
                    if (branches.len == 0) {
                        self.func.setTerm(block, .{ .jump = default_block });
                    }
                    try self.lowerChain(default_block, s.default_branch, false);
                    return;
                },
                .join => |s| {
                    const join_block = try self.func.newBlock(false);
                    try self.join_to_block.put(self.allocator, s.id, join_block);
                    // Lower `remainder` in the current block first, then `body` in `join_block`.
                    try self.lowerChain(block, s.remainder, false);
                    try self.lowerChain(join_block, s.body, true);
                    return;
                },
                .jump => |s| {
                    const target_block = self.join_to_block.get(s.target) orelse return error.UnsupportedStmt;
                    self.func.setTerm(block, .{ .jump = target_block });
                    return;
                },
                .ret => |s| {
                    const val_layout = self.runtimeLayout(self.store.getLocal(s.value).layout_idx);
                    const ret_size = self.layoutByteSize(self.proc_ret_layout);
                    if (ret_size == 0) {
                        if (self.hot_reload_code_ref_vr) |code_ref| {
                            try self.emitCallBuiltin(block, .hot_reload_leave, &.{code_ref}, &.{});
                        }
                        self.func.setTerm(block, .{ .ret = .{ .values = @splat(.none), .count = 0 } });
                    } else if (self.sret_ptr_vr) |sret_ptr| {
                        if (!self.direct_sret_locals.contains(s.value)) {
                            try self.emitStoreLocalToMem(block, sret_ptr, 0, s.value, val_layout);
                        }
                        if (self.hot_reload_code_ref_vr) |code_ref| {
                            try self.emitCallBuiltin(block, .hot_reload_leave, &.{code_ref}, &.{});
                        }
                        self.func.setTerm(block, .{ .ret = .{ .values = @splat(.none), .count = 0 } });
                    } else if (self.isAggregateLayout(val_layout)) {
                        const rv = try self.getOrCreateVReg(s.value);
                        const num_words = (ret_size + 7) / 8;
                        if (num_words > 3) return error.UnsupportedStmt;
                        var ret_vals: [3]MachIR.VReg = @splat(.none);
                        for (0..num_words) |w| {
                            const off_u: u32 = @intCast(w * 8);
                            const rem: u32 = ret_size - off_u;
                            const w_vr = self.func.newVReg();
                            try self.func.appendInst(block, .{ .load_mem = .{
                                .dst = w_vr,
                                .base = rv,
                                .offset_bytes = @intCast(off_u),
                                .kind = wordMemKind(rem),
                            } });
                            ret_vals[w] = w_vr;
                        }
                        if (self.hot_reload_code_ref_vr) |code_ref| {
                            try self.emitCallBuiltin(block, .hot_reload_leave, &.{code_ref}, &.{});
                        }
                        self.func.setTerm(block, .{ .ret = .{ .values = ret_vals, .count = @intCast(num_words) } });
                    } else if (is128BitLayout(val_layout)) {
                        const rv_lo = try self.getOrCreateVReg(s.value);
                        const rv_hi = try self.getOrCreateVRegHi(s.value);
                        if (self.hot_reload_code_ref_vr) |code_ref| {
                            try self.emitCallBuiltin(block, .hot_reload_leave, &.{code_ref}, &.{});
                        }
                        self.func.setTerm(block, .{ .ret = .{ .values = .{ rv_lo, rv_hi, .none }, .count = 2 } });
                    } else if (self.isVectorLayout(val_layout)) {
                        const rv = try self.getOrCreateVReg(s.value);
                        const rv_lo = self.func.newVReg();
                        const rv_hi = self.func.newVReg();
                        try self.func.appendInst(block, .{ .vto_u128 = .{ .dst_lo = rv_lo, .dst_hi = rv_hi, .src = rv } });
                        if (self.hot_reload_code_ref_vr) |code_ref| {
                            try self.emitCallBuiltin(block, .hot_reload_leave, &.{code_ref}, &.{});
                        }
                        self.func.setTerm(block, .{ .ret = .{ .values = .{ rv_lo, rv_hi, .none }, .count = 2 } });
                    } else {
                        const rv = try self.getOrCreateVReg(s.value);
                        if (self.hot_reload_code_ref_vr) |code_ref| {
                            try self.emitCallBuiltin(block, .hot_reload_leave, &.{code_ref}, &.{});
                        }
                        self.func.setTerm(block, .{ .ret = .{ .values = .{ rv, .none, .none }, .count = 1 } });
                    }
                    return;
                },
                .crash => |c| {
                    switch (c.msg) {
                        .literal => |lit| {
                            const msg = self.store.getString(lit);
                            const code = try self.func.internTrapMessageWithChecked(msg, c.checked_error);
                            self.func.blocks.items[block.index()].is_cold = true;
                            self.func.setTerm(block, .{ .trap = code });
                        },
                        .local => |msg_local| {
                            const msg_ptr = try self.materializeLocalAddr(block, msg_local, .str);
                            const bf: BuiltinFn = if (c.checked_error) .checked_error_crash_str else .crash_str;
                            try self.emitCallBuiltin(block, bf, &.{msg_ptr}, &.{});
                            self.func.blocks.items[block.index()].is_cold = true;
                            self.func.setTerm(block, .{ .trap = 0xFFFF });
                        },
                    }
                    return;
                },
                .debug => |d| {
                    const msg_ptr = try self.materializeLocalAddr(block, d.message, .str);
                    try self.emitCallBuiltin(block, .dbg_str, &.{msg_ptr}, &.{});
                    current = d.next;
                },
                .expect => |e| {
                    const cond_vr = try self.getOrCreateVReg(e.condition);
                    if (e.site) |site| {
                        const site_vr = self.func.newVReg();
                        try self.func.appendInst(block, .{ .load_addr = .{ .dst = site_vr, .target = .{ .expect_site = @backingInt(site) } } });
                        try self.emitCallRuntimeSymbol(block, .roc_expect_observed, &.{ site_vr, cond_vr }, &.{});
                        current = e.next;
                    } else {
                        const fail_blk = try self.func.newBlock(true);
                        const cont_blk = try self.func.newBlock(false);
                        self.func.setTerm(block, .{ .branch_nz = .{
                            .cond = cond_vr,
                            .if_nonzero = cont_blk,
                            .if_zero = fail_blk,
                        } });
                        const expect_msg = "expect failed";
                        const msg_vr = self.func.newVReg();
                        try self.func.appendInst(fail_blk, .{ .load_addr = .{ .dst = msg_vr, .target = .{ .message = expect_msg } } });
                        const len_vr = try self.emitConstI64(fail_blk, @intCast(expect_msg.len));
                        try self.emitCallRuntimeSymbol(fail_blk, .roc_expect_failed, &.{ msg_vr, len_vr }, &.{});
                        self.func.setTerm(fail_blk, .{ .jump = cont_blk });
                        try self.lowerChain(cont_blk, e.next, false);
                        return;
                    }
                },
                .expect_err => |ee| {
                    const msg_ptr = try self.materializeLocalAddr(block, ee.message, .str);
                    const start_vr = try self.emitConstI64(block, @intCast(ee.region.start.offset));
                    const end_vr = try self.emitConstI64(block, @intCast(ee.region.end.offset));
                    try self.emitCallBuiltin(block, .expect_err_str, &.{ msg_ptr, start_vr, end_vr }, &.{});
                    self.func.blocks.items[block.index()].is_cold = true;
                    self.func.setTerm(block, .{ .trap = 0xFFFF });
                    return;
                },
                .str_match => |sm| {
                    const src_ptr = try self.materializeLocalAddr(block, sm.source, .str);
                    const source = try self.emitLoadStrSourceShape(block, src_ptr);
                    const data = self.store.stmtRow(sm.data);
                    const miss_blk = try self.func.newBlock(false);
                    const match_blk = try self.emitStrMatchArm(block, source, data.prefix, data.steps, data.end, miss_blk);
                    try self.lowerChain(match_blk, sm.on_match, false);
                    try self.lowerChain(miss_blk, sm.on_miss, false);
                    return;
                },
                .str_match_set => |sms| {
                    const src_ptr = try self.materializeLocalAddr(block, sms.source, .str);
                    const source = try self.emitLoadStrSourceShape(block, src_ptr);
                    const arms = self.store.getStrMatchArms(sms.arms);
                    const final_miss = try self.func.newBlock(false);
                    var cur_blk = block;
                    for (0..arms.len) |ai| {
                        const arm = GuardedList.at(arms, ai);
                        const next_miss = if (ai + 1 < arms.len) try self.func.newBlock(false) else final_miss;
                        const match_blk = try self.emitStrMatchArm(cur_blk, source, arm.prefix, arm.steps, arm.end, next_miss);
                        try self.lowerChain(match_blk, arm.on_match, false);
                        cur_blk = next_miss;
                    }
                    if (arms.len == 0) {
                        self.func.setTerm(block, .{ .jump = final_miss });
                    }
                    try self.lowerChain(final_miss, sms.on_miss, false);
                    return;
                },
                .comptime_exhaustiveness_failed => {
                    const code = try self.func.internTrapMessage(LIR.comptime_exhaustiveness_failure_message);
                    self.func.blocks.items[block.index()].is_cold = true;
                    self.func.setTerm(block, .{ .trap = code });
                    return;
                },
                .runtime_error => {
                    const code = try self.func.internTrapMessage("hit a runtime error");
                    self.func.blocks.items[block.index()].is_cold = true;
                    self.func.setTerm(block, .{ .trap = code });
                    return;
                },
                .assign_call_erased => |s| {
                    const assign = self.store.stmtRow(s.data);
                    const closure_ptr = try self.getOrCreateVReg(assign.closure);
                    const arg_refs = self.store.getLocalSpan(assign.args);
                    const plan = self.store.getErasedCallArgsPlan(assign.arg_plan);
                    const arg_offsets = self.store.getErasedCallArgOffsets(plan);
                    if (arg_offsets.len != arg_refs.len) return error.UnsupportedStmt;

                    const args_ptr: MachIR.VReg = if (arg_refs.len == 0)
                        try self.emitConstI64(block, 0)
                    else blk_ap: {
                        const args_slot = try self.func.allocStackSlot(@max(plan.size, 1), 16);
                        const ap = self.func.newVReg();
                        try self.func.appendInst(block, .{ .stack_addr = .{ .dst = ap, .slot_offset = args_slot } });
                        for (0..arg_refs.len) |ai| {
                            const arg_local = GuardedList.at(arg_refs, ai);
                            const arg_layout = self.runtimeLayout(self.store.getLocal(arg_local).layout_idx);
                            try self.emitStoreLocalToMem(block, ap, GuardedList.at(arg_offsets, ai), arg_local, arg_layout);
                        }
                        break :blk_ap ap;
                    };

                    const fn_ptr = self.func.newVReg();
                    try self.func.appendInst(block, .{ .load_mem = .{
                        .dst = fn_ptr,
                        .base = closure_ptr,
                        .offset_bytes = 0,
                        .kind = .u64,
                    } });

                    const target_layout = self.runtimeLayout(self.store.getLocal(s.target).layout_idx);
                    const ret_size = self.layoutByteSize(target_layout);

                    if (assign.deferred) {
                        const cell_vr = self.pending_cell_vr orelse return error.UnsupportedStmt;
                        const plan_sz_vr = try self.emitConstI64(block, @intCast(plan.size));
                        const transfer_vr = try self.emitConstI64(block, 0);
                        try self.emitCallBuiltin(block, .native_callable_defer, &.{ cell_vr, fn_ptr, closure_ptr, args_ptr, plan_sz_vr, transfer_vr }, &.{});
                        if (self.isAggregateLayout(target_layout)) {
                            _ = try self.getOrCreateAggregateSlot(block, s.target);
                        } else if (self.isVectorLayout(target_layout)) {
                            const zvr = try self.getOrCreateVReg(s.target);
                            try self.func.appendInst(block, .{ .vconst = .{ .dst = zvr, .lo = 0, .hi = 0 } });
                        } else {
                            const zvr = try self.getOrCreateVReg(s.target);
                            try self.func.appendInst(block, .{ .const_i64 = .{ .dst = zvr, .value = 0 } });
                            if (is128BitLayout(target_layout)) {
                                const zhi = try self.getOrCreateVRegHi(s.target);
                                try self.func.appendInst(block, .{ .const_i64 = .{ .dst = zhi, .value = 0 } });
                            }
                        }
                    } else {
                        const capture_ptr = try self.emitPtrOffset(block, closure_ptr, @intCast(builtins.erased_callable.capture_offset));
                        const reuse_vr = if (assign.reuse_closure) closure_ptr else try self.emitConstI64(block, 0);
                        const ret_ptr: MachIR.VReg = if (ret_size == 0)
                            try self.emitConstI64(block, 0)
                        else if (self.isAggregateLayout(target_layout))
                            try self.getOrCreateAggregateSlot(block, s.target)
                        else blk_rp: {
                            const ret_slot = try self.func.allocStackSlot(ret_size, 16);
                            const rp = self.func.newVReg();
                            try self.func.appendInst(block, .{ .stack_addr = .{ .dst = rp, .slot_offset = ret_slot } });
                            break :blk_rp rp;
                        };
                        try self.emitCallBuiltin(block, .native_callable_call, &.{ fn_ptr, ret_ptr, args_ptr, capture_ptr, reuse_vr }, &.{});
                        if (ret_size == 0) {
                            const zvr = try self.getOrCreateVReg(s.target);
                            try self.func.appendInst(block, .{ .const_i64 = .{ .dst = zvr, .value = 0 } });
                        } else if (!self.isAggregateLayout(target_layout)) {
                            try self.emitLoadLocalFromMem(block, s.target, target_layout, ret_ptr, 0);
                        }
                    }
                    if (assign.drive.canDriveHere()) {
                        block = try self.emitDrivePending(block, assign.drive, s.target, target_layout);
                    }
                    current = s.next;
                },
                .assign_packed_erased_fn => |s| {
                    const assign = self.store.stmtRow(s.data);
                    const capture_size: u32 = if (assign.capture_layout.get()) |cl| self.layoutByteSize(self.runtimeLayout(cl)) else 0;
                    const base_capture_size: u32 = self.erased_capture_prefix + capture_size;
                    const dst = try self.getOrCreateVReg(s.target);

                    if (assign.reuse.get()) |reuse_local| {
                        const cap_src_slot = try self.func.allocStackSlot(@max(base_capture_size, 8), 16);
                        const cap_src_ptr = self.func.newVReg();
                        try self.func.appendInst(block, .{ .stack_addr = .{ .dst = cap_src_ptr, .slot_offset = cap_src_slot } });
                        if (self.erased_capture_prefix != 0) {
                            const code_ref = self.func.newVReg();
                            try self.emitCallBuiltin(block, .hot_reload_retain_current, &.{}, &.{code_ref});
                            try self.func.appendInst(block, .{ .store_mem = .{
                                .base = cap_src_ptr,
                                .offset_bytes = @intCast(@offsetOf(builtins.erased_callable.HotReloadCaptureHeader, "code_ref")),
                                .value = code_ref,
                                .kind = .u64,
                            } });
                            const orig_drop = try self.emitMaterializeErasedOnDrop(block, assign.on_drop);
                            try self.func.appendInst(block, .{ .store_mem = .{
                                .base = cap_src_ptr,
                                .offset_bytes = @intCast(@offsetOf(builtins.erased_callable.HotReloadCaptureHeader, "original_on_drop")),
                                .value = orig_drop,
                                .kind = .u64,
                            } });
                            const orig_copy = try self.emitMaterializeErasedOnDrop(block, assign.on_copy);
                            try self.func.appendInst(block, .{ .store_mem = .{
                                .base = cap_src_ptr,
                                .offset_bytes = @intCast(@offsetOf(builtins.erased_callable.HotReloadCaptureHeader, "original_on_copy")),
                                .value = orig_copy,
                                .kind = .u64,
                            } });
                        }
                        if (assign.capture.get()) |cap_local| {
                            if (capture_size > 0) {
                                const cap_layout = self.runtimeLayout(assign.capture_layout.get().?);
                                try self.emitStoreLocalToMem(block, cap_src_ptr, self.erased_capture_prefix, cap_local, cap_layout);
                            }
                        }
                        const proc_addr = self.func.newVReg();
                        try self.func.appendInst(block, .{ .load_addr = .{ .dst = proc_addr, .target = .{ .proc = assign.proc } } });
                        const on_drop_vr = if (self.erased_capture_prefix != 0) blk_hd: {
                            const vr = self.func.newVReg();
                            try self.func.appendInst(block, .{ .load_addr = .{ .dst = vr, .target = .{ .builtin = .hot_reload_erased_callable_drop } } });
                            break :blk_hd vr;
                        } else try self.emitMaterializeErasedOnDrop(block, assign.on_drop);
                        const reuse_ptr = try self.getOrCreateVReg(reuse_local);
                        const cap_sz_vr = try self.emitConstI64(block, @intCast(base_capture_size));
                        const mode_val: builtins.utils.UpdateMode = if (assign.reuse_unique) .InPlace else .Immutable;
                        const mode_vr = try self.emitConstI64(block, @backingInt(mode_val));
                        try self.emitCallBuiltin(block, .erased_callable_repack, &.{ reuse_ptr, proc_addr, on_drop_vr, cap_src_ptr, cap_sz_vr, mode_vr }, &.{dst});
                        try self.emitWriteErasedCaptureMetadata(block, dst, base_capture_size, assign.on_copy);
                    } else {
                        const payload_size: u32 = @intCast(builtins.erased_callable.payloadSize(base_capture_size));
                        const heap_ptr = self.func.newVReg();
                        if (assign.frame) {
                            const prefix: u32 = builtins.erased_callable.payload_alignment;
                            const frame_slot = try self.func.allocStackSlot(prefix + payload_size, 16);
                            const raw_slot_ptr = self.func.newVReg();
                            try self.func.appendInst(block, .{ .stack_addr = .{ .dst = raw_slot_ptr, .slot_offset = frame_slot } });
                            const rc_frame_vr = try self.emitConstI64(block, builtins.utils.REFCOUNT_FRAME);
                            try self.func.appendInst(block, .{ .store_mem = .{
                                .base = raw_slot_ptr,
                                .offset_bytes = @intCast(prefix - 8),
                                .value = rc_frame_vr,
                                .kind = .u64,
                            } });
                            try self.func.appendInst(block, .{ .add_imm = .{
                                .dst = heap_ptr,
                                .lhs = raw_slot_ptr,
                                .imm = @intCast(prefix),
                            } });
                        } else {
                            const sz_vr = try self.emitConstI64(block, @intCast(payload_size));
                            const align_vr = try self.emitConstI64(block, builtins.erased_callable.payload_alignment);
                            const rc_vr = try self.emitConstI64(block, if (builtins.erased_callable.allocation_has_refcounted_children) 1 else 0);
                            try self.emitCallBuiltin(block, .allocate_with_refcount, &.{ sz_vr, align_vr, rc_vr }, &.{heap_ptr});
                        }

                        const proc_addr = self.func.newVReg();
                        try self.func.appendInst(block, .{ .load_addr = .{ .dst = proc_addr, .target = .{ .proc = assign.proc } } });
                        try self.func.appendInst(block, .{ .store_mem = .{ .base = heap_ptr, .offset_bytes = 0, .value = proc_addr, .kind = .u64 } });

                        if (self.erased_capture_prefix != 0) {
                            const hot_drop = self.func.newVReg();
                            try self.func.appendInst(block, .{ .load_addr = .{ .dst = hot_drop, .target = .{ .builtin = .hot_reload_erased_callable_drop } } });
                            try self.func.appendInst(block, .{ .store_mem = .{ .base = heap_ptr, .offset_bytes = 8, .value = hot_drop, .kind = .u64 } });
                            const code_ref = if (!assign.frame) blk_cr: {
                                const cr = self.func.newVReg();
                                try self.emitCallBuiltin(block, .hot_reload_retain_current, &.{}, &.{cr});
                                break :blk_cr cr;
                            } else try self.emitConstI64(block, 0);
                            try self.func.appendInst(block, .{ .store_mem = .{
                                .base = heap_ptr,
                                .offset_bytes = @intCast(builtins.erased_callable.capture_offset + @offsetOf(builtins.erased_callable.HotReloadCaptureHeader, "code_ref")),
                                .value = code_ref,
                                .kind = .u64,
                            } });
                            const orig_drop = try self.emitMaterializeErasedOnDrop(block, assign.on_drop);
                            try self.func.appendInst(block, .{ .store_mem = .{
                                .base = heap_ptr,
                                .offset_bytes = @intCast(builtins.erased_callable.capture_offset + @offsetOf(builtins.erased_callable.HotReloadCaptureHeader, "original_on_drop")),
                                .value = orig_drop,
                                .kind = .u64,
                            } });
                            const orig_copy = try self.emitMaterializeErasedOnDrop(block, assign.on_copy);
                            try self.func.appendInst(block, .{ .store_mem = .{
                                .base = heap_ptr,
                                .offset_bytes = @intCast(builtins.erased_callable.capture_offset + @offsetOf(builtins.erased_callable.HotReloadCaptureHeader, "original_on_copy")),
                                .value = orig_copy,
                                .kind = .u64,
                            } });
                        } else {
                            const on_drop_vr = try self.emitMaterializeErasedOnDrop(block, assign.on_drop);
                            try self.func.appendInst(block, .{ .store_mem = .{ .base = heap_ptr, .offset_bytes = 8, .value = on_drop_vr, .kind = .u64 } });
                        }

                        try self.emitWriteErasedCaptureMetadata(block, heap_ptr, base_capture_size, assign.on_copy);
                        if (assign.capture.get()) |cap_local| {
                            if (capture_size > 0) {
                                const cap_layout = self.runtimeLayout(assign.capture_layout.get().?);
                                try self.emitStoreLocalToMem(block, heap_ptr, @intCast(builtins.erased_callable.capture_offset + self.erased_capture_prefix), cap_local, cap_layout);
                            }
                        }
                        try self.func.appendInst(block, .{ .mov = .{ .dst = dst, .src = heap_ptr } });
                    }
                    current = s.next;
                },
                .dyn => return error.UnsupportedStmt,
            }
        }
    }
};
