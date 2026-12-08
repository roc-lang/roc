//! Multi-target deterministic machine-code emission pipeline for Roc's
//! optimizing native compiler backend.
//!
//! Supports native targets (`aarch64`, `aarch64_windows`, `x86_64`, `x86_64_windows`, `riscv64`)
//! via exhaustive `switch (isa)` dispatch over Z3-verified generated encoders
//! (`isa/<target>/generated/encode.zig`) and lowering rules (`lower.zig`).
//!
//! Pipeline:
//!   ARC-complete LIR -> `LirToMach` -> `MachOpt` -> `Schedule` (cold-trap outlining)
//!   -> `RegAlloc` -> `RegAllocCertify` (Debug / `verify_regalloc`)
//!   -> `EmitPipeline` -> relocatable / executable machine code bytes + call/trap patches.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const builtins = @import("builtins");
const lir = @import("lir");
const layout_mod = @import("layout");

const MachIR = @import("MachIR.zig");
const MachOpt = @import("MachOpt.zig");
const InternalAbi = @import("InternalAbi.zig");
const LirToMach = @import("LirToMach.zig");
const Schedule = @import("Schedule.zig");
const RegAlloc = @import("RegAlloc.zig");
const RegAllocCertify = @import("RegAllocCertify.zig");
const SimdEmit = @import("SimdEmit.zig");

const a64_enc = @import("isa/aarch64/generated/encode.zig");
const a64_lower = @import("isa/aarch64/generated/lower.zig");
const x64_enc = @import("isa/x86_64/generated/encode.zig");
const x64_lower = @import("isa/x86_64/generated/lower.zig");
const rv64_enc = @import("isa/riscv64/generated/encode.zig");
const rv64_lower = @import("isa/riscv64/generated/lower.zig");

const Allocator = std.mem.Allocator;

/// Errors returned by native lowering, certification, or machine-code emission.
pub const EmitError = Allocator.Error || LirToMach.LowerError || RegAllocCertify.CertifyError || error{BranchOutOfRange};

/// Relocatable direct call site emitted inside `CompiledProc.code`.
pub const CallPatch = struct {
    /// Byte offset of the call instruction (`BL` on AArch64, `CALL` on x86-64) from `code[0]`.
    instr_offset: usize,
    /// Target procedure symbol identifier (`@backingInt(LirProcSpecId)`).
    target_symbol_id: u32,
};

/// Relocatable explicit LIR RC helper call site emitted inside `CompiledProc.code`.
pub const RcHelperPatch = struct {
    /// Byte offset of the call instruction (`BL` on AArch64, `CALL` on x86-64) from `code[0]`.
    instr_offset: usize,
    /// Encoded `RcHelperVariant` key (`atomicity << encoded_bits | RcHelperKey.encode()`).
    target_key: u64,
};

/// Relocatable C-ABI builtin call site emitted inside `CompiledProc.code`.
pub const BuiltinCallPatch = struct {
    /// Byte offset of the call instruction (`BL` on AArch64, `CALL` on x86-64) from `code[0]`.
    instr_offset: usize,
    /// Target runtime builtin function in `builtins.builtin_registry.BuiltinFn`.
    builtin_fn: builtins.builtin_registry.BuiltinFn,
};

/// Relocatable host runtime symbol call site emitted inside `CompiledProc.code`.
pub const RuntimeCallPatch = struct {
    /// Byte offset of the call instruction (`BL` on AArch64, `CALL` on x86-64) from `code[0]`.
    instr_offset: usize,
    /// Target host runtime symbol in `builtins.in_process_host.Symbol`.
    symbol: builtins.in_process_host.Symbol,
};

/// Patchable 64-bit runtime address load (`16B` on AArch64, `10B` on x86-64) emitted inside `CompiledProc.code`.
pub const AddrPatch = struct {
    /// Byte offset of the reserved patch slot from `code[0]`.
    instr_offset: usize,
    /// Physical destination GPR index (`0..30` on AArch64, `0..15` on x86-64).
    dst_reg: u8,
    /// Logical address target to materialize into `dst_reg`.
    target: MachIR.AddrTarget,
};

/// Cold trap branch stub emitted inside `CompiledProc.code` for runtime `roc_crashed` calls.
pub const TrapStub = struct {
    /// Byte offset of the unconditional branch instruction (`B` on AArch64, `JMP` on x86-64).
    patch_offset: usize,
    /// Roc runtime crash message string to forward to `roc_crashed`.
    message: []const u8,
    /// Whether this crash came from a checked-error expression (`emitCheckedErrorCrash`).
    checked_error: bool = false,
};

/// Optional compilation controls for `compileLirProcWithOptions` / `compileMachFuncWithOptions`.
pub const CompileOptions = struct {
    /// Optional bottom-up IPRA callee clobber lookup.
    ipra: ?RegAlloc.IpraLookup = null,
    /// Physical GPR bitmask kept untouched throughout the procedure (e.g. `roc_ops`).
    reserved_gpr_mask: u32 = 0,
    /// When true, trap blocks with messages emit patchable branch stubs for `roc_crashed`
    /// instead of raw `BRK`/`UD2` traps.
    emit_trap_stubs: bool = false,
    /// When true, run `MachOpt.optimize` before `Schedule` and `RegAlloc`.
    run_mach_opt: bool = true,
    /// Maximum return-value byte size passed in GPRs before using hidden `sret` pointer
    /// (24 on AArch64 `--opt=native`, 16 on x86-64).
    max_in_reg_ret_bytes: u32 = 24,
    /// When true (AArch64 internal ABI), align 128-bit (`i128`/`u128`/`Dec`) params/args
    /// to an even argument register index (`X0:X1`, `X2:X3`, `X4:X5`, `X6:X7`).
    align_128bit_params: bool = false,
    /// Leading bytes reserved before erased callable captures (0 normally,
    /// `hot_reload_capture_prefix_size` when hot reload is active).
    erased_capture_prefix: u32 = 0,
    /// When true, restrict code emission to the portable v1 baseline ISA
    /// (SSE2-only on x86-64; no PMULL/crypto extensions on AArch64).
    is_baseline_v1: bool = false,
    /// Optional lookup for exact frozen 64-bit constant words inside static-data exports.
    static_data_words: ?LirToMach.StaticDataWordsCallback = null,
};

/// Owned machine code bytes, patch tables, and deterministic telemetry for one compiled procedure.
pub const CompiledProc = struct {
    allocator: Allocator,
    isa: MachIR.NativeIsa,
    code: []u8,
    /// Relocatable direct call sites inside `code`.
    call_patches: []CallPatch,
    /// Relocatable explicit LIR RC helper call sites inside `code`.
    rc_helper_patches: []RcHelperPatch,
    /// Relocatable C-ABI builtin call sites inside `code`.
    builtin_call_patches: []BuiltinCallPatch,
    /// Relocatable host runtime symbol call sites inside `code`.
    runtime_call_patches: []RuntimeCallPatch,
    /// Patchable 64-bit address-load sites inside `code`.
    addr_patches: []AddrPatch,
    /// Cold trap branch stubs inside `code` waiting for `roc_crashed` emission.
    trap_stubs: []TrapStub,
    /// Number of cold trap blocks sunk out-of-line by `Schedule`.
    cold_block_count: u32,
    /// Number of spill slots allocated (0 when fully register-resident).
    spill_slot_count: u32,
    /// Total local aggregate stack bytes allocated (`stack_addr` region).
    local_stack_bytes: u32,
    /// Size of the emitted function prologue in bytes (for Windows COFF `.xdata` unwind info).
    prologue_size: u32 = 0,
    /// Total bytes subtracted from `RSP`/`SP` in the prologue (for Windows COFF `.xdata` unwind info).
    stack_alloc: u32 = 0,
    /// Byte offset of the canonical epilogue from function start (for Windows ARM64 COFF `.xdata`, 0 if none).
    epilogue_offset: u32 = 0,
    /// Whether this procedure establishes a frame pointer in its prologue.
    uses_frame: bool,
    /// Callee-saved GPR mask actually used (0 for register-resident leaf procs).
    callee_saved_used_mask: u32,
    /// Callee-saved FPR mask actually used (0 when no FP callee-saved regs are used).
    fp_callee_saved_used_mask: u32,
    /// Exact caller-visible clobbered physical GPR mask for bottom-up IPRA.
    clobbered_gpr_mask: u32,
    /// Exact caller-visible clobbered physical FPR mask for bottom-up IPRA.
    clobbered_fpr_mask: u32,
    /// Number of Z3-verified lowering rules active for this ISA.
    verified_rule_count: usize,

    /// Release all memory owned by this compiled procedure.
    pub fn deinit(self: *CompiledProc) void {
        self.allocator.free(self.code);
        self.allocator.free(self.call_patches);
        self.allocator.free(self.rc_helper_patches);
        self.allocator.free(self.builtin_call_patches);
        self.allocator.free(self.runtime_call_patches);
        self.allocator.free(self.addr_patches);
        self.allocator.free(self.trap_stubs);
    }
};

/// Compile an ARC-complete LIR procedure end-to-end into native machine code for `isa`.
pub fn compileLirProc(
    allocator: Allocator,
    isa: MachIR.NativeIsa,
    store: *const lir.LirStore,
    layouts: *const layout_mod.Store,
    proc_id: lir.LIR.LirProcSpecId,
    cc: MachIR.CallingConv,
) EmitError!CompiledProc {
    return compileLirProcWithOptions(allocator, isa, store, layouts, proc_id, cc, .{});
}

/// Compile an ARC-complete LIR procedure with explicit IPRA, reserved registers, and trap-stub options.
pub fn compileLirProcWithOptions(
    allocator: Allocator,
    isa: MachIR.NativeIsa,
    store: *const lir.LirStore,
    layouts: *const layout_mod.Store,
    proc_id: lir.LIR.LirProcSpecId,
    cc: MachIR.CallingConv,
    opts: CompileOptions,
) EmitError!CompiledProc {
    // Match the platform C-ABI argument register count (8 on AArch64, 6 on System V x86-64)
    // so internal Roc calls interoperate bit-for-bit with `LirCodeGen` and stay within `[8]VReg`.
    const max_reg_args: u8 = @intCast(InternalAbi.abiSpec(isa, .c_abi).arg_regs.len);
    var func = try LirToMach.Builder.lowerProcWithOptions(allocator, store, layouts, proc_id, cc, .{
        .max_in_reg_ret_bytes = opts.max_in_reg_ret_bytes,
        .align_128bit_params = opts.align_128bit_params,
        .max_reg_args = max_reg_args,
        .max_c_gpr_args = 16,
        .erased_capture_prefix = opts.erased_capture_prefix,
        .is_baseline_v1 = opts.is_baseline_v1,
        .is_aarch64 = isa.isAArch64(),
        .static_data_words = opts.static_data_words,
    });
    defer func.deinit();
    if (opts.run_mach_opt) {
        try MachOpt.optimize(allocator, &func);
    }
    return compileMachFuncMutWithOptions(allocator, isa, &func, opts);
}

/// Compile a `MachIR.Func` through Schedule -> RegAlloc -> RegAllocCertify -> ISA emission.
pub fn compileMachFunc(
    allocator: Allocator,
    isa: MachIR.NativeIsa,
    func: *const MachIR.Func,
) EmitError!CompiledProc {
    return compileMachFuncWithOptions(allocator, isa, func, .{ .run_mach_opt = false });
}

/// Compile a `MachIR.Func` using optional bottom-up IPRA callee clobber masks.
pub fn compileMachFuncWithIpra(
    allocator: Allocator,
    isa: MachIR.NativeIsa,
    func: *const MachIR.Func,
    ipra: ?RegAlloc.IpraLookup,
) EmitError!CompiledProc {
    return compileMachFuncWithOptions(allocator, isa, func, .{ .ipra = ipra, .run_mach_opt = false });
}

/// Compile a `MachIR.Func` with explicit IPRA, reserved GPR mask, and trap-stub options.
pub fn compileMachFuncWithOptions(
    allocator: Allocator,
    isa: MachIR.NativeIsa,
    func: *const MachIR.Func,
    opts: CompileOptions,
) EmitError!CompiledProc {
    var owned = try func.clone(allocator);
    defer owned.deinit();
    return compileMachFuncMutWithOptions(allocator, isa, &owned, opts);
}

/// Compile a mutable `MachIR.Func` in-place through Schedule (loop-contiguous RPO +
/// latency/pressure-aware list scheduling) -> call-free loop splitting ->
/// loop-weighted priority RegAlloc (with spilled rematerialization & IPRA) ->
/// RegAllocCertify -> ISA emission.
pub fn compileMachFuncMutWithOptions(
    allocator: Allocator,
    isa: MachIR.NativeIsa,
    func: *MachIR.Func,
    opts: CompileOptions,
) EmitError!CompiledProc {
    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);

    Schedule.scheduleInstructions(func, sched.block_order);
    _ = try RegAlloc.splitCallFreeLoopInvariants(allocator, func, &sched);

    var plan = try RegAlloc.allocateWithLayout(allocator, isa, func, sched.block_order, sched.loop_depth, opts.ipra, opts.reserved_gpr_mask);
    defer plan.deinit();

    // If any cheap pure definition (`const_i64`, `const_f32`/`f64`, `stack_addr`,
    // `load_addr`) spilled under register pressure, rematerialize it directly at
    // its use sites and re-allocate once so it consumes zero spill slots.
    if (try RegAlloc.rematerializeSpilledDefs(allocator, func, &plan)) {
        plan.deinit();
        plan = try RegAlloc.allocateWithLayout(allocator, isa, func, sched.block_order, sched.loop_depth, opts.ipra, opts.reserved_gpr_mask);
    }

    // Z3 #329: If any loop-invariant VReg spilled globally (e.g. live across an outer high-pressure
    // loop like `nbody_f64`'s `i`-loop) but is used inside a low-pressure call-free inner loop
    // (`pos`-loop, `dict_100k` probe loop), reload it once at the loop's unique preheader and re-allocate!
    if (plan.spill_slot_count > 0 and try RegAlloc.splitSpilledLoopInvariants(allocator, func, &sched, &plan)) {
        sched.deinit(allocator);
        sched = try Schedule.orderBlocks(allocator, func);
        plan.deinit();
        plan = try RegAlloc.allocateWithLayout(allocator, isa, func, sched.block_order, sched.loop_depth, opts.ipra, opts.reserved_gpr_mask);
    }

    // Always certify in Debug builds or when `ROC_VERIFY_REGALLOC` developer diagnostic is set.
    if (builtin.mode == .debug or base.dev_diagnostics.isSet(.verify_regalloc)) {
        try RegAllocCertify.certifyWithOptions(isa, func, sched.block_order, &plan, opts.reserved_gpr_mask);
    }

    var cold_count: u32 = 0;
    for (sched.block_order) |bid| {
        if (func.blocks.items[bid.index()].is_cold) cold_count += 1;
    }

    var call_patches: std.ArrayList(CallPatch) = .empty;
    errdefer call_patches.deinit(allocator);
    var rc_helper_patches: std.ArrayList(RcHelperPatch) = .empty;
    errdefer rc_helper_patches.deinit(allocator);
    var builtin_call_patches: std.ArrayList(BuiltinCallPatch) = .empty;
    errdefer builtin_call_patches.deinit(allocator);
    var runtime_call_patches: std.ArrayList(RuntimeCallPatch) = .empty;
    errdefer runtime_call_patches.deinit(allocator);
    var addr_patches: std.ArrayList(AddrPatch) = .empty;
    errdefer addr_patches.deinit(allocator);
    var trap_stubs: std.ArrayList(TrapStub) = .empty;
    errdefer trap_stubs.deinit(allocator);

    const extra_frame = funcNeedsExtraFrame(func);
    const has_simd = funcUsesVec128(func);
    const has_jump_table = funcHasJumpTable(func);
    const win_trap_frame = ((isa == .x86_64_windows or isa == .aarch64_windows) and opts.emit_trap_stubs and funcHasTrap(func));
    const uses_frame = plan.callee_saved_used_mask != 0 or plan.fp_callee_saved_used_mask != 0 or plan.spill_slot_count != 0 or plan.vec_spill_slot_count != 0 or plan.call_points.len != 0 or func.local_stack_bytes != 0 or extra_frame or has_simd or (isa.isX86_64() and has_jump_table) or win_trap_frame;

    var extra_clobbered_gpr_mask: u32 = 0;
    var prologue_size: u32 = 0;
    var stack_alloc: u32 = 0;
    var epilogue_offset: u32 = 0;
    const code = switch (isa) {
        .aarch64, .aarch64_windows => try emitAArch64(allocator, isa, func, sched.block_order, &plan, opts.emit_trap_stubs, extra_frame, has_simd, opts.is_baseline_v1, &prologue_size, &stack_alloc, &epilogue_offset, &extra_clobbered_gpr_mask, &call_patches, &rc_helper_patches, &builtin_call_patches, &runtime_call_patches, &addr_patches, &trap_stubs),
        .x86_64, .x86_64_windows => try emitX86_64(allocator, isa, func, sched.block_order, &plan, opts.emit_trap_stubs, extra_frame, has_simd, opts.is_baseline_v1, &prologue_size, &stack_alloc, &call_patches, &rc_helper_patches, &builtin_call_patches, &runtime_call_patches, &addr_patches, &trap_stubs),
        .riscv64 => try emitRiscv64(allocator, func, sched.block_order, &plan),
    };

    const verified_rules: usize = switch (isa) {
        .aarch64, .aarch64_windows => a64_lower.verified_rule_count,
        .x86_64, .x86_64_windows => x64_lower.verified_rule_count,
        .riscv64 => rv64_lower.verified_rule_count,
    };

    return .{
        .allocator = allocator,
        .isa = isa,
        .code = code,
        .call_patches = try call_patches.toOwnedSlice(allocator),
        .rc_helper_patches = try rc_helper_patches.toOwnedSlice(allocator),
        .builtin_call_patches = try builtin_call_patches.toOwnedSlice(allocator),
        .runtime_call_patches = try runtime_call_patches.toOwnedSlice(allocator),
        .addr_patches = try addr_patches.toOwnedSlice(allocator),
        .trap_stubs = try trap_stubs.toOwnedSlice(allocator),
        .cold_block_count = cold_count,
        .spill_slot_count = plan.spill_slot_count,
        .local_stack_bytes = func.local_stack_bytes,
        .prologue_size = prologue_size,
        .stack_alloc = stack_alloc,
        .epilogue_offset = epilogue_offset,
        .uses_frame = uses_frame,
        .callee_saved_used_mask = plan.callee_saved_used_mask,
        .fp_callee_saved_used_mask = plan.fp_callee_saved_used_mask,
        .clobbered_gpr_mask = plan.clobbered_gpr_mask | extra_clobbered_gpr_mask,
        .clobbered_fpr_mask = plan.clobbered_fpr_mask,
        .verified_rule_count = verified_rules,
    };
}

fn funcNeedsExtraFrame(func: *const MachIR.Func) bool {
    if (func.callee_arg_pop_bytes > 0) return true;
    for (func.blocks.items) |blk| {
        for (blk.insts.items) |inst| {
            if (inst == .load_caller_arg or inst == .caller_arg_addr) return true;
        }
        if (blk.term == .tail_call and blk.term.tail_call.callee_arg_block_bytes > 0) return true;
    }
    return false;
}

fn funcHasTrap(func: *const MachIR.Func) bool {
    for (func.blocks.items) |blk| {
        if (blk.term == .trap) return true;
    }
    return false;
}

fn funcHasJumpTable(func: *const MachIR.Func) bool {
    for (func.blocks.items) |blk| {
        if (blk.term == .jump_table) return true;
    }
    return false;
}

fn funcUsesVec128(func: *const MachIR.Func) bool {
    for (func.vreg_classes.items) |rc| {
        if (rc == .vec128) return true;
    }
    return false;
}

// AArch64 (ARMv8-A) Emitter—uses Z3-verified `a64_enc` and `a64_lower` rules

const A64FixupKind = enum { b26, bcond19, cbz19, cbnz19, tbz14, tbnz14 };

const A64Fixup = struct {
    offset: usize,
    target: MachIR.BlockId,
    kind: A64FixupKind,
    cond_or_reg: u5,
    bit: u6 = 0,
};

const A64JumpTableFixup = struct {
    table_base: usize,
    entry_offset: usize,
    target: MachIR.BlockId,
};

inline fn a64AddShlReg(rm: u5, rn: u5, rd: u5, shift: u6) u32 {
    return a64_enc.addReg(1, rm, rn, rd) | (@as(u32, shift) << 10);
}

inline fn a64SubShlReg(rm: u5, rn: u5, rd: u5, shift: u6) u32 {
    return a64_enc.subReg(1, rm, rn, rd) | (@as(u32, shift) << 10);
}

inline fn a64Adr(rd: u5, imm21: i21) u32 {
    const u: u21 = @bitCast(imm21);
    const immlo: u32 = u & 3;
    const immhi: u32 = u >> 2;
    return (immlo << 29) | (@as(u32, 0x10) << 24) | (immhi << 5) | @as(u32, rd);
}

/// LDRSW Xt, [Xn, Xm, LSL #2] (sign-extended 32-bit jump-table offset load).
inline fn a64LdrswIdx(rt: u5, rn: u5, rm: u5) u32 {
    return 0xB8A0_7800 | (@as(u32, rm) << 16) | (@as(u32, rn) << 5) | @as(u32, rt);
}

fn a64Emit32(buf: *std.ArrayList(u8), allocator: Allocator, inst: u32) Allocator.Error!void {
    const bytes: [4]u8 = @bitCast(inst);
    try buf.appendSlice(allocator, &bytes);
}

/// Encode a single-run 64-bit bitmask immediate (`N = 1`, Z3 #256) into `(immr, imms)`.
fn a64EncodeBitmaskImm64(val: u64) ?struct { immr: u6, imms: u6 } {
    if (!MachOpt.isSingleRunBitmask64(val)) return null;
    const rot: u6 = if ((val & 1) == 0)
        @intCast(@ctz(val))
    else
        @intCast((64 - @as(u32, @clz(~val))) & 63);
    const rotated = std.math.rotr(u64, val, rot);
    const ones: u32 = @popCount(rotated);
    return .{
        .immr = @intCast((64 - @as(u32, rot)) & 63),
        .imms = @intCast(ones - 1),
    };
}

inline fn a64AndImm64(immr: u6, imms: u6, rn: u5, rd: u5) u32 {
    return 0x9240_0000 | (@as(u32, immr) << 16) | (@as(u32, imms) << 10) | (@as(u32, rn) << 5) | @as(u32, rd);
}

inline fn a64OrrImm64(immr: u6, imms: u6, rn: u5, rd: u5) u32 {
    return 0xB240_0000 | (@as(u32, immr) << 16) | (@as(u32, imms) << 10) | (@as(u32, rn) << 5) | @as(u32, rd);
}

inline fn a64EorImm64(immr: u6, imms: u6, rn: u5, rd: u5) u32 {
    return 0xD240_0000 | (@as(u32, immr) << 16) | (@as(u32, imms) << 10) | (@as(u32, rn) << 5) | @as(u32, rd);
}

inline fn a64TstImm64(immr: u6, imms: u6, rn: u5) u32 {
    return 0xF240_0000 | (@as(u32, immr) << 16) | (@as(u32, imms) << 10) | (@as(u32, rn) << 5) | 31;
}

inline fn a64RorImm(is_32bit: bool, shift: u6, rn: u5, rd: u5) u32 {
    if (is_32bit) {
        const s5: u5 = @truncate(shift);
        return 0x1380_0000 | (@as(u32, rn) << 16) | (@as(u32, s5) << 10) | (@as(u32, rn) << 5) | @as(u32, rd);
    }
    return 0x93C0_0000 | (@as(u32, rn) << 16) | (@as(u32, shift) << 10) | (@as(u32, rn) << 5) | @as(u32, rd);
}

inline fn a64Madd64(rm: u5, ra: u5, rn: u5, rd: u5) u32 {
    return 0x9B00_0000 | (@as(u32, rm) << 16) | (@as(u32, ra) << 10) | (@as(u32, rn) << 5) | @as(u32, rd);
}

inline fn a64Tbz(is_nz: bool, bit: u6, imm14: u14, rt: u5) u32 {
    const b5: u32 = @as(u32, bit >> 5) << 31;
    const op: u32 = if (is_nz) 0x3700_0000 else 0x3600_0000;
    const b40: u32 = @as(u32, bit & 31) << 19;
    return b5 | op | b40 | (@as(u32, imm14) << 5) | @as(u32, rt);
}

inline fn a64StpOff(imm7: u7, rt2: u5, rn: u5, rt1: u5) u32 {
    return 0xA900_0000 | (@as(u32, imm7) << 15) | (@as(u32, rt2) << 10) | (@as(u32, rn) << 5) | @as(u32, rt1);
}

inline fn a64LdpOff(imm7: u7, rt2: u5, rn: u5, rt1: u5) u32 {
    return 0xA940_0000 | (@as(u32, imm7) << 15) | (@as(u32, rt2) << 10) | (@as(u32, rn) << 5) | @as(u32, rt1);
}

inline fn a64FstpOff(imm7: u7, rt2: u5, rn: u5, rt1: u5) u32 {
    return 0x6D00_0000 | (@as(u32, imm7) << 15) | (@as(u32, rt2) << 10) | (@as(u32, rn) << 5) | @as(u32, rt1);
}

inline fn a64FldpOff(imm7: u7, rt2: u5, rn: u5, rt1: u5) u32 {
    return 0x6D40_0000 | (@as(u32, imm7) << 15) | (@as(u32, rt2) << 10) | (@as(u32, rn) << 5) | @as(u32, rt1);
}

fn a64EmitSaveCalleeRegs(
    buf: *std.ArrayList(u8),
    allocator: Allocator,
    saved_regs: []const u5,
    saved_fregs: []const u5,
) Allocator.Error!void {
    // Pair consecutive callee-saved GPRs and FPRs with signed-offset `STP` (Z3 #262).
    var idx: usize = 0;
    while (idx + 1 < saved_regs.len) : (idx += 2) {
        try a64Emit32(buf, allocator, a64StpOff(@intCast(idx), saved_regs[idx + 1], 31, saved_regs[idx]));
    }
    if (idx < saved_regs.len) {
        try a64Emit32(buf, allocator, a64_enc.strUoff(@intCast(idx), 31, saved_regs[idx]));
    }
    var fidx: usize = 0;
    while (fidx + 1 < saved_fregs.len) : (fidx += 2) {
        try a64Emit32(buf, allocator, a64FstpOff(@intCast(saved_regs.len + fidx), saved_fregs[fidx + 1], 31, saved_fregs[fidx]));
    }
    if (fidx < saved_fregs.len) {
        try a64Emit32(buf, allocator, a64_enc.fstrUoff(3, @intCast(saved_regs.len + fidx), 31, saved_fregs[fidx]));
    }
}

fn a64EmitRestoreCalleeRegs(
    buf: *std.ArrayList(u8),
    allocator: Allocator,
    saved_regs: []const u5,
    saved_fregs: []const u5,
) Allocator.Error!void {
    var idx: usize = 0;
    while (idx + 1 < saved_regs.len) : (idx += 2) {
        try a64Emit32(buf, allocator, a64LdpOff(@intCast(idx), saved_regs[idx + 1], 31, saved_regs[idx]));
    }
    if (idx < saved_regs.len) {
        try a64Emit32(buf, allocator, a64_enc.ldrUoff(@intCast(idx), 31, saved_regs[idx]));
    }
    var fidx: usize = 0;
    while (fidx + 1 < saved_fregs.len) : (fidx += 2) {
        try a64Emit32(buf, allocator, a64FldpOff(@intCast(saved_regs.len + fidx), saved_fregs[fidx + 1], 31, saved_fregs[fidx]));
    }
    if (fidx < saved_fregs.len) {
        try a64Emit32(buf, allocator, a64_enc.fldrUoff(3, @intCast(saved_regs.len + fidx), 31, saved_fregs[fidx]));
    }
}

/// Fixed Windows ARM64 callee-saved GPR pair slots (in 8-byte units from SP/FP),
/// matching `dev.object.coff.CoffWriter.arm64_pairs` 1-to-1 for COFF `.pdata`/`.xdata` SEH unwind.
const a64_win_callee_pairs = [_]struct { reg: u5, slot: u7 }{
    .{ .reg = 19, .slot = 2 }, // [SP + 16]
    .{ .reg = 21, .slot = 4 }, // [SP + 32]
    .{ .reg = 23, .slot = 6 }, // [SP + 48]
    .{ .reg = 25, .slot = 8 }, // [SP + 64]
    .{ .reg = 27, .slot = 10 }, // [SP + 80]
};

inline fn a64WinPairUsed(mask: u32, reg: u5) bool {
    return (mask & ((@as(u32, 1) << reg) | (@as(u32, 1) << (reg + 1)))) != 0;
}

fn a64WinHeaderSlots(callee_saved_mask: u32) usize {
    var end_slots: usize = 2; // 16 bytes for saved (X29, X30) at [SP + 0..15]
    for (a64_win_callee_pairs) |pair| {
        if (a64WinPairUsed(callee_saved_mask, pair.reg)) {
            end_slots = @as(usize, pair.slot) + 2;
        }
    }
    return end_slots;
}

fn a64EmitWinFrameAlloc(buf: *std.ArrayList(u8), allocator: Allocator, frame_bytes: u32) Allocator.Error!void {
    std.debug.assert(frame_bytes >= 16 and (frame_bytes % 16) == 0);
    if (frame_bytes <= 504) {
        const neg_slots: u7 = @bitCast(-@as(i7, @intCast(frame_bytes / 8)));
        try a64Emit32(buf, allocator, a64_enc.stpPre(neg_slots, 30, 31, 29)); // stp x29, x30, [sp, #-frame]!
    } else if (frame_bytes < 4096) {
        try a64Emit32(buf, allocator, a64_enc.subImm(1, @intCast(frame_bytes), 31, 31));
        try a64Emit32(buf, allocator, a64StpOff(0, 30, 31, 29)); // stp x29, x30, [sp, #0]
    } else {
        // Exact 4096-byte page-probing chunks matching `CoffWriter.appendArm64AllocChunks`.
        var rem = frame_bytes;
        while (rem > 0) {
            const chunk = @min(rem, 4096);
            if (chunk == 4096) {
                try a64Emit32(buf, allocator, a64_enc.subImm(1, 1, 31, 31) | (@as(u32, 1) << 22)); // sub sp, sp, #1, lsl #12
            } else {
                try a64Emit32(buf, allocator, a64_enc.subImm(1, @intCast(chunk), 31, 31));
            }
            try a64Emit32(buf, allocator, a64_enc.strUoff(0, 31, 31)); // str xzr, [sp]
            rem -= chunk;
        }
        try a64Emit32(buf, allocator, a64StpOff(0, 30, 31, 29)); // stp x29, x30, [sp, #0]
    }
}

fn a64EmitWinFrameFree(buf: *std.ArrayList(u8), allocator: Allocator, frame_bytes: u32, scratch: u5) Allocator.Error!void {
    std.debug.assert(frame_bytes >= 16 and (frame_bytes % 16) == 0);
    if (frame_bytes <= 504) {
        const pos_slots: u7 = @intCast(frame_bytes / 8);
        try a64Emit32(buf, allocator, a64_enc.ldpPost(pos_slots, 30, 31, 29)); // ldp x29, x30, [sp], #frame
    } else {
        try a64Emit32(buf, allocator, a64LdpOff(0, 30, 31, 29)); // ldp x29, x30, [sp, #0]
        try a64EmitAddSp(buf, allocator, frame_bytes, scratch);
    }
}

fn a64EmitWinSaveGprPairs(buf: *std.ArrayList(u8), allocator: Allocator, callee_saved_mask: u32) Allocator.Error!void {
    for (a64_win_callee_pairs) |pair| {
        if (a64WinPairUsed(callee_saved_mask, pair.reg)) {
            try a64Emit32(buf, allocator, a64StpOff(pair.slot, pair.reg + 1, 31, pair.reg));
        }
    }
}

fn a64EmitWinRestoreGprPairs(buf: *std.ArrayList(u8), allocator: Allocator, callee_saved_mask: u32) Allocator.Error!void {
    for (a64_win_callee_pairs) |pair| {
        if (a64WinPairUsed(callee_saved_mask, pair.reg)) {
            try a64Emit32(buf, allocator, a64LdpOff(pair.slot, pair.reg + 1, 31, pair.reg));
        }
    }
}

fn a64EmitWinSaveFregs(buf: *std.ArrayList(u8), allocator: Allocator, saved_fregs: []const u5, base_slots: usize) Allocator.Error!void {
    var fidx: usize = 0;
    while (fidx + 1 < saved_fregs.len) : (fidx += 2) {
        try a64Emit32(buf, allocator, a64FstpOff(@intCast(base_slots + fidx), saved_fregs[fidx + 1], 31, saved_fregs[fidx]));
    }
    if (fidx < saved_fregs.len) {
        try a64Emit32(buf, allocator, a64_enc.fstrUoff(3, @intCast(base_slots + fidx), 31, saved_fregs[fidx]));
    }
}

fn a64EmitWinRestoreFregs(buf: *std.ArrayList(u8), allocator: Allocator, saved_fregs: []const u5, base_slots: usize) Allocator.Error!void {
    var fidx: usize = 0;
    while (fidx + 1 < saved_fregs.len) : (fidx += 2) {
        try a64Emit32(buf, allocator, a64FldpOff(@intCast(base_slots + fidx), saved_fregs[fidx + 1], 31, saved_fregs[fidx]));
    }
    if (fidx < saved_fregs.len) {
        try a64Emit32(buf, allocator, a64_enc.fldrUoff(3, @intCast(base_slots + fidx), 31, saved_fregs[fidx]));
    }
}

inline fn a64LoadMemIdx(kind: MachIR.MemKind, scaled: bool, rm: u5, rn: u5, rt: u5) u32 {
    const base_op: u32 = switch (kind) {
        .u8 => 0x3860_6800,
        .i8 => 0x38A0_6800,
        .u16 => 0x7860_6800,
        .i16 => 0x78A0_6800,
        .u32 => 0xB860_6800,
        .i32 => 0xB8A0_6800,
        .u64 => 0xF860_6800,
        .f32 => 0xBC60_6800,
        .f64 => 0xFC60_6800,
    };
    const s_bit: u32 = if (scaled) (@as(u32, 1) << 12) else 0;
    return base_op | s_bit | (@as(u32, rm) << 16) | (@as(u32, rn) << 5) | @as(u32, rt);
}

inline fn a64StoreMemIdx(kind: MachIR.MemKind, scaled: bool, rm: u5, rn: u5, rt: u5) u32 {
    const base_op: u32 = switch (kind) {
        .u8, .i8 => 0x3820_6800,
        .u16, .i16 => 0x7820_6800,
        .u32, .i32 => 0xB820_6800,
        .u64 => 0xF820_6800,
        .f32 => 0xBC20_6800,
        .f64 => 0xFC20_6800,
    };
    const s_bit: u32 = if (scaled) (@as(u32, 1) << 12) else 0;
    return base_op | s_bit | (@as(u32, rm) << 16) | (@as(u32, rn) << 5) | @as(u32, rt);
}

fn a64EmitConst64(buf: *std.ArrayList(u8), allocator: Allocator, rd: u5, value: i64) Allocator.Error!void {
    const u: u64 = @bitCast(value);
    const inv: u64 = ~u;
    if (inv <= 0xFFFF) {
        try a64Emit32(buf, allocator, a64_enc.movn(1, 0, @truncate(inv), rd));
        return;
    }
    const p0: u16 = @truncate(u);
    const p1: u16 = @truncate(u >> 16);
    const p2: u16 = @truncate(u >> 32);
    const p3: u16 = @truncate(u >> 48);
    // Single-instruction `MOVZ` if only one 16-bit halfword is non-zero; otherwise
    // check single-instruction logical bitmask immediate (`ORR Xd, XZR, #imm`).
    const nonzero_chunks: u32 = @as(u32, @intFromBool(p0 != 0)) + @as(u32, @intFromBool(p1 != 0)) + @as(u32, @intFromBool(p2 != 0)) + @as(u32, @intFromBool(p3 != 0));
    if (nonzero_chunks == 0) {
        try a64Emit32(buf, allocator, a64_enc.movz(1, 0, 0, rd));
        return;
    }
    if (nonzero_chunks == 1) {
        if (p0 != 0) {
            try a64Emit32(buf, allocator, a64_enc.movz(1, 0, p0, rd));
        } else if (p1 != 0) {
            try a64Emit32(buf, allocator, a64_enc.movz(1, 1, p1, rd));
        } else if (p2 != 0) {
            try a64Emit32(buf, allocator, a64_enc.movz(1, 2, p2, rd));
        } else {
            try a64Emit32(buf, allocator, a64_enc.movz(1, 3, p3, rd));
        }
        return;
    }
    if (a64EncodeBitmaskImm64(u)) |enc| {
        try a64Emit32(buf, allocator, a64OrrImm64(enc.immr, enc.imms, 31, rd));
        return;
    }
    try a64Emit32(buf, allocator, a64_enc.movz(1, 0, p0, rd));
    if (p1 != 0) try a64Emit32(buf, allocator, a64_enc.movk(1, 1, p1, rd));
    if (p2 != 0) try a64Emit32(buf, allocator, a64_enc.movk(1, 2, p2, rd));
    if (p3 != 0) try a64Emit32(buf, allocator, a64_enc.movk(1, 3, p3, rd));
}

/// Emit a cycle-safe parallel register-to-register move (`dsts[i] = srcs[i]`) on AArch64,
/// breaking cycles via `scratch`.
fn a64EmitParallelMoves(
    buf: *std.ArrayList(u8),
    allocator: Allocator,
    src_regs_in: []const u5,
    dst_regs_in: []const u5,
    scratch: u5,
) Allocator.Error!void {
    std.debug.assert(src_regs_in.len == dst_regs_in.len and src_regs_in.len <= 12);
    var srcs: [12]u5 = @splat(0);
    var dsts: [12]u5 = @splat(0);
    var count: usize = 0;
    for (src_regs_in, dst_regs_in) |s, d| {
        if (s != d) {
            srcs[count] = s;
            dsts[count] = d;
            count += 1;
        }
    }
    var done: [12]bool = @splat(false);
    var remaining = count;
    while (remaining > 0) {
        var progressed = false;
        for (0..count) |i| {
            if (done[i]) continue;
            var dst_is_needed = false;
            for (0..count) |j| {
                if (!done[j] and j != i and srcs[j] == dsts[i]) {
                    dst_is_needed = true;
                    break;
                }
            }
            if (!dst_is_needed) {
                try a64Emit32(buf, allocator, a64_enc.orrReg(1, srcs[i], 31, dsts[i]));
                done[i] = true;
                remaining -= 1;
                progressed = true;
                break;
            }
        }
        if (!progressed) {
            for (0..count) |i| {
                if (!done[i]) {
                    try a64Emit32(buf, allocator, a64_enc.orrReg(1, srcs[i], 31, scratch));
                    const old_src = srcs[i];
                    for (0..count) |j| {
                        if (!done[j] and srcs[j] == old_src) srcs[j] = scratch;
                    }
                    break;
                }
            }
        }
    }
}

fn a64CondCode(cond: MachIR.CondKind) u4 {
    return switch (cond) {
        .eq => 0x0,
        .ne => 0x1,
        .ge_u => 0x2, // CS/HS
        .lt_u => 0x3, // CC/LO
        .gt_u => 0x8, // HI
        .le_u => 0x9, // LS
        .ge_s => 0xA, // GE
        .lt_s => 0xB, // LT
        .gt_s => 0xC, // GT
        .le_s => 0xD, // LE
    };
}

/// IEEE-754 exact AArch64 condition codes after `FCMP Dn, Dm` (NaN produces NZCV=0011).
/// Every predicate satisfies `cc ^ 1 == exact boolean negation including NaN`.
fn a64FloatCondCode(cond: MachIR.CondKind) u4 {
    return switch (cond) {
        .eq => 0x0, // EQ (Z==1; false on NaN)
        .ne => 0x1, // NE (Z==0; true on NaN)
        .lt_s, .lt_u => 0x4, // MI (N==1; false on NaN)
        .le_s, .le_u => 0x9, // LS (C==0 || Z==1; false on NaN)
        .gt_s, .gt_u => 0xC, // GT (Z==0 && N==V; false on NaN)
        .ge_s, .ge_u => 0xA, // GE (N==V; false on NaN)
    };
}

/// Emit a cycle-safe parallel FPR-to-FPR move (`dsts[i] = srcs[i]`) on AArch64,
/// breaking cycles via `fscratch`.
fn a64EmitParallelFpMoves(
    buf: *std.ArrayList(u8),
    allocator: Allocator,
    src_regs_in: []const u5,
    dst_regs_in: []const u5,
    fscratch: u5,
) Allocator.Error!void {
    std.debug.assert(src_regs_in.len == dst_regs_in.len and src_regs_in.len <= 12);
    var srcs: [12]u5 = @splat(0);
    var dsts: [12]u5 = @splat(0);
    var count: usize = 0;
    for (src_regs_in, dst_regs_in) |s, d| {
        if (s != d) {
            srcs[count] = s;
            dsts[count] = d;
            count += 1;
        }
    }
    var done: [12]bool = @splat(false);
    var remaining = count;
    while (remaining > 0) {
        var progressed = false;
        for (0..count) |i| {
            if (done[i]) continue;
            var dst_is_needed = false;
            for (0..count) |j| {
                if (!done[j] and j != i and srcs[j] == dsts[i]) {
                    dst_is_needed = true;
                    break;
                }
            }
            if (!dst_is_needed) {
                try a64Emit32(buf, allocator, a64_enc.fmovReg(1, srcs[i], dsts[i]));
                done[i] = true;
                remaining -= 1;
                progressed = true;
                break;
            }
        }
        if (!progressed) {
            for (0..count) |i| {
                if (!done[i]) {
                    try a64Emit32(buf, allocator, a64_enc.fmovReg(1, srcs[i], fscratch));
                    const old_src = srcs[i];
                    for (0..count) |j| {
                        if (!done[j] and srcs[j] == old_src) srcs[j] = fscratch;
                    }
                    break;
                }
            }
        }
    }
}

fn a64EmitSubSpProbed(buf: *std.ArrayList(u8), allocator: Allocator, bytes: u32, scratch: u5) Allocator.Error!void {
    if (bytes == 0) return;
    if (bytes <= 4095) {
        try a64Emit32(buf, allocator, a64_enc.subImm(1, @intCast(bytes), 31, 31));
        return;
    }
    const chunks: u32 = bytes / 4080;
    const rem: u12 = @intCast(bytes % 4080);
    if (chunks <= 4) {
        for (0..chunks) |_| {
            try a64Emit32(buf, allocator, a64_enc.subImm(1, 4080, 31, 31));
            try a64Emit32(buf, allocator, a64_enc.strUoff(0, 31, 31)); // str xzr, [sp] (probe)
        }
    } else {
        try a64EmitConst64(buf, allocator, scratch, @intCast(chunks));
        try a64Emit32(buf, allocator, a64_enc.subImm(1, 4080, 31, 31));
        try a64Emit32(buf, allocator, a64_enc.strUoff(0, 31, 31)); // str xzr, [sp] (probe)
        try a64Emit32(buf, allocator, a64_enc.subsImm(1, 1, scratch, scratch));
        const neg3: u19 = @bitCast(@as(i19, -3));
        try a64Emit32(buf, allocator, a64_enc.bCond(neg3, 0x1)); // b.ne -12
    }
    if (rem > 0) {
        try a64Emit32(buf, allocator, a64_enc.subImm(1, rem, 31, 31));
        try a64Emit32(buf, allocator, a64_enc.strUoff(0, 31, 31)); // str xzr, [sp] (probe remainder page)
    }
}

fn a64EmitAddSp(buf: *std.ArrayList(u8), allocator: Allocator, bytes: u32, scratch: u5) Allocator.Error!void {
    if (bytes == 0) return;
    if (bytes <= 4095) {
        try a64Emit32(buf, allocator, a64_enc.addImm(1, @intCast(bytes), 31, 31));
    } else {
        try a64EmitConst64(buf, allocator, scratch, @intCast(bytes));
        try a64Emit32(buf, allocator, a64_enc.addExtReg(1, scratch, 31, 31));
    }
}

fn a64EmitSpAddr(buf: *std.ArrayList(u8), allocator: Allocator, byte_offset: u32, dst: u5, scratch: u5) Allocator.Error!void {
    if (byte_offset <= 4095) {
        try a64Emit32(buf, allocator, a64_enc.addImm(1, @intCast(byte_offset), 31, dst));
    } else {
        try a64EmitConst64(buf, allocator, scratch, @intCast(byte_offset));
        try a64Emit32(buf, allocator, a64_enc.addExtReg(1, scratch, 31, dst));
    }
}

fn a64EmitLoadSp64(buf: *std.ArrayList(u8), allocator: Allocator, byte_offset: u32, dst: u5, scratch: u5) Allocator.Error!void {
    const slot = byte_offset / 8;
    if (slot <= 4095 and (byte_offset & 7) == 0) {
        try a64Emit32(buf, allocator, a64_enc.ldrUoff(@intCast(slot), 31, dst));
    } else {
        try a64EmitSpAddr(buf, allocator, byte_offset, scratch, scratch);
        try a64Emit32(buf, allocator, a64_enc.ldrUoff(0, scratch, dst));
    }
}

/// Z3 rule #286: Zero-frame leaf early-return shrink-wrapping for AArch64.
/// When a frame-needing function's entry block tests an incoming GPR parameter
/// (optionally via 0..2 pure zero-ext/mask/mov instructions) and branches directly
/// to a pure leaf return block (returning 0..4 GPR values via `ret` or `ret_multi`
/// with no calls, loads, or stack usage), emit the fast check and leaf return BEFORE
/// `stp x29, x30` / callee-save spills. On the slow path, all ABI argument registers
/// (`x0..x7`, `d0..d7`), `sp`, `fp`, `lr`, and callee-saved regs remain intact.
/// Returns `slow_bid` if `b0.insts` is empty (so `b0` on the slow path can jump
/// straight to `slow_bid`), or `null` if `b0` should execute normally after prologue.
fn a64TryEmitLeafEarlyReturn(
    buf: *std.ArrayList(u8),
    allocator: Allocator,
    func: *const MachIR.Func,
    abi: InternalAbi.AbiSpec,
    ip0: u5,
    ip1: u5,
    extra_clobbered_gpr_mask: *u32,
) Allocator.Error!?MachIR.BlockId {
    if (func.blocks.items.len < 2 or func.callee_arg_pop_bytes != 0) return null;
    const b0 = &func.blocks.items[0];
    if (b0.insts.items.len > 2) return null;

    // Ensure entry block 0 has zero predecessors (never a loop header).
    for (func.blocks.items) |*b| {
        const hits_entry: bool = switch (b.term) {
            .jump => |t| t == .entry,
            .branch_nz => |br| br.if_nonzero == .entry or br.if_zero == .entry,
            .branch_cmp => |br| br.if_true == .entry or br.if_false == .entry,
            .branch_cmp_imm => |br| br.if_true == .entry or br.if_false == .entry,
            .branch_bit => |br| br.if_set == .entry or br.if_clear == .entry,
            .branch_fcmp => |br| br.if_true == .entry or br.if_false == .entry,
            .jump_table => |jt| blk: {
                for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |t| {
                    if (t == .entry) break :blk true;
                }
                break :blk false;
            },
            .ret, .tail_call, .trap => false,
        };
        if (hits_entry) return null;
    }

    // Map incoming GPR parameters to their ABI registers (`x0..x7`).
    const VRegMap = struct {
        vrs: [16]MachIR.VReg = undefined,
        regs: [16]u5 = undefined,
        len: usize = 0,

        fn get(self: *const @This(), vr: MachIR.VReg) ?u5 {
            var i: usize = self.len;
            while (i > 0) {
                i -= 1;
                if (self.vrs[i] == vr) return self.regs[i];
            }
            return null;
        }
        fn put(self: *@This(), vr: MachIR.VReg, r: u5) bool {
            if (self.len >= self.vrs.len) return false;
            self.vrs[self.len] = vr;
            self.regs[self.len] = r;
            self.len += 1;
            return true;
        }
    };

    var entry_map = VRegMap{};
    switch (func.calling_conv) {
        .c_abi => {
            var gpr_i: usize = 0;
            for (func.params.items) |p_vr| {
                switch (func.vregClass(p_vr)) {
                    .gpr => {
                        if (gpr_i >= abi.arg_regs.len) break;
                        if (!entry_map.put(p_vr, @intCast(abi.arg_regs[gpr_i]))) return null;
                        gpr_i += 1;
                    },
                    .fpr, .vec128 => {},
                }
            }
        },
        .roc_internal => {
            for (func.params.items, 0..) |p_vr, pi| {
                if (pi >= abi.arg_regs.len) break;
                if (func.vregClass(p_vr) == .gpr) {
                    if (!entry_map.put(p_vr, @intCast(abi.arg_regs[pi]))) return null;
                }
            }
        },
    }

    const PureInstOk = struct {
        fn check(inst: MachIR.Inst, map: *VRegMap, dst_reg: u5) bool {
            if (inst == .const_i64) return map.put(inst.const_i64.dst, dst_reg);
            if (inst == .mov) return map.get(inst.mov.src) != null and map.put(inst.mov.dst, dst_reg);
            if (inst == .zext) return map.get(inst.zext.src) != null and map.put(inst.zext.dst, dst_reg);
            if (inst == .bit_and_imm) return map.get(inst.bit_and_imm.lhs) != null and map.put(inst.bit_and_imm.dst, dst_reg);
            if (inst == .add_imm) return map.get(inst.add_imm.lhs) != null and inst.add_imm.imm >= -4095 and inst.add_imm.imm <= 4095 and map.put(inst.add_imm.dst, dst_reg);
            if (inst == .sub_imm) return map.get(inst.sub_imm.lhs) != null and inst.sub_imm.imm >= -4095 and inst.sub_imm.imm <= 4095 and map.put(inst.sub_imm.dst, dst_reg);
            return false;
        }
        fn emit(b: *std.ArrayList(u8), alloc: Allocator, inst: MachIR.Inst, map: *VRegMap, dst_reg: u5, scratch_ip1: u5) Allocator.Error!void {
            if (inst == .const_i64) {
                const i = inst.const_i64;
                try a64EmitConst64(b, alloc, dst_reg, i.value);
                _ = map.put(i.dst, dst_reg);
            } else if (inst == .mov) {
                const i = inst.mov;
                const sr = map.get(i.src).?;
                if (dst_reg != sr) try a64Emit32(b, alloc, a64_enc.orrReg(1, sr, 31, dst_reg));
                _ = map.put(i.dst, dst_reg);
            } else if (inst == .zext) {
                const i = inst.zext;
                const sr = map.get(i.src).?;
                const imms: u6 = @intCast(i.from_bits - 1);
                try a64Emit32(b, alloc, a64_enc.ubfm(1, 1, 0, imms, sr, dst_reg));
                _ = map.put(i.dst, dst_reg);
            } else if (inst == .bit_and_imm) {
                const i = inst.bit_and_imm;
                const lr = map.get(i.lhs).?;
                if (a64EncodeBitmaskImm64(i.imm)) |enc| {
                    try a64Emit32(b, alloc, a64AndImm64(enc.immr, enc.imms, lr, dst_reg));
                } else {
                    try a64EmitConst64(b, alloc, scratch_ip1, @bitCast(i.imm));
                    try a64Emit32(b, alloc, a64_enc.andReg(1, scratch_ip1, lr, dst_reg));
                }
                _ = map.put(i.dst, dst_reg);
            } else if (inst == .add_imm) {
                const i = inst.add_imm;
                const lr = map.get(i.lhs).?;
                if (i.imm >= 0) {
                    try a64Emit32(b, alloc, a64_enc.addImm(1, @intCast(i.imm), lr, dst_reg));
                } else {
                    try a64Emit32(b, alloc, a64_enc.subImm(1, @intCast(-i.imm), lr, dst_reg));
                }
                _ = map.put(i.dst, dst_reg);
            } else if (inst == .sub_imm) {
                const i = inst.sub_imm;
                const lr = map.get(i.lhs).?;
                if (i.imm >= 0) {
                    try a64Emit32(b, alloc, a64_enc.subImm(1, @intCast(i.imm), lr, dst_reg));
                } else {
                    try a64Emit32(b, alloc, a64_enc.addImm(1, @intCast(-i.imm), lr, dst_reg));
                }
                _ = map.put(i.dst, dst_reg);
            } else {
                unreachable; // checked by PureInstOk.check
            }
        }
    };

    // Check `b0` pre-branch instructions (assigned to caller-saved temps `x9`, `x10`).
    var probe_entry_map = entry_map;
    for (b0.insts.items, 0..) |inst, idx| {
        if (!PureInstOk.check(inst, &probe_entry_map, @intCast(9 + idx))) return null;
    }

    // Extract the 2-way entry branch targets and verify branch operands are available.
    const BranchTargets = struct { a: MachIR.BlockId, b: MachIR.BlockId };
    const targets: BranchTargets = switch (b0.term) {
        .branch_nz => |br| blk: {
            if (probe_entry_map.get(br.cond) == null) return null;
            break :blk .{ .a = br.if_zero, .b = br.if_nonzero };
        },
        .branch_cmp => |br| blk: {
            if (probe_entry_map.get(br.lhs) == null or probe_entry_map.get(br.rhs) == null) return null;
            break :blk .{ .a = br.if_true, .b = br.if_false };
        },
        .branch_cmp_imm => |br| blk: {
            if (probe_entry_map.get(br.lhs) == null) return null;
            break :blk .{ .a = br.if_true, .b = br.if_false };
        },
        .branch_bit => |br| blk: {
            if (probe_entry_map.get(br.lhs) == null) return null;
            break :blk .{ .a = br.if_clear, .b = br.if_set };
        },
        .jump, .branch_fcmp, .jump_table, .ret, .tail_call, .trap => return null,
    };
    if (targets.a == targets.b) return null;

    // Check whether a target block is a pure GPR-only leaf return block (<= 4 insts),
    // either ending directly in `.ret` or jumping in 1 hop to an empty `.ret` block (Z3 #290).
    const resolveLeafRet = struct {
        fn get(f: *const MachIR.Func, bid: MachIR.BlockId) ?@FieldType(MachIR.Terminator, "ret") {
            const blk = &f.blocks.items[bid.index()];
            return switch (blk.term) {
                .ret => |r| r,
                .jump => |tgt| blk2: {
                    const tblk = &f.blocks.items[tgt.index()];
                    if (tblk.insts.items.len == 0 and tblk.term == .ret) break :blk2 tblk.term.ret;
                    break :blk2 null;
                },
                .branch_nz, .branch_cmp, .branch_cmp_imm, .branch_bit, .branch_fcmp, .jump_table, .tail_call, .trap => null,
            };
        }
    }.get;

    const isPureLeafRet = struct {
        fn check(f: *const MachIR.Func, bid: MachIR.BlockId, base_map: VRegMap, max_rets: usize) bool {
            const blk = &f.blocks.items[bid.index()];
            if (blk.insts.items.len > 4) return false;
            var m = base_map;
            for (blk.insts.items, 0..) |inst, idx| {
                if (!PureInstOk.check(inst, &m, @intCast(11 + idx))) return false;
            }
            const r = resolveLeafRet(f, bid) orelse return false;
            if (r.count > max_rets) return false;
            for (0..r.count) |k| {
                const v = r.values[k];
                if (f.vregClass(v) != .gpr) return false;
                if (m.get(v) == null) return false;
            }
            return true;
        }
    }.check;

    const a_is_leaf = isPureLeafRet(func, targets.a, probe_entry_map, abi.ret_regs.len);
    const b_is_leaf = !a_is_leaf and isPureLeafRet(func, targets.b, probe_entry_map, abi.ret_regs.len);
    if (!a_is_leaf and !b_is_leaf) return null;
    const leaf_is_a = a_is_leaf;
    const leaf_bid = if (leaf_is_a) targets.a else targets.b;
    const slow_bid = if (leaf_is_a) targets.b else targets.a;

    // 1. Emit `b0`'s 0..2 pure instructions into `x9..x10` (preserves all `x0..x7`).
    var live_map = entry_map;
    for (b0.insts.items, 0..) |inst, idx| {
        const dst_r: u5 = @intCast(9 + idx);
        try PureInstOk.emit(buf, allocator, inst, &live_map, dst_r, ip1);
        extra_clobbered_gpr_mask.* |= @as(u32, 1) << dst_r;
    }

    // 2. Emit branch-to-slow-path (falling through into the leaf return path).
    const SlowBrKind = enum { cbz, cbnz, bcond, tbz, tbnz };
    var br_kind: SlowBrKind = undefined;
    var br_cond_or_reg: u5 = 0;
    var br_bit: u6 = 0;
    var br_off: usize = 0;
    switch (b0.term) {
        .branch_nz => |br| {
            const cr = live_map.get(br.cond).?;
            br_off = buf.items.len;
            br_cond_or_reg = cr;
            // `a` = if_zero, `b` = if_nonzero. If leaf is `a`, branch to slow when nonzero (`cbnz`).
            br_kind = if (leaf_is_a) .cbnz else .cbz;
            try a64Emit32(buf, allocator, 0);
        },
        .branch_cmp => |br| {
            const lr = live_map.get(br.lhs).?;
            const rr = live_map.get(br.rhs).?;
            try a64Emit32(buf, allocator, a64_enc.subsReg(1, rr, lr, 31));
            const cc = a64CondCode(br.cond);
            br_off = buf.items.len;
            // `a` = if_true, `b` = if_false. If leaf is `a`, branch to slow on inverted cc.
            br_cond_or_reg = if (leaf_is_a) (cc ^ 1) else cc;
            br_kind = .bcond;
            try a64Emit32(buf, allocator, 0);
        },
        .branch_cmp_imm => |br| {
            const lr = live_map.get(br.lhs).?;
            if (br.imm >= 0 and br.imm <= 4095) {
                try a64Emit32(buf, allocator, a64_enc.subsImm(1, @intCast(br.imm), lr, 31));
            } else if (br.imm < 0 and br.imm >= -4095) {
                try a64Emit32(buf, allocator, a64_enc.addsImm(1, @intCast(-br.imm), lr, 31));
            } else {
                try a64EmitConst64(buf, allocator, ip1, br.imm);
                try a64Emit32(buf, allocator, a64_enc.subsReg(1, ip1, lr, 31));
            }
            const cc = a64CondCode(br.cond);
            br_off = buf.items.len;
            br_cond_or_reg = if (leaf_is_a) (cc ^ 1) else cc;
            br_kind = .bcond;
            try a64Emit32(buf, allocator, 0);
        },
        .branch_bit => |br| {
            const lr = live_map.get(br.lhs).?;
            br_off = buf.items.len;
            br_cond_or_reg = lr;
            br_bit = br.bit;
            // `a` = if_clear, `b` = if_set. If leaf is `a`, branch to slow when set (`tbnz`).
            br_kind = if (leaf_is_a) .tbnz else .tbz;
            try a64Emit32(buf, allocator, 0);
        },
        .jump, .branch_fcmp, .jump_table, .ret, .tail_call, .trap => unreachable, // checked above
    }

    // 3. Emit leaf block instructions into `x11..x14`, move return values, and `ret`.
    const leaf_blk = &func.blocks.items[leaf_bid.index()];
    for (leaf_blk.insts.items, 0..) |inst, idx| {
        const dst_r: u5 = @intCast(11 + idx);
        try PureInstOk.emit(buf, allocator, inst, &live_map, dst_r, ip1);
        extra_clobbered_gpr_mask.* |= @as(u32, 1) << dst_r;
    }
    const leaf_ret = resolveLeafRet(func, leaf_bid) orelse unreachable; // checked by isPureLeafRet
    {
        var srcs: [3]u5 = @splat(0);
        var dsts: [3]u5 = @splat(0);
        for (0..leaf_ret.count) |k| {
            srcs[k] = live_map.get(leaf_ret.values[k]).?;
            dsts[k] = @intCast(abi.ret_regs[k]);
            extra_clobbered_gpr_mask.* |= @as(u32, 1) << dsts[k];
        }
        try a64EmitParallelMoves(buf, allocator, srcs[0..leaf_ret.count], dsts[0..leaf_ret.count], ip0);
    }
    extra_clobbered_gpr_mask.* |= (@as(u32, 1) << ip0) | (@as(u32, 1) << ip1);
    try a64Emit32(buf, allocator, a64_enc.retReg(30));

    // 4. Patch the slow-path branch to right here (immediately before the prologue).
    const slow_off = buf.items.len;
    const delta_words: i64 = @divExact(@as(i64, @intCast(slow_off)) - @as(i64, @intCast(br_off)), 4);
    const patched: u32 = switch (br_kind) {
        .cbz => a64_enc.cbz(1, @bitCast(@as(i19, @intCast(delta_words))), br_cond_or_reg),
        .cbnz => a64_enc.cbnz(1, @bitCast(@as(i19, @intCast(delta_words))), br_cond_or_reg),
        .bcond => a64_enc.bCond(@bitCast(@as(i19, @intCast(delta_words))), @truncate(br_cond_or_reg)),
        .tbz => a64Tbz(false, br_bit, @bitCast(@as(i14, @intCast(delta_words))), br_cond_or_reg),
        .tbnz => a64Tbz(true, br_bit, @bitCast(@as(i14, @intCast(delta_words))), br_cond_or_reg),
    };
    const raw: [4]u8 = @bitCast(patched);
    @memcpy(buf.items[br_off .. br_off + 4], &raw);

    if (b0.insts.items.len == 0) return slow_bid;
    // If every VReg defined in `b0` is only used inside `b0` or `leaf_bid` (never in `slow_bid` or elsewhere),
    // the slow path can jump straight to `slow_bid` after the prologue without re-evaluating `b0`'s branch!
    var b0_defs_local = true;
    for (b0.insts.items) |b0_inst| {
        for (b0_inst.operands().defSlice()) |d| {
            if (d == .none) continue;
            for (func.blocks.items, 0..) |*ob, obi| {
                if (obi == 0 or obi == leaf_bid.index()) continue;
                for (ob.insts.items) |oi| {
                    for (oi.operands().useSlice()) |u| {
                        if (u == d) {
                            b0_defs_local = false;
                            break;
                        }
                    }
                    if (!b0_defs_local) break;
                }
                if (!b0_defs_local) break;
                const t_uses = ob.term.uses();
                for (0..ob.term.useCount()) |k| {
                    if (t_uses[k] == d) {
                        b0_defs_local = false;
                        break;
                    }
                }
                if (!b0_defs_local) break;
            }
            if (!b0_defs_local) break;
        }
        if (!b0_defs_local) break;
    }
    return if (b0_defs_local) slow_bid else null;
}

/// Z3 #311: Zero-frame sret leaf early-return shrink-wrapping before prologue.
/// Detects functions whose entry block initializes only local stack slots and branches
/// on a GPR parameter (`x1..x7`) to a leaf block that writes a constant static-rodata
/// (or constant-word) aggregate into the sret pointer (`params[0]`, `x0`) and returns
/// void. Emits the fast leaf copy directly into `[x0]` before the prologue and branches
/// to the prologue on the slow path with all incoming argument registers untouched.
fn a64TryEmitSretLeafEarlyReturn(
    buf: *std.ArrayList(u8),
    allocator: Allocator,
    func: *const MachIR.Func,
    abi: InternalAbi.AbiSpec,
    ip0: u5,
    ip1: u5,
    extra_clobbered_gpr_mask: *u32,
    addr_patches: *std.ArrayList(AddrPatch),
) Allocator.Error!bool {
    if (func.blocks.items.len < 2 or func.callee_arg_pop_bytes != 0 or func.params.items.len < 2) return false;
    if (func.vregClass(func.params.items[0]) != .gpr) return false;
    if (abi.arg_regs.len < 2 or abi.arg_regs[0] != 0) return false;

    const b0 = &func.blocks.items[0];
    if (b0.insts.items.len > 24) return false;

    // Ensure entry block 0 has zero predecessors (never a loop header).
    for (func.blocks.items) |*b| {
        const hits_entry: bool = switch (b.term) {
            .jump => |t| t == .entry,
            .branch_nz => |br| br.if_nonzero == .entry or br.if_zero == .entry,
            .branch_cmp => |br| br.if_true == .entry or br.if_false == .entry,
            .branch_cmp_imm => |br| br.if_true == .entry or br.if_false == .entry,
            .branch_bit => |br| br.if_set == .entry or br.if_clear == .entry,
            .branch_fcmp => |br| br.if_true == .entry or br.if_false == .entry,
            .jump_table => |jt| blk: {
                for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |t| {
                    if (t == .entry) break :blk true;
                }
                break :blk false;
            },
            .ret, .tail_call, .trap => false,
        };
        if (hits_entry) return false;
    }

    const WordVal = union(enum) {
        rodata: struct { target: MachIR.AddrTarget, off: u32 },
        const64: i64,
    };
    const SymVal = union(enum) {
        sret_ptr: i32,
        param_gpr: u5,
        stack_ptr: i32,
        rodata_ptr: struct { target: MachIR.AddrTarget, off: i32 },
        word: WordVal,
        vec128: [2]WordVal,
    };
    const SymMap = struct {
        vrs: [64]MachIR.VReg = undefined,
        vals: [64]SymVal = undefined,
        len: usize = 0,

        fn get(self: *const @This(), vr: MachIR.VReg) ?SymVal {
            var i: usize = self.len;
            while (i > 0) {
                i -= 1;
                if (self.vrs[i] == vr) return self.vals[i];
            }
            return null;
        }
        fn put(self: *@This(), vr: MachIR.VReg, val: SymVal) bool {
            for (0..self.len) |i| {
                if (self.vrs[i] == vr) {
                    self.vals[i] = val;
                    return true;
                }
            }
            if (self.len >= self.vrs.len) return false;
            self.vrs[self.len] = vr;
            self.vals[self.len] = val;
            self.len += 1;
            return true;
        }
    };
    const WordMem = struct {
        offs: [32]u32 = undefined,
        vals: [32]WordVal = undefined,
        len: usize = 0,

        fn get(self: *const @This(), off: u32) ?WordVal {
            for (0..self.len) |i| {
                if (self.offs[i] == off) return self.vals[i];
            }
            return null;
        }
        fn set(self: *@This(), off: u32, val: WordVal) bool {
            for (0..self.len) |i| {
                if (self.offs[i] == off) {
                    self.vals[i] = val;
                    return true;
                }
            }
            if (self.len >= self.offs.len) return false;
            self.offs[self.len] = off;
            self.vals[self.len] = val;
            self.len += 1;
            return true;
        }
    };

    const SimStep = struct {
        fn step(inst: MachIR.Inst, vmap: *SymMap, stack_mem: *WordMem, sret_mem: ?*WordMem) bool {
            if (inst == .const_i64) {
                const i = inst.const_i64;
                return vmap.put(i.dst, .{ .word = .{ .const64 = i.value } });
            } else if (inst == .mov) {
                const i = inst.mov;
                const sv = vmap.get(i.src) orelse return false;
                return vmap.put(i.dst, sv);
            } else if (inst == .stack_addr) {
                const i = inst.stack_addr;
                return vmap.put(i.dst, .{ .stack_ptr = @intCast(i.slot_offset) });
            } else if (inst == .load_addr) {
                const i = inst.load_addr;
                switch (i.target) {
                    .static_data, .static_str => return vmap.put(i.dst, .{ .rodata_ptr = .{ .target = i.target, .off = 0 } }),
                    .proc, .rc_helper, .message, .expect_site, .builtin => return false,
                }
            } else if (inst == .add_imm) {
                const i = inst.add_imm;
                const lv = vmap.get(i.lhs) orelse return false;
                switch (lv) {
                    .stack_ptr => |off| return vmap.put(i.dst, .{ .stack_ptr = off + @as(i32, i.imm) }),
                    .sret_ptr => |off| return vmap.put(i.dst, .{ .sret_ptr = off + @as(i32, i.imm) }),
                    .rodata_ptr => |rp| return vmap.put(i.dst, .{ .rodata_ptr = .{ .target = rp.target, .off = rp.off + @as(i32, i.imm) } }),
                    .param_gpr, .word, .vec128 => return false,
                }
            } else if (inst == .store_stack) {
                const i = inst.store_stack;
                if (i.kind != .u64 or (i.slot_offset & 7) != 0) return false;
                const vv = vmap.get(i.value) orelse return false;
                if (vv != .word) return false;
                return stack_mem.set(i.slot_offset, vv.word);
            } else if (inst == .load_stack) {
                const i = inst.load_stack;
                if (sret_mem == null) return false;
                if (i.kind != .u64 or (i.slot_offset & 7) != 0) return false;
                const w = stack_mem.get(i.slot_offset) orelse return false;
                return vmap.put(i.dst, .{ .word = w });
            } else if (inst == .load_mem) {
                const i = inst.load_mem;
                if (sret_mem == null or i.kind != .u64) return false;
                const bv = vmap.get(i.base) orelse return false;
                switch (bv) {
                    .rodata_ptr => |rp| {
                        const total = rp.off + i.offset_bytes;
                        if (total < 0) return false;
                        return vmap.put(i.dst, .{ .word = .{ .rodata = .{ .target = rp.target, .off = @intCast(total) } } });
                    },
                    .stack_ptr => |soff| {
                        const total = soff + i.offset_bytes;
                        if (total < 0 or (total & 7) != 0) return false;
                        const w = stack_mem.get(@intCast(total)) orelse return false;
                        return vmap.put(i.dst, .{ .word = w });
                    },
                    .sret_ptr, .param_gpr, .word, .vec128 => return false,
                }
            } else if (inst == .load64) {
                const i = inst.load64;
                if (sret_mem == null) return false;
                const bv = vmap.get(i.base) orelse return false;
                switch (bv) {
                    .rodata_ptr => |rp| {
                        const total = rp.off + i.offset_bytes;
                        if (total < 0) return false;
                        return vmap.put(i.dst, .{ .word = .{ .rodata = .{ .target = rp.target, .off = @intCast(total) } } });
                    },
                    .stack_ptr => |soff| {
                        const total = soff + i.offset_bytes;
                        if (total < 0 or (total & 7) != 0) return false;
                        const w = stack_mem.get(@intCast(total)) orelse return false;
                        return vmap.put(i.dst, .{ .word = w });
                    },
                    .sret_ptr, .param_gpr, .word, .vec128 => return false,
                }
            } else if (inst == .store_mem) {
                const i = inst.store_mem;
                if (i.kind != .u64) return false;
                const bv = vmap.get(i.base) orelse return false;
                const vv = vmap.get(i.value) orelse return false;
                if (vv != .word) return false;
                switch (bv) {
                    .stack_ptr => |soff| {
                        const total = soff + i.offset_bytes;
                        if (total < 0 or (total & 7) != 0) return false;
                        return stack_mem.set(@intCast(total), vv.word);
                    },
                    .sret_ptr => |soff| {
                        const sm = sret_mem orelse return false;
                        const total = soff + i.offset_bytes;
                        if (total < 0 or (total & 7) != 0) return false;
                        return sm.set(@intCast(total), vv.word);
                    },
                    .rodata_ptr, .param_gpr, .word, .vec128 => return false,
                }
            } else if (inst == .store64) {
                const i = inst.store64;
                const bv = vmap.get(i.base) orelse return false;
                const vv = vmap.get(i.value) orelse return false;
                if (vv != .word) return false;
                switch (bv) {
                    .stack_ptr => |soff| {
                        const total = soff + i.offset_bytes;
                        if (total < 0 or (total & 7) != 0) return false;
                        return stack_mem.set(@intCast(total), vv.word);
                    },
                    .sret_ptr => |soff| {
                        const sm = sret_mem orelse return false;
                        const total = soff + i.offset_bytes;
                        if (total < 0 or (total & 7) != 0) return false;
                        return sm.set(@intCast(total), vv.word);
                    },
                    .rodata_ptr, .param_gpr, .word, .vec128 => return false,
                }
            } else if (inst == .vload128) {
                const i = inst.vload128;
                if (sret_mem == null) return false;
                const bv = vmap.get(i.base) orelse return false;
                switch (bv) {
                    .rodata_ptr => |rp| {
                        const total = rp.off + i.offset_bytes;
                        if (total < 0) return false;
                        const u: u32 = @intCast(total);
                        return vmap.put(i.dst, .{ .vec128 = .{
                            .{ .rodata = .{ .target = rp.target, .off = u } },
                            .{ .rodata = .{ .target = rp.target, .off = u + 8 } },
                        } });
                    },
                    .stack_ptr => |soff| {
                        const total = soff + i.offset_bytes;
                        if (total < 0 or (total & 7) != 0) return false;
                        const u: u32 = @intCast(total);
                        const w0 = stack_mem.get(u) orelse return false;
                        const w1 = stack_mem.get(u + 8) orelse return false;
                        return vmap.put(i.dst, .{ .vec128 = .{ w0, w1 } });
                    },
                    .sret_ptr, .param_gpr, .word, .vec128 => return false,
                }
            } else if (inst == .vstore128) {
                const i = inst.vstore128;
                const bv = vmap.get(i.base) orelse return false;
                const vv = vmap.get(i.value) orelse return false;
                if (vv != .vec128) return false;
                switch (bv) {
                    .stack_ptr => |soff| {
                        const total = soff + i.offset_bytes;
                        if (total < 0 or (total & 7) != 0) return false;
                        const u: u32 = @intCast(total);
                        return stack_mem.set(u, vv.vec128[0]) and stack_mem.set(u + 8, vv.vec128[1]);
                    },
                    .sret_ptr => |soff| {
                        const sm = sret_mem orelse return false;
                        const total = soff + i.offset_bytes;
                        if (total < 0 or (total & 7) != 0) return false;
                        const u: u32 = @intCast(total);
                        return sm.set(u, vv.vec128[0]) and sm.set(u + 8, vv.vec128[1]);
                    },
                    .rodata_ptr, .param_gpr, .word, .vec128 => return false,
                }
            }
            return false;
        }
    };

    var entry_map = SymMap{};
    if (!entry_map.put(func.params.items[0], .{ .sret_ptr = 0 })) return false;
    switch (func.calling_conv) {
        .c_abi => {
            var gpr_i: usize = 1;
            for (func.params.items[1..]) |p_vr| {
                switch (func.vregClass(p_vr)) {
                    .gpr => {
                        if (gpr_i >= abi.arg_regs.len) break;
                        if (!entry_map.put(p_vr, .{ .param_gpr = @intCast(abi.arg_regs[gpr_i]) })) return false;
                        gpr_i += 1;
                    },
                    .fpr, .vec128 => {},
                }
            }
        },
        .roc_internal => {
            for (func.params.items[1..], 1..) |p_vr, pi| {
                if (pi >= abi.arg_regs.len) break;
                if (func.vregClass(p_vr) == .gpr) {
                    if (!entry_map.put(p_vr, .{ .param_gpr = @intCast(abi.arg_regs[pi]) })) return false;
                }
            }
        },
    }

    var entry_stack = WordMem{};
    for (b0.insts.items) |inst| {
        if (!SimStep.step(inst, &entry_map, &entry_stack, null)) return false;
    }

    const CondInfo = struct {
        reg: u5,
        a: MachIR.BlockId,
        b: MachIR.BlockId,
    };
    const cond_info: CondInfo = switch (b0.term) {
        .branch_nz => |br| blk: {
            const cv = entry_map.get(br.cond) orelse return false;
            if (cv != .param_gpr) return false;
            break :blk .{ .reg = cv.param_gpr, .a = br.if_zero, .b = br.if_nonzero };
        },
        .branch_cmp_imm => |br| blk: {
            const lv = entry_map.get(br.lhs) orelse return false;
            if (lv != .param_gpr) return false;
            break :blk .{ .reg = lv.param_gpr, .a = br.if_true, .b = br.if_false };
        },
        .branch_bit => |br| blk: {
            const lv = entry_map.get(br.lhs) orelse return false;
            if (lv != .param_gpr) return false;
            break :blk .{ .reg = lv.param_gpr, .a = br.if_clear, .b = br.if_set };
        },
        .jump, .branch_cmp, .branch_fcmp, .jump_table, .ret, .tail_call, .trap => return false,
    };
    if (cond_info.a == cond_info.b) return false;

    const tryLeafSret = struct {
        fn run(f: *const MachIR.Func, bid: MachIR.BlockId, base_map: SymMap, base_stack: WordMem) ?WordMem {
            const blk = &f.blocks.items[bid.index()];
            if (blk.insts.items.len == 0 or blk.insts.items.len > 32) return null;
            const is_void_ret: bool = switch (blk.term) {
                .ret => |r| r.count == 0,
                .jump => |tgt| blk2: {
                    const tblk = &f.blocks.items[tgt.index()];
                    break :blk2 tblk.insts.items.len == 0 and tblk.term == .ret and tblk.term.ret.count == 0;
                },
                .branch_nz, .branch_cmp, .branch_cmp_imm, .branch_bit, .branch_fcmp, .jump_table, .tail_call, .trap => false,
            };
            if (!is_void_ret) return null;

            var vmap = base_map;
            var stack_mem = base_stack;
            var sret_mem = WordMem{};
            for (blk.insts.items) |inst| {
                if (!SimStep.step(inst, &vmap, &stack_mem, &sret_mem)) return null;
            }
            if (sret_mem.len == 0 or sret_mem.len > 8) return null;
            return sret_mem;
        }
    }.run;

    var leaf_is_a = true;
    const sret_mem: WordMem = tryLeafSret(func, cond_info.a, entry_map, entry_stack) orelse blk: {
        leaf_is_a = false;
        break :blk tryLeafSret(func, cond_info.b, entry_map, entry_stack) orelse return false;
    };

    // Verify all sret words come from a single contiguous static rodata aggregate
    // starting at offset 0 (`[0, 8, ..., (n-1)*8]`, `n <= 6`), so we can emit a tiny
    // zero-frame `load_addr + ldp/stp + ret` fast path before the prologue.
    const word_count = sret_mem.len;
    if (word_count > 6) return false;
    var ro_target: ?MachIR.AddrTarget = null;
    for (0..word_count) |wi| {
        const expected_off: u32 = @intCast(wi * 8);
        const w = sret_mem.get(expected_off) orelse return false;
        if (w != .rodata) return false;
        if (w.rodata.off != expected_off) return false;
        if (ro_target) |rt| {
            if (!std.meta.eql(rt, w.rodata.target)) return false;
        } else {
            ro_target = w.rodata.target;
        }
    }
    const target = ro_target orelse return false;

    // 1. Emit branch-to-prologue on the slow condition (leaving all x0..x7 untouched).
    const SlowBrKind = enum { cbz, cbnz, bcond, tbz, tbnz };
    var br_kind: SlowBrKind = undefined;
    var br_cond_or_reg: u5 = 0;
    var br_bit: u6 = 0;
    var br_off: usize = 0;
    switch (b0.term) {
        .branch_nz => {
            br_off = buf.items.len;
            br_cond_or_reg = cond_info.reg;
            br_kind = if (leaf_is_a) .cbnz else .cbz;
            try a64Emit32(buf, allocator, 0);
        },
        .branch_cmp_imm => |br| {
            if (br.imm >= 0 and br.imm <= 4095) {
                try a64Emit32(buf, allocator, a64_enc.subsImm(1, @intCast(br.imm), cond_info.reg, 31));
            } else if (br.imm < 0 and br.imm >= -4095) {
                try a64Emit32(buf, allocator, a64_enc.addsImm(1, @intCast(-br.imm), cond_info.reg, 31));
            } else {
                try a64EmitConst64(buf, allocator, ip1, br.imm);
                try a64Emit32(buf, allocator, a64_enc.subsReg(1, ip1, cond_info.reg, 31));
            }
            const cc = a64CondCode(br.cond);
            br_off = buf.items.len;
            br_cond_or_reg = if (leaf_is_a) (cc ^ 1) else cc;
            br_kind = .bcond;
            try a64Emit32(buf, allocator, 0);
        },
        .branch_bit => |br| {
            br_off = buf.items.len;
            br_cond_or_reg = cond_info.reg;
            br_bit = br.bit;
            br_kind = if (leaf_is_a) .tbnz else .tbz;
            try a64Emit32(buf, allocator, 0);
        },
        .jump, .branch_cmp, .branch_fcmp, .jump_table, .ret, .tail_call, .trap => unreachable, // checked above
    }

    // 2. Load rodata address into `ip0` (`x16`), copy `word_count * 8` bytes into `[x0]`, and `ret`.
    try addr_patches.append(allocator, .{
        .instr_offset = buf.items.len,
        .dst_reg = ip0,
        .target = target,
    });
    for (0..4) |_| try a64Emit32(buf, allocator, 0xD503201F);

    // Load all words into caller-saved temps `x9..x14`, then store pairs into `[x0]`.
    extra_clobbered_gpr_mask.* |= (@as(u32, 1) << ip0) | (@as(u32, 1) << ip1);
    var wi: usize = 0;
    while (wi + 1 < word_count) : (wi += 2) {
        const imm7: u7 = @intCast(wi);
        const r0: u5 = @intCast(9 + wi);
        const r1: u5 = @intCast(10 + wi);
        try a64Emit32(buf, allocator, a64LdpOff(imm7, r1, ip0, r0));
        extra_clobbered_gpr_mask.* |= (@as(u32, 1) << r0) | (@as(u32, 1) << r1);
    }
    if (wi < word_count) {
        const r0: u5 = @intCast(9 + wi);
        try a64Emit32(buf, allocator, a64_enc.ldrUoff(@intCast(wi), ip0, r0));
        extra_clobbered_gpr_mask.* |= @as(u32, 1) << r0;
    }
    wi = 0;
    while (wi + 1 < word_count) : (wi += 2) {
        const imm7: u7 = @intCast(wi);
        const r0: u5 = @intCast(9 + wi);
        const r1: u5 = @intCast(10 + wi);
        try a64Emit32(buf, allocator, a64StpOff(imm7, r1, 0, r0));
    }
    if (wi < word_count) {
        const r0: u5 = @intCast(9 + wi);
        try a64Emit32(buf, allocator, a64_enc.strUoff(@intCast(wi), 0, r0));
    }
    try a64Emit32(buf, allocator, a64_enc.retReg(30));

    // 3. Patch slow-path branch to right here (immediately before the normal prologue).
    const slow_off = buf.items.len;
    const delta_words: i64 = @divExact(@as(i64, @intCast(slow_off)) - @as(i64, @intCast(br_off)), 4);
    const patched: u32 = switch (br_kind) {
        .cbz => a64_enc.cbz(1, @bitCast(@as(i19, @intCast(delta_words))), br_cond_or_reg),
        .cbnz => a64_enc.cbnz(1, @bitCast(@as(i19, @intCast(delta_words))), br_cond_or_reg),
        .bcond => a64_enc.bCond(@bitCast(@as(i19, @intCast(delta_words))), @truncate(br_cond_or_reg)),
        .tbz => a64Tbz(false, br_bit, @bitCast(@as(i14, @intCast(delta_words))), br_cond_or_reg),
        .tbnz => a64Tbz(true, br_bit, @bitCast(@as(i14, @intCast(delta_words))), br_cond_or_reg),
    };
    const raw: [4]u8 = @bitCast(patched);
    @memcpy(buf.items[br_off .. br_off + 4], &raw);
    return true;
}

fn emitAArch64(
    allocator: Allocator,
    isa: MachIR.NativeIsa,
    func: *const MachIR.Func,
    block_order: []const MachIR.BlockId,
    plan: *const RegAlloc.Plan,
    emit_trap_stubs: bool,
    extra_frame: bool,
    has_simd: bool,
    is_baseline_v1: bool,
    out_prologue_size: *u32,
    out_stack_alloc: *u32,
    out_epilogue_offset: *u32,
    extra_clobbered_gpr_mask: *u32,
    call_patches: *std.ArrayList(CallPatch),
    rc_helper_patches: *std.ArrayList(RcHelperPatch),
    builtin_call_patches: *std.ArrayList(BuiltinCallPatch),
    runtime_call_patches: *std.ArrayList(RuntimeCallPatch),
    addr_patches: *std.ArrayList(AddrPatch),
    trap_stubs: *std.ArrayList(TrapStub),
) EmitError![]u8 {
    const is_windows = (isa == .aarch64_windows);
    const abi = InternalAbi.abiSpec(isa, func.calling_conv);
    const ip0: u5 = @intCast(abi.scratch_regs[0]); // X16
    const ip1: u5 = @intCast(abi.scratch_regs[1]); // X17
    const fp_ip0: u5 = @intCast(abi.fp_scratch_regs[0]); // D16
    const fp_ip1: u5 = @intCast(abi.fp_scratch_regs[1]); // D17

    var buf: std.ArrayList(u8) = .empty;
    errdefer buf.deinit(allocator);

    var fixups: std.ArrayList(A64Fixup) = .empty;
    defer fixups.deinit(allocator);
    var jt_fixups: std.ArrayList(A64JumpTableFixup) = .empty;
    defer jt_fixups.deinit(allocator);
    var win_epilogue_fixups: std.ArrayList(usize) = .empty;
    defer win_epilogue_fixups.deinit(allocator);
    var win_has_ret: bool = false;

    const block_offsets = try allocator.alloc(usize, func.blocks.items.len);
    defer allocator.free(block_offsets);
    @memset(block_offsets, 0);

    // Count callee-saved GPRs + callee-saved FPRs (`D8..D15`) + spill slots.
    var saved_regs: [16]u5 = undefined;
    var saved_count: usize = 0;
    for (abi.callee_saved_regs) |r| {
        if ((plan.callee_saved_used_mask & (@as(u32, 1) << @intCast(r))) != 0) {
            saved_regs[saved_count] = @intCast(r);
            saved_count += 1;
        }
    }
    var saved_fregs: [16]u5 = undefined;
    var saved_fp_count: usize = 0;
    for (abi.fp_callee_saved_regs) |r| {
        if ((plan.fp_callee_saved_used_mask & (@as(u32, 1) << @intCast(r))) != 0) {
            saved_fregs[saved_fp_count] = @intCast(r);
            saved_fp_count += 1;
        }
    }
    const win_trap_frame = is_windows and emit_trap_stubs and funcHasTrap(func);
    const needs_frame = (saved_count > 0) or (saved_fp_count > 0) or (plan.spill_slot_count > 0) or (plan.vec_spill_slot_count > 0) or (plan.call_points.len > 0) or (func.local_stack_bytes > 0) or extra_frame or has_simd or win_trap_frame;
    const win_gpr_header_slots: usize = if (is_windows and needs_frame) a64WinHeaderSlots(plan.callee_saved_used_mask) else 0;
    const spill_base_slots: usize = if (is_windows) win_gpr_header_slots + saved_fp_count else saved_count + saved_fp_count;
    const scalar_spill_end: u32 = @intCast((spill_base_slots + plan.spill_slot_count) * 8);
    const vec_spill_base: u32 = if (plan.vec_spill_slot_count > 0 or has_simd) (scalar_spill_end + 15) & ~@as(u32, 15) else scalar_spill_end;
    const simd_scratch_base: u32 = vec_spill_base + plan.vec_spill_slot_count * 16;
    const simd_scratch_bytes: u32 = if (has_simd) SimdEmit.simd_frame_scratch_bytes else 0;
    const pre_local_bytes: u32 = simd_scratch_base + simd_scratch_bytes;
    const local_base_bytes: u32 = if (func.local_stack_bytes > 0) (pre_local_bytes + 15) & ~@as(u32, 15) else pre_local_bytes;
    const raw_frame_bytes: u32 = local_base_bytes + func.local_stack_bytes;
    const aligned_frame_bytes: u32 = (raw_frame_bytes + 15) & ~@as(u32, 15);
    const fp_to_caller_sp: u32 = if (is_windows) aligned_frame_bytes else 16;
    const sp_to_caller_sp: u32 = if (is_windows) aligned_frame_bytes else aligned_frame_bytes + 16;

    var total_inst_count: usize = 0;
    for (block_order) |bid| {
        const b = &func.blocks.items[bid.index()];
        total_inst_count += b.insts.items.len;
        if (b.term == .jump_table) total_inst_count += b.term.jump_table.targets_len + 8;
    }
    const allow_tbz14 = total_inst_count <= 1024 and block_order.len <= 256;

    // Precompute block-entry liveness (`vreg_used_before_def`) and exact 32-bit zero-extended
    // invariant (`vreg_is_u32`) for `csel xzr` / `str xzr` (Z3 #309) and `eor wD, wN, wM, ror/lsr #k` (Z3 #314).
    const num_vregs: usize = func.vreg_count;
    const vreg_used_before_def = try allocator.alloc(bool, num_vregs);
    defer allocator.free(vreg_used_before_def);
    const vreg_seen_def = try allocator.alloc(bool, num_vregs);
    defer allocator.free(vreg_seen_def);
    const vreg_is_u32 = try allocator.alloc(bool, num_vregs);
    defer allocator.free(vreg_is_u32);
    const vreg_is_zero = try allocator.alloc(bool, num_vregs);
    defer allocator.free(vreg_is_zero);
    const vreg_has_def = try allocator.alloc(bool, num_vregs);
    defer allocator.free(vreg_has_def);
    @memset(vreg_used_before_def, false);
    @memset(vreg_is_u32, true);
    @memset(vreg_is_zero, true);
    @memset(vreg_has_def, false);
    for (func.params.items) |p| {
        if (p != .none and p.index() < num_vregs) {
            vreg_is_u32[p.index()] = false;
            vreg_is_zero[p.index()] = false;
            vreg_has_def[p.index()] = true;
        }
    }
    for (block_order) |obid| {
        const b = &func.blocks.items[obid.index()];
        @memset(vreg_seen_def, false);
        for (b.insts.items) |b_inst| {
            const ops = b_inst.operands();
            for (ops.useSlice()) |u| {
                if (u != .none and u.index() < num_vregs and !vreg_seen_def[u.index()]) {
                    vreg_used_before_def[u.index()] = true;
                }
            }
            const is_z0 = (b_inst == .const_i64 and b_inst.const_i64.value == 0);
            for (ops.defSlice()) |d| {
                if (d != .none and d.index() < num_vregs) {
                    vreg_seen_def[d.index()] = true;
                    vreg_has_def[d.index()] = true;
                    if (!is_z0) vreg_is_zero[d.index()] = false;
                }
            }
        }
        const t_uses = b.term.uses();
        for (0..b.term.useCount()) |k| {
            const u = t_uses[k];
            if (u != .none and u.index() < num_vregs and !vreg_seen_def[u.index()]) {
                vreg_used_before_def[u.index()] = true;
            }
        }
    }
    for (0..num_vregs) |vi| {
        if (!vreg_has_def[vi]) {
            vreg_is_u32[vi] = false;
            vreg_is_zero[vi] = false;
        }
    }
    // Monotone greatest fixed point: `vreg_is_u32[v]` stays true iff EVERY reachable def of `v` produces a value in `[0, 2^32 - 1]`.
    var u32_changed = true;
    while (u32_changed) {
        u32_changed = false;
        for (block_order) |obid| {
            const b = &func.blocks.items[obid.index()];
            for (b.insts.items) |b_inst| {
                const ops = b_inst.operands();
                const is_u32_def = if (b_inst == .ror_imm)
                    b_inst.ror_imm.is_32bit
                else if (b_inst == .add_wrap32)
                    true
                else if (b_inst == .load_mem)
                    (b_inst.load_mem.kind == .u8 or b_inst.load_mem.kind == .u16 or b_inst.load_mem.kind == .u32)
                else if (b_inst == .load_mem_idx)
                    (b_inst.load_mem_idx.kind == .u8 or b_inst.load_mem_idx.kind == .u16 or b_inst.load_mem_idx.kind == .u32)
                else if (b_inst == .load_stack)
                    (b_inst.load_stack.kind == .u8 or b_inst.load_stack.kind == .u16 or b_inst.load_stack.kind == .u32)
                else if (b_inst == .zext)
                    true
                else if (b_inst == .const_i64)
                    (@as(u64, @bitCast(b_inst.const_i64.value)) <= 0xFFFF_FFFF)
                else if (b_inst == .bit_and_imm)
                    (b_inst.bit_and_imm.imm <= 0xFFFF_FFFF)
                else if (b_inst == .lsr_imm)
                    (b_inst.lsr_imm.shift >= 32 or (b_inst.lsr_imm.lhs.index() < num_vregs and vreg_is_u32[b_inst.lsr_imm.lhs.index()]))
                else if (b_inst == .bit_and)
                    ((b_inst.bit_and.lhs.index() < num_vregs and vreg_is_u32[b_inst.bit_and.lhs.index()]) or
                        (b_inst.bit_and.rhs.index() < num_vregs and vreg_is_u32[b_inst.bit_and.rhs.index()]))
                else if (b_inst == .bit_or)
                    (b_inst.bit_or.lhs.index() < num_vregs and vreg_is_u32[b_inst.bit_or.lhs.index()] and
                        b_inst.bit_or.rhs.index() < num_vregs and vreg_is_u32[b_inst.bit_or.rhs.index()])
                else if (b_inst == .bit_xor)
                    (b_inst.bit_xor.lhs.index() < num_vregs and vreg_is_u32[b_inst.bit_xor.lhs.index()] and
                        b_inst.bit_xor.rhs.index() < num_vregs and vreg_is_u32[b_inst.bit_xor.rhs.index()])
                else if (b_inst == .bit_bic)
                    (b_inst.bit_bic.lhs.index() < num_vregs and vreg_is_u32[b_inst.bit_bic.lhs.index()])
                else if (b_inst == .mov)
                    (b_inst.mov.src.index() < num_vregs and vreg_is_u32[b_inst.mov.src.index()])
                else
                    false;
                if (!is_u32_def) {
                    for (ops.defSlice()) |d| {
                        if (d != .none and d.index() < num_vregs and vreg_is_u32[d.index()]) {
                            vreg_is_u32[d.index()] = false;
                            u32_changed = true;
                        }
                    }
                }
            }
        }
    }
    const isDeadAfterNext = struct {
        fn check(b: *const MachIR.Block, idx: usize, vr: MachIR.VReg, used_before_def: []const bool) bool {
            if (vr == .none or vr.index() >= used_before_def.len) return false;
            for (b.insts.items[idx + 2 ..]) |later| {
                const ops = later.operands();
                for (ops.useSlice()) |u| {
                    if (u == vr) return false;
                }
                for (ops.defSlice()) |d| {
                    if (d == vr) return true;
                }
            }
            const t_uses = b.term.uses();
            for (0..b.term.useCount()) |k| {
                if (t_uses[k] == vr) return false;
            }
            return !used_before_def[vr.index()];
        }
    }.check;

    // 0. Z3 #286 & #311: Zero-frame leaf early-return shrink-wrapping before prologue.
    const shrink_wrapped_slow_bid: ?MachIR.BlockId = if (!is_windows and needs_frame and block_order.len >= 2 and block_order[0] == .entry)
        try a64TryEmitLeafEarlyReturn(&buf, allocator, func, abi, ip0, ip1, extra_clobbered_gpr_mask)
    else
        null;
    if (!is_windows and needs_frame and buf.items.len == 0 and block_order.len >= 2 and block_order[0] == .entry) {
        _ = try a64TryEmitSretLeafEarlyReturn(&buf, allocator, func, abi, ip0, ip1, extra_clobbered_gpr_mask, addr_patches);
    }

    // 1. Prologue (zero instructions for register-resident leaf procs!)
    if (needs_frame) {
        if (is_windows) {
            try a64EmitWinFrameAlloc(&buf, allocator, aligned_frame_bytes);
            try a64Emit32(&buf, allocator, a64_enc.addImm(1, 0, 31, 29)); // mov x29, sp
            try a64EmitWinSaveGprPairs(&buf, allocator, plan.callee_saved_used_mask);
            out_prologue_size.* = @intCast(buf.items.len);
            out_stack_alloc.* = aligned_frame_bytes;
            try a64EmitWinSaveFregs(&buf, allocator, saved_fregs[0..saved_fp_count], win_gpr_header_slots);
        } else {
            const neg2: u7 = @bitCast(@as(i7, -2));
            try a64Emit32(&buf, allocator, a64_enc.stpPre(neg2, 30, 31, 29)); // stp x29, x30, [sp, #-16]!
            try a64Emit32(&buf, allocator, a64_enc.addImm(1, 0, 31, 29)); // mov x29, sp
            try a64EmitSubSpProbed(&buf, allocator, aligned_frame_bytes, ip0);
            try a64EmitSaveCalleeRegs(&buf, allocator, saved_regs[0..saved_count], saved_fregs[0..saved_fp_count]);
        }
    }

    // 2. Move incoming ABI parameters safely: spill spilled params FIRST, then parallel moves.
    {
        var g_srcs: [12]u5 = @splat(0);
        var g_dsts: [12]u5 = @splat(0);
        var g_cnt: usize = 0;
        var f_srcs: [12]u5 = @splat(0);
        var f_dsts: [12]u5 = @splat(0);
        var f_cnt: usize = 0;

        switch (func.calling_conv) {
            .c_abi => {
                var gpr_i: usize = 0;
                var fpr_i: usize = 0;
                for (func.params.items) |p_vr| {
                    switch (func.vregClass(p_vr)) {
                        .gpr => {
                            if (gpr_i >= abi.arg_regs.len) break;
                            const src_r: u5 = @intCast(abi.arg_regs[gpr_i]);
                            gpr_i += 1;
                            switch (plan.locationOf(p_vr)) {
                                .spill => |slot| try a64Emit32(&buf, allocator, a64_enc.strUoff(@intCast(spill_base_slots + slot), 31, src_r)),
                                .reg => |dst| {
                                    g_srcs[g_cnt] = src_r;
                                    g_dsts[g_cnt] = @intCast(dst);
                                    g_cnt += 1;
                                },
                                .freg, .vreg, .vspill, .unassigned => {},
                            }
                        },
                        .fpr => {
                            if (fpr_i >= abi.fp_arg_regs.len) break;
                            const src_fr: u5 = @intCast(abi.fp_arg_regs[fpr_i]);
                            fpr_i += 1;
                            switch (plan.locationOf(p_vr)) {
                                .spill => |slot| try a64Emit32(&buf, allocator, a64_enc.fstrUoff(3, @intCast(spill_base_slots + slot), 31, src_fr)),
                                .freg => |dst| {
                                    f_srcs[f_cnt] = src_fr;
                                    f_dsts[f_cnt] = @intCast(dst);
                                    f_cnt += 1;
                                },
                                .reg, .vreg, .vspill, .unassigned => {},
                            }
                        },
                        .vec128 => unreachable, // vector params arrive in GPR pairs or by pointer
                    }
                }
                try a64EmitParallelMoves(&buf, allocator, g_srcs[0..g_cnt], g_dsts[0..g_cnt], ip0);
                try a64EmitParallelFpMoves(&buf, allocator, f_srcs[0..f_cnt], f_dsts[0..f_cnt], fp_ip0);
            },
            .roc_internal => {
                // In Roc internal ABI, ALL scalar params arrive in GPR `abi.arg_regs[pi]`.
                // Move FPR params out of GPRs FIRST (no bank conflict with GPR moves).
                for (func.params.items, 0..) |p_vr, pi| {
                    if (pi >= abi.arg_regs.len) break;
                    const src_r: u5 = @intCast(abi.arg_regs[pi]);
                    switch (plan.locationOf(p_vr)) {
                        .spill => |slot| try a64Emit32(&buf, allocator, a64_enc.strUoff(@intCast(spill_base_slots + slot), 31, src_r)),
                        .freg => |dst_fr| try a64Emit32(&buf, allocator, a64_enc.fmovGprToFp(1, 1, src_r, @intCast(dst_fr))),
                        .reg => |dst| {
                            g_srcs[g_cnt] = src_r;
                            g_dsts[g_cnt] = @intCast(dst);
                            g_cnt += 1;
                        },
                        .vreg, .vspill, .unassigned => {},
                    }
                }
                try a64EmitParallelMoves(&buf, allocator, g_srcs[0..g_cnt], g_dsts[0..g_cnt], ip0);
            },
        }
    }

    const loadVReg = struct {
        fn load(b: *std.ArrayList(u8), alloc: Allocator, p: *const RegAlloc.Plan, vr: MachIR.VReg, scratch: u5, spill_base: usize) Allocator.Error!u5 {
            return switch (p.locationOf(vr)) {
                .reg => |r| @intCast(r),
                .spill => |slot| {
                    try a64Emit32(b, alloc, a64_enc.ldrUoff(@intCast(spill_base + slot), 31, scratch));
                    return scratch;
                },
                .freg, .vreg, .vspill, .unassigned => scratch,
            };
        }
        fn dstReg(p: *const RegAlloc.Plan, vr: MachIR.VReg, scratch: u5) u5 {
            return switch (p.locationOf(vr)) {
                .reg => |r| @intCast(r),
                .spill, .freg, .vreg, .vspill, .unassigned => scratch,
            };
        }
        fn commitDst(b: *std.ArrayList(u8), alloc: Allocator, p: *const RegAlloc.Plan, vr: MachIR.VReg, reg: u5, spill_base: usize) Allocator.Error!void {
            switch (p.locationOf(vr)) {
                .spill => |slot| try a64Emit32(b, alloc, a64_enc.strUoff(@intCast(spill_base + slot), 31, reg)),
                .reg, .freg, .vreg, .vspill, .unassigned => {},
            }
        }
    };

    const loadFReg = struct {
        fn load(b: *std.ArrayList(u8), alloc: Allocator, p: *const RegAlloc.Plan, vr: MachIR.VReg, fscratch: u5, spill_base: usize) Allocator.Error!u5 {
            return switch (p.locationOf(vr)) {
                .freg => |r| @intCast(r),
                .spill => |slot| {
                    try a64Emit32(b, alloc, a64_enc.fldrUoff(3, @intCast(spill_base + slot), 31, fscratch));
                    return fscratch;
                },
                .reg, .vreg, .vspill, .unassigned => fscratch,
            };
        }
        fn dstReg(p: *const RegAlloc.Plan, vr: MachIR.VReg, fscratch: u5) u5 {
            return switch (p.locationOf(vr)) {
                .freg => |r| @intCast(r),
                .spill, .reg, .vreg, .vspill, .unassigned => fscratch,
            };
        }
        fn commitDst(b: *std.ArrayList(u8), alloc: Allocator, p: *const RegAlloc.Plan, vr: MachIR.VReg, freg: u5, spill_base: usize) Allocator.Error!void {
            switch (p.locationOf(vr)) {
                .spill => |slot| try a64Emit32(b, alloc, a64_enc.fstrUoff(3, @intCast(spill_base + slot), 31, freg)),
                .freg, .reg, .vreg, .vspill, .unassigned => {},
            }
        }
    };

    const loadVec = struct {
        fn regBit(p: *const RegAlloc.Plan, vr: MachIR.VReg) u32 {
            return switch (p.locationOf(vr)) {
                .vreg, .freg => |r| @as(u32, 1) << @intCast(r),
                .reg, .spill, .vspill, .unassigned => 0,
            };
        }
        fn loadWithTemps(b: *std.ArrayList(u8), alloc: Allocator, p: *const RegAlloc.Plan, vr: MachIR.VReg, temps: *SimdEmit.A64TempVecs, vbase: u32, addr_sc: u5) Allocator.Error!u5 {
            return switch (p.locationOf(vr)) {
                .vreg => |r| @intCast(r),
                .vspill => |slot| {
                    const tmp = try temps.alloc();
                    try SimdEmit.a64VLoad(b, alloc, tmp, 31, @intCast(vbase + slot * 16), addr_sc);
                    return tmp;
                },
                .reg, .freg, .spill, .unassigned => try temps.alloc(),
            };
        }
        fn dstWithTemps(p: *const RegAlloc.Plan, vr: MachIR.VReg, temps: *SimdEmit.A64TempVecs) Allocator.Error!u5 {
            return switch (p.locationOf(vr)) {
                .vreg => |r| @intCast(r),
                .reg, .freg, .spill, .vspill, .unassigned => try temps.alloc(),
            };
        }
        fn commit(b: *std.ArrayList(u8), alloc: Allocator, p: *const RegAlloc.Plan, vr: MachIR.VReg, vreg: u5, vbase: u32, addr_sc: u5) Allocator.Error!void {
            switch (p.locationOf(vr)) {
                .vspill => |slot| try SimdEmit.a64VStore(b, alloc, 31, @intCast(vbase + slot * 16), vreg, addr_sc),
                .reg, .freg, .vreg, .spill, .unassigned => {},
            }
        }
    };

    // Precompute block predecessor counts over reachable blocks for Z3 #303/#308 elision & CCMP fusion.
    const blk_pred_count = try allocator.alloc(u32, func.blocks.items.len);
    defer allocator.free(blk_pred_count);
    @memset(blk_pred_count, 0);
    const isZeroByteNopBlock = struct {
        fn check(f: *const MachIR.Func, p: *const RegAlloc.Plan, b_id: MachIR.BlockId) bool {
            for (f.blocks.items[b_id.index()].insts.items) |in_b| {
                if (in_b == .mov) {
                    const m = in_b.mov;
                    if (m.dst != m.src and !std.meta.eql(p.locations[m.dst.index()], p.locations[m.src.index()])) return false;
                } else if (in_b == .fmov) {
                    const m = in_b.fmov;
                    if (m.dst != m.src and !std.meta.eql(p.locations[m.dst.index()], p.locations[m.src.index()])) return false;
                } else {
                    return false;
                }
            }
            return true;
        }
    }.check;

    const skipped_fused = try allocator.alloc(bool, func.blocks.items.len);
    defer allocator.free(skipped_fused);
    @memset(skipped_fused, false);

    // Z3 #345(c): Bypass zero-byte `.jump` trampoline blocks (blocks whose only instructions are
    // coalesced same-location `.mov`/`.fmov` and whose terminator is `.jump(T)`): redirect every
    // target through `resolved_target` and skip emitting the empty trampoline block so `b.cond +8; b T`
    // collapses into a single inverted branch!
    const resolved_target = try allocator.alloc(MachIR.BlockId, func.blocks.items.len);
    defer allocator.free(resolved_target);
    for (0..func.blocks.items.len) |bi| {
        resolved_target[bi] = @fromBackingInt(@as(u32, @intCast(bi)));
    }
    for (block_order) |obid| {
        if (obid == .entry) continue;
        if (shrink_wrapped_slow_bid != null and obid == shrink_wrapped_slow_bid.?) continue;
        var cur = obid;
        var steps: u8 = 0;
        while (steps < 16) : (steps += 1) {
            if (cur == .entry) break;
            if (shrink_wrapped_slow_bid != null and cur == shrink_wrapped_slow_bid.?) break;
            if (func.blocks.items[cur.index()].term != .jump) break;
            if (!isZeroByteNopBlock(func, plan, cur)) break;
            const nxt = func.blocks.items[cur.index()].term.jump;
            if (nxt == cur or nxt == obid) break;
            cur = nxt;
        }
        if (cur != obid) {
            resolved_target[obid.index()] = cur;
            skipped_fused[obid.index()] = true;
        }
    }

    for (block_order) |obid| {
        if (skipped_fused[obid.index()]) continue;
        const b = &func.blocks.items[obid.index()];
        var sbuf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(b.term, &sbuf)) |s| {
            blk_pred_count[resolved_target[s.index()].index()] +|= 1;
        }
        if (b.term == .jump_table) {
            const jt = b.term.jump_table;
            for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |tgt| {
                blk_pred_count[resolved_target[tgt.index()].index()] +|= 1;
            }
        }
        var tb_buf: [2]MachIR.BlockId = undefined;
        for (b.insts.items) |inst| {
            for (inst.trapBlocks(&tb_buf)) |tb| {
                blk_pred_count[resolved_target[tb.index()].index()] +|= 1;
            }
        }
    }
    const FallthroughCmp = struct { bid: MachIR.BlockId, lhs: MachIR.VReg, rhs: MachIR.VReg };
    var prev_fallthrough_cmp: ?FallthroughCmp = null;
    const sameBlockBody = struct {
        fn check(f: *const MachIR.Func, a: MachIR.BlockId, b: MachIR.BlockId) bool {
            if (a == b) return true;
            const ba = &f.blocks.items[a.index()];
            const bb = &f.blocks.items[b.index()];
            if (ba.insts.items.len != bb.insts.items.len or !std.meta.eql(ba.term, bb.term)) return false;
            for (ba.insts.items, bb.insts.items) |ia, ib| {
                if (!std.meta.eql(ia, ib)) return false;
            }
            return true;
        }
    }.check;

    // Z3 #308: 4-bit NZCV immediate that makes AArch64 condition `cc` evaluate to FALSE
    // when the first condition of a `CMP; CCMP` short-circuit pair fails.
    const a64CcmpFailNzcv = struct {
        fn get(cc: u4) ?u4 {
            return switch (cc) {
                0x0 => 0b0000, // EQ (Z==1) -> Z=0
                0x1 => 0b0100, // NE (Z==0) -> Z=1
                0x2 => 0b0000, // HS (C==1) -> C=0
                0x3 => 0b0010, // LO (C==0) -> C=1
                0x8 => 0b0100, // HI (C==1 && Z==0) -> C=0,Z=1
                0x9 => 0b0010, // LS (C==0 || Z==1) -> C=1,Z=0
                0xA => 0b1000, // GE (N==V) -> N=1,V=0
                0xB => 0b0000, // LT (N!=V) -> N=0,V=0
                0xC => 0b0100, // GT (Z==0 && N==V) -> Z=1,N=0,V=0
                0xD => 0b0000, // LE (Z==1 || N!=V) -> Z=0,N=0,V=0
                else => null,
            };
        }
    }.get;
    const a64CcmpReg = struct {
        fn enc(rn: u5, rm: u5, nzcv: u4, cond: u4) u32 {
            return 0xFA40_0000 | (@as(u32, rm) << 16) | (@as(u32, cond) << 12) | (@as(u32, rn) << 5) | @as(u32, nzcv);
        }
    }.enc;

    // 3. Emit blocks in scheduled order (hot first, cold traps last).
    for (block_order, 0..) |bid, order_idx| {
        block_offsets[bid.index()] = buf.items.len;
        if (skipped_fused[bid.index()]) {
            prev_fallthrough_cmp = null;
            continue;
        }
        const blk = &func.blocks.items[bid.index()];
        // Effective next emitted block (skipping any blocks already fused into earlier CCMPs).
        var next_idx = order_idx + 1;
        while (next_idx < block_order.len and skipped_fused[block_order[next_idx].index()]) : (next_idx += 1) {}
        const next_bid: ?MachIR.BlockId = if (next_idx < block_order.len) block_order[next_idx] else null;
        // Exact zero-byte fallthrough check: returns true iff falling through past `bid` lands at `resolved_target[target]`.
        const fallsThroughTo = struct {
            fn check(order: []const MachIR.BlockId, skipped: []const bool, res: []const MachIR.BlockId, start_i: usize, target: MachIR.BlockId) bool {
                const rt = res[target.index()];
                var k = start_i;
                while (k < order.len and skipped[order[k].index()]) : (k += 1) {}
                return k < order.len and order[k] == rt;
            }
        }.check;
        const incoming_cmp = prev_fallthrough_cmp;
        prev_fallthrough_cmp = null;

        if (bid == .entry) {
            if (shrink_wrapped_slow_bid) |slow_bid| {
                if (next_bid == null or next_bid.? != slow_bid) {
                    try fixups.append(allocator, .{ .offset = buf.items.len, .target = slow_bid, .kind = .b26, .cond_or_reg = 0 });
                    try a64Emit32(&buf, allocator, a64_enc.bImm(0));
                }
                continue;
            }
        }

        const isDeadAfterIdx = struct {
            fn check(b: *const MachIR.Block, after_idx: usize, vr: MachIR.VReg, used_before_def: []const bool) bool {
                if (vr == .none or vr.index() >= used_before_def.len) return false;
                for (b.insts.items[after_idx + 1 ..]) |later| {
                    const ops = later.operands();
                    for (ops.useSlice()) |u| {
                        if (u == vr) return false;
                    }
                    for (ops.defSlice()) |d| {
                        if (d == vr) return true;
                    }
                }
                const t_uses = b.term.uses();
                for (0..b.term.useCount()) |k| {
                    if (t_uses[k] == vr) return false;
                }
                return !used_before_def[vr.index()];
            }
        }.check;
        var live_cmp_valid = false;
        var live_cmp_lhs: MachIR.VReg = .none;
        var live_cmp_rhs: MachIR.VReg = .none;
        var live_cmp_imm_valid = false;
        var live_cmp_imm_lhs: MachIR.VReg = .none;
        var live_cmp_imm_val: u12 = 0;

        var inst_idx: usize = 0;
        while (inst_idx < blk.insts.items.len) : (inst_idx += 1) {
            const inst = blk.insts.items[inst_idx];
            // Z3 #335(b) & #336(b): Fuse branchless compare-store-update sequences:
            //   c  = cmp(cond, a, b)
            //   [1..2 flag-preserving ops: optional `select(cond2, a, b, tv, fv)` and/or `store_mem_idx(.u64, scale=3)`]
            //   nc = bit_xor_imm(c, 1)
            //   r' = add_wrap(r, nc)  |  l' = add_wrap(l, c)   (in either order, with c & nc dead after!)
            // into `CMP a, b; [CSEL/STR...]; CSINC; CSINC` (beats LLVM on BOTH `pd70` merge AND `flux_partition`!).
            if (inst == .cmp and inst_idx + 5 < blk.insts.items.len) {
                const c = inst.cmp;
                const inst1 = blk.insts.items[inst_idx + 1];
                const inst2 = blk.insts.items[inst_idx + 2];
                const inst3 = blk.insts.items[inst_idx + 3];
                const inst4 = blk.insts.items[inst_idx + 4];
                const inst5 = blk.insts.items[inst_idx + 5];
                const mid_is_sel_str = (inst1 == .select and inst2 == .store_mem_idx);
                const mid_is_str_str = (inst1 == .store_mem_idx and inst2 == .store_mem_idx);
                if ((mid_is_sel_str or mid_is_str_str) and inst3 == .bit_xor_imm and inst4 == .add_wrap and inst5 == .add_wrap) {
                    const x1 = inst3.bit_xor_imm;
                    const a4 = inst4.add_wrap;
                    const a5 = inst5.add_wrap;
                    const mid_ok: bool = if (mid_is_sel_str) blk_m1: {
                        const sel = inst1.select;
                        const sm = inst2.store_mem_idx;
                        break :blk_m1 sel.lhs == c.lhs and sel.rhs == c.rhs and
                            c.dst != sel.lhs and c.dst != sel.rhs and c.dst != sel.true_val and c.dst != sel.false_val and
                            sm.kind == .u64 and sm.scale == 3 and sm.value == sel.dst and sm.base != c.dst and sm.index != c.dst and
                            plan.locationOf(sel.true_val) == .reg and plan.locationOf(sel.false_val) == .reg and
                            plan.locationOf(sel.dst) == .reg and
                            plan.locationOf(sm.base) == .reg and plan.locationOf(sm.index) == .reg;
                    } else blk_m2: {
                        const sm1 = inst1.store_mem_idx;
                        const sm2 = inst2.store_mem_idx;
                        break :blk_m2 sm1.kind == .u64 and sm1.scale == 3 and sm2.kind == .u64 and sm2.scale == 3 and
                            sm1.base != c.dst and sm1.index != c.dst and sm1.value != c.dst and
                            sm2.base != c.dst and sm2.index != c.dst and sm2.value != c.dst and
                            plan.locationOf(sm1.base) == .reg and plan.locationOf(sm1.index) == .reg and plan.locationOf(sm1.value) == .reg and
                            plan.locationOf(sm2.base) == .reg and plan.locationOf(sm2.index) == .reg and plan.locationOf(sm2.value) == .reg;
                    };
                    if (mid_ok and
                        x1.lhs == c.dst and x1.imm == 1 and x1.dst != c.dst and
                        isDeadAfterIdx(blk, inst_idx + 5, c.dst, vreg_used_before_def) and
                        isDeadAfterIdx(blk, inst_idx + 5, x1.dst, vreg_used_before_def))
                    {
                        const AddKind = enum { uses_c, uses_nc, none };
                        const a4_kind: AddKind = if ((a4.lhs == c.dst) != (a4.rhs == c.dst) and a4.lhs != x1.dst and a4.rhs != x1.dst)
                            .uses_c
                        else if ((a4.lhs == x1.dst) != (a4.rhs == x1.dst) and a4.lhs != c.dst and a4.rhs != c.dst)
                            .uses_nc
                        else
                            .none;
                        const a5_kind: AddKind = if ((a5.lhs == c.dst) != (a5.rhs == c.dst) and a5.lhs != x1.dst and a5.rhs != x1.dst)
                            .uses_c
                        else if ((a5.lhs == x1.dst) != (a5.rhs == x1.dst) and a5.lhs != c.dst and a5.rhs != c.dst)
                            .uses_nc
                        else
                            .none;
                        if (a4_kind != .none and a5_kind != .none and a4_kind != a5_kind) {
                            const acc4_vr = if (a4_kind == .uses_c)
                                (if (a4.lhs == c.dst) a4.rhs else a4.lhs)
                            else
                                (if (a4.lhs == x1.dst) a4.rhs else a4.lhs);
                            const acc5_vr = if (a5_kind == .uses_c)
                                (if (a5.lhs == c.dst) a5.rhs else a5.lhs)
                            else
                                (if (a5.lhs == x1.dst) a5.rhs else a5.lhs);
                            if (plan.locationOf(c.lhs) == .reg and plan.locationOf(c.rhs) == .reg and
                                plan.locationOf(acc4_vr) == .reg and plan.locationOf(a4.dst) == .reg and
                                plan.locationOf(acc5_vr) == .reg and plan.locationOf(a5.dst) == .reg)
                            {
                                const lr: u5 = @intCast(plan.locationOf(c.lhs).reg);
                                const rr: u5 = @intCast(plan.locationOf(c.rhs).reg);
                                try a64Emit32(&buf, allocator, a64_enc.subsReg(1, rr, lr, 31));
                                if (mid_is_sel_str) {
                                    const sel = inst1.select;
                                    const sm = inst2.store_mem_idx;
                                    const tr: u5 = @intCast(plan.locationOf(sel.true_val).reg);
                                    const fr: u5 = @intCast(plan.locationOf(sel.false_val).reg);
                                    const vdr: u5 = @intCast(plan.locationOf(sel.dst).reg);
                                    const br: u5 = @intCast(plan.locationOf(sm.base).reg);
                                    const ir: u5 = @intCast(plan.locationOf(sm.index).reg);
                                    try a64Emit32(&buf, allocator, a64_enc.cselReg(1, fr, a64CondCode(sel.cond), tr, vdr));
                                    try a64Emit32(&buf, allocator, a64StoreMemIdx(.u64, true, ir, br, vdr));
                                } else {
                                    const sm1 = inst1.store_mem_idx;
                                    const sm2 = inst2.store_mem_idx;
                                    try a64Emit32(&buf, allocator, a64StoreMemIdx(.u64, true, @intCast(plan.locationOf(sm1.index).reg), @intCast(plan.locationOf(sm1.base).reg), @intCast(plan.locationOf(sm1.value).reg)));
                                    try a64Emit32(&buf, allocator, a64StoreMemIdx(.u64, true, @intCast(plan.locationOf(sm2.index).reg), @intCast(plan.locationOf(sm2.base).reg), @intCast(plan.locationOf(sm2.value).reg)));
                                }
                                const a4r: u5 = @intCast(plan.locationOf(acc4_vr).reg);
                                const d4r: u5 = @intCast(plan.locationOf(a4.dst).reg);
                                const a5r: u5 = @intCast(plan.locationOf(acc5_vr).reg);
                                const d5r: u5 = @intCast(plan.locationOf(a5.dst).reg);
                                const cc4: u4 = if (a4_kind == .uses_c) (a64CondCode(c.cond) ^ 1) else a64CondCode(c.cond);
                                const cc5: u4 = if (a5_kind == .uses_c) (a64CondCode(c.cond) ^ 1) else a64CondCode(c.cond);
                                try a64Emit32(&buf, allocator, a64_enc.csincReg(1, a4r, cc4, a4r, d4r));
                                try a64Emit32(&buf, allocator, a64_enc.csincReg(1, a5r, cc5, a5r, d5r));
                                live_cmp_valid = false;
                                live_cmp_imm_valid = false;
                                inst_idx += 5;
                                continue;
                            }
                        }
                    }
                }
            }
            // Invalidate `live_cmp` before peephole pairs (peephole pairs manage/reset flags conservatively).
            // Z3 #303: Pair adjacent 64-bit `load_mem` / `store_mem` / `load_stack` / `store_stack`
            // into single AArch64 `LDP` / `STP` instructions when both operands are in GPRs.
            if (inst_idx + 1 < blk.insts.items.len) {
                const next_inst = blk.insts.items[inst_idx + 1];
                if (inst == .load_mem and next_inst == .load_mem) {
                    const l1 = inst.load_mem;
                    const l2 = next_inst.load_mem;
                    if (l1.kind == .u64 and l2.kind == .u64 and l1.base == l2.base and
                        l2.offset_bytes == l1.offset_bytes + 8 and
                        (l1.offset_bytes & 7) == 0 and l1.offset_bytes >= -512 and l1.offset_bytes <= 504 and
                        l1.dst != l1.base and l1.dst != l2.dst)
                    {
                        const b_loc = plan.locationOf(l1.base);
                        const d1_loc = plan.locationOf(l1.dst);
                        const d2_loc = plan.locationOf(l2.dst);
                        if (b_loc == .reg and d1_loc == .reg and d2_loc == .reg and
                            d1_loc.reg != d2_loc.reg and d1_loc.reg != b_loc.reg)
                        {
                            const imm7: u7 = @bitCast(@as(i7, @intCast(@divExact(l1.offset_bytes, 8))));
                            try a64Emit32(&buf, allocator, a64LdpOff(imm7, @intCast(d2_loc.reg), @intCast(b_loc.reg), @intCast(d1_loc.reg)));
                            live_cmp_valid = false;
                            live_cmp_imm_valid = false;
                            inst_idx += 1;
                            continue;
                        }
                    }
                } else if (inst == .store_mem and next_inst == .store_mem) {
                    const s1 = inst.store_mem;
                    const s2 = next_inst.store_mem;
                    if (s1.kind == .u64 and s2.kind == .u64 and s1.base == s2.base and
                        s2.offset_bytes == s1.offset_bytes + 8 and
                        (s1.offset_bytes & 7) == 0 and s1.offset_bytes >= -512 and s1.offset_bytes <= 504)
                    {
                        const b_loc = plan.locationOf(s1.base);
                        const v1_loc = plan.locationOf(s1.value);
                        const v2_loc = plan.locationOf(s2.value);
                        if (b_loc == .reg and v1_loc == .reg and v2_loc == .reg) {
                            const imm7: u7 = @bitCast(@as(i7, @intCast(@divExact(s1.offset_bytes, 8))));
                            try a64Emit32(&buf, allocator, a64StpOff(imm7, @intCast(v2_loc.reg), @intCast(b_loc.reg), @intCast(v1_loc.reg)));
                            inst_idx += 1;
                            continue;
                        }
                    }
                } else if (inst == .load_stack and next_inst == .load_stack) {
                    const l1 = inst.load_stack;
                    const l2 = next_inst.load_stack;
                    if (l1.kind == .u64 and l2.kind == .u64 and l2.slot_offset == l1.slot_offset + 8 and l1.dst != l2.dst) {
                        const off1: u32 = local_base_bytes + l1.slot_offset;
                        if ((off1 & 7) == 0 and off1 <= 504) {
                            const d1_loc = plan.locationOf(l1.dst);
                            const d2_loc = plan.locationOf(l2.dst);
                            if (d1_loc == .reg and d2_loc == .reg and d1_loc.reg != d2_loc.reg) {
                                const imm7: u7 = @intCast(off1 / 8);
                                try a64Emit32(&buf, allocator, a64LdpOff(imm7, @intCast(d2_loc.reg), 31, @intCast(d1_loc.reg)));
                                live_cmp_valid = false;
                                live_cmp_imm_valid = false;
                                inst_idx += 1;
                                continue;
                            }
                        }
                    }
                } else if (inst == .store_stack and next_inst == .store_stack) {
                    const s1 = inst.store_stack;
                    const s2 = next_inst.store_stack;
                    if (s1.kind == .u64 and s2.kind == .u64 and s2.slot_offset == s1.slot_offset + 8) {
                        const off1: u32 = local_base_bytes + s1.slot_offset;
                        if ((off1 & 7) == 0 and off1 <= 504) {
                            const v1_loc = plan.locationOf(s1.value);
                            const v2_loc = plan.locationOf(s2.value);
                            if (v1_loc == .reg and v2_loc == .reg) {
                                const imm7: u7 = @intCast(off1 / 8);
                                try a64Emit32(&buf, allocator, a64StpOff(imm7, @intCast(v2_loc.reg), 31, @intCast(v1_loc.reg)));
                                inst_idx += 1;
                                continue;
                            }
                        }
                    }
                } else if (inst == .const_i64 and inst.const_i64.value == 0) {
                    // Z3 #309: Fold block-local dead `const_i64 0` immediately before
                    // `select` / `select_imm` / `select_bit` / integer `store_mem` directly into `XZR` (reg 31).
                    const zvr = inst.const_i64.dst;
                    if (isDeadAfterNext(blk, inst_idx, zvr, vreg_used_before_def)) {
                        if (next_inst == .select) {
                            const s = next_inst.select;
                            if (s.lhs != zvr and s.rhs != zvr and (s.true_val == zvr or s.false_val == zvr)) {
                                const lr = try loadVReg.load(&buf, allocator, plan, s.lhs, ip0, spill_base_slots);
                                const rr = try loadVReg.load(&buf, allocator, plan, s.rhs, ip1, spill_base_slots);
                                try a64Emit32(&buf, allocator, a64_enc.subsReg(1, rr, lr, 31));
                                const tr: u5 = if (s.true_val == zvr) 31 else try loadVReg.load(&buf, allocator, plan, s.true_val, ip0, spill_base_slots);
                                const fr: u5 = if (s.false_val == zvr) 31 else try loadVReg.load(&buf, allocator, plan, s.false_val, ip1, spill_base_slots);
                                const dr = loadVReg.dstReg(plan, s.dst, ip0);
                                try a64Emit32(&buf, allocator, a64_enc.cselReg(1, fr, a64CondCode(s.cond), tr, dr));
                                try loadVReg.commitDst(&buf, allocator, plan, s.dst, dr, spill_base_slots);
                                live_cmp_valid = false;
                                live_cmp_imm_valid = false;
                                inst_idx += 1;
                                continue;
                            }
                        } else if (next_inst == .select_imm) {
                            const s = next_inst.select_imm;
                            if (s.lhs != zvr and (s.true_val == zvr or s.false_val == zvr)) {
                                const reuse_imm = live_cmp_imm_valid and live_cmp_imm_lhs == s.lhs and live_cmp_imm_val == s.imm;
                                if (!reuse_imm) {
                                    const lr = try loadVReg.load(&buf, allocator, plan, s.lhs, ip0, spill_base_slots);
                                    try a64Emit32(&buf, allocator, a64_enc.subsImm(1, s.imm, lr, 31));
                                }
                                const tr: u5 = if (s.true_val == zvr) 31 else try loadVReg.load(&buf, allocator, plan, s.true_val, ip0, spill_base_slots);
                                const fr: u5 = if (s.false_val == zvr) 31 else try loadVReg.load(&buf, allocator, plan, s.false_val, ip1, spill_base_slots);
                                const dr = loadVReg.dstReg(plan, s.dst, ip0);
                                try a64Emit32(&buf, allocator, a64_enc.cselReg(1, fr, a64CondCode(s.cond), tr, dr));
                                try loadVReg.commitDst(&buf, allocator, plan, s.dst, dr, spill_base_slots);
                                live_cmp_valid = false;
                                if (plan.locationOf(s.lhs) == .reg and s.dst != s.lhs and
                                    plan.locationOf(s.dst) == .reg and
                                    plan.locationOf(s.dst).reg != plan.locationOf(s.lhs).reg)
                                {
                                    live_cmp_imm_valid = true;
                                    live_cmp_imm_lhs = s.lhs;
                                    live_cmp_imm_val = s.imm;
                                } else {
                                    live_cmp_imm_valid = false;
                                }
                                inst_idx += 1;
                                continue;
                            }
                        } else if (next_inst == .select_bit) {
                            const s = next_inst.select_bit;
                            if (s.lhs != zvr and (s.on_set == zvr or s.on_clear == zvr)) {
                                const lr = try loadVReg.load(&buf, allocator, plan, s.lhs, ip0, spill_base_slots);
                                const enc = a64EncodeBitmaskImm64(@as(u64, 1) << s.bit).?;
                                try a64Emit32(&buf, allocator, a64TstImm64(enc.immr, enc.imms, lr));
                                const tr: u5 = if (s.on_set == zvr) 31 else try loadVReg.load(&buf, allocator, plan, s.on_set, ip0, spill_base_slots);
                                const fr: u5 = if (s.on_clear == zvr) 31 else try loadVReg.load(&buf, allocator, plan, s.on_clear, ip1, spill_base_slots);
                                const dr = loadVReg.dstReg(plan, s.dst, ip0);
                                try a64Emit32(&buf, allocator, a64_enc.cselReg(1, fr, 0x1, tr, dr));
                                try loadVReg.commitDst(&buf, allocator, plan, s.dst, dr, spill_base_slots);
                                live_cmp_valid = false;
                                live_cmp_imm_valid = false;
                                inst_idx += 1;
                                continue;
                            }
                        } else if (next_inst == .store_mem) {
                            const sm = next_inst.store_mem;
                            if (!sm.kind.isFloat() and sm.value == zvr and sm.base != zvr) {
                                const scale = sm.kind.byteSize();
                                if (sm.offset_bytes >= 0 and @rem(@as(u32, @intCast(sm.offset_bytes)), scale) == 0 and @divExact(@as(u32, @intCast(sm.offset_bytes)), scale) <= 4095) {
                                    const br = try loadVReg.load(&buf, allocator, plan, sm.base, ip0, spill_base_slots);
                                    const imm12: u12 = @intCast(@divExact(@as(u32, @intCast(sm.offset_bytes)), scale));
                                    const enc: u32 = switch (sm.kind) {
                                        .u8, .i8 => a64_enc.strbUoff(imm12, br, 31),
                                        .u16, .i16 => a64_enc.strhUoff(imm12, br, 31),
                                        .u32, .i32 => a64_enc.strwUoff(imm12, br, 31),
                                        .u64 => a64_enc.strUoff(imm12, br, 31),
                                        .f32, .f64 => unreachable, // excluded by `!sm.kind.isFloat()`
                                    };
                                    try a64Emit32(&buf, allocator, enc);
                                    live_cmp_valid = false;
                                    live_cmp_imm_valid = false;
                                    inst_idx += 1;
                                    continue;
                                }
                            }
                        }
                    }
                } else if (inst == .const_i64 and inst.const_i64.value == 1) {
                    // Z3 #323(b): Fold block-local dead `const_i64 1` immediately before `select`/`select_imm`
                    // into AArch64 `csinc Xd, Xn, XZR, cond` (eliminates `mov xT, #1` in `sort_100k`!).
                    const ovr = inst.const_i64.dst;
                    if (isDeadAfterNext(blk, inst_idx, ovr, vreg_used_before_def)) {
                        if (next_inst == .select) {
                            const s = next_inst.select;
                            if (s.lhs != ovr and s.rhs != ovr and (s.true_val == ovr) != (s.false_val == ovr)) {
                                const lr = try loadVReg.load(&buf, allocator, plan, s.lhs, ip0, spill_base_slots);
                                const rr = try loadVReg.load(&buf, allocator, plan, s.rhs, ip1, spill_base_slots);
                                try a64Emit32(&buf, allocator, a64_enc.subsReg(1, rr, lr, 31));
                                const other_vr = if (s.false_val == ovr) s.true_val else s.false_val;
                                const nr: u5 = if (other_vr.index() < num_vregs and vreg_is_zero[other_vr.index()]) 31 else try loadVReg.load(&buf, allocator, plan, other_vr, ip0, spill_base_slots);
                                const cc = if (s.false_val == ovr) a64CondCode(s.cond) else (a64CondCode(s.cond) ^ 1);
                                const dr = loadVReg.dstReg(plan, s.dst, ip0);
                                try a64Emit32(&buf, allocator, a64_enc.csincReg(1, 31, cc, nr, dr));
                                try loadVReg.commitDst(&buf, allocator, plan, s.dst, dr, spill_base_slots);
                                live_cmp_valid = false;
                                live_cmp_imm_valid = false;
                                inst_idx += 1;
                                continue;
                            }
                        } else if (next_inst == .select_imm) {
                            const s = next_inst.select_imm;
                            if (s.lhs != ovr and (s.true_val == ovr) != (s.false_val == ovr)) {
                                const reuse_imm = live_cmp_imm_valid and live_cmp_imm_lhs == s.lhs and live_cmp_imm_val == s.imm;
                                if (!reuse_imm) {
                                    const lr = try loadVReg.load(&buf, allocator, plan, s.lhs, ip0, spill_base_slots);
                                    try a64Emit32(&buf, allocator, a64_enc.subsImm(1, s.imm, lr, 31));
                                }
                                const other_vr = if (s.false_val == ovr) s.true_val else s.false_val;
                                const nr: u5 = if (other_vr.index() < num_vregs and vreg_is_zero[other_vr.index()]) 31 else try loadVReg.load(&buf, allocator, plan, other_vr, ip0, spill_base_slots);
                                const cc = if (s.false_val == ovr) a64CondCode(s.cond) else (a64CondCode(s.cond) ^ 1);
                                const dr = loadVReg.dstReg(plan, s.dst, ip0);
                                try a64Emit32(&buf, allocator, a64_enc.csincReg(1, 31, cc, nr, dr));
                                try loadVReg.commitDst(&buf, allocator, plan, s.dst, dr, spill_base_slots);
                                live_cmp_valid = false;
                                if (plan.locationOf(s.lhs) == .reg and s.dst != s.lhs and
                                    plan.locationOf(s.dst) == .reg and
                                    plan.locationOf(s.dst).reg != plan.locationOf(s.lhs).reg)
                                {
                                    live_cmp_imm_valid = true;
                                    live_cmp_imm_lhs = s.lhs;
                                    live_cmp_imm_val = s.imm;
                                } else {
                                    live_cmp_imm_valid = false;
                                }
                                inst_idx += 1;
                                continue;
                            }
                        }
                    }
                } else if (inst == .cmp and next_inst == .select and
                    inst.cmp.lhs == next_inst.select.lhs and inst.cmp.rhs == next_inst.select.rhs and
                    inst.cmp.dst != next_inst.select.lhs and inst.cmp.dst != next_inst.select.rhs and
                    inst.cmp.dst != next_inst.select.true_val and inst.cmp.dst != next_inst.select.false_val)
                {
                    // Z3 #332 (codegen companion): Share NZCV flags between `cmp(lhs, rhs)` and immediately
                    // following `select(lhs, rhs, ...)` (`sort_100k` forward & backward merges!).
                    const c = inst.cmp;
                    const s = next_inst.select;
                    const lr = try loadVReg.load(&buf, allocator, plan, c.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, c.rhs, ip1, spill_base_slots);
                    try a64Emit32(&buf, allocator, a64_enc.subsReg(1, rr, lr, 31));
                    const dr1 = loadVReg.dstReg(plan, c.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.csincReg(1, 31, a64CondCode(c.cond) ^ 1, 31, dr1));
                    try loadVReg.commitDst(&buf, allocator, plan, c.dst, dr1, spill_base_slots);
                    // Neither `csinc`, `str`, nor `ldr` modifies NZCV flags.
                    const tr: u5 = if (s.true_val.index() < num_vregs and vreg_is_zero[s.true_val.index()]) 31 else try loadVReg.load(&buf, allocator, plan, s.true_val, ip0, spill_base_slots);
                    const fr: u5 = if (s.false_val.index() < num_vregs and vreg_is_zero[s.false_val.index()]) 31 else try loadVReg.load(&buf, allocator, plan, s.false_val, ip1, spill_base_slots);
                    const dr2 = loadVReg.dstReg(plan, s.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.cselReg(1, fr, a64CondCode(s.cond), tr, dr2));
                    try loadVReg.commitDst(&buf, allocator, plan, s.dst, dr2, spill_base_slots);
                    live_cmp_valid = false;
                    live_cmp_imm_valid = false;
                    inst_idx += 1;
                    continue;
                } else if ((inst == .cmp or inst == .cmp_imm) and next_inst == .add_wrap) {
                    // Z3 #327: Fuse `c = cmp(lhs, rhs); dst = acc + c` (dead `c`) into
                    // `CMP lhs, rhs; CSINC Xd, Xacc, Xacc, inv(cond)` (`cinc`, e.g. `sort_100k` presort loop!).
                    const cvr = if (inst == .cmp) inst.cmp.dst else inst.cmp_imm.dst;
                    const add = next_inst.add_wrap;
                    if ((add.lhs == cvr) != (add.rhs == cvr) and isDeadAfterNext(blk, inst_idx, cvr, vreg_used_before_def)) {
                        const acc_vr = if (add.lhs == cvr) add.rhs else add.lhs;
                        const cond_kind = if (inst == .cmp) inst.cmp.cond else inst.cmp_imm.cond;
                        if (inst == .cmp) {
                            const lr = try loadVReg.load(&buf, allocator, plan, inst.cmp.lhs, ip0, spill_base_slots);
                            const rr = try loadVReg.load(&buf, allocator, plan, inst.cmp.rhs, ip1, spill_base_slots);
                            try a64Emit32(&buf, allocator, a64_enc.subsReg(1, rr, lr, 31));
                        } else {
                            const lr = try loadVReg.load(&buf, allocator, plan, inst.cmp_imm.lhs, ip0, spill_base_slots);
                            try a64Emit32(&buf, allocator, a64_enc.subsImm(1, inst.cmp_imm.imm, lr, 31));
                        }
                        // LDR does not modify NZCV flags!
                        const ar = try loadVReg.load(&buf, allocator, plan, acc_vr, ip0, spill_base_slots);
                        const dr = loadVReg.dstReg(plan, add.dst, ip0);
                        const inv_cc = a64CondCode(cond_kind) ^ 1;
                        try a64Emit32(&buf, allocator, a64_enc.csincReg(1, ar, inv_cc, ar, dr));
                        try loadVReg.commitDst(&buf, allocator, plan, add.dst, dr, spill_base_slots);
                        live_cmp_valid = false;
                        live_cmp_imm_valid = false;
                        inst_idx += 1;
                        continue;
                    }
                } else if (next_inst == .bit_xor and
                    ((inst == .ror_imm and inst.ror_imm.is_32bit) or
                        (inst == .lsr_imm and inst.lsr_imm.shift < 32 and inst.lsr_imm.lhs.index() < num_vregs and vreg_is_u32[inst.lsr_imm.lhs.index()])))
                {
                    // Z3 #314: AArch64 shifted-register `eor wD, wN, wM, ror/lsr #k` (zero-extends to 64 bits)
                    // when both XOR operands are known 32-bit zero-extended and the shifted temp is dead!
                    const is_ror = (inst == .ror_imm);
                    const sh_dst = if (is_ror) inst.ror_imm.dst else inst.lsr_imm.dst;
                    const sh_src = if (is_ror) inst.ror_imm.src else inst.lsr_imm.lhs;
                    const sh_amt: u6 = if (is_ror) inst.ror_imm.shift else inst.lsr_imm.shift;
                    const bx = next_inst.bit_xor;
                    const other_opt: ?MachIR.VReg = if (bx.lhs == sh_dst and bx.rhs != sh_dst)
                        bx.rhs
                    else if (bx.rhs == sh_dst and bx.lhs != sh_dst)
                        bx.lhs
                    else
                        null;
                    if (other_opt) |other_vr| {
                        if (other_vr.index() < num_vregs and vreg_is_u32[other_vr.index()] and
                            isDeadAfterNext(blk, inst_idx, sh_dst, vreg_used_before_def))
                        {
                            const nr = try loadVReg.load(&buf, allocator, plan, other_vr, ip0, spill_base_slots);
                            const mr = try loadVReg.load(&buf, allocator, plan, sh_src, ip1, spill_base_slots);
                            const dr = loadVReg.dstReg(plan, bx.dst, ip0);
                            const shift_type: u32 = if (is_ror) 3 else 1; // 0b11 = ROR, 0b01 = LSR
                            // EOR (shifted register), 32-bit (`sf=0`, zero-extends to 64-bit Xd):
                            // `0x4A00_0000 | (shift << 22) | (Rm << 16) | (imm6 << 10) | (Rn << 5) | Rd`
                            const eor_enc: u32 = 0x4A00_0000 | (shift_type << 22) | (@as(u32, mr) << 16) | (@as(u32, sh_amt) << 10) | (@as(u32, nr) << 5) | @as(u32, dr);
                            try a64Emit32(&buf, allocator, eor_enc);
                            try loadVReg.commitDst(&buf, allocator, plan, bx.dst, dr, spill_base_slots);
                            live_cmp_valid = false;
                            live_cmp_imm_valid = false;
                            inst_idx += 1;
                            continue;
                        }
                    }
                } else if (inst == .lsr_imm and next_inst == .bit_and_imm and
                    next_inst.bit_and_imm.lhs == inst.lsr_imm.dst and
                    isDeadAfterNext(blk, inst_idx, inst.lsr_imm.dst, vreg_used_before_def))
                {
                    // Z3 #344(b): Fuse `(x >>u shift) & ((1 << width) - 1)` -> single AArch64 `UBFX Xd, Xn, #shift, #width`.
                    const mask = next_inst.bit_and_imm.imm;
                    const shift = inst.lsr_imm.shift;
                    if (mask != 0 and mask != std.math.maxInt(u64) and ((mask + 1) & mask) == 0) {
                        const width: u7 = @intCast(@ctz(mask + 1));
                        if (@as(u7, shift) + width <= 64) {
                            const lr = try loadVReg.load(&buf, allocator, plan, inst.lsr_imm.lhs, ip0, spill_base_slots);
                            const dr = loadVReg.dstReg(plan, next_inst.bit_and_imm.dst, ip0);
                            const imms: u6 = @intCast(@as(u7, shift) + width - 1);
                            try a64Emit32(&buf, allocator, a64_enc.ubfm(1, 1, shift, imms, lr, dr));
                            try loadVReg.commitDst(&buf, allocator, plan, next_inst.bit_and_imm.dst, dr, spill_base_slots);
                            if (live_cmp_valid) {
                                const lreg = plan.locationOf(live_cmp_lhs).reg;
                                const rreg = plan.locationOf(live_cmp_rhs).reg;
                                const dloc = plan.locationOf(next_inst.bit_and_imm.dst);
                                if (next_inst.bit_and_imm.dst == live_cmp_lhs or next_inst.bit_and_imm.dst == live_cmp_rhs or
                                    (dloc == .reg and (dloc.reg == lreg or dloc.reg == rreg)))
                                {
                                    live_cmp_valid = false;
                                }
                            }
                            if (live_cmp_imm_valid) {
                                const lreg = plan.locationOf(live_cmp_imm_lhs).reg;
                                const dloc = plan.locationOf(next_inst.bit_and_imm.dst);
                                if (next_inst.bit_and_imm.dst == live_cmp_imm_lhs or (dloc == .reg and dloc.reg == lreg)) {
                                    live_cmp_imm_valid = false;
                                }
                            }
                            inst_idx += 1;
                            continue;
                        }
                    }
                }
            }
            // Maintain `live_cmp` / `live_cmp_imm` across flag-preserving instructions
            // (`.select` and `.select_imm` handle their own flag reuse/update).
            if (inst != .select and inst != .select_imm) {
                const keeps_flags = (inst == .store_mem or inst == .store_mem_idx or
                    inst == .load_mem or inst == .load_mem_idx or
                    inst == .const_i64 or
                    inst == .mov or inst == .fmov or
                    inst == .add_wrap or inst == .sub_wrap or
                    inst == .add_imm or inst == .sub_imm or
                    inst == .bit_xor_imm);
                if (!keeps_flags) {
                    live_cmp_valid = false;
                    live_cmp_imm_valid = false;
                } else {
                    if (live_cmp_valid) {
                        const lhs_reg = plan.locationOf(live_cmp_lhs).reg;
                        const rhs_reg = plan.locationOf(live_cmp_rhs).reg;
                        for (inst.operands().defSlice()) |d| {
                            if (d == live_cmp_lhs or d == live_cmp_rhs) {
                                live_cmp_valid = false;
                                break;
                            }
                            const dloc = plan.locationOf(d);
                            if (dloc == .reg and (dloc.reg == lhs_reg or dloc.reg == rhs_reg)) {
                                live_cmp_valid = false;
                                break;
                            }
                        }
                    }
                    if (live_cmp_imm_valid) {
                        const lhs_reg = plan.locationOf(live_cmp_imm_lhs).reg;
                        for (inst.operands().defSlice()) |d| {
                            if (d == live_cmp_imm_lhs) {
                                live_cmp_imm_valid = false;
                                break;
                            }
                            const dloc = plan.locationOf(d);
                            if (dloc == .reg and dloc.reg == lhs_reg) {
                                live_cmp_imm_valid = false;
                                break;
                            }
                        }
                    }
                }
            }
            switch (inst) {
                .const_i64 => |i| {
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64EmitConst64(&buf, allocator, dr, i.value);
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .const_f64 => |i| {
                    const dfr = loadFReg.dstReg(plan, i.dst, fp_ip0);
                    try a64EmitConst64(&buf, allocator, ip0, @bitCast(i.bits));
                    try a64Emit32(&buf, allocator, a64_enc.fmovGprToFp(1, 1, ip0, dfr));
                    try loadFReg.commitDst(&buf, allocator, plan, i.dst, dfr, spill_base_slots);
                },
                .const_f32 => |i| {
                    const dfr = loadFReg.dstReg(plan, i.dst, fp_ip0);
                    try a64EmitConst64(&buf, allocator, ip0, @as(i64, i.bits));
                    try a64Emit32(&buf, allocator, a64_enc.fmovGprToFp(0, 0, ip0, dfr));
                    try loadFReg.commitDst(&buf, allocator, plan, i.dst, dfr, spill_base_slots);
                },
                .mov => |i| {
                    if (i.dst == i.src or std.meta.eql(plan.locations[i.dst.index()], plan.locations[i.src.index()])) continue;
                    const sr = try loadVReg.load(&buf, allocator, plan, i.src, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    if (dr != sr) try a64Emit32(&buf, allocator, a64_enc.orrReg(1, sr, 31, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .fmov => |i| {
                    if (i.dst == i.src or std.meta.eql(plan.locations[i.dst.index()], plan.locations[i.src.index()])) continue;
                    const sfr = try loadFReg.load(&buf, allocator, plan, i.src, fp_ip0, spill_base_slots);
                    const dfr = loadFReg.dstReg(plan, i.dst, fp_ip0);
                    if (dfr != sfr) try a64Emit32(&buf, allocator, a64_enc.fmovReg(1, sfr, dfr));
                    try loadFReg.commitDst(&buf, allocator, plan, i.dst, dfr, spill_base_slots);
                },
                .add_wrap => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.addReg(1, rr, lr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .add_wrap32 => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.addReg(0, rr, lr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .sub_wrap => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.subReg(1, rr, lr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .mul_wrap => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.mulReg(1, rr, lr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .umulh => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.umulhReg(rr, lr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .smulh => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.smulhReg(rr, lr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .add_imm => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.addImm(1, i.imm, lr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .sub_imm => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.subImm(1, i.imm, lr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .add_shl_imm => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64AddShlReg(rr, lr, dr, i.shift));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .sub_shl_imm => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64SubShlReg(rr, lr, dr, i.shift));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .cmp_trap => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    try a64Emit32(&buf, allocator, a64_enc.subsReg(1, rr, lr, 31));
                    const cc = a64CondCode(i.cond);
                    try fixups.append(allocator, .{ .offset = buf.items.len, .target = i.trap_block, .kind = .bcond19, .cond_or_reg = cc });
                    try a64Emit32(&buf, allocator, a64_enc.bCond(0, cc));
                },
                // Z3-proven `aarch64.sadd_trap64`: ADDS + B.VS
                .sadd_trap => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.addsReg(1, rr, lr, dr));
                    try fixups.append(allocator, .{ .offset = buf.items.len, .target = i.trap_block, .kind = .bcond19, .cond_or_reg = 0x6 }); // VS
                    try a64Emit32(&buf, allocator, a64_enc.bCond(0, 0x6));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                // Z3-proven `aarch64.uadd_trap64`: ADDS + B.CS
                .uadd_trap => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.addsReg(1, rr, lr, dr));
                    try fixups.append(allocator, .{ .offset = buf.items.len, .target = i.trap_block, .kind = .bcond19, .cond_or_reg = 0x2 }); // CS
                    try a64Emit32(&buf, allocator, a64_enc.bCond(0, 0x2));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                // Z3-proven `aarch64.ssub_trap64`: SUBS + B.VS
                .ssub_trap => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.subsReg(1, rr, lr, dr));
                    try fixups.append(allocator, .{ .offset = buf.items.len, .target = i.trap_block, .kind = .bcond19, .cond_or_reg = 0x6 }); // VS
                    try a64Emit32(&buf, allocator, a64_enc.bCond(0, 0x6));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                // Z3-proven `aarch64.usub_trap64`: SUBS + B.CC
                .usub_trap => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.subsReg(1, rr, lr, dr));
                    try fixups.append(allocator, .{ .offset = buf.items.len, .target = i.trap_block, .kind = .bcond19, .cond_or_reg = 0x3 }); // CC
                    try a64Emit32(&buf, allocator, a64_enc.bCond(0, 0x3));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .sadd_trap_imm => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.addsImm(1, i.imm, lr, dr));
                    try fixups.append(allocator, .{ .offset = buf.items.len, .target = i.trap_block, .kind = .bcond19, .cond_or_reg = 0x6 }); // VS
                    try a64Emit32(&buf, allocator, a64_enc.bCond(0, 0x6));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .uadd_trap_imm => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.addsImm(1, i.imm, lr, dr));
                    try fixups.append(allocator, .{ .offset = buf.items.len, .target = i.trap_block, .kind = .bcond19, .cond_or_reg = 0x2 }); // CS
                    try a64Emit32(&buf, allocator, a64_enc.bCond(0, 0x2));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .ssub_trap_imm => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.subsImm(1, i.imm, lr, dr));
                    try fixups.append(allocator, .{ .offset = buf.items.len, .target = i.trap_block, .kind = .bcond19, .cond_or_reg = 0x6 }); // VS
                    try a64Emit32(&buf, allocator, a64_enc.bCond(0, 0x6));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .usub_trap_imm => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.subsImm(1, i.imm, lr, dr));
                    try fixups.append(allocator, .{ .offset = buf.items.len, .target = i.trap_block, .kind = .bcond19, .cond_or_reg = 0x3 }); // CC
                    try a64Emit32(&buf, allocator, a64_enc.bCond(0, 0x3));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                // Z3-proven `aarch64.umul_trap64`: MUL -> dr (early-clobber), UMULH -> ip1, CBNZ ip1
                .umul_trap => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    if (dr != lr and dr != rr) {
                        try a64Emit32(&buf, allocator, a64_enc.mulReg(1, rr, lr, dr));
                        try a64Emit32(&buf, allocator, a64_enc.umulhReg(rr, lr, ip1));
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = i.trap_block, .kind = .cbnz19, .cond_or_reg = ip1 });
                        try a64Emit32(&buf, allocator, a64_enc.cbnz(1, 0, ip1));
                        try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                    } else if (rr != ip1) {
                        // `dr == lr == ip0` (both `dst` and `lhs` spilled), `rhs` in register:
                        // compute `UMULH` into `ip1` before `MUL` overwrites `ip0`.
                        try a64Emit32(&buf, allocator, a64_enc.umulhReg(rr, lr, ip1));
                        try a64Emit32(&buf, allocator, a64_enc.mulReg(1, rr, lr, dr));
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = i.trap_block, .kind = .cbnz19, .cond_or_reg = ip1 });
                        try a64Emit32(&buf, allocator, a64_enc.cbnz(1, 0, ip1));
                        try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                    } else {
                        // All three of `lhs`, `rhs`, `dst` spilled (`dr == lr == ip0`, `rr == ip1`):
                        // `early_clobber_defs` guarantees `spill(dst)` is disjoint from `spill(lhs)` and `spill(rhs)`.
                        try a64Emit32(&buf, allocator, a64_enc.mulReg(1, ip1, ip0, ip0));
                        try loadVReg.commitDst(&buf, allocator, plan, i.dst, ip0, spill_base_slots);
                        const lr2 = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                        try a64Emit32(&buf, allocator, a64_enc.umulhReg(ip1, lr2, ip1));
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = i.trap_block, .kind = .cbnz19, .cond_or_reg = ip1 });
                        try a64Emit32(&buf, allocator, a64_enc.cbnz(1, 0, ip1));
                    }
                },
                // Z3-proven `aarch64.smul_trap64`: MUL -> dr (early-clobber), SMULH -> ip1, ASR #63 -> ip0, CMP ip1, ip0, B.NE
                .smul_trap => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    var committed = false;
                    if (dr != lr and dr != rr) {
                        try a64Emit32(&buf, allocator, a64_enc.mulReg(1, rr, lr, dr));
                        try a64Emit32(&buf, allocator, a64_enc.smulhReg(rr, lr, ip1));
                    } else if (rr != ip1) {
                        try a64Emit32(&buf, allocator, a64_enc.smulhReg(rr, lr, ip1));
                        try a64Emit32(&buf, allocator, a64_enc.mulReg(1, rr, lr, dr));
                    } else {
                        // All three of `lhs`, `rhs`, `dst` spilled (`dr == lr == ip0`, `rr == ip1`):
                        // `early_clobber_defs` guarantees `spill(dst)` is disjoint from `spill(lhs)` and `spill(rhs)`.
                        try a64Emit32(&buf, allocator, a64_enc.mulReg(1, ip1, ip0, ip0));
                        try loadVReg.commitDst(&buf, allocator, plan, i.dst, ip0, spill_base_slots);
                        committed = true;
                        const lr2 = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                        try a64Emit32(&buf, allocator, a64_enc.smulhReg(ip1, lr2, ip1));
                        _ = try loadVReg.load(&buf, allocator, plan, i.dst, ip0, spill_base_slots);
                    }
                    // Z3 #340: `CMP ip1, dr, ASR #63` (`SUBS XZR, ip1, dr, ASR #63`) checks overflow in 1 instruction
                    // without clobbering `ip0`.
                    try a64Emit32(&buf, allocator, a64_enc.subsReg(1, dr, ip1, 31) | (@as(u32, 0b10) << 22) | (@as(u32, 63) << 10));
                    try fixups.append(allocator, .{ .offset = buf.items.len, .target = i.trap_block, .kind = .bcond19, .cond_or_reg = 0x1 }); // NE
                    try a64Emit32(&buf, allocator, a64_enc.bCond(0, 0x1));
                    if (!committed) {
                        try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                    }
                },
                .udiv_unchecked => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.udivReg(1, rr, lr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .urem_unchecked => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    if (dr != lr and dr != rr) {
                        try a64Emit32(&buf, allocator, a64_enc.udivReg(1, rr, lr, dr));
                        try a64Emit32(&buf, allocator, a64_enc.msubReg(1, rr, lr, dr, dr));
                    } else if (lr != ip0 and rr != ip0) {
                        // Z3 #300: 2-instruction `udiv ip0, lr, rr; msub dr, ip0, rr, lr` even when `dr == lr` or `dr == rr`.
                        try a64Emit32(&buf, allocator, a64_enc.udivReg(1, rr, lr, ip0));
                        try a64Emit32(&buf, allocator, a64_enc.msubReg(1, rr, lr, ip0, dr));
                    } else if (lr != ip1 and rr != ip1) {
                        try a64Emit32(&buf, allocator, a64_enc.udivReg(1, rr, lr, ip1));
                        try a64Emit32(&buf, allocator, a64_enc.msubReg(1, rr, lr, ip1, dr));
                    } else {
                        try a64Emit32(&buf, allocator, a64_enc.udivReg(1, rr, lr, ip0));
                        try a64Emit32(&buf, allocator, a64_enc.mulReg(1, rr, ip0, ip0));
                        const lhs_reload = try loadVReg.load(&buf, allocator, plan, i.lhs, ip1, spill_base_slots);
                        try a64Emit32(&buf, allocator, a64_enc.subReg(1, ip0, lhs_reload, dr));
                    }
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .udiv_trap => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try fixups.append(allocator, .{ .offset = buf.items.len, .target = i.trap_block, .kind = .cbz19, .cond_or_reg = rr });
                    try a64Emit32(&buf, allocator, a64_enc.cbz(1, 0, rr));
                    try a64Emit32(&buf, allocator, a64_enc.udivReg(1, rr, lr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .urem_trap, .srem_trap => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try fixups.append(allocator, .{ .offset = buf.items.len, .target = i.trap_block, .kind = .cbz19, .cond_or_reg = rr });
                    try a64Emit32(&buf, allocator, a64_enc.cbz(1, 0, rr));
                    // Note: ARMv8-A hardware `SDIV(minInt(i64), -1)` returns `minInt(i64)` without trapping,
                    // and `MSUB` computes `minInt - (minInt * -1) == 0` mod 2^64, matching Roc semantics exactly.
                    if (dr != lr and dr != rr) {
                        const div_enc = if (inst == .urem_trap) a64_enc.udivReg(1, rr, lr, dr) else a64_enc.sdivReg(1, rr, lr, dr);
                        try a64Emit32(&buf, allocator, div_enc);
                        try a64Emit32(&buf, allocator, a64_enc.msubReg(1, rr, lr, dr, dr));
                    } else {
                        // Spilled `dst` aliasing spilled `lhs` (`dr == lr == ip0`): compute `lhs - (lhs/rhs)*rhs`.
                        const div_enc = if (inst == .urem_trap) a64_enc.udivReg(1, rr, lr, ip0) else a64_enc.sdivReg(1, rr, lr, ip0);
                        try a64Emit32(&buf, allocator, div_enc);
                        try a64Emit32(&buf, allocator, a64_enc.mulReg(1, rr, ip0, ip0));
                        const lhs_reload = try loadVReg.load(&buf, allocator, plan, i.lhs, ip1, spill_base_slots);
                        try a64Emit32(&buf, allocator, a64_enc.subReg(1, ip0, lhs_reload, dr));
                    }
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .sdiv_trap => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try fixups.append(allocator, .{ .offset = buf.items.len, .target = i.zero_trap, .kind = .cbz19, .cond_or_reg = rr });
                    try a64Emit32(&buf, allocator, a64_enc.cbz(1, 0, rr));
                    // Check `rhs == -1 && lhs == minInt(i64)` (`SUBS XZR, XZR, lhs` sets V iff `lhs == minInt(i64)`).
                    try a64Emit32(&buf, allocator, a64_enc.addsImm(1, 1, rr, 31)); // CMN rr, #1
                    try a64Emit32(&buf, allocator, a64_enc.bCond(3, 0x1)); // B.NE +3 words -> SDIV
                    try a64Emit32(&buf, allocator, a64_enc.subsReg(1, lr, 31, 31)); // SUBS XZR, XZR, lr
                    try fixups.append(allocator, .{ .offset = buf.items.len, .target = i.overflow_trap, .kind = .bcond19, .cond_or_reg = 0x6 }); // B.VS
                    try a64Emit32(&buf, allocator, a64_enc.bCond(0, 0x6));
                    try a64Emit32(&buf, allocator, a64_enc.sdivReg(1, rr, lr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .add_wrap128, .sub_wrap128 => |i| {
                    const is_add = inst == .add_wrap128;
                    const a_lo = try loadVReg.load(&buf, allocator, plan, i.a_lo, ip0, spill_base_slots);
                    const blo = try loadVReg.load(&buf, allocator, plan, i.b_lo, ip1, spill_base_slots);
                    const dlo = loadVReg.dstReg(plan, i.dst_lo, ip0);
                    try a64Emit32(&buf, allocator, if (is_add) a64_enc.addsReg(1, blo, a_lo, dlo) else a64_enc.subsReg(1, blo, a_lo, dlo));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst_lo, dlo, spill_base_slots);

                    const ahi = try loadVReg.load(&buf, allocator, plan, i.a_hi, ip0, spill_base_slots);
                    const bhi = try loadVReg.load(&buf, allocator, plan, i.b_hi, ip1, spill_base_slots);
                    const dhi = loadVReg.dstReg(plan, i.dst_hi, ip0);
                    try a64Emit32(&buf, allocator, if (is_add) a64_enc.adcReg(1, bhi, ahi, dhi) else a64_enc.sbcReg(1, bhi, ahi, dhi));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst_hi, dhi, spill_base_slots);
                },
                // Z3-proven 128-bit checked add/sub: ADDS/SUBS lo + ADCS/SBCS hi + B.{VS,CS,CC}
                .sadd_trap128, .uadd_trap128, .ssub_trap128, .usub_trap128 => |i| {
                    const is_add = inst == .sadd_trap128 or inst == .uadd_trap128;
                    const a_lo = try loadVReg.load(&buf, allocator, plan, i.a_lo, ip0, spill_base_slots);
                    const blo = try loadVReg.load(&buf, allocator, plan, i.b_lo, ip1, spill_base_slots);
                    const dlo = loadVReg.dstReg(plan, i.dst_lo, ip0);
                    try a64Emit32(&buf, allocator, if (is_add) a64_enc.addsReg(1, blo, a_lo, dlo) else a64_enc.subsReg(1, blo, a_lo, dlo));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst_lo, dlo, spill_base_slots);

                    const ahi = try loadVReg.load(&buf, allocator, plan, i.a_hi, ip0, spill_base_slots);
                    const bhi = try loadVReg.load(&buf, allocator, plan, i.b_hi, ip1, spill_base_slots);
                    const dhi = loadVReg.dstReg(plan, i.dst_hi, ip0);
                    try a64Emit32(&buf, allocator, if (is_add) a64_enc.adcsReg(1, bhi, ahi, dhi) else a64_enc.sbcsReg(1, bhi, ahi, dhi));
                    const trap_cc: u4 = if (inst == .uadd_trap128)
                        0x2 // CS
                    else if (inst == .usub_trap128)
                        0x3 // CC
                    else
                        0x6; // VS (sadd_trap128, ssub_trap128)
                    try fixups.append(allocator, .{ .offset = buf.items.len, .target = i.trap_block, .kind = .bcond19, .cond_or_reg = trap_cc });
                    try a64Emit32(&buf, allocator, a64_enc.bCond(0, trap_cc));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst_hi, dhi, spill_base_slots);
                },
                .cmp128 => |i| {
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    if (i.cond == .eq or i.cond == .ne) {
                        const a_lo = try loadVReg.load(&buf, allocator, plan, i.a_lo, ip0, spill_base_slots);
                        const blo = try loadVReg.load(&buf, allocator, plan, i.b_lo, ip1, spill_base_slots);
                        try a64Emit32(&buf, allocator, a64_enc.eorReg(1, blo, a_lo, dr));
                        if (dr == ip0) try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);

                        const ahi = try loadVReg.load(&buf, allocator, plan, i.a_hi, ip0, spill_base_slots);
                        const bhi = try loadVReg.load(&buf, allocator, plan, i.b_hi, ip1, spill_base_slots);
                        try a64Emit32(&buf, allocator, a64_enc.eorReg(1, bhi, ahi, ip1));
                        const lo_diff = if (dr == ip0)
                            try loadVReg.load(&buf, allocator, plan, i.dst, ip0, spill_base_slots)
                        else
                            dr;
                        try a64Emit32(&buf, allocator, a64_enc.orrReg(1, ip1, lo_diff, dr));
                        try a64Emit32(&buf, allocator, a64_enc.subsImm(1, 0, dr, 31));
                        const inv_cc = a64CondCode(i.cond) ^ 1;
                        try a64Emit32(&buf, allocator, a64_enc.csincReg(1, 31, inv_cc, 31, dr));
                        try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                    } else {
                        const swap = i.cond == .gt_s or i.cond == .le_s or i.cond == .gt_u or i.cond == .le_u;
                        const eff_cond = if (swap) i.cond.swapOperands() else i.cond;
                        const a_lo_vr = if (swap) i.b_lo else i.a_lo;
                        const a_hi_vr = if (swap) i.b_hi else i.a_hi;
                        const b_lo_vr = if (swap) i.a_lo else i.b_lo;
                        const b_hi_vr = if (swap) i.a_hi else i.b_hi;

                        const a_lo = try loadVReg.load(&buf, allocator, plan, a_lo_vr, ip0, spill_base_slots);
                        const blo = try loadVReg.load(&buf, allocator, plan, b_lo_vr, ip1, spill_base_slots);
                        try a64Emit32(&buf, allocator, a64_enc.subsReg(1, blo, a_lo, 31));
                        const ahi = try loadVReg.load(&buf, allocator, plan, a_hi_vr, ip0, spill_base_slots);
                        const bhi = try loadVReg.load(&buf, allocator, plan, b_hi_vr, ip1, spill_base_slots);
                        try a64Emit32(&buf, allocator, a64_enc.sbcsReg(1, bhi, ahi, 31));
                        const inv_cc = a64CondCode(eff_cond) ^ 1;
                        try a64Emit32(&buf, allocator, a64_enc.csincReg(1, 31, inv_cc, 31, dr));
                        try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                    }
                },
                .bit_and => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.andReg(1, rr, lr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .bit_bic => |i| {
                    // Z3 #295: AArch64 `BIC Xd, Xn, Xm` (`lhs & ~rhs`, bit 21 = N = 1).
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.andReg(1, rr, lr, dr) | (@as(u32, 1) << 21));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .bit_or => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.orrReg(1, rr, lr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .bit_xor => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.eorReg(1, rr, lr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .bit_and_imm => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    if (a64EncodeBitmaskImm64(i.imm)) |enc| {
                        try a64Emit32(&buf, allocator, a64AndImm64(enc.immr, enc.imms, lr, dr));
                    } else {
                        try a64EmitConst64(&buf, allocator, ip1, @bitCast(i.imm));
                        try a64Emit32(&buf, allocator, a64_enc.andReg(1, ip1, lr, dr));
                    }
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .bit_or_imm => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    if (a64EncodeBitmaskImm64(i.imm)) |enc| {
                        try a64Emit32(&buf, allocator, a64OrrImm64(enc.immr, enc.imms, lr, dr));
                    } else {
                        try a64EmitConst64(&buf, allocator, ip1, @bitCast(i.imm));
                        try a64Emit32(&buf, allocator, a64_enc.orrReg(1, ip1, lr, dr));
                    }
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .bit_xor_imm => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    if (a64EncodeBitmaskImm64(i.imm)) |enc| {
                        try a64Emit32(&buf, allocator, a64EorImm64(enc.immr, enc.imms, lr, dr));
                    } else {
                        try a64EmitConst64(&buf, allocator, ip1, @bitCast(i.imm));
                        try a64Emit32(&buf, allocator, a64_enc.eorReg(1, ip1, lr, dr));
                    }
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .shl => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.lslvReg(1, rr, lr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .lsr => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.lsrvReg(1, rr, lr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .asr => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.asrvReg(1, rr, lr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .ror => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    // RORV Xd, Xn, Xm (opcode2 = 0b1011 = lsrvReg | (0x2 << 10)).
                    try a64Emit32(&buf, allocator, a64_enc.lsrvReg(1, rr, lr, dr) | (@as(u32, 0x2) << 10));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .shl_imm => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    if (i.shift == 0) {
                        if (dr != lr) try a64Emit32(&buf, allocator, a64_enc.orrReg(1, lr, 31, dr));
                    } else {
                        const immr: u6 = @intCast((@as(u7, 64) - @as(u7, i.shift)) & 63);
                        const imms: u6 = @intCast(@as(u7, 63) - @as(u7, i.shift));
                        try a64Emit32(&buf, allocator, a64_enc.ubfm(1, 1, immr, imms, lr, dr));
                    }
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .lsr_imm => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.ubfm(1, 1, i.shift, 63, lr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .asr_imm => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.sbfm(1, 1, i.shift, 63, lr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .ror_imm => |i| {
                    const sr = try loadVReg.load(&buf, allocator, plan, i.src, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64RorImm(i.is_32bit, i.shift, sr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .madd => |i| {
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    if (plan.locationOf(i.mul_a) == .spill and plan.locationOf(i.mul_b) == .spill and plan.locationOf(i.addend) == .spill) {
                        const ar = try loadVReg.load(&buf, allocator, plan, i.mul_a, ip0, spill_base_slots);
                        const br = try loadVReg.load(&buf, allocator, plan, i.mul_b, ip1, spill_base_slots);
                        try a64Emit32(&buf, allocator, a64_enc.mulReg(1, br, ar, ip0));
                        const cr = try loadVReg.load(&buf, allocator, plan, i.addend, ip1, spill_base_slots);
                        try a64Emit32(&buf, allocator, a64_enc.addReg(1, ip0, cr, dr));
                    } else {
                        var next_sc: u5 = ip0;
                        const ar = if (plan.locationOf(i.mul_a) == .spill) blk_a: {
                            const r = try loadVReg.load(&buf, allocator, plan, i.mul_a, next_sc, spill_base_slots);
                            next_sc = ip1;
                            break :blk_a r;
                        } else @as(u5, @intCast(plan.locationOf(i.mul_a).reg));
                        const br = if (plan.locationOf(i.mul_b) == .spill) blk_b: {
                            const r = try loadVReg.load(&buf, allocator, plan, i.mul_b, next_sc, spill_base_slots);
                            next_sc = ip1;
                            break :blk_b r;
                        } else @as(u5, @intCast(plan.locationOf(i.mul_b).reg));
                        const cr = try loadVReg.load(&buf, allocator, plan, i.addend, next_sc, spill_base_slots);
                        try a64Emit32(&buf, allocator, a64Madd64(br, cr, ar, dr));
                    }
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .msub => |i| {
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    if (plan.locationOf(i.mul_a) == .spill and plan.locationOf(i.mul_b) == .spill and plan.locationOf(i.minuend) == .spill) {
                        const ar = try loadVReg.load(&buf, allocator, plan, i.mul_a, ip0, spill_base_slots);
                        const br = try loadVReg.load(&buf, allocator, plan, i.mul_b, ip1, spill_base_slots);
                        try a64Emit32(&buf, allocator, a64_enc.mulReg(1, br, ar, ip0));
                        const cr = try loadVReg.load(&buf, allocator, plan, i.minuend, ip1, spill_base_slots);
                        try a64Emit32(&buf, allocator, a64_enc.subReg(1, ip0, cr, dr));
                    } else {
                        var next_sc: u5 = ip0;
                        const ar = if (plan.locationOf(i.mul_a) == .spill) blk_a: {
                            const r = try loadVReg.load(&buf, allocator, plan, i.mul_a, next_sc, spill_base_slots);
                            next_sc = ip1;
                            break :blk_a r;
                        } else @as(u5, @intCast(plan.locationOf(i.mul_a).reg));
                        const br = if (plan.locationOf(i.mul_b) == .spill) blk_b: {
                            const r = try loadVReg.load(&buf, allocator, plan, i.mul_b, next_sc, spill_base_slots);
                            next_sc = ip1;
                            break :blk_b r;
                        } else @as(u5, @intCast(plan.locationOf(i.mul_b).reg));
                        const cr = try loadVReg.load(&buf, allocator, plan, i.minuend, next_sc, spill_base_slots);
                        try a64Emit32(&buf, allocator, a64_enc.msubReg(1, br, cr, ar, dr));
                    }
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .neg_wrap => |i| {
                    const sr = try loadVReg.load(&buf, allocator, plan, i.src, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.subReg(1, sr, 31, dr)); // SUB dr, XZR, sr
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .bit_not => |i| {
                    const sr = try loadVReg.load(&buf, allocator, plan, i.src, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.movn(1, 0, 0, ip1)); // ip1 = -1
                    try a64Emit32(&buf, allocator, a64_enc.eorReg(1, ip1, sr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .sneg_trap => |i| {
                    const sr = try loadVReg.load(&buf, allocator, plan, i.src, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.subsReg(1, sr, 31, dr)); // NEGS dr, sr
                    try fixups.append(allocator, .{ .offset = buf.items.len, .target = i.trap_block, .kind = .bcond19, .cond_or_reg = 0x6 }); // VS
                    try a64Emit32(&buf, allocator, a64_enc.bCond(0, 0x6));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .sabs_trap => |i| {
                    const sr = try loadVReg.load(&buf, allocator, plan, i.src, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.subsReg(1, sr, 31, ip1)); // NEGS ip1, sr
                    try fixups.append(allocator, .{ .offset = buf.items.len, .target = i.trap_block, .kind = .bcond19, .cond_or_reg = 0x6 }); // VS
                    try a64Emit32(&buf, allocator, a64_enc.bCond(0, 0x6));
                    try a64Emit32(&buf, allocator, a64_enc.subsImm(1, 0, sr, 31)); // CMP sr, #0
                    try a64Emit32(&buf, allocator, a64_enc.cselReg(1, ip1, 0xA, sr, dr)); // CSEL dr, sr, ip1, GE
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .check_narrow => |i| {
                    const sr = try loadVReg.load(&buf, allocator, plan, i.src, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    if (!i.is_signed and i.bits >= 1 and i.bits < 64) {
                        // Z3 #300: 2-instruction unsigned narrowing check (`lsr ip1, sr, #bits; cbnz ip1, trap`).
                        try a64Emit32(&buf, allocator, a64_enc.ubfm(1, 1, @intCast(i.bits), 63, sr, ip1));
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = i.trap_block, .kind = .cbnz19, .cond_or_reg = ip1 });
                        try a64Emit32(&buf, allocator, a64_enc.cbnz(1, 0, ip1));
                    } else {
                        const imms: u6 = @intCast(i.bits - 1);
                        try a64Emit32(&buf, allocator, if (i.is_signed)
                            a64_enc.sbfm(1, 1, 0, imms, sr, ip1)
                        else
                            a64_enc.ubfm(1, 1, 0, imms, sr, ip1));
                        try a64Emit32(&buf, allocator, a64_enc.subsReg(1, ip1, sr, 31)); // CMP sr, ext(sr)
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = i.trap_block, .kind = .bcond19, .cond_or_reg = 0x1 }); // B.NE
                        try a64Emit32(&buf, allocator, a64_enc.bCond(0, 0x1));
                    }
                    if (dr != sr) try a64Emit32(&buf, allocator, a64_enc.orrReg(1, sr, 31, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .clz => |i| {
                    const sr = try loadVReg.load(&buf, allocator, plan, i.src, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.clzReg(1, sr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .ctz => |i| {
                    const sr = try loadVReg.load(&buf, allocator, plan, i.src, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.rbitReg(1, sr, dr));
                    try a64Emit32(&buf, allocator, a64_enc.clzReg(1, dr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .zext => |i| {
                    const sr = try loadVReg.load(&buf, allocator, plan, i.src, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    const imms: u6 = @intCast(i.from_bits - 1);
                    try a64Emit32(&buf, allocator, a64_enc.ubfm(1, 1, 0, imms, sr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .sext => |i| {
                    const sr = try loadVReg.load(&buf, allocator, plan, i.src, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    const imms: u6 = @intCast(i.from_bits - 1);
                    try a64Emit32(&buf, allocator, a64_enc.sbfm(1, 1, 0, imms, sr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .fadd => |i| {
                    const lfr = try loadFReg.load(&buf, allocator, plan, i.lhs, fp_ip0, spill_base_slots);
                    const rfr = try loadFReg.load(&buf, allocator, plan, i.rhs, fp_ip1, spill_base_slots);
                    const dfr = loadFReg.dstReg(plan, i.dst, fp_ip0);
                    try a64Emit32(&buf, allocator, a64_enc.faddReg(if (i.is_f32) 0 else 1, rfr, lfr, dfr));
                    try loadFReg.commitDst(&buf, allocator, plan, i.dst, dfr, spill_base_slots);
                },
                .fsub => |i| {
                    const lfr = try loadFReg.load(&buf, allocator, plan, i.lhs, fp_ip0, spill_base_slots);
                    const rfr = try loadFReg.load(&buf, allocator, plan, i.rhs, fp_ip1, spill_base_slots);
                    const dfr = loadFReg.dstReg(plan, i.dst, fp_ip0);
                    try a64Emit32(&buf, allocator, a64_enc.fsubReg(if (i.is_f32) 0 else 1, rfr, lfr, dfr));
                    try loadFReg.commitDst(&buf, allocator, plan, i.dst, dfr, spill_base_slots);
                },
                .fmul => |i| {
                    const lfr = try loadFReg.load(&buf, allocator, plan, i.lhs, fp_ip0, spill_base_slots);
                    const rfr = try loadFReg.load(&buf, allocator, plan, i.rhs, fp_ip1, spill_base_slots);
                    const dfr = loadFReg.dstReg(plan, i.dst, fp_ip0);
                    try a64Emit32(&buf, allocator, a64_enc.fmulReg(if (i.is_f32) 0 else 1, rfr, lfr, dfr));
                    try loadFReg.commitDst(&buf, allocator, plan, i.dst, dfr, spill_base_slots);
                },
                .fdiv => |i| {
                    const lfr = try loadFReg.load(&buf, allocator, plan, i.lhs, fp_ip0, spill_base_slots);
                    const rfr = try loadFReg.load(&buf, allocator, plan, i.rhs, fp_ip1, spill_base_slots);
                    const dfr = loadFReg.dstReg(plan, i.dst, fp_ip0);
                    try a64Emit32(&buf, allocator, a64_enc.fdivReg(if (i.is_f32) 0 else 1, rfr, lfr, dfr));
                    try loadFReg.commitDst(&buf, allocator, plan, i.dst, dfr, spill_base_slots);
                },
                .fneg => |i| {
                    const sfr = try loadFReg.load(&buf, allocator, plan, i.src, fp_ip0, spill_base_slots);
                    const dfr = loadFReg.dstReg(plan, i.dst, fp_ip0);
                    try a64Emit32(&buf, allocator, a64_enc.fnegReg(if (i.is_f32) 0 else 1, sfr, dfr));
                    try loadFReg.commitDst(&buf, allocator, plan, i.dst, dfr, spill_base_slots);
                },
                .fabs => |i| {
                    const sfr = try loadFReg.load(&buf, allocator, plan, i.src, fp_ip0, spill_base_slots);
                    const dfr = loadFReg.dstReg(plan, i.dst, fp_ip0);
                    try a64Emit32(&buf, allocator, a64_enc.fabsReg(if (i.is_f32) 0 else 1, sfr, dfr));
                    try loadFReg.commitDst(&buf, allocator, plan, i.dst, dfr, spill_base_slots);
                },
                .fsqrt => |i| {
                    const sfr = try loadFReg.load(&buf, allocator, plan, i.src, fp_ip0, spill_base_slots);
                    const dfr = loadFReg.dstReg(plan, i.dst, fp_ip0);
                    try a64Emit32(&buf, allocator, a64_enc.fsqrtReg(if (i.is_f32) 0 else 1, sfr, dfr));
                    try loadFReg.commitDst(&buf, allocator, plan, i.dst, dfr, spill_base_slots);
                },
                .fcmp => |i| {
                    const lfr = try loadFReg.load(&buf, allocator, plan, i.lhs, fp_ip0, spill_base_slots);
                    const rfr = try loadFReg.load(&buf, allocator, plan, i.rhs, fp_ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.fcmpReg(if (i.is_f32) 0 else 1, rfr, lfr));
                    const inv_cc = a64FloatCondCode(i.cond) ^ 1;
                    try a64Emit32(&buf, allocator, a64_enc.csincReg(1, 31, inv_cc, 31, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .int_to_float => |i| {
                    const sr = try loadVReg.load(&buf, allocator, plan, i.src, ip0, spill_base_slots);
                    const dfr = loadFReg.dstReg(plan, i.dst, fp_ip0);
                    const ftype: u2 = if (i.dst_is_f32) 0 else 1;
                    try a64Emit32(&buf, allocator, if (i.is_signed)
                        a64_enc.scvtfReg(1, ftype, sr, dfr)
                    else
                        a64_enc.ucvtfReg(1, ftype, sr, dfr));
                    try loadFReg.commitDst(&buf, allocator, plan, i.dst, dfr, spill_base_slots);
                },
                .float_to_float => |i| {
                    const sfr = try loadFReg.load(&buf, allocator, plan, i.src, fp_ip0, spill_base_slots);
                    const dfr = loadFReg.dstReg(plan, i.dst, fp_ip0);
                    if (i.dst_is_f32) {
                        try a64Emit32(&buf, allocator, a64_enc.fcvtReg(1, 0, sfr, dfr));
                    } else {
                        try a64Emit32(&buf, allocator, a64_enc.fcvtReg(0, 1, sfr, dfr));
                    }
                    try loadFReg.commitDst(&buf, allocator, plan, i.dst, dfr, spill_base_slots);
                },
                .float_to_bits => |i| {
                    const sfr = try loadFReg.load(&buf, allocator, plan, i.src, fp_ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    const sf: u1 = if (i.is_f32) 0 else 1;
                    const ftype: u2 = if (i.is_f32) 0 else 1;
                    try a64Emit32(&buf, allocator, a64_enc.fmovFpToGpr(sf, ftype, sfr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .bits_to_float => |i| {
                    const sr = try loadVReg.load(&buf, allocator, plan, i.src, ip0, spill_base_slots);
                    const dfr = loadFReg.dstReg(plan, i.dst, fp_ip0);
                    const sf: u1 = if (i.is_f32) 0 else 1;
                    const ftype: u2 = if (i.is_f32) 0 else 1;
                    try a64Emit32(&buf, allocator, a64_enc.fmovGprToFp(sf, ftype, sr, dfr));
                    try loadFReg.commitDst(&buf, allocator, plan, i.dst, dfr, spill_base_slots);
                },
                // Z3-proven `aarch64.small_str_is_inline`: single LSR #63 (`UBFM Xd, Xn, #63, #63`)
                .small_str_is_inline => |i| {
                    const sr = try loadVReg.load(&buf, allocator, plan, i.word2, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.ubfm(1, 1, 63, 63, sr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                // Z3-proven `aarch64.small_str_len`: single UBFX #56, #7 (`UBFM Xd, Xn, #56, #62`)
                .small_str_len => |i| {
                    const sr = try loadVReg.load(&buf, allocator, plan, i.word2, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.ubfm(1, 1, 56, 62, sr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .cmp => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.subsReg(1, rr, lr, 31)); // CMP lr, rr
                    const inv_cc = a64CondCode(i.cond) ^ 1; // CSET uses CSINC Xd, XZR, XZR, invert(cond)
                    try a64Emit32(&buf, allocator, a64_enc.csincReg(1, 31, inv_cc, 31, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .cmp_imm => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.subsImm(1, i.imm, lr, 31)); // CMP lr, #imm12
                    const inv_cc = a64CondCode(i.cond) ^ 1;
                    try a64Emit32(&buf, allocator, a64_enc.csincReg(1, 31, inv_cc, 31, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .select => |i| {
                    const reuse_flags = live_cmp_valid and live_cmp_lhs == i.lhs and live_cmp_rhs == i.rhs;
                    if (!reuse_flags) {
                        const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                        const rr = try loadVReg.load(&buf, allocator, plan, i.rhs, ip1, spill_base_slots);
                        try a64Emit32(&buf, allocator, a64_enc.subsReg(1, rr, lr, 31));
                    }
                    // LDR does not modify NZCV flags, so loading spilled arm values is safe after CMP.
                    const tr: u5 = if (i.true_val.index() < num_vregs and vreg_is_zero[i.true_val.index()]) 31 else try loadVReg.load(&buf, allocator, plan, i.true_val, ip0, spill_base_slots);
                    const fr: u5 = if (i.false_val.index() < num_vregs and vreg_is_zero[i.false_val.index()]) 31 else try loadVReg.load(&buf, allocator, plan, i.false_val, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.cselReg(1, fr, a64CondCode(i.cond), tr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                    live_cmp_imm_valid = false;
                    if (plan.locationOf(i.lhs) == .reg and plan.locationOf(i.rhs) == .reg and
                        i.dst != i.lhs and i.dst != i.rhs and
                        plan.locationOf(i.dst) == .reg and
                        plan.locationOf(i.dst).reg != plan.locationOf(i.lhs).reg and
                        plan.locationOf(i.dst).reg != plan.locationOf(i.rhs).reg)
                    {
                        live_cmp_valid = true;
                        live_cmp_lhs = i.lhs;
                        live_cmp_rhs = i.rhs;
                    } else {
                        live_cmp_valid = false;
                    }
                },
                .select_imm => |i| {
                    const reuse_imm = live_cmp_imm_valid and live_cmp_imm_lhs == i.lhs and live_cmp_imm_val == i.imm;
                    if (!reuse_imm) {
                        const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                        try a64Emit32(&buf, allocator, a64_enc.subsImm(1, i.imm, lr, 31));
                    }
                    const tr: u5 = if (i.true_val.index() < num_vregs and vreg_is_zero[i.true_val.index()]) 31 else try loadVReg.load(&buf, allocator, plan, i.true_val, ip0, spill_base_slots);
                    const fr: u5 = if (i.false_val.index() < num_vregs and vreg_is_zero[i.false_val.index()]) 31 else try loadVReg.load(&buf, allocator, plan, i.false_val, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.cselReg(1, fr, a64CondCode(i.cond), tr, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                    live_cmp_valid = false;
                    if (plan.locationOf(i.lhs) == .reg and i.dst != i.lhs and
                        plan.locationOf(i.dst) == .reg and
                        plan.locationOf(i.dst).reg != plan.locationOf(i.lhs).reg)
                    {
                        live_cmp_imm_valid = true;
                        live_cmp_imm_lhs = i.lhs;
                        live_cmp_imm_val = i.imm;
                    } else {
                        live_cmp_imm_valid = false;
                    }
                },
                .select_bit => |i| {
                    const lr = try loadVReg.load(&buf, allocator, plan, i.lhs, ip0, spill_base_slots);
                    const enc = a64EncodeBitmaskImm64(@as(u64, 1) << i.bit).?;
                    try a64Emit32(&buf, allocator, a64TstImm64(enc.immr, enc.imms, lr));
                    const tr: u5 = if (i.on_set.index() < num_vregs and vreg_is_zero[i.on_set.index()]) 31 else try loadVReg.load(&buf, allocator, plan, i.on_set, ip0, spill_base_slots);
                    const fr: u5 = if (i.on_clear.index() < num_vregs and vreg_is_zero[i.on_clear.index()]) 31 else try loadVReg.load(&buf, allocator, plan, i.on_clear, ip1, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.cselReg(1, fr, 0x1, tr, dr)); // NE -> on_set
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .stack_addr => |i| {
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    const off: u32 = local_base_bytes + i.slot_offset;
                    if (off <= 4095) {
                        try a64Emit32(&buf, allocator, a64_enc.addImm(1, @intCast(off), 31, dr));
                    } else {
                        try a64Emit32(&buf, allocator, a64_enc.addImm(1, 0, 31, ip0));
                        try a64EmitConst64(&buf, allocator, ip1, @intCast(off));
                        try a64Emit32(&buf, allocator, a64_enc.addReg(1, ip1, ip0, dr));
                    }
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .load_caller_arg => |i| {
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    const total_off: u32 = fp_to_caller_sp + i.byte_offset;
                    const slot = total_off / 8;
                    if (slot <= 4095 and (total_off & 7) == 0) {
                        try a64Emit32(&buf, allocator, a64_enc.ldrUoff(@intCast(slot), 29, dr));
                    } else {
                        try a64EmitConst64(&buf, allocator, ip1, @intCast(total_off));
                        try a64Emit32(&buf, allocator, a64_enc.addReg(1, ip1, 29, ip1));
                        try a64Emit32(&buf, allocator, a64_enc.ldrUoff(0, ip1, dr));
                    }
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .caller_arg_addr => |i| {
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    const total_off: i64 = @as(i64, fp_to_caller_sp) + @as(i64, i.byte_offset);
                    if (total_off >= 0 and total_off <= 4095) {
                        try a64Emit32(&buf, allocator, a64_enc.addImm(1, @intCast(total_off), 29, dr));
                    } else if (total_off < 0 and total_off >= -4095) {
                        try a64Emit32(&buf, allocator, a64_enc.subImm(1, @intCast(-total_off), 29, dr));
                    } else {
                        try a64EmitConst64(&buf, allocator, ip1, total_off);
                        try a64Emit32(&buf, allocator, a64_enc.addReg(1, ip1, 29, dr));
                    }
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .load_addr => |i| {
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    try addr_patches.append(allocator, .{
                        .instr_offset = buf.items.len,
                        .dst_reg = dr,
                        .target = i.target,
                    });
                    for (0..4) |_| try a64Emit32(&buf, allocator, 0xD503201F); // 16B fixed NOP patch slot
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .load_mem => |i| {
                    var br = try loadVReg.load(&buf, allocator, plan, i.base, ip0, spill_base_slots);
                    const scale = i.kind.byteSize();
                    // Z3 #317: Single-instruction AArch64 `ldur` for signed 9-bit byte offsets `[-256, 255]`
                    // when unsigned scaled `imm12` doesn't fit (e.g. refcount load `[ptr, #-8]`).
                    if (i.offset_bytes >= 0 and @rem(@as(u32, @intCast(i.offset_bytes)), scale) == 0 and @divExact(@as(u32, @intCast(i.offset_bytes)), scale) <= 4095) {
                        const imm12: u12 = @intCast(@divExact(@as(u32, @intCast(i.offset_bytes)), scale));
                        if (i.kind.isFloat()) {
                            const dfr = loadFReg.dstReg(plan, i.dst, fp_ip0);
                            const sz: u2 = if (i.kind == .f32) 2 else 3;
                            try a64Emit32(&buf, allocator, a64_enc.fldrUoff(sz, imm12, br, dfr));
                            try loadFReg.commitDst(&buf, allocator, plan, i.dst, dfr, spill_base_slots);
                        } else {
                            const dr = loadVReg.dstReg(plan, i.dst, ip0);
                            const enc: u32 = switch (i.kind) {
                                .u8 => a64_enc.ldrbUoff(imm12, br, dr),
                                .i8 => a64_enc.ldrsbUoff(imm12, br, dr),
                                .u16 => a64_enc.ldrhUoff(imm12, br, dr),
                                .i16 => a64_enc.ldrshUoff(imm12, br, dr),
                                .u32 => a64_enc.ldrwUoff(imm12, br, dr),
                                .i32 => a64_enc.ldrswUoff(imm12, br, dr),
                                .u64 => a64_enc.ldrUoff(imm12, br, dr),
                                .f32, .f64 => unreachable, // handled by `if (i.kind.isFloat())` above
                            };
                            try a64Emit32(&buf, allocator, enc);
                            try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                        }
                    } else if (i.offset_bytes >= -256 and i.offset_bytes <= 255) {
                        const imm9: u32 = @as(u9, @bitCast(@as(i9, @intCast(i.offset_bytes))));
                        if (i.kind.isFloat()) {
                            const dfr = loadFReg.dstReg(plan, i.dst, fp_ip0);
                            const base_op: u32 = if (i.kind == .f32) 0xBC40_0000 else 0xFC40_0000;
                            try a64Emit32(&buf, allocator, base_op | (imm9 << 12) | (@as(u32, br) << 5) | @as(u32, dfr));
                            try loadFReg.commitDst(&buf, allocator, plan, i.dst, dfr, spill_base_slots);
                        } else {
                            const dr = loadVReg.dstReg(plan, i.dst, ip0);
                            const base_op: u32 = switch (i.kind) {
                                .u8 => 0x3840_0000, // LDURB
                                .i8 => 0x3880_0000, // LDURSB Xd
                                .u16 => 0x7840_0000, // LDURH
                                .i16 => 0x7880_0000, // LDURSH Xd
                                .u32 => 0xB840_0000, // LDUR Wd
                                .i32 => 0xB880_0000, // LDURSW Xd
                                .u64 => 0xF840_0000, // LDUR Xd
                                .f32, .f64 => unreachable, // handled by `if (i.kind.isFloat())` above
                            };
                            try a64Emit32(&buf, allocator, base_op | (imm9 << 12) | (@as(u32, br) << 5) | @as(u32, dr));
                            try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                        }
                    } else {
                        try a64EmitConst64(&buf, allocator, ip1, @as(i64, i.offset_bytes));
                        try a64Emit32(&buf, allocator, a64_enc.addReg(1, ip1, br, ip0));
                        br = ip0;
                        if (i.kind.isFloat()) {
                            const dfr = loadFReg.dstReg(plan, i.dst, fp_ip0);
                            const sz: u2 = if (i.kind == .f32) 2 else 3;
                            try a64Emit32(&buf, allocator, a64_enc.fldrUoff(sz, 0, br, dfr));
                            try loadFReg.commitDst(&buf, allocator, plan, i.dst, dfr, spill_base_slots);
                        } else {
                            const dr = loadVReg.dstReg(plan, i.dst, ip0);
                            const enc: u32 = switch (i.kind) {
                                .u8 => a64_enc.ldrbUoff(0, br, dr),
                                .i8 => a64_enc.ldrsbUoff(0, br, dr),
                                .u16 => a64_enc.ldrhUoff(0, br, dr),
                                .i16 => a64_enc.ldrshUoff(0, br, dr),
                                .u32 => a64_enc.ldrwUoff(0, br, dr),
                                .i32 => a64_enc.ldrswUoff(0, br, dr),
                                .u64 => a64_enc.ldrUoff(0, br, dr),
                                .f32, .f64 => unreachable, // handled by `if (i.kind.isFloat())` above
                            };
                            try a64Emit32(&buf, allocator, enc);
                            try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                        }
                    }
                },
                .store_mem => |i| {
                    var br = try loadVReg.load(&buf, allocator, plan, i.base, ip0, spill_base_slots);
                    const scale = i.kind.byteSize();
                    // Z3 #317: Single-instruction AArch64 `stur` for signed 9-bit byte offsets `[-256, 255]`.
                    if (i.offset_bytes >= 0 and @rem(@as(u32, @intCast(i.offset_bytes)), scale) == 0 and @divExact(@as(u32, @intCast(i.offset_bytes)), scale) <= 4095) {
                        const imm12: u12 = @intCast(@divExact(@as(u32, @intCast(i.offset_bytes)), scale));
                        if (i.kind.isFloat()) {
                            const vfr = try loadFReg.load(&buf, allocator, plan, i.value, fp_ip0, spill_base_slots);
                            const sz: u2 = if (i.kind == .f32) 2 else 3;
                            try a64Emit32(&buf, allocator, a64_enc.fstrUoff(sz, imm12, br, vfr));
                        } else {
                            const vr = try loadVReg.load(&buf, allocator, plan, i.value, ip1, spill_base_slots);
                            const enc: u32 = switch (i.kind) {
                                .u8, .i8 => a64_enc.strbUoff(imm12, br, vr),
                                .u16, .i16 => a64_enc.strhUoff(imm12, br, vr),
                                .u32, .i32 => a64_enc.strwUoff(imm12, br, vr),
                                .u64 => a64_enc.strUoff(imm12, br, vr),
                                .f32, .f64 => unreachable, // handled by `if (i.kind.isFloat())` above
                            };
                            try a64Emit32(&buf, allocator, enc);
                        }
                    } else if (i.offset_bytes >= -256 and i.offset_bytes <= 255) {
                        const imm9: u32 = @as(u9, @bitCast(@as(i9, @intCast(i.offset_bytes))));
                        if (i.kind.isFloat()) {
                            const vfr = try loadFReg.load(&buf, allocator, plan, i.value, fp_ip0, spill_base_slots);
                            const base_op: u32 = if (i.kind == .f32) 0xBC00_0000 else 0xFC00_0000;
                            try a64Emit32(&buf, allocator, base_op | (imm9 << 12) | (@as(u32, br) << 5) | @as(u32, vfr));
                        } else {
                            const vr = try loadVReg.load(&buf, allocator, plan, i.value, ip1, spill_base_slots);
                            const base_op: u32 = switch (i.kind) {
                                .u8, .i8 => 0x3800_0000, // STURB
                                .u16, .i16 => 0x7800_0000, // STURH
                                .u32, .i32 => 0xB800_0000, // STUR Wt
                                .u64 => 0xF800_0000, // STUR Xt
                                .f32, .f64 => unreachable, // handled by `if (i.kind.isFloat())` above
                            };
                            try a64Emit32(&buf, allocator, base_op | (imm9 << 12) | (@as(u32, br) << 5) | @as(u32, vr));
                        }
                    } else {
                        try a64EmitConst64(&buf, allocator, ip1, @as(i64, i.offset_bytes));
                        try a64Emit32(&buf, allocator, a64_enc.addReg(1, ip1, br, ip0));
                        br = ip0;
                        if (i.kind.isFloat()) {
                            const vfr = try loadFReg.load(&buf, allocator, plan, i.value, fp_ip0, spill_base_slots);
                            const sz: u2 = if (i.kind == .f32) 2 else 3;
                            try a64Emit32(&buf, allocator, a64_enc.fstrUoff(sz, 0, br, vfr));
                        } else {
                            const vr = try loadVReg.load(&buf, allocator, plan, i.value, ip1, spill_base_slots);
                            const enc: u32 = switch (i.kind) {
                                .u8, .i8 => a64_enc.strbUoff(0, br, vr),
                                .u16, .i16 => a64_enc.strhUoff(0, br, vr),
                                .u32, .i32 => a64_enc.strwUoff(0, br, vr),
                                .u64 => a64_enc.strUoff(0, br, vr),
                                .f32, .f64 => unreachable, // handled by `if (i.kind.isFloat())` above
                            };
                            try a64Emit32(&buf, allocator, enc);
                        }
                    }
                },
                .load_mem_idx => |i| {
                    var br = try loadVReg.load(&buf, allocator, plan, i.base, ip0, spill_base_slots);
                    const ir = try loadVReg.load(&buf, allocator, plan, i.index, ip1, spill_base_slots);
                    const nat_scale: u2 = switch (i.kind.byteSize()) {
                        1 => 0,
                        2 => 1,
                        4 => 2,
                        else => 3,
                    };
                    const use_native_idx = (i.scale == 0) or (i.scale == nat_scale);
                    if (use_native_idx) {
                        const scaled = i.scale != 0;
                        if (i.kind.isFloat()) {
                            const dfr = loadFReg.dstReg(plan, i.dst, fp_ip0);
                            try a64Emit32(&buf, allocator, a64LoadMemIdx(i.kind, scaled, ir, br, dfr));
                            try loadFReg.commitDst(&buf, allocator, plan, i.dst, dfr, spill_base_slots);
                        } else {
                            const dr = loadVReg.dstReg(plan, i.dst, ip0);
                            try a64Emit32(&buf, allocator, a64LoadMemIdx(i.kind, scaled, ir, br, dr));
                            try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                        }
                    } else {
                        const immr: u6 = @intCast((@as(u7, 64) - @as(u7, i.scale)) & 63);
                        const imms: u6 = @intCast(@as(u7, 63) - @as(u7, i.scale));
                        try a64Emit32(&buf, allocator, a64_enc.ubfm(1, 1, immr, imms, ir, ip1));
                        try a64Emit32(&buf, allocator, a64_enc.addReg(1, ip1, br, ip0));
                        br = ip0;
                        if (i.kind.isFloat()) {
                            const dfr = loadFReg.dstReg(plan, i.dst, fp_ip0);
                            const sz: u2 = if (i.kind == .f32) 2 else 3;
                            try a64Emit32(&buf, allocator, a64_enc.fldrUoff(sz, 0, br, dfr));
                            try loadFReg.commitDst(&buf, allocator, plan, i.dst, dfr, spill_base_slots);
                        } else {
                            const dr = loadVReg.dstReg(plan, i.dst, ip0);
                            const enc: u32 = switch (i.kind) {
                                .u8 => a64_enc.ldrbUoff(0, br, dr),
                                .i8 => a64_enc.ldrsbUoff(0, br, dr),
                                .u16 => a64_enc.ldrhUoff(0, br, dr),
                                .i16 => a64_enc.ldrshUoff(0, br, dr),
                                .u32 => a64_enc.ldrwUoff(0, br, dr),
                                .i32 => a64_enc.ldrswUoff(0, br, dr),
                                .u64 => a64_enc.ldrUoff(0, br, dr),
                                .f32, .f64 => unreachable, // handled by `if (i.kind.isFloat())` above
                            };
                            try a64Emit32(&buf, allocator, enc);
                            try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                        }
                    }
                },
                .store_mem_idx => |i| {
                    const nat_scale: u2 = switch (i.kind.byteSize()) {
                        1 => 0,
                        2 => 1,
                        4 => 2,
                        else => 3,
                    };
                    const use_native_idx = (i.scale == 0) or (i.scale == nat_scale);
                    if (i.kind.isFloat()) {
                        const br = try loadVReg.load(&buf, allocator, plan, i.base, ip0, spill_base_slots);
                        const ir = try loadVReg.load(&buf, allocator, plan, i.index, ip1, spill_base_slots);
                        const vfr = try loadFReg.load(&buf, allocator, plan, i.value, fp_ip0, spill_base_slots);
                        if (use_native_idx) {
                            try a64Emit32(&buf, allocator, a64StoreMemIdx(i.kind, i.scale != 0, ir, br, vfr));
                        } else {
                            const immr: u6 = @intCast((@as(u7, 64) - @as(u7, i.scale)) & 63);
                            const imms: u6 = @intCast(@as(u7, 63) - @as(u7, i.scale));
                            try a64Emit32(&buf, allocator, a64_enc.ubfm(1, 1, immr, imms, ir, ip1));
                            try a64Emit32(&buf, allocator, a64_enc.addReg(1, ip1, br, ip0));
                            const sz: u2 = if (i.kind == .f32) 2 else 3;
                            try a64Emit32(&buf, allocator, a64_enc.fstrUoff(sz, 0, ip0, vfr));
                        }
                    } else if (!use_native_idx or (plan.locationOf(i.base) == .spill and plan.locationOf(i.index) == .spill and plan.locationOf(i.value) == .spill)) {
                        const br = try loadVReg.load(&buf, allocator, plan, i.base, ip0, spill_base_slots);
                        const ir = try loadVReg.load(&buf, allocator, plan, i.index, ip1, spill_base_slots);
                        if (i.scale == 0) {
                            try a64Emit32(&buf, allocator, a64_enc.addReg(1, ir, br, ip0));
                        } else {
                            const immr: u6 = @intCast((@as(u7, 64) - @as(u7, i.scale)) & 63);
                            const imms: u6 = @intCast(@as(u7, 63) - @as(u7, i.scale));
                            try a64Emit32(&buf, allocator, a64_enc.ubfm(1, 1, immr, imms, ir, ip1));
                            try a64Emit32(&buf, allocator, a64_enc.addReg(1, ip1, br, ip0));
                        }
                        const vr = try loadVReg.load(&buf, allocator, plan, i.value, ip1, spill_base_slots);
                        const enc: u32 = switch (i.kind) {
                            .u8, .i8 => a64_enc.strbUoff(0, ip0, vr),
                            .u16, .i16 => a64_enc.strhUoff(0, ip0, vr),
                            .u32, .i32 => a64_enc.strwUoff(0, ip0, vr),
                            .u64 => a64_enc.strUoff(0, ip0, vr),
                            .f32, .f64 => unreachable, // float handled above
                        };
                        try a64Emit32(&buf, allocator, enc);
                    } else {
                        var next_sc: u5 = ip0;
                        const br = if (plan.locationOf(i.base) == .spill) blk_b: {
                            const r = try loadVReg.load(&buf, allocator, plan, i.base, next_sc, spill_base_slots);
                            next_sc = ip1;
                            break :blk_b r;
                        } else @as(u5, @intCast(plan.locationOf(i.base).reg));
                        const ir = if (plan.locationOf(i.index) == .spill) blk_i: {
                            const r = try loadVReg.load(&buf, allocator, plan, i.index, next_sc, spill_base_slots);
                            next_sc = ip1;
                            break :blk_i r;
                        } else @as(u5, @intCast(plan.locationOf(i.index).reg));
                        const vr = try loadVReg.load(&buf, allocator, plan, i.value, next_sc, spill_base_slots);
                        try a64Emit32(&buf, allocator, a64StoreMemIdx(i.kind, i.scale != 0, ir, br, vr));
                    }
                },
                .load_stack => |i| {
                    const byte_off: u32 = local_base_bytes + i.slot_offset;
                    const scale = i.kind.byteSize();
                    var br: u5 = 31; // SP
                    var imm12: u12 = 0;
                    if (@rem(byte_off, scale) == 0 and @divExact(byte_off, scale) <= 4095) {
                        imm12 = @intCast(@divExact(byte_off, scale));
                    } else {
                        try a64EmitSpAddr(&buf, allocator, byte_off, ip0, ip0);
                        br = ip0;
                    }
                    if (i.kind.isFloat()) {
                        const dfr = loadFReg.dstReg(plan, i.dst, fp_ip0);
                        const sz: u2 = if (i.kind == .f32) 2 else 3;
                        try a64Emit32(&buf, allocator, a64_enc.fldrUoff(sz, imm12, br, dfr));
                        try loadFReg.commitDst(&buf, allocator, plan, i.dst, dfr, spill_base_slots);
                    } else {
                        const dr = loadVReg.dstReg(plan, i.dst, ip0);
                        const enc: u32 = switch (i.kind) {
                            .u8 => a64_enc.ldrbUoff(imm12, br, dr),
                            .i8 => a64_enc.ldrsbUoff(imm12, br, dr),
                            .u16 => a64_enc.ldrhUoff(imm12, br, dr),
                            .i16 => a64_enc.ldrshUoff(imm12, br, dr),
                            .u32 => a64_enc.ldrwUoff(imm12, br, dr),
                            .i32 => a64_enc.ldrswUoff(imm12, br, dr),
                            .u64 => a64_enc.ldrUoff(imm12, br, dr),
                            .f32, .f64 => unreachable, // handled by `if (i.kind.isFloat())` above
                        };
                        try a64Emit32(&buf, allocator, enc);
                        try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                    }
                },
                .store_stack => |i| {
                    const byte_off: u32 = local_base_bytes + i.slot_offset;
                    const scale = i.kind.byteSize();
                    var br: u5 = 31; // SP
                    var imm12: u12 = 0;
                    if (@rem(byte_off, scale) == 0 and @divExact(byte_off, scale) <= 4095) {
                        imm12 = @intCast(@divExact(byte_off, scale));
                    } else {
                        try a64EmitSpAddr(&buf, allocator, byte_off, ip0, ip0);
                        br = ip0;
                    }
                    if (i.kind.isFloat()) {
                        const vfr = try loadFReg.load(&buf, allocator, plan, i.value, fp_ip0, spill_base_slots);
                        const sz: u2 = if (i.kind == .f32) 2 else 3;
                        try a64Emit32(&buf, allocator, a64_enc.fstrUoff(sz, imm12, br, vfr));
                    } else {
                        const vr = try loadVReg.load(&buf, allocator, plan, i.value, ip1, spill_base_slots);
                        const enc: u32 = switch (i.kind) {
                            .u8, .i8 => a64_enc.strbUoff(imm12, br, vr),
                            .u16, .i16 => a64_enc.strhUoff(imm12, br, vr),
                            .u32, .i32 => a64_enc.strwUoff(imm12, br, vr),
                            .u64 => a64_enc.strUoff(imm12, br, vr),
                            .f32, .f64 => unreachable, // handled by `if (i.kind.isFloat())` above
                        };
                        try a64Emit32(&buf, allocator, enc);
                    }
                },
                .load64 => |i| {
                    const br = try loadVReg.load(&buf, allocator, plan, i.base, ip0, spill_base_slots);
                    const dr = loadVReg.dstReg(plan, i.dst, ip0);
                    const imm12: u12 = @intCast(@divExact(i.offset_bytes, 8));
                    try a64Emit32(&buf, allocator, a64_enc.ldrUoff(imm12, br, dr));
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                },
                .store64 => |i| {
                    const br = try loadVReg.load(&buf, allocator, plan, i.base, ip0, spill_base_slots);
                    const vr = try loadVReg.load(&buf, allocator, plan, i.value, ip1, spill_base_slots);
                    const imm12: u12 = @intCast(@divExact(i.offset_bytes, 8));
                    try a64Emit32(&buf, allocator, a64_enc.strUoff(imm12, br, vr));
                },
                .call_direct => |i| {
                    const call_abi = InternalAbi.abiSpec(.aarch64, if (i.is_internal_roc_abi) .roc_internal else .c_abi);
                    const arg_block_bytes = i.callee_arg_block_bytes;
                    if (arg_block_bytes > 0) {
                        try a64EmitSubSpProbed(&buf, allocator, arg_block_bytes, ip0);
                        if (i.stack_args_word_count > 0) {
                            const src_sp_off: u32 = arg_block_bytes + local_base_bytes + i.stack_args_slot_offset;
                            try a64EmitSpAddr(&buf, allocator, src_sp_off, ip1, ip0);
                            for (0..i.stack_args_word_count) |wk| {
                                if (wk <= 4095) {
                                    try a64Emit32(&buf, allocator, a64_enc.ldrUoff(@intCast(wk), ip1, ip0));
                                    try a64Emit32(&buf, allocator, a64_enc.strUoff(@intCast(wk), 31, ip0));
                                } else {
                                    const off_bytes: u32 = @intCast(wk * 8);
                                    try a64EmitLoadSp64(&buf, allocator, src_sp_off + off_bytes, ip0, ip1);
                                    try a64EmitSpAddr(&buf, allocator, off_bytes, ip1, ip1);
                                    try a64Emit32(&buf, allocator, a64_enc.strUoff(0, ip1, ip0));
                                }
                            }
                        }
                    }
                    if (i.is_internal_roc_abi) {
                        // Roc internal ABI: ALL scalar args go into GPR `call_abi.arg_regs[k]`.
                        var g_srcs: [8]u5 = @splat(0);
                        var g_dsts: [8]u5 = @splat(0);
                        var g_cnt: usize = 0;
                        for (0..i.arg_count) |k| {
                            switch (plan.locationOf(i.args[k])) {
                                .reg => |sr| {
                                    g_srcs[g_cnt] = @intCast(sr);
                                    g_dsts[g_cnt] = @intCast(call_abi.arg_regs[k]);
                                    g_cnt += 1;
                                },
                                .freg, .vreg, .vspill, .spill, .unassigned => {},
                            }
                        }
                        try a64EmitParallelMoves(&buf, allocator, g_srcs[0..g_cnt], g_dsts[0..g_cnt], ip0);
                        for (0..i.arg_count) |k| {
                            const ar: u5 = @intCast(call_abi.arg_regs[k]);
                            switch (plan.locationOf(i.args[k])) {
                                .freg => |sfr| try a64Emit32(&buf, allocator, a64_enc.fmovFpToGpr(1, 1, @intCast(sfr), ar)),
                                .spill => |slot| {
                                    const byte_off: u32 = arg_block_bytes + @as(u32, @intCast((spill_base_slots + slot) * 8));
                                    try a64EmitLoadSp64(&buf, allocator, byte_off, ar, ip0);
                                },
                                .reg, .vreg, .vspill, .unassigned => {},
                            }
                        }
                    } else {
                        // Standard C ABI: independent GPR (`arg_regs`) and FPR (`fp_arg_regs`) slots.
                        var g_srcs: [8]u5 = @splat(0);
                        var g_dsts: [8]u5 = @splat(0);
                        var g_cnt: usize = 0;
                        var f_srcs: [8]u5 = @splat(0);
                        var f_dsts: [8]u5 = @splat(0);
                        var f_cnt: usize = 0;
                        var gpr_i: usize = 0;
                        var fpr_i: usize = 0;
                        var arg_slot: [8]u5 = @splat(0);
                        for (0..i.arg_count) |k| {
                            switch (func.vregClass(i.args[k])) {
                                .gpr => {
                                    const dst_r: u5 = @intCast(call_abi.arg_regs[gpr_i]);
                                    arg_slot[k] = dst_r;
                                    gpr_i += 1;
                                    if (plan.locationOf(i.args[k]) == .reg) {
                                        g_srcs[g_cnt] = @intCast(plan.locationOf(i.args[k]).reg);
                                        g_dsts[g_cnt] = dst_r;
                                        g_cnt += 1;
                                    }
                                },
                                .fpr => {
                                    const dst_fr: u5 = @intCast(call_abi.fp_arg_regs[fpr_i]);
                                    arg_slot[k] = dst_fr;
                                    fpr_i += 1;
                                    if (plan.locationOf(i.args[k]) == .freg) {
                                        f_srcs[f_cnt] = @intCast(plan.locationOf(i.args[k]).freg);
                                        f_dsts[f_cnt] = dst_fr;
                                        f_cnt += 1;
                                    }
                                },
                                .vec128 => unreachable, // vector args cross calls as GPR pairs or by pointer
                            }
                        }
                        try a64EmitParallelMoves(&buf, allocator, g_srcs[0..g_cnt], g_dsts[0..g_cnt], ip0);
                        try a64EmitParallelFpMoves(&buf, allocator, f_srcs[0..f_cnt], f_dsts[0..f_cnt], fp_ip0);
                        for (0..i.arg_count) |k| {
                            if (plan.locationOf(i.args[k]) == .spill) {
                                const slot = plan.locationOf(i.args[k]).spill;
                                switch (func.vregClass(i.args[k])) {
                                    .gpr => try a64Emit32(&buf, allocator, a64_enc.ldrUoff(@intCast(spill_base_slots + slot), 31, arg_slot[k])),
                                    .fpr => try a64Emit32(&buf, allocator, a64_enc.fldrUoff(3, @intCast(spill_base_slots + slot), 31, arg_slot[k])),
                                    .vec128 => unreachable, // vector args cross calls as GPR pairs or by pointer
                                }
                            }
                        }
                    }
                    // Emit relocatable BL and record CallPatch.
                    try call_patches.append(allocator, .{
                        .instr_offset = buf.items.len,
                        .target_symbol_id = i.target_symbol_id,
                    });
                    try a64Emit32(&buf, allocator, a64_enc.blImm(0));
                    // Move return registers (independent GPR/FPR banks) safely into result locations.
                    var r_srcs: [3]u5 = @splat(0);
                    var r_dsts: [3]u5 = @splat(0);
                    var r_cnt: usize = 0;
                    var fr_srcs: [3]u5 = @splat(0);
                    var fr_dsts: [3]u5 = @splat(0);
                    var fr_cnt: usize = 0;
                    var g_ret_i: usize = 0;
                    var f_ret_i: usize = 0;
                    for (0..i.ret_count) |k| {
                        switch (func.vregClass(i.rets[k])) {
                            .gpr => {
                                const rr: u5 = @intCast(call_abi.ret_regs[g_ret_i]);
                                g_ret_i += 1;
                                switch (plan.locationOf(i.rets[k])) {
                                    .spill => |slot| try a64Emit32(&buf, allocator, a64_enc.strUoff(@intCast(spill_base_slots + slot), 31, rr)),
                                    .reg => |dr| {
                                        r_srcs[r_cnt] = rr;
                                        r_dsts[r_cnt] = @intCast(dr);
                                        r_cnt += 1;
                                    },
                                    .freg, .vreg, .vspill, .unassigned => {},
                                }
                            },
                            .fpr => {
                                const frr: u5 = @intCast(call_abi.fp_ret_regs[f_ret_i]);
                                f_ret_i += 1;
                                switch (plan.locationOf(i.rets[k])) {
                                    .spill => |slot| try a64Emit32(&buf, allocator, a64_enc.fstrUoff(3, @intCast(spill_base_slots + slot), 31, frr)),
                                    .freg => |dfr| {
                                        fr_srcs[fr_cnt] = frr;
                                        fr_dsts[fr_cnt] = @intCast(dfr);
                                        fr_cnt += 1;
                                    },
                                    .reg, .vreg, .vspill, .unassigned => {},
                                }
                            },
                            .vec128 => unreachable, // vector returns cross calls as GPR pairs or sret
                        }
                    }
                    try a64EmitParallelMoves(&buf, allocator, r_srcs[0..r_cnt], r_dsts[0..r_cnt], ip0);
                    try a64EmitParallelFpMoves(&buf, allocator, fr_srcs[0..fr_cnt], fr_dsts[0..fr_cnt], fp_ip0);
                },
                .call_rc_helper => |i| {
                    const vr = try loadVReg.load(&buf, allocator, plan, i.value_ptr, ip0, spill_base_slots);
                    if (vr != 0) try a64Emit32(&buf, allocator, a64_enc.orrReg(1, vr, 31, 0));
                    if (i.is_incref) try a64EmitConst64(&buf, allocator, 1, @intCast(i.count));
                    try rc_helper_patches.append(allocator, .{
                        .instr_offset = buf.items.len,
                        .target_key = i.target_key,
                    });
                    try a64Emit32(&buf, allocator, a64_enc.blImm(0));
                },
                .call_builtin => |i| {
                    const call_abi = InternalAbi.abiSpec(.aarch64, .c_abi);
                    var total_gprs: usize = 0;
                    for (0..i.arg_count) |k| {
                        if (func.vregClass(i.args[k]) == .gpr) total_gprs += 1;
                    }
                    const overflow_gprs = if (total_gprs > call_abi.arg_regs.len) total_gprs - call_abi.arg_regs.len else 0;
                    const stack_arg_bytes: u32 = @intCast(((overflow_gprs * 8) + 15) & ~@as(usize, 15));
                    const stack_arg_slots: u32 = stack_arg_bytes / 8;
                    if (stack_arg_bytes > 0) {
                        try a64Emit32(&buf, allocator, a64_enc.subImm(1, @intCast(stack_arg_bytes), 31, 31));
                    }
                    if (overflow_gprs > 0) {
                        var ov_gpr_i: usize = 0;
                        for (0..i.arg_count) |k| {
                            if (func.vregClass(i.args[k]) == .gpr) {
                                if (ov_gpr_i >= call_abi.arg_regs.len) {
                                    const ov_slot: u12 = @intCast(ov_gpr_i - call_abi.arg_regs.len);
                                    const vr = try loadVReg.load(&buf, allocator, plan, i.args[k], ip0, spill_base_slots + stack_arg_slots);
                                    try a64Emit32(&buf, allocator, a64_enc.strUoff(ov_slot, 31, vr));
                                }
                                ov_gpr_i += 1;
                            }
                        }
                    }
                    var g_srcs: [8]u5 = @splat(0);
                    var g_dsts: [8]u5 = @splat(0);
                    var g_cnt: usize = 0;
                    var f_srcs: [8]u5 = @splat(0);
                    var f_dsts: [8]u5 = @splat(0);
                    var f_cnt: usize = 0;
                    var gpr_i: usize = 0;
                    var fpr_i: usize = 0;
                    var arg_slot: [16]u5 = @splat(0);
                    var arg_is_reg: [16]bool = @splat(false);
                    for (0..i.arg_count) |k| {
                        switch (func.vregClass(i.args[k])) {
                            .gpr => {
                                if (gpr_i < call_abi.arg_regs.len) {
                                    const dst_r: u5 = @intCast(call_abi.arg_regs[gpr_i]);
                                    arg_slot[k] = dst_r;
                                    arg_is_reg[k] = true;
                                    if (plan.locationOf(i.args[k]) == .reg) {
                                        g_srcs[g_cnt] = @intCast(plan.locationOf(i.args[k]).reg);
                                        g_dsts[g_cnt] = dst_r;
                                        g_cnt += 1;
                                    }
                                }
                                gpr_i += 1;
                            },
                            .fpr => {
                                const dst_fr: u5 = @intCast(call_abi.fp_arg_regs[fpr_i]);
                                arg_slot[k] = dst_fr;
                                arg_is_reg[k] = true;
                                fpr_i += 1;
                                if (plan.locationOf(i.args[k]) == .freg) {
                                    f_srcs[f_cnt] = @intCast(plan.locationOf(i.args[k]).freg);
                                    f_dsts[f_cnt] = dst_fr;
                                    f_cnt += 1;
                                }
                            },
                            .vec128 => unreachable, // builtin calls pass vector args as GPR pairs
                        }
                    }
                    try a64EmitParallelMoves(&buf, allocator, g_srcs[0..g_cnt], g_dsts[0..g_cnt], ip0);
                    try a64EmitParallelFpMoves(&buf, allocator, f_srcs[0..f_cnt], f_dsts[0..f_cnt], fp_ip0);
                    for (0..i.arg_count) |k| {
                        if (arg_is_reg[k] and plan.locationOf(i.args[k]) == .spill) {
                            const slot = plan.locationOf(i.args[k]).spill;
                            switch (func.vregClass(i.args[k])) {
                                .gpr => try a64Emit32(&buf, allocator, a64_enc.ldrUoff(@intCast(spill_base_slots + stack_arg_slots + slot), 31, arg_slot[k])),
                                .fpr => try a64Emit32(&buf, allocator, a64_enc.fldrUoff(3, @intCast(spill_base_slots + stack_arg_slots + slot), 31, arg_slot[k])),
                                .vec128 => unreachable, // builtin calls pass vector args as GPR pairs
                            }
                        }
                    }
                    try builtin_call_patches.append(allocator, .{
                        .instr_offset = buf.items.len,
                        .builtin_fn = i.builtin_fn,
                    });
                    try a64Emit32(&buf, allocator, a64_enc.blImm(0));
                    if (stack_arg_bytes > 0) {
                        try a64Emit32(&buf, allocator, a64_enc.addImm(1, @intCast(stack_arg_bytes), 31, 31));
                    }
                    var r_srcs: [2]u5 = @splat(0);
                    var r_dsts: [2]u5 = @splat(0);
                    var r_cnt: usize = 0;
                    var fr_srcs: [2]u5 = @splat(0);
                    var fr_dsts: [2]u5 = @splat(0);
                    var fr_cnt: usize = 0;
                    var g_ret_i: usize = 0;
                    var f_ret_i: usize = 0;
                    for (0..i.ret_count) |k| {
                        switch (func.vregClass(i.rets[k])) {
                            .gpr => {
                                const rr: u5 = @intCast(call_abi.ret_regs[g_ret_i]);
                                g_ret_i += 1;
                                switch (plan.locationOf(i.rets[k])) {
                                    .spill => |slot| try a64Emit32(&buf, allocator, a64_enc.strUoff(@intCast(spill_base_slots + slot), 31, rr)),
                                    .reg => |dr| {
                                        r_srcs[r_cnt] = rr;
                                        r_dsts[r_cnt] = @intCast(dr);
                                        r_cnt += 1;
                                    },
                                    .freg, .vreg, .vspill, .unassigned => {},
                                }
                            },
                            .fpr => {
                                const frr: u5 = @intCast(call_abi.fp_ret_regs[f_ret_i]);
                                f_ret_i += 1;
                                switch (plan.locationOf(i.rets[k])) {
                                    .spill => |slot| try a64Emit32(&buf, allocator, a64_enc.fstrUoff(3, @intCast(spill_base_slots + slot), 31, frr)),
                                    .freg => |dfr| {
                                        fr_srcs[fr_cnt] = frr;
                                        fr_dsts[fr_cnt] = @intCast(dfr);
                                        fr_cnt += 1;
                                    },
                                    .reg, .vreg, .vspill, .unassigned => {},
                                }
                            },
                            .vec128 => unreachable, // builtin calls return vectors as GPR pairs
                        }
                    }
                    try a64EmitParallelMoves(&buf, allocator, r_srcs[0..r_cnt], r_dsts[0..r_cnt], ip0);
                    try a64EmitParallelFpMoves(&buf, allocator, fr_srcs[0..fr_cnt], fr_dsts[0..fr_cnt], fp_ip0);
                },
                .call_runtime_symbol => |i| {
                    const call_abi = InternalAbi.abiSpec(.aarch64, .c_abi);
                    var g_srcs: [4]u5 = @splat(0);
                    var g_dsts: [4]u5 = @splat(0);
                    var g_cnt: usize = 0;
                    for (0..i.arg_count) |k| {
                        if (plan.locationOf(i.args[k]) == .reg) {
                            g_srcs[g_cnt] = @intCast(plan.locationOf(i.args[k]).reg);
                            g_dsts[g_cnt] = @intCast(call_abi.arg_regs[k]);
                            g_cnt += 1;
                        }
                    }
                    try a64EmitParallelMoves(&buf, allocator, g_srcs[0..g_cnt], g_dsts[0..g_cnt], ip0);
                    for (0..i.arg_count) |k| {
                        if (plan.locationOf(i.args[k]) == .spill) {
                            const slot = plan.locationOf(i.args[k]).spill;
                            try a64Emit32(&buf, allocator, a64_enc.ldrUoff(@intCast(spill_base_slots + slot), 31, @intCast(call_abi.arg_regs[k])));
                        }
                    }
                    try runtime_call_patches.append(allocator, .{
                        .instr_offset = buf.items.len,
                        .symbol = i.symbol,
                    });
                    try a64Emit32(&buf, allocator, a64_enc.blImm(0));
                    if (i.ret_count > 0) {
                        const rr: u5 = @intCast(call_abi.ret_regs[0]);
                        switch (plan.locationOf(i.rets[0])) {
                            .spill => |slot| try a64Emit32(&buf, allocator, a64_enc.strUoff(@intCast(spill_base_slots + slot), 31, rr)),
                            .reg => |dr| {
                                if (@as(u5, @intCast(dr)) != rr) {
                                    try a64Emit32(&buf, allocator, a64_enc.orrReg(1, rr, 31, @intCast(dr)));
                                }
                            },
                            .freg, .vreg, .vspill, .unassigned => {},
                        }
                    }
                },
                .call_indirect => |i| {
                    const call_abi = InternalAbi.abiSpec(.aarch64, if (i.is_c_abi) .c_abi else .roc_internal);
                    const callee_r = try loadVReg.load(&buf, allocator, plan, i.callee, ip1, spill_base_slots);
                    if (callee_r != ip1) {
                        try a64Emit32(&buf, allocator, a64_enc.orrReg(1, callee_r, 31, ip1));
                    }
                    var g_srcs: [8]u5 = @splat(0);
                    var g_dsts: [8]u5 = @splat(0);
                    var g_cnt: usize = 0;
                    var f_srcs: [8]u5 = @splat(0);
                    var f_dsts: [8]u5 = @splat(0);
                    var f_cnt: usize = 0;
                    var g_idx: usize = 0;
                    var f_idx: usize = 0;
                    for (0..i.arg_count) |k| {
                        const arg_vr = i.args[k];
                        const loc = plan.locationOf(arg_vr);
                        switch (func.vregClass(arg_vr)) {
                            .gpr => {
                                if (loc == .reg) {
                                    g_srcs[g_cnt] = @intCast(loc.reg);
                                    g_dsts[g_cnt] = @intCast(call_abi.arg_regs[g_idx]);
                                    g_cnt += 1;
                                }
                                g_idx += 1;
                            },
                            .fpr => {
                                if (loc == .freg) {
                                    f_srcs[f_cnt] = @intCast(loc.freg);
                                    f_dsts[f_cnt] = @intCast(call_abi.fp_arg_regs[f_idx]);
                                    f_cnt += 1;
                                }
                                f_idx += 1;
                            },
                            .vec128 => unreachable, // indirect calls pass vector args as GPR pairs or by pointer
                        }
                    }
                    try a64EmitParallelMoves(&buf, allocator, g_srcs[0..g_cnt], g_dsts[0..g_cnt], ip0);
                    try a64EmitParallelFpMoves(&buf, allocator, f_srcs[0..f_cnt], f_dsts[0..f_cnt], fp_ip0);
                    g_idx = 0;
                    f_idx = 0;
                    for (0..i.arg_count) |k| {
                        const arg_vr = i.args[k];
                        const loc = plan.locationOf(arg_vr);
                        switch (func.vregClass(arg_vr)) {
                            .gpr => {
                                if (loc == .spill) {
                                    try a64Emit32(&buf, allocator, a64_enc.ldrUoff(@intCast(spill_base_slots + loc.spill), 31, @intCast(call_abi.arg_regs[g_idx])));
                                }
                                g_idx += 1;
                            },
                            .fpr => {
                                if (loc == .spill) {
                                    try a64Emit32(&buf, allocator, a64_enc.fldrUoff(3, @intCast(spill_base_slots + loc.spill), 31, @intCast(call_abi.fp_arg_regs[f_idx])));
                                }
                                f_idx += 1;
                            },
                            .vec128 => unreachable, // indirect calls pass vector args as GPR pairs or by pointer
                        }
                    }
                    try a64Emit32(&buf, allocator, a64_enc.blr(ip1));
                    var r_srcs: [3]u5 = @splat(0);
                    var r_dsts: [3]u5 = @splat(0);
                    var r_cnt: usize = 0;
                    var fr_srcs: [3]u5 = @splat(0);
                    var fr_dsts: [3]u5 = @splat(0);
                    var fr_cnt: usize = 0;
                    var rg_idx: usize = 0;
                    var rf_idx: usize = 0;
                    for (0..i.ret_count) |k| {
                        const ret_vr = i.rets[k];
                        const loc = plan.locationOf(ret_vr);
                        switch (func.vregClass(ret_vr)) {
                            .gpr => {
                                const rr: u5 = @intCast(call_abi.ret_regs[rg_idx]);
                                rg_idx += 1;
                                switch (loc) {
                                    .spill => |slot| try a64Emit32(&buf, allocator, a64_enc.strUoff(@intCast(spill_base_slots + slot), 31, rr)),
                                    .reg => |dr| {
                                        r_srcs[r_cnt] = rr;
                                        r_dsts[r_cnt] = @intCast(dr);
                                        r_cnt += 1;
                                    },
                                    .freg, .vreg, .vspill, .unassigned => {},
                                }
                            },
                            .fpr => {
                                const frr: u5 = @intCast(call_abi.fp_ret_regs[rf_idx]);
                                rf_idx += 1;
                                switch (loc) {
                                    .spill => |slot| try a64Emit32(&buf, allocator, a64_enc.fstrUoff(3, @intCast(spill_base_slots + slot), 31, frr)),
                                    .freg => |dr| {
                                        fr_srcs[fr_cnt] = frr;
                                        fr_dsts[fr_cnt] = @intCast(dr);
                                        fr_cnt += 1;
                                    },
                                    .reg, .vreg, .vspill, .unassigned => {},
                                }
                            },
                            .vec128 => unreachable, // indirect calls return vectors as GPR pairs or sret
                        }
                    }
                    try a64EmitParallelMoves(&buf, allocator, r_srcs[0..r_cnt], r_dsts[0..r_cnt], ip0);
                    try a64EmitParallelFpMoves(&buf, allocator, fr_srcs[0..fr_cnt], fr_dsts[0..fr_cnt], fp_ip0);
                },
                .vmov => |i| {
                    var temps: SimdEmit.A64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_base = simd_scratch_base,
                        .addr_scratch = ip0,
                        .protected_mask = loadVec.regBit(plan, i.dst) | loadVec.regBit(plan, i.src),
                    };
                    const sr = try loadVec.loadWithTemps(&buf, allocator, plan, i.src, &temps, vec_spill_base, ip0);
                    const dr = try loadVec.dstWithTemps(plan, i.dst, &temps);
                    try SimdEmit.a64VMov(&buf, allocator, dr, sr);
                    try loadVec.commit(&buf, allocator, plan, i.dst, dr, vec_spill_base, ip0);
                    try temps.releaseAll();
                },
                .vconst => |i| {
                    var temps: SimdEmit.A64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_base = simd_scratch_base,
                        .addr_scratch = ip0,
                        .protected_mask = loadVec.regBit(plan, i.dst),
                    };
                    const dr = try loadVec.dstWithTemps(plan, i.dst, &temps);
                    try SimdEmit.a64VConst(&buf, allocator, dr, i.lo, i.hi, ip0);
                    try loadVec.commit(&buf, allocator, plan, i.dst, dr, vec_spill_base, ip0);
                    try temps.releaseAll();
                },
                .vload128 => |i| {
                    var temps: SimdEmit.A64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_base = simd_scratch_base,
                        .addr_scratch = ip1,
                        .protected_mask = loadVec.regBit(plan, i.dst),
                    };
                    const br = try loadVReg.load(&buf, allocator, plan, i.base, ip0, spill_base_slots);
                    const dr = try loadVec.dstWithTemps(plan, i.dst, &temps);
                    try SimdEmit.a64VLoad(&buf, allocator, dr, br, i.offset_bytes, ip1);
                    try loadVec.commit(&buf, allocator, plan, i.dst, dr, vec_spill_base, ip1);
                    try temps.releaseAll();
                },
                .vstore128 => |i| {
                    var temps: SimdEmit.A64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_base = simd_scratch_base,
                        .addr_scratch = ip1,
                        .protected_mask = loadVec.regBit(plan, i.value),
                    };
                    const br = try loadVReg.load(&buf, allocator, plan, i.base, ip0, spill_base_slots);
                    const vr = try loadVec.loadWithTemps(&buf, allocator, plan, i.value, &temps, vec_spill_base, ip1);
                    try SimdEmit.a64VStore(&buf, allocator, br, i.offset_bytes, vr, ip1);
                    try temps.releaseAll();
                },
                .mem_copy => |i| {
                    const fsc0: u5 = 16;
                    const fsc1: u5 = 17;
                    const sz: u32 = i.size_bytes;
                    if (sz >= 16) {
                        const src_loc = plan.locationOf(i.src);
                        const dst_loc = plan.locationOf(i.dst);
                        if (sz <= 256 and src_loc == .reg and dst_loc == .reg) {
                            // Straight-line NEON `LDP`/`STP Q16, Q17, [reg, #imm]` for medium aggregates (<= 256B):
                            // zero loop/branch overhead and 32B per 2 instructions.
                            const sr: u5 = @intCast(src_loc.reg);
                            const dr: u5 = @intCast(dst_loc.reg);
                            var off: u32 = 0;
                            while (off + 32 <= sz) : (off += 32) {
                                const imm7: u7 = @intCast(off / 16);
                                try a64Emit32(&buf, allocator, 0xAD400000 | (@as(u32, imm7) << 15) | (@as(u32, fsc1) << 10) | (@as(u32, sr) << 5) | fsc0);
                                try a64Emit32(&buf, allocator, 0xAD000000 | (@as(u32, imm7) << 15) | (@as(u32, fsc1) << 10) | (@as(u32, dr) << 5) | fsc0);
                            }
                            const rem: u32 = sz & 31;
                            if (rem > 0) {
                                if (rem > 16 and sz >= 32) {
                                    const tail_off: u32 = sz - 32;
                                    if ((tail_off & 15) == 0) {
                                        const imm7: u7 = @intCast(tail_off / 16);
                                        try a64Emit32(&buf, allocator, 0xAD400000 | (@as(u32, imm7) << 15) | (@as(u32, fsc1) << 10) | (@as(u32, sr) << 5) | fsc0);
                                        try a64Emit32(&buf, allocator, 0xAD000000 | (@as(u32, imm7) << 15) | (@as(u32, fsc1) << 10) | (@as(u32, dr) << 5) | fsc0);
                                    } else {
                                        try a64Emit32(&buf, allocator, a64_enc.addImm(1, @intCast(tail_off), sr, ip1));
                                        try a64Emit32(&buf, allocator, 0xAD400000 | (@as(u32, fsc1) << 10) | (@as(u32, ip1) << 5) | fsc0);
                                        try a64Emit32(&buf, allocator, a64_enc.addImm(1, @intCast(tail_off), dr, ip1));
                                        try a64Emit32(&buf, allocator, 0xAD000000 | (@as(u32, fsc1) << 10) | (@as(u32, ip1) << 5) | fsc0);
                                    }
                                } else if (rem > 16) {
                                    try SimdEmit.a64VLoad(&buf, allocator, fsc0, sr, 0, ip0);
                                    try SimdEmit.a64VLoad(&buf, allocator, fsc1, sr, @intCast(sz - 16), ip0);
                                    try SimdEmit.a64VStore(&buf, allocator, dr, 0, fsc0, ip0);
                                    try SimdEmit.a64VStore(&buf, allocator, dr, @intCast(sz - 16), fsc1, ip0);
                                } else {
                                    try SimdEmit.a64VLoad(&buf, allocator, fsc0, sr, @intCast(sz - 16), ip0);
                                    try SimdEmit.a64VStore(&buf, allocator, dr, @intCast(sz - 16), fsc0, ip0);
                                }
                            }
                        } else {
                            const loop_bytes: u32 = sz & ~@as(u32, 31);
                            if (loop_bytes > 0) {
                                try a64EmitConst64(&buf, allocator, ip0, @intCast(loop_bytes));
                                const loop_top: usize = buf.items.len;
                                try a64Emit32(&buf, allocator, a64_enc.subImm(1, 32, ip0, ip0));
                                const sr = try loadVReg.load(&buf, allocator, plan, i.src, ip1, spill_base_slots);
                                try a64Emit32(&buf, allocator, a64_enc.addReg(1, ip0, sr, ip1));
                                // LDP Q16, Q17, [X17]
                                try a64Emit32(&buf, allocator, 0xAD400000 | (@as(u32, fsc1) << 10) | (@as(u32, ip1) << 5) | fsc0);
                                const dr = try loadVReg.load(&buf, allocator, plan, i.dst, ip1, spill_base_slots);
                                try a64Emit32(&buf, allocator, a64_enc.addReg(1, ip0, dr, ip1));
                                // STP Q16, Q17, [X17]
                                try a64Emit32(&buf, allocator, 0xAD000000 | (@as(u32, fsc1) << 10) | (@as(u32, ip1) << 5) | fsc0);
                                const rel_words: i32 = -@as(i32, @intCast((buf.items.len - loop_top) / 4));
                                try a64Emit32(&buf, allocator, a64_enc.cbnz(1, @bitCast(@as(i19, @intCast(rel_words))), ip0));
                            }
                            const rem: u32 = sz & 31;
                            if (rem > 0) {
                                if (rem > 16 and sz >= 32) {
                                    try a64EmitConst64(&buf, allocator, ip0, @intCast(sz - 32));
                                    const sr = try loadVReg.load(&buf, allocator, plan, i.src, ip1, spill_base_slots);
                                    try a64Emit32(&buf, allocator, a64_enc.addReg(1, ip0, sr, ip1));
                                    try a64Emit32(&buf, allocator, 0xAD400000 | (@as(u32, fsc1) << 10) | (@as(u32, ip1) << 5) | fsc0);
                                    const dr = try loadVReg.load(&buf, allocator, plan, i.dst, ip1, spill_base_slots);
                                    try a64Emit32(&buf, allocator, a64_enc.addReg(1, ip0, dr, ip1));
                                    try a64Emit32(&buf, allocator, 0xAD000000 | (@as(u32, fsc1) << 10) | (@as(u32, ip1) << 5) | fsc0);
                                } else if (rem > 16) {
                                    const sr0 = try loadVReg.load(&buf, allocator, plan, i.src, ip1, spill_base_slots);
                                    try SimdEmit.a64VLoad(&buf, allocator, fsc0, sr0, 0, ip0);
                                    try SimdEmit.a64VLoad(&buf, allocator, fsc1, sr0, @intCast(sz - 16), ip0);
                                    const dr0 = try loadVReg.load(&buf, allocator, plan, i.dst, ip1, spill_base_slots);
                                    try SimdEmit.a64VStore(&buf, allocator, dr0, 0, fsc0, ip0);
                                    try SimdEmit.a64VStore(&buf, allocator, dr0, @intCast(sz - 16), fsc1, ip0);
                                } else {
                                    try a64EmitConst64(&buf, allocator, ip0, @intCast(sz - 16));
                                    const sr = try loadVReg.load(&buf, allocator, plan, i.src, ip1, spill_base_slots);
                                    try a64Emit32(&buf, allocator, a64_enc.addReg(1, ip0, sr, ip1));
                                    try SimdEmit.a64VLoad(&buf, allocator, fsc0, ip1, 0, ip0);
                                    const dr = try loadVReg.load(&buf, allocator, plan, i.dst, ip1, spill_base_slots);
                                    try a64Emit32(&buf, allocator, a64_enc.addReg(1, ip0, dr, ip1));
                                    try SimdEmit.a64VStore(&buf, allocator, ip1, 0, fsc0, ip0);
                                }
                            }
                        }
                    } else if (sz > 0) {
                        var off: u32 = 0;
                        while (off < sz) : (off += 1) {
                            const sr = try loadVReg.load(&buf, allocator, plan, i.src, ip0, spill_base_slots);
                            try a64Emit32(&buf, allocator, a64_enc.ldrbUoff(@intCast(off), sr, ip1));
                            const dr = try loadVReg.load(&buf, allocator, plan, i.dst, ip0, spill_base_slots);
                            try a64Emit32(&buf, allocator, a64_enc.strbUoff(@intCast(off), dr, ip1));
                        }
                    }
                },
                .vsplat => |i| {
                    var temps: SimdEmit.A64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_base = simd_scratch_base,
                        .addr_scratch = ip1,
                        .protected_mask = loadVec.regBit(plan, i.dst),
                    };
                    if (i.kind.isFloat()) {
                        const sr = try loadFReg.load(&buf, allocator, plan, i.src, fp_ip0, spill_base_slots);
                        temps.protected_mask |= (@as(u32, 1) << sr);
                        const dr = try loadVec.dstWithTemps(plan, i.dst, &temps);
                        try SimdEmit.a64VSplatFloat(&buf, allocator, dr, sr, i.kind);
                        try loadVec.commit(&buf, allocator, plan, i.dst, dr, vec_spill_base, ip1);
                    } else {
                        const sr = try loadVReg.load(&buf, allocator, plan, i.src, ip0, spill_base_slots);
                        const dr = try loadVec.dstWithTemps(plan, i.dst, &temps);
                        try SimdEmit.a64VSplat(&buf, allocator, dr, sr, i.kind);
                        try loadVec.commit(&buf, allocator, plan, i.dst, dr, vec_spill_base, ip1);
                    }
                    try temps.releaseAll();
                },
                .vpack_f64x2 => |i| {
                    var temps: SimdEmit.A64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_base = simd_scratch_base,
                        .addr_scratch = ip1,
                        .protected_mask = loadVec.regBit(plan, i.dst),
                    };
                    const lor = try loadFReg.load(&buf, allocator, plan, i.lo, fp_ip0, spill_base_slots);
                    const hir = try loadFReg.load(&buf, allocator, plan, i.hi, fp_ip1, spill_base_slots);
                    temps.protected_mask |= (@as(u32, 1) << lor) | (@as(u32, 1) << hir);
                    const dr = try loadVec.dstWithTemps(plan, i.dst, &temps);
                    try SimdEmit.a64VPackF64x2(&buf, allocator, dr, lor, hir);
                    try loadVec.commit(&buf, allocator, plan, i.dst, dr, vec_spill_base, ip1);
                    try temps.releaseAll();
                },
                .vfrom_u128 => |i| {
                    var temps: SimdEmit.A64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_base = simd_scratch_base,
                        .addr_scratch = ip0,
                        .protected_mask = loadVec.regBit(plan, i.dst),
                    };
                    const lor = try loadVReg.load(&buf, allocator, plan, i.lo, ip0, spill_base_slots);
                    const hir = try loadVReg.load(&buf, allocator, plan, i.hi, ip1, spill_base_slots);
                    const dr = try loadVec.dstWithTemps(plan, i.dst, &temps);
                    try SimdEmit.a64VFromU128(&buf, allocator, dr, lor, hir);
                    try loadVec.commit(&buf, allocator, plan, i.dst, dr, vec_spill_base, ip0);
                    try temps.releaseAll();
                },
                .vto_u128 => |i| {
                    var temps: SimdEmit.A64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_base = simd_scratch_base,
                        .addr_scratch = ip0,
                        .protected_mask = loadVec.regBit(plan, i.src),
                    };
                    const sr = try loadVec.loadWithTemps(&buf, allocator, plan, i.src, &temps, vec_spill_base, ip0);
                    const dlo = loadVReg.dstReg(plan, i.dst_lo, ip0);
                    const dhi = loadVReg.dstReg(plan, i.dst_hi, ip1);
                    try SimdEmit.a64VToU128(&buf, allocator, dlo, dhi, sr);
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst_lo, dlo, spill_base_slots);
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst_hi, dhi, spill_base_slots);
                    try temps.releaseAll();
                },
                .vextract_lane => |i| {
                    var temps: SimdEmit.A64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_base = simd_scratch_base,
                        .addr_scratch = ip1,
                        .protected_mask = loadVec.regBit(plan, i.src) | (if (i.kind.isFloat()) loadVec.regBit(plan, i.dst) else 0),
                    };
                    const sr = try loadVec.loadWithTemps(&buf, allocator, plan, i.src, &temps, vec_spill_base, ip1);
                    if (i.kind.isFloat()) {
                        const dr = loadFReg.dstReg(plan, i.dst, fp_ip0);
                        try SimdEmit.a64VExtractLaneFloat(&buf, allocator, dr, sr, i.kind, i.lane);
                        try loadFReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                    } else {
                        const dr = loadVReg.dstReg(plan, i.dst, ip0);
                        try SimdEmit.a64VExtractLane(&buf, allocator, dr, sr, i.kind, i.lane);
                        try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                    }
                    try temps.releaseAll();
                },
                .vbitmask => |i| {
                    var temps: SimdEmit.A64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_base = simd_scratch_base,
                        .addr_scratch = ip0,
                        .protected_mask = loadVec.regBit(plan, i.src),
                    };
                    const sr = try loadVec.loadWithTemps(&buf, allocator, plan, i.src, &temps, vec_spill_base, ip0);
                    const dr = loadVReg.dstReg(plan, i.dst, ip1);
                    try SimdEmit.a64VBitmask(&buf, allocator, dr, sr, i.kind, &temps, ip0);
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                    try temps.releaseAll();
                },
                .vsum_lanes => |i| {
                    var temps: SimdEmit.A64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_base = simd_scratch_base,
                        .addr_scratch = ip0,
                        .protected_mask = loadVec.regBit(plan, i.src),
                    };
                    const sr = try loadVec.loadWithTemps(&buf, allocator, plan, i.src, &temps, vec_spill_base, ip0);
                    const dr = loadVReg.dstReg(plan, i.dst, ip1);
                    try SimdEmit.a64VSumLanes(&buf, allocator, dr, sr, i.kind, &temps, ip0);
                    try loadVReg.commitDst(&buf, allocator, plan, i.dst, dr, spill_base_slots);
                    try temps.releaseAll();
                },
                .vunop => |i| {
                    var temps: SimdEmit.A64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_base = simd_scratch_base,
                        .addr_scratch = ip0,
                        .protected_mask = loadVec.regBit(plan, i.dst) | loadVec.regBit(plan, i.src),
                    };
                    const sr = try loadVec.loadWithTemps(&buf, allocator, plan, i.src, &temps, vec_spill_base, ip0);
                    const dr = try loadVec.dstWithTemps(plan, i.dst, &temps);
                    try SimdEmit.a64VUnop(&buf, allocator, i.op, dr, sr, i.kind);
                    try loadVec.commit(&buf, allocator, plan, i.dst, dr, vec_spill_base, ip0);
                    try temps.releaseAll();
                },
                .vbinop => |i| {
                    var temps: SimdEmit.A64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_base = simd_scratch_base,
                        .addr_scratch = ip0,
                        .protected_mask = loadVec.regBit(plan, i.dst) | loadVec.regBit(plan, i.lhs) | loadVec.regBit(plan, i.rhs),
                    };
                    const lr = try loadVec.loadWithTemps(&buf, allocator, plan, i.lhs, &temps, vec_spill_base, ip0);
                    const rr = try loadVec.loadWithTemps(&buf, allocator, plan, i.rhs, &temps, vec_spill_base, ip0);
                    const dr = try loadVec.dstWithTemps(plan, i.dst, &temps);
                    try SimdEmit.a64VBinop(&buf, allocator, is_baseline_v1, i.op, dr, lr, rr, i.kind, i.dst_kind, &temps, ip0, ip1);
                    try loadVec.commit(&buf, allocator, plan, i.dst, dr, vec_spill_base, ip0);
                    try temps.releaseAll();
                },
                .vbit_select => |i| {
                    var temps: SimdEmit.A64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_base = simd_scratch_base,
                        .addr_scratch = ip0,
                        .protected_mask = loadVec.regBit(plan, i.dst) | loadVec.regBit(plan, i.mask) | loadVec.regBit(plan, i.on_true) | loadVec.regBit(plan, i.on_false),
                    };
                    const mr = try loadVec.loadWithTemps(&buf, allocator, plan, i.mask, &temps, vec_spill_base, ip0);
                    const tr = try loadVec.loadWithTemps(&buf, allocator, plan, i.on_true, &temps, vec_spill_base, ip0);
                    const fr = try loadVec.loadWithTemps(&buf, allocator, plan, i.on_false, &temps, vec_spill_base, ip0);
                    const dr = try loadVec.dstWithTemps(plan, i.dst, &temps);
                    try SimdEmit.a64VBitSelect(&buf, allocator, dr, mr, tr, fr);
                    try loadVec.commit(&buf, allocator, plan, i.dst, dr, vec_spill_base, ip0);
                    try temps.releaseAll();
                },
                .vext_imm => |i| {
                    var temps: SimdEmit.A64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_base = simd_scratch_base,
                        .addr_scratch = ip0,
                        .protected_mask = loadVec.regBit(plan, i.dst) | loadVec.regBit(plan, i.lhs) | loadVec.regBit(plan, i.rhs),
                    };
                    const lr = try loadVec.loadWithTemps(&buf, allocator, plan, i.lhs, &temps, vec_spill_base, ip0);
                    const rr = try loadVec.loadWithTemps(&buf, allocator, plan, i.rhs, &temps, vec_spill_base, ip0);
                    const dr = try loadVec.dstWithTemps(plan, i.dst, &temps);
                    try SimdEmit.a64VExtImm(&buf, allocator, dr, lr, rr, i.shift);
                    try loadVec.commit(&buf, allocator, plan, i.dst, dr, vec_spill_base, ip0);
                    try temps.releaseAll();
                },
                .vshift => |i| {
                    var temps: SimdEmit.A64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_base = simd_scratch_base,
                        .addr_scratch = ip0,
                        .protected_mask = loadVec.regBit(plan, i.dst) | loadVec.regBit(plan, i.vec),
                    };
                    const vr = try loadVec.loadWithTemps(&buf, allocator, plan, i.vec, &temps, vec_spill_base, ip0);
                    const cr = try loadVReg.load(&buf, allocator, plan, i.count, ip1, spill_base_slots);
                    const dr = try loadVec.dstWithTemps(plan, i.dst, &temps);
                    try SimdEmit.a64VShift(&buf, allocator, i.op, dr, vr, cr, i.kind, &temps, ip0);
                    try loadVec.commit(&buf, allocator, plan, i.dst, dr, vec_spill_base, ip0);
                    try temps.releaseAll();
                },
            }
        }

        // Terminator emission (with fallthrough elision!)
        switch (blk.term) {
            .jump => |target_raw| {
                const target = resolved_target[target_raw.index()];
                if (!fallsThroughTo(block_order, skipped_fused, resolved_target, next_idx, target)) {
                    try fixups.append(allocator, .{ .offset = buf.items.len, .target = target, .kind = .b26, .cond_or_reg = 0 });
                    try a64Emit32(&buf, allocator, a64_enc.bImm(0));
                }
            },
            .branch_nz => |b| {
                const if_nz = resolved_target[b.if_nonzero.index()];
                const if_z = resolved_target[b.if_zero.index()];
                // Z3 #308: Fuse `branch_nz(c1, cand, EXIT)` + empty single-pred `cand: branch_cmp(cond2, a2, b2, T2, F2)`
                // sharing `EXIT` (either same BlockId or structurally identical duplicated latch block!)
                // into `cmp c1, #0; ccmp a2, b2, #nzcv_fail, c1_pass_cc; b.keep_cc KEEP` (1 branch instead of 2!).
                var fused_ccmp = false;
                const cands = [2]struct { nb: MachIR.BlockId, exit_bid: MachIR.BlockId, c1_pass_cc: u4 }{
                    .{ .nb = if_nz, .exit_bid = if_z, .c1_pass_cc = 0x1 }, // NE
                    .{ .nb = if_z, .exit_bid = if_nz, .c1_pass_cc = 0x0 }, // EQ
                };
                for (cands) |cand| {
                    const nb = cand.nb;
                    if (nb == bid or blk_pred_count[nb.index()] != 1) continue;
                    // Only skip/fuse a block that appears strictly later in `block_order` so its code isn't already emitted.
                    var nb_later = false;
                    for (block_order[order_idx + 1 ..]) |f_bid| {
                        if (f_bid == nb) {
                            nb_later = true;
                            break;
                        }
                    }
                    if (!nb_later) continue;
                    const nblk = &func.blocks.items[nb.index()];
                    if (nblk.insts.items.len != 0 or nblk.term != .branch_cmp) continue;
                    const b2 = nblk.term.branch_cmp;
                    const b2_t = resolved_target[b2.if_true.index()];
                    const b2_f = resolved_target[b2.if_false.index()];
                    if (b2_t == b2_f) continue;
                    const t_is_exit = sameBlockBody(func, b2_t, cand.exit_bid);
                    const f_is_exit = !t_is_exit and sameBlockBody(func, b2_f, cand.exit_bid);
                    if (!t_is_exit and !f_is_exit) continue;
                    const a2_loc = plan.locationOf(b2.lhs);
                    const b2_loc = plan.locationOf(b2.rhs);
                    if (a2_loc != .reg or b2_loc != .reg) continue;
                    const keep_bid = if (t_is_exit) b2_f else b2_t;
                    const keep_cc = if (t_is_exit) a64CondCode(b2.cond) ^ 1 else a64CondCode(b2.cond);
                    const nzcv_fail = a64CcmpFailNzcv(keep_cc) orelse continue;
                    const cr = try loadVReg.load(&buf, allocator, plan, b.cond, ip0, spill_base_slots);
                    try a64Emit32(&buf, allocator, a64_enc.subsImm(1, 0, cr, 31));
                    try a64Emit32(&buf, allocator, a64CcmpReg(@intCast(a2_loc.reg), @intCast(b2_loc.reg), nzcv_fail, cand.c1_pass_cc));
                    skipped_fused[nb.index()] = true;
                    const dup_exit_bid = if (t_is_exit) b2_t else b2_f;
                    if (dup_exit_bid != cand.exit_bid and blk_pred_count[dup_exit_bid.index()] == 1) {
                        skipped_fused[dup_exit_bid.index()] = true;
                    }
                    var after_idx = order_idx + 1;
                    while (after_idx < block_order.len and skipped_fused[block_order[after_idx].index()]) : (after_idx += 1) {}
                    const after_nb: ?MachIR.BlockId = if (after_idx < block_order.len) block_order[after_idx] else null;
                    if (after_nb != null and after_nb.? == cand.exit_bid) {
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = keep_bid, .kind = .bcond19, .cond_or_reg = keep_cc });
                        try a64Emit32(&buf, allocator, a64_enc.bCond(0, keep_cc));
                    } else if (after_nb != null and after_nb.? == keep_bid) {
                        const inv_cc = keep_cc ^ 1;
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = cand.exit_bid, .kind = .bcond19, .cond_or_reg = inv_cc });
                        try a64Emit32(&buf, allocator, a64_enc.bCond(0, inv_cc));
                    } else {
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = keep_bid, .kind = .bcond19, .cond_or_reg = keep_cc });
                        try a64Emit32(&buf, allocator, a64_enc.bCond(0, keep_cc));
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = cand.exit_bid, .kind = .b26, .cond_or_reg = 0 });
                        try a64Emit32(&buf, allocator, a64_enc.bImm(0));
                    }
                    fused_ccmp = true;
                    break;
                }
                if (!fused_ccmp) {
                    const cr = try loadVReg.load(&buf, allocator, plan, b.cond, ip0, spill_base_slots);
                    if (fallsThroughTo(block_order, skipped_fused, resolved_target, next_idx, if_z)) {
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_nz, .kind = .cbnz19, .cond_or_reg = cr });
                        try a64Emit32(&buf, allocator, a64_enc.cbnz(1, 0, cr));
                    } else if (fallsThroughTo(block_order, skipped_fused, resolved_target, next_idx, if_nz)) {
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_z, .kind = .cbz19, .cond_or_reg = cr });
                        try a64Emit32(&buf, allocator, a64_enc.cbz(1, 0, cr));
                    } else {
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_nz, .kind = .cbnz19, .cond_or_reg = cr });
                        try a64Emit32(&buf, allocator, a64_enc.cbnz(1, 0, cr));
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_z, .kind = .b26, .cond_or_reg = 0 });
                        try a64Emit32(&buf, allocator, a64_enc.bImm(0));
                    }
                }
            },
            .branch_cmp => |b| {
                const if_t = resolved_target[b.if_true.index()];
                const if_f = resolved_target[b.if_false.index()];
                // Z3 #303: Elide duplicate `cmp lhs, rhs` when falling straight through from a
                // single-predecessor `branch_cmp` on the exact same operands (`B.cond` preserves NZCV).
                const reuse_flags = blk.insts.items.len == 0 and blk_pred_count[bid.index()] == 1 and
                    incoming_cmp != null and incoming_cmp.?.bid == bid and
                    incoming_cmp.?.lhs == b.lhs and incoming_cmp.?.rhs == b.rhs;
                if (!reuse_flags) {
                    const lr = try loadVReg.load(&buf, allocator, plan, b.lhs, ip0, spill_base_slots);
                    const rr = try loadVReg.load(&buf, allocator, plan, b.rhs, ip1, spill_base_slots);
                    try a64Emit32(&buf, allocator, a64_enc.subsReg(1, rr, lr, 31));
                }
                const cc = a64CondCode(b.cond);
                // Z3 #308: Fuse `branch_cmp` + empty single-pred `next_bid: branch_cmp` sharing exit into `ccmp`.
                var fused_ccmp = false;
                if (next_bid) |nb| {
                    if (blk_pred_count[nb.index()] == 1 and nb != bid and (nb == if_t or nb == if_f)) {
                        const nblk = &func.blocks.items[nb.index()];
                        if (nblk.insts.items.len == 0 and nblk.term == .branch_cmp) {
                            const b2 = nblk.term.branch_cmp;
                            const b2_t = resolved_target[b2.if_true.index()];
                            const b2_f = resolved_target[b2.if_false.index()];
                            const exit_bid = if (nb == if_t) if_f else if_t;
                            if (b2_t != b2_f and (b2_t == exit_bid or b2_f == exit_bid)) {
                                const a2_loc = plan.locationOf(b2.lhs);
                                const b2_loc = plan.locationOf(b2.rhs);
                                if (a2_loc == .reg and b2_loc == .reg) {
                                    const keep_bid = if (b2_t == exit_bid) b2_f else b2_t;
                                    const keep_cc = if (b2_t == exit_bid) a64CondCode(b2.cond) ^ 1 else a64CondCode(b2.cond);
                                    if (a64CcmpFailNzcv(keep_cc)) |nzcv_fail| {
                                        const c1_pass_cc: u4 = if (nb == if_t) cc else cc ^ 1;
                                        try a64Emit32(&buf, allocator, a64CcmpReg(@intCast(a2_loc.reg), @intCast(b2_loc.reg), nzcv_fail, c1_pass_cc));
                                        skipped_fused[nb.index()] = true;
                                        var after_idx = order_idx + 1;
                                        while (after_idx < block_order.len and skipped_fused[block_order[after_idx].index()]) : (after_idx += 1) {}
                                        const after_nb: ?MachIR.BlockId = if (after_idx < block_order.len) block_order[after_idx] else null;
                                        if (after_nb != null and after_nb.? == exit_bid) {
                                            try fixups.append(allocator, .{ .offset = buf.items.len, .target = keep_bid, .kind = .bcond19, .cond_or_reg = keep_cc });
                                            try a64Emit32(&buf, allocator, a64_enc.bCond(0, keep_cc));
                                        } else if (after_nb != null and after_nb.? == keep_bid) {
                                            const inv_cc = keep_cc ^ 1;
                                            try fixups.append(allocator, .{ .offset = buf.items.len, .target = exit_bid, .kind = .bcond19, .cond_or_reg = inv_cc });
                                            try a64Emit32(&buf, allocator, a64_enc.bCond(0, inv_cc));
                                        } else {
                                            try fixups.append(allocator, .{ .offset = buf.items.len, .target = keep_bid, .kind = .bcond19, .cond_or_reg = keep_cc });
                                            try a64Emit32(&buf, allocator, a64_enc.bCond(0, keep_cc));
                                            try fixups.append(allocator, .{ .offset = buf.items.len, .target = exit_bid, .kind = .b26, .cond_or_reg = 0 });
                                            try a64Emit32(&buf, allocator, a64_enc.bImm(0));
                                        }
                                        fused_ccmp = true;
                                    }
                                }
                            }
                        }
                    }
                }
                if (!fused_ccmp) {
                    if (fallsThroughTo(block_order, skipped_fused, resolved_target, next_idx, if_f)) {
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_t, .kind = .bcond19, .cond_or_reg = cc });
                        try a64Emit32(&buf, allocator, a64_enc.bCond(0, cc));
                        if (next_bid != null and next_bid.? == if_f) {
                            prev_fallthrough_cmp = .{ .bid = next_bid.?, .lhs = b.lhs, .rhs = b.rhs };
                        }
                    } else if (fallsThroughTo(block_order, skipped_fused, resolved_target, next_idx, if_t)) {
                        const inv_cc = cc ^ 1;
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_f, .kind = .bcond19, .cond_or_reg = inv_cc });
                        try a64Emit32(&buf, allocator, a64_enc.bCond(0, inv_cc));
                        if (next_bid != null and next_bid.? == if_t) {
                            prev_fallthrough_cmp = .{ .bid = next_bid.?, .lhs = b.lhs, .rhs = b.rhs };
                        }
                    } else {
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_t, .kind = .bcond19, .cond_or_reg = cc });
                        try a64Emit32(&buf, allocator, a64_enc.bCond(0, cc));
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_f, .kind = .b26, .cond_or_reg = 0 });
                        try a64Emit32(&buf, allocator, a64_enc.bImm(0));
                    }
                }
            },
            .branch_cmp_imm => |b| {
                const if_t = resolved_target[b.if_true.index()];
                const if_f = resolved_target[b.if_false.index()];
                const lr = try loadVReg.load(&buf, allocator, plan, b.lhs, ip0, spill_base_slots);
                // Z3 #344(a): Fuse zero-comparison (`== 0`, `<=u 0`, `!= 0`, `>u 0`) into a single `cbz`/`cbnz`.
                const zero_is_true = b.imm == 0 and (b.cond == .eq or b.cond == .le_u);
                const zero_is_false = b.imm == 0 and (b.cond == .ne or b.cond == .gt_u);
                if (zero_is_true or zero_is_false) {
                    const if_zero = if (zero_is_true) if_t else if_f;
                    const if_nonzero = if (zero_is_true) if_f else if_t;
                    if (fallsThroughTo(block_order, skipped_fused, resolved_target, next_idx, if_zero)) {
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_nonzero, .kind = .cbnz19, .cond_or_reg = lr });
                        try a64Emit32(&buf, allocator, a64_enc.cbnz(1, 0, lr));
                    } else if (fallsThroughTo(block_order, skipped_fused, resolved_target, next_idx, if_nonzero)) {
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_zero, .kind = .cbz19, .cond_or_reg = lr });
                        try a64Emit32(&buf, allocator, a64_enc.cbz(1, 0, lr));
                    } else {
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_nonzero, .kind = .cbnz19, .cond_or_reg = lr });
                        try a64Emit32(&buf, allocator, a64_enc.cbnz(1, 0, lr));
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_zero, .kind = .b26, .cond_or_reg = 0 });
                        try a64Emit32(&buf, allocator, a64_enc.bImm(0));
                    }
                } else {
                    if (b.imm >= 0 and b.imm <= 4095) {
                        try a64Emit32(&buf, allocator, a64_enc.subsImm(1, @intCast(b.imm), lr, 31));
                    } else if (b.imm < 0 and b.imm >= -4095) {
                        try a64Emit32(&buf, allocator, a64_enc.addsImm(1, @intCast(-b.imm), lr, 31));
                    } else {
                        try a64EmitConst64(&buf, allocator, ip1, b.imm);
                        try a64Emit32(&buf, allocator, a64_enc.subsReg(1, ip1, lr, 31));
                    }
                    const cc = a64CondCode(b.cond);
                    if (fallsThroughTo(block_order, skipped_fused, resolved_target, next_idx, if_f)) {
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_t, .kind = .bcond19, .cond_or_reg = cc });
                        try a64Emit32(&buf, allocator, a64_enc.bCond(0, cc));
                    } else if (fallsThroughTo(block_order, skipped_fused, resolved_target, next_idx, if_t)) {
                        const inv_cc = cc ^ 1;
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_f, .kind = .bcond19, .cond_or_reg = inv_cc });
                        try a64Emit32(&buf, allocator, a64_enc.bCond(0, inv_cc));
                    } else {
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_t, .kind = .bcond19, .cond_or_reg = cc });
                        try a64Emit32(&buf, allocator, a64_enc.bCond(0, cc));
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_f, .kind = .b26, .cond_or_reg = 0 });
                        try a64Emit32(&buf, allocator, a64_enc.bImm(0));
                    }
                }
            },
            .branch_bit => |b| {
                const if_s = resolved_target[b.if_set.index()];
                const if_c = resolved_target[b.if_clear.index()];
                const lr = try loadVReg.load(&buf, allocator, plan, b.lhs, ip0, spill_base_slots);
                if (allow_tbz14) {
                    if (fallsThroughTo(block_order, skipped_fused, resolved_target, next_idx, if_c)) {
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_s, .kind = .tbnz14, .cond_or_reg = lr, .bit = b.bit });
                        try a64Emit32(&buf, allocator, a64Tbz(true, b.bit, 0, lr));
                    } else if (fallsThroughTo(block_order, skipped_fused, resolved_target, next_idx, if_s)) {
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_c, .kind = .tbz14, .cond_or_reg = lr, .bit = b.bit });
                        try a64Emit32(&buf, allocator, a64Tbz(false, b.bit, 0, lr));
                    } else {
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_s, .kind = .tbnz14, .cond_or_reg = lr, .bit = b.bit });
                        try a64Emit32(&buf, allocator, a64Tbz(true, b.bit, 0, lr));
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_c, .kind = .b26, .cond_or_reg = 0 });
                        try a64Emit32(&buf, allocator, a64_enc.bImm(0));
                    }
                } else {
                    const enc = a64EncodeBitmaskImm64(@as(u64, 1) << b.bit).?;
                    try a64Emit32(&buf, allocator, a64TstImm64(enc.immr, enc.imms, lr));
                    if (fallsThroughTo(block_order, skipped_fused, resolved_target, next_idx, if_c)) {
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_s, .kind = .bcond19, .cond_or_reg = 0x1 }); // B.NE
                        try a64Emit32(&buf, allocator, a64_enc.bCond(0, 0x1));
                    } else if (fallsThroughTo(block_order, skipped_fused, resolved_target, next_idx, if_s)) {
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_c, .kind = .bcond19, .cond_or_reg = 0x0 }); // B.EQ
                        try a64Emit32(&buf, allocator, a64_enc.bCond(0, 0x0));
                    } else {
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_s, .kind = .bcond19, .cond_or_reg = 0x1 });
                        try a64Emit32(&buf, allocator, a64_enc.bCond(0, 0x1));
                        try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_c, .kind = .b26, .cond_or_reg = 0 });
                        try a64Emit32(&buf, allocator, a64_enc.bImm(0));
                    }
                }
            },
            .branch_fcmp => |b| {
                const if_t = resolved_target[b.if_true.index()];
                const if_f = resolved_target[b.if_false.index()];
                const lfr = try loadFReg.load(&buf, allocator, plan, b.lhs, fp_ip0, spill_base_slots);
                const rfr = try loadFReg.load(&buf, allocator, plan, b.rhs, fp_ip1, spill_base_slots);
                try a64Emit32(&buf, allocator, a64_enc.fcmpReg(if (b.is_f32) 0 else 1, rfr, lfr));
                const cc = a64FloatCondCode(b.cond) ^ @as(u4, if (b.invert_result) 1 else 0);
                if (fallsThroughTo(block_order, skipped_fused, resolved_target, next_idx, if_f)) {
                    try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_t, .kind = .bcond19, .cond_or_reg = cc });
                    try a64Emit32(&buf, allocator, a64_enc.bCond(0, cc));
                } else if (fallsThroughTo(block_order, skipped_fused, resolved_target, next_idx, if_t)) {
                    const inv_cc = cc ^ 1;
                    try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_f, .kind = .bcond19, .cond_or_reg = inv_cc });
                    try a64Emit32(&buf, allocator, a64_enc.bCond(0, inv_cc));
                } else {
                    try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_t, .kind = .bcond19, .cond_or_reg = cc });
                    try a64Emit32(&buf, allocator, a64_enc.bCond(0, cc));
                    try fixups.append(allocator, .{ .offset = buf.items.len, .target = if_f, .kind = .b26, .cond_or_reg = 0 });
                    try a64Emit32(&buf, allocator, a64_enc.bImm(0));
                }
            },
            .jump_table => |jt| {
                // Z3 #270: O(1) PIC dense jump table: SUB/ADD min_val -> CMP len -> B.HS default
                // -> ADR ip1, #16 -> LDRSW ip0, [ip1, ip0, LSL #2] -> ADD ip1, ip1, ip0 -> BR ip1 -> i32 table.
                const lr = try loadVReg.load(&buf, allocator, plan, jt.lhs, ip0, spill_base_slots);
                if (jt.min_val == 0) {
                    if (lr != ip0) try a64Emit32(&buf, allocator, a64_enc.orrReg(1, lr, 31, ip0));
                } else if (jt.min_val > 0 and jt.min_val <= 4095) {
                    try a64Emit32(&buf, allocator, a64_enc.subImm(1, @intCast(jt.min_val), lr, ip0));
                } else if (jt.min_val < 0 and -jt.min_val <= 4095) {
                    try a64Emit32(&buf, allocator, a64_enc.addImm(1, @intCast(-jt.min_val), lr, ip0));
                } else {
                    try a64EmitConst64(&buf, allocator, ip1, @bitCast(jt.min_val));
                    try a64Emit32(&buf, allocator, a64_enc.subReg(1, ip1, lr, ip0));
                }
                try a64Emit32(&buf, allocator, a64_enc.subsImm(1, @intCast(jt.targets_len), ip0, 31));
                try fixups.append(allocator, .{ .offset = buf.items.len, .target = jt.default_block, .kind = .bcond19, .cond_or_reg = 0x2 }); // B.HS (CS)
                try a64Emit32(&buf, allocator, a64_enc.bCond(0, 0x2));
                try a64Emit32(&buf, allocator, a64Adr(ip1, 16));
                try a64Emit32(&buf, allocator, a64LdrswIdx(ip0, ip1, ip0));
                try a64Emit32(&buf, allocator, a64_enc.addReg(1, ip0, ip1, ip1));
                try a64Emit32(&buf, allocator, a64_enc.brReg(ip1));
                const table_base = buf.items.len;
                const targets = func.jumpTableTargets(jt.targets_start, jt.targets_len);
                for (targets) |tgt| {
                    try jt_fixups.append(allocator, .{
                        .table_base = table_base,
                        .entry_offset = buf.items.len,
                        .target = tgt,
                    });
                    try a64Emit32(&buf, allocator, 0);
                }
            },
            .ret => |r| {
                // Cycle-safe parallel moves of GPR and FPR return values into ABI return banks.
                var g_srcs: [3]u5 = @splat(0);
                var g_dsts: [3]u5 = @splat(0);
                var g_cnt: usize = 0;
                var f_srcs: [3]u5 = @splat(0);
                var f_dsts: [3]u5 = @splat(0);
                var f_cnt: usize = 0;
                var ret_slot: [3]u5 = @splat(0);
                var g_ret_i: usize = 0;
                var f_ret_i: usize = 0;
                for (0..r.count) |k| {
                    switch (func.vregClass(r.values[k])) {
                        .gpr => {
                            const rr: u5 = @intCast(abi.ret_regs[g_ret_i]);
                            ret_slot[k] = rr;
                            g_ret_i += 1;
                            if (plan.locationOf(r.values[k]) == .reg) {
                                g_srcs[g_cnt] = @intCast(plan.locationOf(r.values[k]).reg);
                                g_dsts[g_cnt] = rr;
                                g_cnt += 1;
                            }
                        },
                        .fpr => {
                            const frr: u5 = @intCast(abi.fp_ret_regs[f_ret_i]);
                            ret_slot[k] = frr;
                            f_ret_i += 1;
                            if (plan.locationOf(r.values[k]) == .freg) {
                                f_srcs[f_cnt] = @intCast(plan.locationOf(r.values[k]).freg);
                                f_dsts[f_cnt] = frr;
                                f_cnt += 1;
                            }
                        },
                        .vec128 => unreachable, // vector returns cross ABI as GPR pairs or sret
                    }
                }
                try a64EmitParallelMoves(&buf, allocator, g_srcs[0..g_cnt], g_dsts[0..g_cnt], ip0);
                try a64EmitParallelFpMoves(&buf, allocator, f_srcs[0..f_cnt], f_dsts[0..f_cnt], fp_ip0);
                for (0..r.count) |k| {
                    if (plan.locationOf(r.values[k]) == .spill) {
                        const slot = plan.locationOf(r.values[k]).spill;
                        switch (func.vregClass(r.values[k])) {
                            .gpr => try a64Emit32(&buf, allocator, a64_enc.ldrUoff(@intCast(spill_base_slots + slot), 31, ret_slot[k])),
                            .fpr => try a64Emit32(&buf, allocator, a64_enc.fldrUoff(3, @intCast(spill_base_slots + slot), 31, ret_slot[k])),
                            .vec128 => unreachable, // vector returns cross ABI as GPR pairs or sret
                        }
                    }
                }
                if (is_windows and needs_frame) {
                    win_has_ret = true;
                    // Fall straight through to the canonical Windows SEH epilogue if no further blocks emit code.
                    var has_later_emitted = false;
                    for (block_order[next_idx..]) |later_bid| {
                        if (!skipped_fused[later_bid.index()]) {
                            has_later_emitted = true;
                            break;
                        }
                    }
                    if (has_later_emitted) {
                        try win_epilogue_fixups.append(allocator, buf.items.len);
                        try a64Emit32(&buf, allocator, a64_enc.bImm(0));
                    }
                } else {
                    if (needs_frame) {
                        try a64EmitRestoreCalleeRegs(&buf, allocator, saved_regs[0..saved_count], saved_fregs[0..saved_fp_count]);
                        try a64EmitAddSp(&buf, allocator, aligned_frame_bytes, ip0);
                        try a64Emit32(&buf, allocator, a64_enc.ldpPost(2, 30, 31, 29)); // ldp x29, x30, [sp], #16
                    }
                    try a64EmitAddSp(&buf, allocator, func.callee_arg_pop_bytes, ip0);
                    try a64Emit32(&buf, allocator, a64_enc.retReg(30));
                }
            },
            .tail_call => |tc| {
                const call_abi = InternalAbi.abiSpec(isa, .roc_internal);
                var g_srcs: [8]u5 = @splat(0);
                var g_dsts: [8]u5 = @splat(0);
                var g_cnt: usize = 0;
                for (0..tc.arg_count) |k| {
                    if (plan.locationOf(tc.args[k]) == .reg) {
                        g_srcs[g_cnt] = @intCast(plan.locationOf(tc.args[k]).reg);
                        g_dsts[g_cnt] = @intCast(call_abi.arg_regs[k]);
                        g_cnt += 1;
                    }
                }
                try a64EmitParallelMoves(&buf, allocator, g_srcs[0..g_cnt], g_dsts[0..g_cnt], ip0);
                for (0..tc.arg_count) |k| {
                    const ar: u5 = @intCast(call_abi.arg_regs[k]);
                    switch (plan.locationOf(tc.args[k])) {
                        .freg => |sfr| try a64Emit32(&buf, allocator, a64_enc.fmovFpToGpr(1, 1, @intCast(sfr), ar)),
                        .spill => |slot| try a64EmitLoadSp64(&buf, allocator, @intCast((spill_base_slots + slot) * 8), ar, ip0),
                        .reg, .vreg, .vspill, .unassigned => {},
                    }
                }
                if (needs_frame) {
                    if (is_windows) {
                        try a64EmitWinRestoreFregs(&buf, allocator, saved_fregs[0..saved_fp_count], win_gpr_header_slots);
                        try a64EmitWinRestoreGprPairs(&buf, allocator, plan.callee_saved_used_mask);
                    } else {
                        try a64EmitRestoreCalleeRegs(&buf, allocator, saved_regs[0..saved_count], saved_fregs[0..saved_fp_count]);
                    }
                }
                const own_pop: u32 = func.callee_arg_pop_bytes;
                const callee_pop: u32 = tc.callee_arg_block_bytes;
                if (own_pop == 0 and callee_pop == 0) {
                    if (needs_frame) {
                        if (is_windows) {
                            try a64EmitWinFrameFree(&buf, allocator, aligned_frame_bytes, ip0);
                        } else {
                            try a64EmitAddSp(&buf, allocator, aligned_frame_bytes, ip0);
                            try a64Emit32(&buf, allocator, a64_enc.ldpPost(2, 30, 31, 29));
                        }
                    }
                } else {
                    // X9=saved_fp, X10=saved_lr, X11=callee_entry_sp, X12=staging_src, X13=tmp.
                    const delta: i64 = @as(i64, own_pop) - @as(i64, callee_pop);
                    const src_sp_off: u32 = local_base_bytes + tc.staging_slot_offset;
                    try a64EmitSpAddr(&buf, allocator, src_sp_off, 12, 13);
                    const dst_fp_off: i64 = @as(i64, fp_to_caller_sp) + delta;
                    if (dst_fp_off >= 0 and dst_fp_off <= 4095) {
                        try a64Emit32(&buf, allocator, a64_enc.addImm(1, @intCast(dst_fp_off), 29, 11));
                    } else if (dst_fp_off < 0 and dst_fp_off >= -4095) {
                        try a64Emit32(&buf, allocator, a64_enc.subImm(1, @intCast(-dst_fp_off), 29, 11));
                    } else {
                        try a64EmitConst64(&buf, allocator, 13, dst_fp_off);
                        try a64Emit32(&buf, allocator, a64_enc.addReg(1, 13, 29, 11));
                    }
                    const dst_rel_sp: i64 = @as(i64, sp_to_caller_sp) + delta;
                    if (dst_rel_sp < 0) {
                        const extra_sub: u32 = (@as(u32, @intCast(-dst_rel_sp)) + 15) & ~@as(u32, 15);
                        try a64EmitSubSpProbed(&buf, allocator, extra_sub, 13);
                    }
                    try a64Emit32(&buf, allocator, a64_enc.ldrUoff(0, 29, 9)); // X9 = saved X29
                    try a64Emit32(&buf, allocator, a64_enc.ldrUoff(1, 29, 10)); // X10 = saved X30
                    const copy_words: u32 = tc.copy_bytes / 8;
                    if (copy_words > 0) {
                        if (dst_rel_sp >= @as(i64, src_sp_off)) {
                            var wk: u32 = copy_words;
                            while (wk > 0) {
                                wk -= 1;
                                if (wk <= 4095) {
                                    try a64Emit32(&buf, allocator, a64_enc.ldrUoff(@intCast(wk), 12, 13));
                                    try a64Emit32(&buf, allocator, a64_enc.strUoff(@intCast(wk), 11, 13));
                                } else {
                                    try a64EmitConst64(&buf, allocator, 14, @intCast(wk * 8));
                                    try a64Emit32(&buf, allocator, a64_enc.addReg(1, 14, 12, 15));
                                    try a64Emit32(&buf, allocator, a64_enc.ldrUoff(0, 15, 13));
                                    try a64Emit32(&buf, allocator, a64_enc.addReg(1, 14, 11, 15));
                                    try a64Emit32(&buf, allocator, a64_enc.strUoff(0, 15, 13));
                                }
                            }
                        } else {
                            for (0..copy_words) |wk| {
                                if (wk <= 4095) {
                                    try a64Emit32(&buf, allocator, a64_enc.ldrUoff(@intCast(wk), 12, 13));
                                    try a64Emit32(&buf, allocator, a64_enc.strUoff(@intCast(wk), 11, 13));
                                } else {
                                    try a64EmitConst64(&buf, allocator, 14, @intCast(wk * 8));
                                    try a64Emit32(&buf, allocator, a64_enc.addReg(1, 14, 12, 15));
                                    try a64Emit32(&buf, allocator, a64_enc.ldrUoff(0, 15, 13));
                                    try a64Emit32(&buf, allocator, a64_enc.addReg(1, 14, 11, 15));
                                    try a64Emit32(&buf, allocator, a64_enc.strUoff(0, 15, 13));
                                }
                            }
                        }
                    }
                    try a64Emit32(&buf, allocator, a64_enc.addImm(1, 0, 11, 31)); // mov sp, x11
                    try a64Emit32(&buf, allocator, a64_enc.orrReg(1, 9, 31, 29)); // mov x29, x9
                    try a64Emit32(&buf, allocator, a64_enc.orrReg(1, 10, 31, 30)); // mov x30, x10
                }
                if (tc.is_self_call) {
                    const delta_words: i64 = -@divExact(@as(i64, @intCast(buf.items.len)), 4);
                    try a64Emit32(&buf, allocator, a64_enc.bImm(@bitCast(@as(i26, @intCast(delta_words)))));
                } else {
                    try addr_patches.append(allocator, .{
                        .instr_offset = buf.items.len,
                        .dst_reg = ip0,
                        .target = .{ .proc = @fromBackingInt(tc.target_symbol_id) },
                    });
                    for (0..4) |_| try a64Emit32(&buf, allocator, 0xD503201F);
                    try a64Emit32(&buf, allocator, a64_enc.brReg(ip0));
                }
            },
            .trap => |code| {
                if (emit_trap_stubs) {
                    if (func.trapMessageEntry(code)) |entry| {
                        try trap_stubs.append(allocator, .{
                            .patch_offset = buf.items.len,
                            .message = entry.message,
                            .checked_error = entry.checked_error,
                        });
                        try a64Emit32(&buf, allocator, a64_enc.bImm(0));
                    } else {
                        try a64Emit32(&buf, allocator, a64_enc.brkImm(code));
                    }
                } else {
                    try a64Emit32(&buf, allocator, a64_enc.brkImm(code));
                }
            },
        }
    }

    // 3b. Emit the single canonical Windows ARM64 SEH epilogue (matching `CoffWriter.appendArm64EpilogueSequence`).
    if (is_windows and needs_frame and win_has_ret) {
        const shared_fp_restore_off = buf.items.len;
        try a64EmitWinRestoreFregs(&buf, allocator, saved_fregs[0..saved_fp_count], win_gpr_header_slots);
        out_epilogue_offset.* = @intCast(buf.items.len);
        try a64EmitWinRestoreGprPairs(&buf, allocator, plan.callee_saved_used_mask);
        try a64EmitWinFrameFree(&buf, allocator, aligned_frame_bytes, ip0);
        try a64EmitAddSp(&buf, allocator, func.callee_arg_pop_bytes, ip0);
        try a64Emit32(&buf, allocator, a64_enc.retReg(30));

        for (win_epilogue_fixups.items) |fx_off| {
            const delta_bytes: i64 = @as(i64, @intCast(shared_fp_restore_off)) - @as(i64, @intCast(fx_off));
            const delta_words: i64 = @divExact(delta_bytes, 4);
            if (delta_words < -(1 << 25) or delta_words >= (1 << 25)) return error.BranchOutOfRange;
            const raw: [4]u8 = @bitCast(a64_enc.bImm(@bitCast(@as(i26, @intCast(delta_words)))));
            @memcpy(buf.items[fx_off .. fx_off + 4], &raw);
        }
    }

    // 4. Patch all PC-relative branches using exact emitted block offsets.
    for (fixups.items) |fx| {
        const target_off = block_offsets[resolved_target[fx.target.index()].index()];
        const delta_bytes: i64 = @as(i64, @intCast(target_off)) - @as(i64, @intCast(fx.offset));
        const delta_words: i64 = @divExact(delta_bytes, 4);
        const patched: u32 = switch (fx.kind) {
            .b26 => blk: {
                if (delta_words < -(1 << 25) or delta_words >= (1 << 25)) return error.BranchOutOfRange;
                break :blk a64_enc.bImm(@bitCast(@as(i26, @intCast(delta_words))));
            },
            .bcond19 => blk: {
                if (delta_words < -(1 << 18) or delta_words >= (1 << 18)) return error.BranchOutOfRange;
                break :blk a64_enc.bCond(@bitCast(@as(i19, @intCast(delta_words))), @truncate(fx.cond_or_reg));
            },
            .cbz19 => blk: {
                if (delta_words < -(1 << 18) or delta_words >= (1 << 18)) return error.BranchOutOfRange;
                break :blk a64_enc.cbz(1, @bitCast(@as(i19, @intCast(delta_words))), fx.cond_or_reg);
            },
            .cbnz19 => blk: {
                if (delta_words < -(1 << 18) or delta_words >= (1 << 18)) return error.BranchOutOfRange;
                break :blk a64_enc.cbnz(1, @bitCast(@as(i19, @intCast(delta_words))), fx.cond_or_reg);
            },
            .tbz14 => blk: {
                if (delta_words < -(1 << 13) or delta_words >= (1 << 13)) return error.BranchOutOfRange;
                break :blk a64Tbz(false, fx.bit, @bitCast(@as(i14, @intCast(delta_words))), fx.cond_or_reg);
            },
            .tbnz14 => blk: {
                if (delta_words < -(1 << 13) or delta_words >= (1 << 13)) return error.BranchOutOfRange;
                break :blk a64Tbz(true, fx.bit, @bitCast(@as(i14, @intCast(delta_words))), fx.cond_or_reg);
            },
        };
        const raw: [4]u8 = @bitCast(patched);
        @memcpy(buf.items[fx.offset .. fx.offset + 4], &raw);
    }

    for (jt_fixups.items) |jtf| {
        const target_off = block_offsets[resolved_target[jtf.target.index()].index()];
        const delta_i64: i64 = @as(i64, @intCast(target_off)) - @as(i64, @intCast(jtf.table_base));
        if (delta_i64 < std.math.minInt(i32) or delta_i64 > std.math.maxInt(i32)) return error.BranchOutOfRange;
        const raw: [4]u8 = @bitCast(@as(i32, @intCast(delta_i64)));
        @memcpy(buf.items[jtf.entry_offset .. jtf.entry_offset + 4], &raw);
    }

    return buf.toOwnedSlice(allocator);
}

// x86-64 Emitter—uses Z3-verified `x64_enc` and `x64_lower` rules

const X64Fixup = struct {
    rel32_offset: usize,
    next_ip: usize,
    target: MachIR.BlockId,
};

const X64JumpTableFixup = struct {
    table_base: usize,
    entry_offset: usize,
    target: MachIR.BlockId,
};

/// Emit `LEA dst, [base + index*(1<<scale) + 0]` (works for all 16 GPRs as `base`, any non-RSP `index`, `scale in 0..3`).
fn x64EmitLeaScaled(buf: *std.ArrayList(u8), allocator: Allocator, dst: u4, base_reg: u4, idx_reg: u4, scale: u2) Allocator.Error!void {
    const sib: u8 = (@as(u8, scale) << 6) | (@as(u8, @as(u3, @truncate(idx_reg))) << 3) | @as(u8, @as(u3, @truncate(base_reg)));
    const bytes = [_]u8{
        x64_enc.rex(1, @truncate(dst >> 3), @truncate(idx_reg >> 3), @truncate(base_reg >> 3)),
        0x8D,
        x64_enc.modrm(0b01, @truncate(dst), 0b100),
        sib,
        0x00,
    };
    try buf.appendSlice(allocator, &bytes);
}

fn x64Push(buf: *std.ArrayList(u8), allocator: Allocator, enc: x64_enc.EncodedBytes) Allocator.Error!void {
    try buf.appendSlice(allocator, enc.slice());
}

fn x64EmitOrImm32(buf: *std.ArrayList(u8), allocator: Allocator, dst: u4, imm: i32) Allocator.Error!void {
    const imm_b: [4]u8 = @bitCast(imm);
    const bytes = [_]u8{
        x64_enc.rex(1, 0, 0, @truncate(dst >> 3)),
        0x81,
        x64_enc.modrm(3, 1, @truncate(dst)),
        imm_b[0],
        imm_b[1],
        imm_b[2],
        imm_b[3],
    };
    try buf.appendSlice(allocator, &bytes);
}

fn x64EmitAnd32Imm32(buf: *std.ArrayList(u8), allocator: Allocator, dst: u4, imm: u32) Allocator.Error!void {
    const imm_b: [4]u8 = @bitCast(imm);
    if (dst >= 8) {
        try buf.append(allocator, x64_enc.rex(0, 0, 0, 1));
    }
    const bytes = [_]u8{
        0x81,
        x64_enc.modrm(3, 4, @truncate(dst)),
        imm_b[0],
        imm_b[1],
        imm_b[2],
        imm_b[3],
    };
    try buf.appendSlice(allocator, &bytes);
}

fn x64EmitRorImm(buf: *std.ArrayList(u8), allocator: Allocator, dst: u4, shift: u6, is_32bit: bool) Allocator.Error!void {
    if (is_32bit) {
        if (dst >= 8) {
            try buf.append(allocator, x64_enc.rex(0, 0, 0, 1));
        }
        const bytes = [_]u8{
            0xC1,
            x64_enc.modrm(3, 1, @truncate(dst)),
            @as(u8, shift & 31),
        };
        try buf.appendSlice(allocator, &bytes);
    } else {
        const bytes = [_]u8{
            x64_enc.rex(1, 0, 0, @truncate(dst >> 3)),
            0xC1,
            x64_enc.modrm(3, 1, @truncate(dst)),
            @as(u8, shift),
        };
        try buf.appendSlice(allocator, &bytes);
    }
}

fn x64EmitTestImm32(buf: *std.ArrayList(u8), allocator: Allocator, reg: u4, imm: i32) Allocator.Error!void {
    const imm_b: [4]u8 = @bitCast(imm);
    const bytes = [_]u8{
        x64_enc.rex(1, 0, 0, @truncate(reg >> 3)),
        0xF7,
        x64_enc.modrm(3, 0, @truncate(reg)),
        imm_b[0],
        imm_b[1],
        imm_b[2],
        imm_b[3],
    };
    try buf.appendSlice(allocator, &bytes);
}

fn x64EmitBtImm8(buf: *std.ArrayList(u8), allocator: Allocator, reg: u4, bit: u6) Allocator.Error!void {
    const bytes = [_]u8{
        x64_enc.rex(1, 0, 0, @truncate(reg >> 3)),
        0x0F,
        0xBA,
        x64_enc.modrm(3, 4, @truncate(reg)),
        @as(u8, bit),
    };
    try buf.appendSlice(allocator, &bytes);
}

fn x64EmitSibTail(buf: *std.ArrayList(u8), allocator: Allocator, reg: u4, base_reg: u4, index: u4, scale: u2) Allocator.Error!void {
    std.debug.assert(index != 4); // RSP cannot be encoded as a SIB index register
    const needs_disp8 = (base_reg & 7) == 5;
    const mod: u2 = if (needs_disp8) 1 else 0;
    const sib: u8 = (@as(u8, scale) << 6) | (@as(u8, @as(u3, @truncate(index))) << 3) | @as(u8, @as(u3, @truncate(base_reg)));
    try buf.append(allocator, x64_enc.modrm(mod, @truncate(reg), 4));
    try buf.append(allocator, sib);
    if (needs_disp8) try buf.append(allocator, 0);
}

fn x64EmitLoadSib(buf: *std.ArrayList(u8), allocator: Allocator, dst: u4, base_reg: u4, index: u4, scale: u2, kind: MachIR.MemKind) Allocator.Error!void {
    const r: u1 = @truncate(dst >> 3);
    const x: u1 = @truncate(index >> 3);
    const b: u1 = @truncate(base_reg >> 3);
    switch (kind) {
        .u8 => {
            try buf.appendSlice(allocator, &[_]u8{ x64_enc.rex(1, r, x, b), 0x0F, 0xB6 });
        },
        .i8 => {
            try buf.appendSlice(allocator, &[_]u8{ x64_enc.rex(1, r, x, b), 0x0F, 0xBE });
        },
        .u16 => {
            try buf.appendSlice(allocator, &[_]u8{ x64_enc.rex(1, r, x, b), 0x0F, 0xB7 });
        },
        .i16 => {
            try buf.appendSlice(allocator, &[_]u8{ x64_enc.rex(1, r, x, b), 0x0F, 0xBF });
        },
        .u32 => {
            if (r != 0 or x != 0 or b != 0) try buf.append(allocator, x64_enc.rex(0, r, x, b));
            try buf.append(allocator, 0x8B);
        },
        .i32 => {
            try buf.appendSlice(allocator, &[_]u8{ x64_enc.rex(1, r, x, b), 0x63 });
        },
        .u64 => {
            try buf.appendSlice(allocator, &[_]u8{ x64_enc.rex(1, r, x, b), 0x8B });
        },
        .f32 => {
            try buf.append(allocator, 0xF3);
            if (r != 0 or x != 0 or b != 0) try buf.append(allocator, x64_enc.rex(0, r, x, b));
            try buf.appendSlice(allocator, &[_]u8{ 0x0F, 0x10 });
        },
        .f64 => {
            try buf.append(allocator, 0xF2);
            if (r != 0 or x != 0 or b != 0) try buf.append(allocator, x64_enc.rex(0, r, x, b));
            try buf.appendSlice(allocator, &[_]u8{ 0x0F, 0x10 });
        },
    }
    try x64EmitSibTail(buf, allocator, dst, base_reg, index, scale);
}

fn x64EmitStoreSib(buf: *std.ArrayList(u8), allocator: Allocator, base_reg: u4, index: u4, scale: u2, src: u4, kind: MachIR.MemKind) Allocator.Error!void {
    const r: u1 = @truncate(src >> 3);
    const x: u1 = @truncate(index >> 3);
    const b: u1 = @truncate(base_reg >> 3);
    switch (kind) {
        .u8, .i8 => {
            if (src >= 4 or x != 0 or b != 0) try buf.append(allocator, x64_enc.rex(0, r, x, b));
            try buf.append(allocator, 0x88);
        },
        .u16, .i16 => {
            try buf.append(allocator, 0x66);
            if (r != 0 or x != 0 or b != 0) try buf.append(allocator, x64_enc.rex(0, r, x, b));
            try buf.append(allocator, 0x89);
        },
        .u32, .i32 => {
            if (r != 0 or x != 0 or b != 0) try buf.append(allocator, x64_enc.rex(0, r, x, b));
            try buf.append(allocator, 0x89);
        },
        .u64 => {
            try buf.appendSlice(allocator, &[_]u8{ x64_enc.rex(1, r, x, b), 0x89 });
        },
        .f32 => {
            try buf.append(allocator, 0xF3);
            if (r != 0 or x != 0 or b != 0) try buf.append(allocator, x64_enc.rex(0, r, x, b));
            try buf.appendSlice(allocator, &[_]u8{ 0x0F, 0x11 });
        },
        .f64 => {
            try buf.append(allocator, 0xF2);
            if (r != 0 or x != 0 or b != 0) try buf.append(allocator, x64_enc.rex(0, r, x, b));
            try buf.appendSlice(allocator, &[_]u8{ 0x0F, 0x11 });
        },
    }
    try x64EmitSibTail(buf, allocator, src, base_reg, index, scale);
}

fn x64CondCode(cond: MachIR.CondKind) u4 {
    return switch (cond) {
        .eq => 0x4,
        .ne => 0x5,
        .lt_u => 0x2,
        .ge_u => 0x3,
        .le_u => 0x6,
        .gt_u => 0x7,
        .lt_s => 0xC,
        .ge_s => 0xD,
        .le_s => 0xE,
        .gt_s => 0xF,
    };
}

fn x64EmitParallelMoves(
    buf: *std.ArrayList(u8),
    allocator: Allocator,
    src_regs_in: []const u4,
    dst_regs_in: []const u4,
    scratch: u4,
) Allocator.Error!void {
    std.debug.assert(src_regs_in.len == dst_regs_in.len and src_regs_in.len <= 8);
    var srcs: [8]u4 = @splat(0);
    var dsts: [8]u4 = @splat(0);
    var count: usize = 0;
    for (src_regs_in, dst_regs_in) |s, d| {
        if (s != d) {
            srcs[count] = s;
            dsts[count] = d;
            count += 1;
        }
    }
    var done: [8]bool = @splat(false);
    var remaining = count;
    while (remaining > 0) {
        var progressed = false;
        for (0..count) |i| {
            if (done[i]) continue;
            var dst_is_needed = false;
            for (0..count) |j| {
                if (!done[j] and j != i and srcs[j] == dsts[i]) {
                    dst_is_needed = true;
                    break;
                }
            }
            if (!dst_is_needed) {
                try x64Push(buf, allocator, x64_enc.movRR(dsts[i], srcs[i]));
                done[i] = true;
                remaining -= 1;
                progressed = true;
                break;
            }
        }
        if (!progressed) {
            for (0..count) |i| {
                if (!done[i]) {
                    try x64Push(buf, allocator, x64_enc.movRR(scratch, srcs[i]));
                    const old_src = srcs[i];
                    for (0..count) |j| {
                        if (!done[j] and srcs[j] == old_src) srcs[j] = scratch;
                    }
                    break;
                }
            }
        }
    }
}

fn x64EmitParallelFpMoves(
    buf: *std.ArrayList(u8),
    allocator: Allocator,
    src_regs_in: []const u4,
    dst_regs_in: []const u4,
    fscratch: u4,
) Allocator.Error!void {
    std.debug.assert(src_regs_in.len == dst_regs_in.len and src_regs_in.len <= 8);
    var srcs: [8]u4 = @splat(0);
    var dsts: [8]u4 = @splat(0);
    var count: usize = 0;
    for (src_regs_in, dst_regs_in) |s, d| {
        if (s != d) {
            srcs[count] = s;
            dsts[count] = d;
            count += 1;
        }
    }
    var done: [8]bool = @splat(false);
    var remaining = count;
    while (remaining > 0) {
        var progressed = false;
        for (0..count) |i| {
            if (done[i]) continue;
            var dst_is_needed = false;
            for (0..count) |j| {
                if (!done[j] and j != i and srcs[j] == dsts[i]) {
                    dst_is_needed = true;
                    break;
                }
            }
            if (!dst_is_needed) {
                try x64Push(buf, allocator, x64_enc.movsdRR(dsts[i], srcs[i]));
                done[i] = true;
                remaining -= 1;
                progressed = true;
                break;
            }
        }
        if (!progressed) {
            for (0..count) |i| {
                if (!done[i]) {
                    try x64Push(buf, allocator, x64_enc.movsdRR(fscratch, srcs[i]));
                    const old_src = srcs[i];
                    for (0..count) |j| {
                        if (!done[j] and srcs[j] == old_src) srcs[j] = fscratch;
                    }
                    break;
                }
            }
        }
    }
}

fn x64EmitSubRspProbed(buf: *std.ArrayList(u8), allocator: Allocator, bytes: u32, scratch: u4) Allocator.Error!void {
    if (bytes == 0) return;
    if (bytes < 4096) {
        try x64Push(buf, allocator, x64_enc.subImm32(4, @intCast(bytes)));
        return;
    }
    // Compact page-probing loop (fixed <= 48B size for any frame up to 2GB so
    // Windows COFF `UNWIND_INFO.SizeOfProlog` always fits in `u8`).
    try x64Push(buf, allocator, x64_enc.movImm64(scratch, bytes));
    const loop_start = buf.items.len;
    try x64Push(buf, allocator, x64_enc.subImm32(4, 4096));
    try x64Push(buf, allocator, x64_enc.storeDisp32(4, 0, scratch));
    try x64Push(buf, allocator, x64_enc.subImm32(scratch, 4096));
    try x64Push(buf, allocator, x64_enc.cmpImm32(scratch, 4096));
    const after_ja = buf.items.len + 6;
    const rel: i32 = @intCast(@as(i64, @intCast(loop_start)) - @as(i64, @intCast(after_ja)));
    try x64Push(buf, allocator, x64_enc.jccRel32(0x7, rel)); // JA .loop
    try x64Push(buf, allocator, x64_enc.subRR(4, scratch));
    try x64Push(buf, allocator, x64_enc.storeDisp32(4, 0, scratch));
}

fn emitX86_64(
    allocator: Allocator,
    isa: MachIR.NativeIsa,
    func: *const MachIR.Func,
    block_order: []const MachIR.BlockId,
    plan: *const RegAlloc.Plan,
    emit_trap_stubs: bool,
    extra_frame: bool,
    has_simd: bool,
    is_baseline_v1: bool,
    out_prologue_size: *u32,
    out_stack_alloc: *u32,
    call_patches: *std.ArrayList(CallPatch),
    rc_helper_patches: *std.ArrayList(RcHelperPatch),
    builtin_call_patches: *std.ArrayList(BuiltinCallPatch),
    runtime_call_patches: *std.ArrayList(RuntimeCallPatch),
    addr_patches: *std.ArrayList(AddrPatch),
    trap_stubs: *std.ArrayList(TrapStub),
) EmitError![]u8 {
    @setEvalBranchQuota(20_000);
    const is_windows = (isa == .x86_64_windows);
    const abi = InternalAbi.abiSpec(isa, func.calling_conv);
    const scratch: u4 = @intCast(abi.scratch_regs[0]); // R11
    const fp_sc0: u4 = @intCast(abi.fp_scratch_regs[0]); // XMM14 (SysV) or XMM4 (Win64)
    const fp_sc1: u4 = @intCast(abi.fp_scratch_regs[1]); // XMM15 (SysV) or XMM5 (Win64)
    const shadow_space: i32 = if (is_windows) 32 else 0;
    const incoming_arg_base: i32 = 16 + shadow_space;

    var buf: std.ArrayList(u8) = .empty;
    errdefer buf.deinit(allocator);
    var fixups: std.ArrayList(X64Fixup) = .empty;
    defer fixups.deinit(allocator);
    var jt_fixups: std.ArrayList(X64JumpTableFixup) = .empty;
    defer jt_fixups.deinit(allocator);
    const block_offsets = try allocator.alloc(usize, func.blocks.items.len);
    defer allocator.free(block_offsets);
    @memset(block_offsets, 0);

    var has_jump_table = false;
    var has_trap = false;
    for (block_order) |bid| {
        const term = func.blocks.items[bid.index()].term;
        if (term == .jump_table) has_jump_table = true;
        if (term == .trap) has_trap = true;
    }

    var saved: [8]u4 = undefined;
    var saved_count: usize = 0;
    for (abi.callee_saved_regs) |r| {
        if ((plan.callee_saved_used_mask & (@as(u32, 1) << @intCast(r))) != 0) {
            saved[saved_count] = @intCast(r);
            saved_count += 1;
        }
    }
    var fp_saved: [16]u4 = undefined;
    var fp_saved_count: usize = 0;
    for (abi.fp_callee_saved_regs) |r| {
        if ((plan.fp_callee_saved_used_mask & (@as(u32, 1) << @intCast(r))) != 0) {
            fp_saved[fp_saved_count] = @intCast(r);
            fp_saved_count += 1;
        }
    }
    const needs_frame = (saved_count > 0) or (fp_saved_count > 0) or (plan.spill_slot_count > 0) or (plan.vec_spill_slot_count > 0) or (plan.call_points.len > 0) or (func.local_stack_bytes > 0) or extra_frame or has_simd or has_jump_table or (is_windows and emit_trap_stubs and has_trap);
    // On entry RSP is 8 mod 16; `push rbp` aligns RSP to 0 mod 16.
    // Layout below RBP (descending): saved GPRs -> scalar spills -> 16B-aligned callee-saved XMMs (Win64) ->
    // 16B-aligned vec spills -> SIMD scratch -> jt scratch -> local aggregate slots -> 32B outgoing shadow space (Win64).
    const raw_spill_bytes: u32 = @intCast(saved_count * 8 + plan.spill_slot_count * 8);
    const fp_save_base: u32 = if (fp_saved_count > 0 or plan.vec_spill_slot_count > 0 or has_simd) (raw_spill_bytes + 15) & ~@as(u32, 15) else raw_spill_bytes;
    const fp_save_bytes: u32 = @intCast(fp_saved_count * 16);
    const vec_spill_end: u32 = fp_save_base + fp_save_bytes;
    const vec_spill_bytes: u32 = plan.vec_spill_slot_count * 16;
    const simd_scratch_bytes: u32 = if (has_simd) SimdEmit.simd_frame_scratch_bytes else 0;
    const simd_scratch_top: u32 = vec_spill_end + vec_spill_bytes;
    const jt_scratch_bytes: u32 = if (has_jump_table) 8 else 0;
    const jt_scratch_end: u32 = simd_scratch_top + simd_scratch_bytes + jt_scratch_bytes;
    // Pre-allocate 32B outgoing shadow space at `[RSP..RSP+32)` on Windows x64 whenever
    // this proc contains any call so <=4-arg calls need zero per-call `sub/add rsp, 32`.
    const outgoing_shadow_bytes: u32 = if (is_windows and plan.call_points.len > 0) 32 else 0;
    const total_below_rbp: u32 = jt_scratch_end + func.local_stack_bytes + outgoing_shadow_bytes;
    const aligned_below_rbp: u32 = (total_below_rbp + 15) & ~@as(u32, 15);
    const spill_sub_bytes: i32 = @intCast(aligned_below_rbp - @as(u32, @intCast(saved_count * 8)));
    const local_base_disp: i32 = -@as(i32, @intCast(aligned_below_rbp - outgoing_shadow_bytes));
    const simd_scratch_disp: i32 = -@as(i32, @intCast(simd_scratch_top + simd_scratch_bytes));
    const jt_scratch_disp: i32 = -@as(i32, @intCast(jt_scratch_end));

    if (needs_frame) {
        try x64Push(&buf, allocator, x64_enc.pushReg(5)); // push rbp
        try x64Push(&buf, allocator, x64_enc.movRR(5, 4)); // mov rbp, rsp
        if (is_windows) {
            // Microsoft x64 SEH-compliant prologue: allocate full frame BEFORE saving non-volatile
            // registers (zero red-zone writes) so `coff.zig`'s `.xdata` matches byte-for-byte.
            if (aligned_below_rbp > 0) {
                try x64EmitSubRspProbed(&buf, allocator, aligned_below_rbp, scratch);
            }
            out_prologue_size.* = @intCast(buf.items.len);
            out_stack_alloc.* = aligned_below_rbp;
            for (saved[0..saved_count], 0..) |r, idx| {
                try x64Push(&buf, allocator, x64_enc.storeDisp32(5, -@as(i32, @intCast((idx + 1) * 8)), r));
            }
            for (fp_saved[0..fp_saved_count], 0..) |xr, idx| {
                const x_disp: i32 = -@as(i32, @intCast(fp_save_base + (idx + 1) * 16));
                try SimdEmit.x64VStore(&buf, allocator, 5, x_disp, xr);
            }
        } else {
            for (saved[0..saved_count]) |r| try x64Push(&buf, allocator, x64_enc.pushReg(r));
            if (spill_sub_bytes > 0) {
                try x64EmitSubRspProbed(&buf, allocator, @intCast(spill_sub_bytes), scratch);
            }
            out_prologue_size.* = 0;
            out_stack_alloc.* = 0;
        }
    } else {
        out_prologue_size.* = 0;
        out_stack_alloc.* = 0;
    }

    const spillDisp = struct {
        fn of(saved_cnt: usize, slot: u32) i32 {
            return -@as(i32, @intCast((saved_cnt + slot + 1) * 8));
        }
    }.of;

    // Move incoming ABI parameters safely: spill spilled params FIRST, then parallel moves.
    {
        var g_srcs: [8]u4 = @splat(0);
        var g_dsts: [8]u4 = @splat(0);
        var g_cnt: usize = 0;
        var f_srcs: [8]u4 = @splat(0);
        var f_dsts: [8]u4 = @splat(0);
        var f_cnt: usize = 0;

        switch (func.calling_conv) {
            .c_abi => {
                var gpr_i: usize = 0;
                var fpr_i: usize = 0;
                for (func.params.items, 0..) |p_vr, pi| {
                    switch (func.vregClass(p_vr)) {
                        .gpr => {
                            const idx = if (is_windows) pi else gpr_i;
                            if (idx >= abi.arg_regs.len) break;
                            const src: u4 = @intCast(abi.arg_regs[idx]);
                            gpr_i += 1;
                            switch (plan.locationOf(p_vr)) {
                                .spill => |slot| try x64Push(&buf, allocator, x64_enc.storeDisp32(5, spillDisp(saved_count, slot), src)),
                                .reg => |d| {
                                    g_srcs[g_cnt] = src;
                                    g_dsts[g_cnt] = @intCast(d);
                                    g_cnt += 1;
                                },
                                .freg, .vreg, .vspill, .unassigned => {},
                            }
                        },
                        .fpr => {
                            const idx = if (is_windows) pi else fpr_i;
                            if (idx >= abi.fp_arg_regs.len) break;
                            const src_fr: u4 = @intCast(abi.fp_arg_regs[idx]);
                            fpr_i += 1;
                            switch (plan.locationOf(p_vr)) {
                                .spill => |slot| try x64Push(&buf, allocator, x64_enc.movsdStoreDisp32(5, spillDisp(saved_count, slot), src_fr)),
                                .freg => |d| {
                                    f_srcs[f_cnt] = src_fr;
                                    f_dsts[f_cnt] = @intCast(d);
                                    f_cnt += 1;
                                },
                                .reg, .vreg, .vspill, .unassigned => {},
                            }
                        },
                        .vec128 => unreachable, // vector params arrive in GPR pairs or by pointer
                    }
                }
                try x64EmitParallelMoves(&buf, allocator, g_srcs[0..g_cnt], g_dsts[0..g_cnt], scratch);
                try x64EmitParallelFpMoves(&buf, allocator, f_srcs[0..f_cnt], f_dsts[0..f_cnt], fp_sc0);
            },
            .roc_internal => {
                for (func.params.items, 0..) |p_vr, pi| {
                    if (pi >= abi.arg_regs.len) break;
                    const src: u4 = @intCast(abi.arg_regs[pi]);
                    switch (plan.locationOf(p_vr)) {
                        .spill => |slot| try x64Push(&buf, allocator, x64_enc.storeDisp32(5, spillDisp(saved_count, slot), src)),
                        .freg => |d_fr| try x64Push(&buf, allocator, x64_enc.movqGprToXmm(@intCast(d_fr), src)),
                        .reg => |d| {
                            g_srcs[g_cnt] = src;
                            g_dsts[g_cnt] = @intCast(d);
                            g_cnt += 1;
                        },
                        .vreg, .vspill, .unassigned => {},
                    }
                }
                try x64EmitParallelMoves(&buf, allocator, g_srcs[0..g_cnt], g_dsts[0..g_cnt], scratch);
            },
        }
    }

    const getReg = struct {
        fn load(b: *std.ArrayList(u8), alloc: Allocator, p: *const RegAlloc.Plan, vr: MachIR.VReg, sc: u4, saved_cnt: usize) Allocator.Error!u4 {
            return switch (p.locationOf(vr)) {
                .reg => |r| @intCast(r),
                .spill => |slot| {
                    try x64Push(b, alloc, x64_enc.loadDisp32(sc, 5, -@as(i32, @intCast((saved_cnt + slot + 1) * 8))));
                    return sc;
                },
                .freg, .vreg, .vspill, .unassigned => sc,
            };
        }
        fn dstReg(p: *const RegAlloc.Plan, vr: MachIR.VReg, sc: u4) u4 {
            return switch (p.locationOf(vr)) {
                .reg => |r| @intCast(r),
                .spill, .freg, .vreg, .vspill, .unassigned => sc,
            };
        }
        fn commit(b: *std.ArrayList(u8), alloc: Allocator, p: *const RegAlloc.Plan, vr: MachIR.VReg, reg: u4, saved_cnt: usize) Allocator.Error!void {
            switch (p.locationOf(vr)) {
                .spill => |slot| try x64Push(b, alloc, x64_enc.storeDisp32(5, -@as(i32, @intCast((saved_cnt + slot + 1) * 8)), reg)),
                .reg, .freg, .vreg, .vspill, .unassigned => {},
            }
        }
    };

    const getFReg = struct {
        fn load(b: *std.ArrayList(u8), alloc: Allocator, p: *const RegAlloc.Plan, vr: MachIR.VReg, fsc: u4, saved_cnt: usize) Allocator.Error!u4 {
            return switch (p.locationOf(vr)) {
                .freg => |r| @intCast(r),
                .spill => |slot| {
                    try x64Push(b, alloc, x64_enc.movsdLoadDisp32(fsc, 5, -@as(i32, @intCast((saved_cnt + slot + 1) * 8))));
                    return fsc;
                },
                .reg, .vreg, .vspill, .unassigned => fsc,
            };
        }
        fn dstReg(p: *const RegAlloc.Plan, vr: MachIR.VReg, fsc: u4) u4 {
            return switch (p.locationOf(vr)) {
                .freg => |r| @intCast(r),
                .spill, .reg, .vreg, .vspill, .unassigned => fsc,
            };
        }
        fn commit(b: *std.ArrayList(u8), alloc: Allocator, p: *const RegAlloc.Plan, vr: MachIR.VReg, freg: u4, saved_cnt: usize) Allocator.Error!void {
            switch (p.locationOf(vr)) {
                .spill => |slot| try x64Push(b, alloc, x64_enc.movsdStoreDisp32(5, -@as(i32, @intCast((saved_cnt + slot + 1) * 8)), freg)),
                .freg, .reg, .vreg, .vspill, .unassigned => {},
            }
        }
    };

    const getVec = struct {
        fn slotDisp(v_end: u32, slot: u32) i32 {
            return -@as(i32, @intCast(v_end + (slot + 1) * 16));
        }
        fn regBit(p: *const RegAlloc.Plan, vr: MachIR.VReg) u32 {
            return switch (p.locationOf(vr)) {
                .vreg, .freg => |r| @as(u32, 1) << @intCast(r),
                .reg, .spill, .vspill, .unassigned => 0,
            };
        }
        fn loadWithTemps(b: *std.ArrayList(u8), alloc: Allocator, p: *const RegAlloc.Plan, vr: MachIR.VReg, temps: *SimdEmit.X64TempVecs, v_end: u32) Allocator.Error!u4 {
            return switch (p.locationOf(vr)) {
                .vreg => |r| @intCast(r),
                .vspill => |slot| {
                    const tmp = try temps.alloc();
                    try SimdEmit.x64VLoad(b, alloc, tmp, 5, slotDisp(v_end, slot));
                    return tmp;
                },
                .reg, .freg, .spill, .unassigned => try temps.alloc(),
            };
        }
        fn dstWithTemps(p: *const RegAlloc.Plan, vr: MachIR.VReg, temps: *SimdEmit.X64TempVecs) Allocator.Error!u4 {
            return switch (p.locationOf(vr)) {
                .vreg => |r| @intCast(r),
                .reg, .freg, .spill, .vspill, .unassigned => try temps.alloc(),
            };
        }
        fn commit(b: *std.ArrayList(u8), alloc: Allocator, p: *const RegAlloc.Plan, vr: MachIR.VReg, vreg: u4, v_end: u32) Allocator.Error!void {
            switch (p.locationOf(vr)) {
                .vspill => |slot| try SimdEmit.x64VStore(b, alloc, 5, slotDisp(v_end, slot), vreg),
                .reg, .freg, .vreg, .spill, .unassigned => {},
            }
        }
    };

    const emitFpBin2 = struct {
        fn run(
            b: *std.ArrayList(u8),
            alloc: Allocator,
            p: *const RegAlloc.Plan,
            dst: MachIR.VReg,
            lhs: MachIR.VReg,
            rhs: MachIR.VReg,
            sc0: u4,
            sc1: u4,
            saved_cnt: usize,
            comptime opFn: anytype,
        ) Allocator.Error!void {
            const dr = getFReg.dstReg(p, dst, sc0);
            const lr = try getFReg.load(b, alloc, p, lhs, sc0, saved_cnt);
            const rr = try getFReg.load(b, alloc, p, rhs, sc1, saved_cnt);
            if (dr == rr and dr != lr) {
                try x64Push(b, alloc, x64_enc.movsdRR(sc1, rr));
                try x64Push(b, alloc, x64_enc.movsdRR(dr, lr));
                try x64Push(b, alloc, opFn(dr, sc1));
            } else {
                if (dr != lr) try x64Push(b, alloc, x64_enc.movsdRR(dr, lr));
                try x64Push(b, alloc, opFn(dr, rr));
            }
            try getFReg.commit(b, alloc, p, dst, dr, saved_cnt);
        }
    }.run;

    // Helper for 2-operand x86-64 ALU (`dr = lr op rr`) handling `dr == rr` hazard safely.
    const emitBin2 = struct {
        fn run(
            b: *std.ArrayList(u8),
            alloc: Allocator,
            p: *const RegAlloc.Plan,
            dst: MachIR.VReg,
            lhs: MachIR.VReg,
            rhs: MachIR.VReg,
            sc: u4,
            saved_cnt: usize,
            comptime opFn: anytype,
        ) Allocator.Error!void {
            const dr = getReg.dstReg(p, dst, sc);
            const lhs_loc = p.locationOf(lhs);
            const rhs_loc = p.locationOf(rhs);
            if (rhs_loc == .reg and @as(u4, @intCast(rhs_loc.reg)) == dr and !(lhs_loc == .reg and @as(u4, @intCast(lhs_loc.reg)) == dr)) {
                // `dr == rr` and `dr != lr`: stash `rr` in `sc`, move `lr` into `dr`, apply op.
                try x64Push(b, alloc, x64_enc.movRR(sc, dr));
                const lr = try getReg.load(b, alloc, p, lhs, dr, saved_cnt);
                if (dr != lr) try x64Push(b, alloc, x64_enc.movRR(dr, lr));
                try x64Push(b, alloc, opFn(dr, sc));
            } else if (lhs_loc == .spill and rhs_loc == .spill and dr == sc) {
                // Both spilled and dst spilled: load lhs into `sc`, borrow RAX for rhs via
                // PUSH/MOV/POP (all preserve RFLAGS across multi-word ADC/SBB chains!).
                try x64Push(b, alloc, x64_enc.loadDisp32(sc, 5, -@as(i32, @intCast((saved_cnt + lhs_loc.spill + 1) * 8))));
                try x64Push(b, alloc, x64_enc.pushReg(0));
                try x64Push(b, alloc, x64_enc.loadDisp32(0, 5, -@as(i32, @intCast((saved_cnt + rhs_loc.spill + 1) * 8))));
                try x64Push(b, alloc, opFn(sc, 0));
                try x64Push(b, alloc, x64_enc.popReg(0));
            } else {
                const lr = try getReg.load(b, alloc, p, lhs, dr, saved_cnt);
                if (dr != lr) try x64Push(b, alloc, x64_enc.movRR(dr, lr));
                const rr = try getReg.load(b, alloc, p, rhs, sc, saved_cnt);
                try x64Push(b, alloc, opFn(dr, rr));
            }
            try getReg.commit(b, alloc, p, dst, dr, saved_cnt);
        }
    }.run;

    for (block_order, 0..) |bid, order_idx| {
        block_offsets[bid.index()] = buf.items.len;
        const blk = &func.blocks.items[bid.index()];
        const next_bid: ?MachIR.BlockId = if (order_idx + 1 < block_order.len) block_order[order_idx + 1] else null;

        for (blk.insts.items) |inst| {
            switch (inst) {
                .const_i64 => |i| {
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    try x64Push(&buf, allocator, x64_enc.movImm64(dr, @bitCast(i.value)));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .const_f64 => |i| {
                    const dfr = getFReg.dstReg(plan, i.dst, fp_sc0);
                    try x64Push(&buf, allocator, x64_enc.movImm64(scratch, i.bits));
                    try x64Push(&buf, allocator, x64_enc.movqGprToXmm(dfr, scratch));
                    try getFReg.commit(&buf, allocator, plan, i.dst, dfr, saved_count);
                },
                .const_f32 => |i| {
                    const dfr = getFReg.dstReg(plan, i.dst, fp_sc0);
                    try x64Push(&buf, allocator, x64_enc.movImm64(scratch, @as(u64, i.bits)));
                    try x64Push(&buf, allocator, x64_enc.movqGprToXmm(dfr, scratch));
                    try getFReg.commit(&buf, allocator, plan, i.dst, dfr, saved_count);
                },
                .mov => |i| {
                    if (i.dst == i.src or std.meta.eql(plan.locations[i.dst.index()], plan.locations[i.src.index()])) continue;
                    const sr = try getReg.load(&buf, allocator, plan, i.src, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (dr != sr) try x64Push(&buf, allocator, x64_enc.movRR(dr, sr));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .fmov => |i| {
                    const sfr = try getFReg.load(&buf, allocator, plan, i.src, fp_sc0, saved_count);
                    const dfr = getFReg.dstReg(plan, i.dst, fp_sc0);
                    if (dfr != sfr) try x64Push(&buf, allocator, x64_enc.movsdRR(dfr, sfr));
                    try getFReg.commit(&buf, allocator, plan, i.dst, dfr, saved_count);
                },
                .add_wrap => |i| try emitBin2(&buf, allocator, plan, i.dst, i.lhs, i.rhs, scratch, saved_count, x64_enc.addRR),
                .add_wrap32 => |i| {
                    try emitBin2(&buf, allocator, plan, i.dst, i.lhs, i.rhs, scratch, saved_count, x64_enc.addRR);
                    const dr = try getReg.load(&buf, allocator, plan, i.dst, scratch, saved_count);
                    try x64Push(&buf, allocator, x64_enc.mov32RR(dr, dr));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .sub_wrap => |i| try emitBin2(&buf, allocator, plan, i.dst, i.lhs, i.rhs, scratch, saved_count, x64_enc.subRR),
                .mul_wrap => |i| try emitBin2(&buf, allocator, plan, i.dst, i.lhs, i.rhs, scratch, saved_count, x64_enc.imulRR),
                .umulh => |i| {
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (dr != 0) try x64Push(&buf, allocator, x64_enc.pushReg(0));
                    if (dr != 2) try x64Push(&buf, allocator, x64_enc.pushReg(2));
                    var rr = try getReg.load(&buf, allocator, plan, i.rhs, scratch, saved_count);
                    if (rr == 0) {
                        try x64Push(&buf, allocator, x64_enc.movRR(scratch, 0));
                        rr = scratch;
                    }
                    const lr = try getReg.load(&buf, allocator, plan, i.lhs, 0, saved_count);
                    if (lr != 0) try x64Push(&buf, allocator, x64_enc.movRR(0, lr));
                    try x64Push(&buf, allocator, x64_enc.mulR(rr));
                    if (dr != 2) try x64Push(&buf, allocator, x64_enc.movRR(dr, 2));
                    if (dr != 2) try x64Push(&buf, allocator, x64_enc.popReg(2));
                    if (dr != 0) try x64Push(&buf, allocator, x64_enc.popReg(0));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .smulh => |i| {
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (dr != 0) try x64Push(&buf, allocator, x64_enc.pushReg(0));
                    if (dr != 2) try x64Push(&buf, allocator, x64_enc.pushReg(2));
                    var rr = try getReg.load(&buf, allocator, plan, i.rhs, scratch, saved_count);
                    if (rr == 0) {
                        try x64Push(&buf, allocator, x64_enc.movRR(scratch, 0));
                        rr = scratch;
                    }
                    const lr = try getReg.load(&buf, allocator, plan, i.lhs, 0, saved_count);
                    if (lr != 0) try x64Push(&buf, allocator, x64_enc.movRR(0, lr));
                    try x64Push(&buf, allocator, x64_enc.imulR(rr));
                    if (dr != 2) try x64Push(&buf, allocator, x64_enc.movRR(dr, 2));
                    if (dr != 2) try x64Push(&buf, allocator, x64_enc.popReg(2));
                    if (dr != 0) try x64Push(&buf, allocator, x64_enc.popReg(0));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .add_imm => |i| {
                    const lr = try getReg.load(&buf, allocator, plan, i.lhs, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (dr != lr) try x64Push(&buf, allocator, x64_enc.movRR(dr, lr));
                    try x64Push(&buf, allocator, x64_enc.addImm32(dr, @as(i32, i.imm)));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .sub_imm => |i| {
                    const lr = try getReg.load(&buf, allocator, plan, i.lhs, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (dr != lr) try x64Push(&buf, allocator, x64_enc.movRR(dr, lr));
                    try x64Push(&buf, allocator, x64_enc.subImm32(dr, @as(i32, i.imm)));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .add_shl_imm, .sub_shl_imm => |i| {
                    const is_sub = inst == .sub_shl_imm;
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (!is_sub and i.shift <= 3 and plan.locationOf(i.lhs) == .reg and plan.locationOf(i.rhs) == .reg) {
                        const lr: u4 = @intCast(plan.locationOf(i.lhs).reg);
                        const rr: u4 = @intCast(plan.locationOf(i.rhs).reg);
                        try x64EmitLeaScaled(&buf, allocator, dr, lr, rr, @intCast(i.shift));
                        try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                    } else {
                        const rr = try getReg.load(&buf, allocator, plan, i.rhs, scratch, saved_count);
                        if (rr != scratch) try x64Push(&buf, allocator, x64_enc.movRR(scratch, rr));
                        if (i.shift > 0) try x64Push(&buf, allocator, x64_enc.shlImm(scratch, i.shift));
                        if (is_sub) try x64Push(&buf, allocator, x64_enc.negR(scratch));
                        switch (plan.locationOf(i.lhs)) {
                            .reg => |lr_raw| try x64Push(&buf, allocator, x64_enc.addRR(scratch, @intCast(lr_raw))),
                            .spill => |slot| {
                                try x64Push(&buf, allocator, x64_enc.pushReg(0));
                                try x64Push(&buf, allocator, x64_enc.loadDisp32(0, 5, spillDisp(saved_count, slot)));
                                try x64Push(&buf, allocator, x64_enc.addRR(scratch, 0));
                                try x64Push(&buf, allocator, x64_enc.popReg(0));
                            },
                            .freg, .vreg, .vspill, .unassigned => {},
                        }
                        if (dr != scratch) try x64Push(&buf, allocator, x64_enc.movRR(dr, scratch));
                        try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                    }
                },
                .cmp_trap => |i| {
                    const lhs_spilled = plan.locationOf(i.lhs) == .spill;
                    const rhs_spilled = plan.locationOf(i.rhs) == .spill;
                    if (lhs_spilled and rhs_spilled) {
                        const lr = try getReg.load(&buf, allocator, plan, i.lhs, scratch, saved_count);
                        try x64Push(&buf, allocator, x64_enc.pushReg(0));
                        const rr = try getReg.load(&buf, allocator, plan, i.rhs, 0, saved_count);
                        try x64Push(&buf, allocator, x64_enc.cmpRR(lr, rr));
                        try x64Push(&buf, allocator, x64_enc.popReg(0)); // pop does not modify RFLAGS
                    } else {
                        const lr = try getReg.load(&buf, allocator, plan, i.lhs, scratch, saved_count);
                        const rr = try getReg.load(&buf, allocator, plan, i.rhs, scratch, saved_count);
                        try x64Push(&buf, allocator, x64_enc.cmpRR(lr, rr));
                    }
                    try x64Push(&buf, allocator, x64_enc.jccRel32(x64CondCode(i.cond), 0));
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = i.trap_block });
                },
                .sadd_trap, .uadd_trap => |i| {
                    try emitBin2(&buf, allocator, plan, i.dst, i.lhs, i.rhs, scratch, saved_count, x64_enc.addRR);
                    const cc: u4 = if (inst == .sadd_trap) 0x0 else 0x2; // JO or JC
                    try x64Push(&buf, allocator, x64_enc.jccRel32(cc, 0));
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = i.trap_block });
                },
                .ssub_trap, .usub_trap => |i| {
                    try emitBin2(&buf, allocator, plan, i.dst, i.lhs, i.rhs, scratch, saved_count, x64_enc.subRR);
                    const cc: u4 = if (inst == .ssub_trap) 0x0 else 0x2; // JO or JB
                    try x64Push(&buf, allocator, x64_enc.jccRel32(cc, 0));
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = i.trap_block });
                },
                .sadd_trap_imm, .uadd_trap_imm => |i| {
                    const lr = try getReg.load(&buf, allocator, plan, i.lhs, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (dr != lr) try x64Push(&buf, allocator, x64_enc.movRR(dr, lr));
                    try x64Push(&buf, allocator, x64_enc.addImm32(dr, @as(i32, i.imm)));
                    const cc: u4 = if (inst == .sadd_trap_imm) 0x0 else 0x2;
                    try x64Push(&buf, allocator, x64_enc.jccRel32(cc, 0));
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = i.trap_block });
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .ssub_trap_imm, .usub_trap_imm => |i| {
                    const lr = try getReg.load(&buf, allocator, plan, i.lhs, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (dr != lr) try x64Push(&buf, allocator, x64_enc.movRR(dr, lr));
                    try x64Push(&buf, allocator, x64_enc.subImm32(dr, @as(i32, i.imm)));
                    const cc: u4 = if (inst == .ssub_trap_imm) 0x0 else 0x2;
                    try x64Push(&buf, allocator, x64_enc.jccRel32(cc, 0));
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = i.trap_block });
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .smul_trap => |i| {
                    try emitBin2(&buf, allocator, plan, i.dst, i.lhs, i.rhs, scratch, saved_count, x64_enc.imulRR);
                    try x64Push(&buf, allocator, x64_enc.jccRel32(0x0, 0)); // JO
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = i.trap_block });
                },
                .umul_trap => |i| {
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    // Preserve RAX/RDX if not overwritten by `dr`.
                    if (dr != 0) try x64Push(&buf, allocator, x64_enc.pushReg(0));
                    if (dr != 2) try x64Push(&buf, allocator, x64_enc.pushReg(2));
                    const rr = try getReg.load(&buf, allocator, plan, i.rhs, scratch, saved_count);
                    const lr = try getReg.load(&buf, allocator, plan, i.lhs, 0, saved_count);
                    if (lr != 0) try x64Push(&buf, allocator, x64_enc.movRR(0, lr));
                    try x64Push(&buf, allocator, x64_enc.mulR(rr));
                    if (dr != 0) try x64Push(&buf, allocator, x64_enc.movRR(dr, 0));
                    if (dr != 2) try x64Push(&buf, allocator, x64_enc.popReg(2));
                    if (dr != 0) try x64Push(&buf, allocator, x64_enc.popReg(0));
                    try x64Push(&buf, allocator, x64_enc.jccRel32(0x0, 0)); // JO (pop does not alter OF)
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = i.trap_block });
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .udiv_unchecked, .urem_unchecked => |i| {
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (dr != 0) try x64Push(&buf, allocator, x64_enc.pushReg(0));
                    if (dr != 2) try x64Push(&buf, allocator, x64_enc.pushReg(2));
                    const rr = try getReg.load(&buf, allocator, plan, i.rhs, scratch, saved_count);
                    if (rr != scratch) try x64Push(&buf, allocator, x64_enc.movRR(scratch, rr));
                    const lr = try getReg.load(&buf, allocator, plan, i.lhs, 0, saved_count);
                    if (lr != 0) try x64Push(&buf, allocator, x64_enc.movRR(0, lr));
                    try x64Push(&buf, allocator, x64_enc.xorRR(2, 2)); // RDX = 0
                    try x64Push(&buf, allocator, x64_enc.divR(scratch));
                    const res_reg: u4 = if (inst == .udiv_unchecked) 0 else 2;
                    if (dr != res_reg) try x64Push(&buf, allocator, x64_enc.movRR(dr, res_reg));
                    if (dr != 2) try x64Push(&buf, allocator, x64_enc.popReg(2));
                    if (dr != 0) try x64Push(&buf, allocator, x64_enc.popReg(0));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .udiv_trap, .urem_trap => |i| {
                    const rr0 = try getReg.load(&buf, allocator, plan, i.rhs, scratch, saved_count);
                    try x64Push(&buf, allocator, x64_enc.andRR(rr0, rr0));
                    try x64Push(&buf, allocator, x64_enc.jccRel32(0x4, 0)); // JE zero_trap (RSP 16B-aligned)
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = i.trap_block });
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (dr != 0) try x64Push(&buf, allocator, x64_enc.pushReg(0));
                    if (dr != 2) try x64Push(&buf, allocator, x64_enc.pushReg(2));
                    const rr = try getReg.load(&buf, allocator, plan, i.rhs, scratch, saved_count);
                    if (rr != scratch) try x64Push(&buf, allocator, x64_enc.movRR(scratch, rr));
                    const lr = try getReg.load(&buf, allocator, plan, i.lhs, 0, saved_count);
                    if (lr != 0) try x64Push(&buf, allocator, x64_enc.movRR(0, lr));
                    try x64Push(&buf, allocator, x64_enc.xorRR(2, 2)); // RDX = 0
                    try x64Push(&buf, allocator, x64_enc.divR(scratch));
                    const res_reg: u4 = if (inst == .udiv_trap) 0 else 2;
                    if (dr != res_reg) try x64Push(&buf, allocator, x64_enc.movRR(dr, res_reg));
                    if (dr != 2) try x64Push(&buf, allocator, x64_enc.popReg(2));
                    if (dr != 0) try x64Push(&buf, allocator, x64_enc.popReg(0));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .sdiv_trap => |i| {
                    const rr0 = try getReg.load(&buf, allocator, plan, i.rhs, scratch, saved_count);
                    try x64Push(&buf, allocator, x64_enc.andRR(rr0, rr0));
                    try x64Push(&buf, allocator, x64_enc.jccRel32(0x4, 0)); // JE zero_trap
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = i.zero_trap });
                    // Check `rhs == -1 && lhs == minInt(i64)` before pushing RAX/RDX.
                    try x64Push(&buf, allocator, x64_enc.cmpImm32(rr0, -1));
                    try x64Push(&buf, allocator, x64_enc.jccRel32(0x5, 0)); // JNE .do_idiv
                    const jne_patch = buf.items.len - 4;
                    const jne_next_ip = buf.items.len;
                    const lr0 = try getReg.load(&buf, allocator, plan, i.lhs, scratch, saved_count);
                    if (lr0 != scratch) try x64Push(&buf, allocator, x64_enc.movRR(scratch, lr0));
                    try x64Push(&buf, allocator, x64_enc.negR(scratch)); // OF=1 iff lhs == minInt(i64)
                    try x64Push(&buf, allocator, x64_enc.jccRel32(0x0, 0)); // JO overflow_trap
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = i.overflow_trap });
                    const jne_rel: i32 = @intCast(@as(i64, @intCast(buf.items.len)) - @as(i64, @intCast(jne_next_ip)));
                    const jne_raw: [4]u8 = @bitCast(jne_rel);
                    @memcpy(buf.items[jne_patch .. jne_patch + 4], &jne_raw);

                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (dr != 0) try x64Push(&buf, allocator, x64_enc.pushReg(0));
                    if (dr != 2) try x64Push(&buf, allocator, x64_enc.pushReg(2));
                    const rr = try getReg.load(&buf, allocator, plan, i.rhs, scratch, saved_count);
                    if (rr != scratch) try x64Push(&buf, allocator, x64_enc.movRR(scratch, rr));
                    const lr = try getReg.load(&buf, allocator, plan, i.lhs, 0, saved_count);
                    if (lr != 0) try x64Push(&buf, allocator, x64_enc.movRR(0, lr));
                    try x64Push(&buf, allocator, x64_enc.cqo());
                    try x64Push(&buf, allocator, x64_enc.idivR(scratch));
                    if (dr != 0) try x64Push(&buf, allocator, x64_enc.movRR(dr, 0));
                    if (dr != 2) try x64Push(&buf, allocator, x64_enc.popReg(2));
                    if (dr != 0) try x64Push(&buf, allocator, x64_enc.popReg(0));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .srem_trap => |i| {
                    const rr0 = try getReg.load(&buf, allocator, plan, i.rhs, scratch, saved_count);
                    try x64Push(&buf, allocator, x64_enc.andRR(rr0, rr0));
                    try x64Push(&buf, allocator, x64_enc.jccRel32(0x4, 0)); // JE zero_trap
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = i.trap_block });
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    // For any signed 64-bit x, `x % -1 == 0` (avoids x86-64 IDIV #DE on `minInt % -1`).
                    try x64Push(&buf, allocator, x64_enc.cmpImm32(rr0, -1));
                    try x64Push(&buf, allocator, x64_enc.jccRel32(0x5, 0)); // JNE .do_idiv
                    const jne_patch = buf.items.len - 4;
                    const jne_next_ip = buf.items.len;
                    try x64Push(&buf, allocator, x64_enc.xorRR(dr, dr));
                    try x64Push(&buf, allocator, x64_enc.jmpRel32(0)); // JMP .done
                    const jmp_patch = buf.items.len - 4;
                    const jmp_next_ip = buf.items.len;
                    const jne_rel: i32 = @intCast(@as(i64, @intCast(buf.items.len)) - @as(i64, @intCast(jne_next_ip)));
                    const jne_raw: [4]u8 = @bitCast(jne_rel);
                    @memcpy(buf.items[jne_patch .. jne_patch + 4], &jne_raw);

                    if (dr != 0) try x64Push(&buf, allocator, x64_enc.pushReg(0));
                    if (dr != 2) try x64Push(&buf, allocator, x64_enc.pushReg(2));
                    const rr = try getReg.load(&buf, allocator, plan, i.rhs, scratch, saved_count);
                    if (rr != scratch) try x64Push(&buf, allocator, x64_enc.movRR(scratch, rr));
                    const lr = try getReg.load(&buf, allocator, plan, i.lhs, 0, saved_count);
                    if (lr != 0) try x64Push(&buf, allocator, x64_enc.movRR(0, lr));
                    try x64Push(&buf, allocator, x64_enc.cqo());
                    try x64Push(&buf, allocator, x64_enc.idivR(scratch));
                    if (dr != 2) try x64Push(&buf, allocator, x64_enc.movRR(dr, 2));
                    if (dr != 2) try x64Push(&buf, allocator, x64_enc.popReg(2));
                    if (dr != 0) try x64Push(&buf, allocator, x64_enc.popReg(0));
                    const jmp_rel: i32 = @intCast(@as(i64, @intCast(buf.items.len)) - @as(i64, @intCast(jmp_next_ip)));
                    const jmp_raw: [4]u8 = @bitCast(jmp_rel);
                    @memcpy(buf.items[jmp_patch .. jmp_patch + 4], &jmp_raw);
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .add_wrap128 => |i| {
                    try emitBin2(&buf, allocator, plan, i.dst_lo, i.a_lo, i.b_lo, scratch, saved_count, x64_enc.addRR);
                    try emitBin2(&buf, allocator, plan, i.dst_hi, i.a_hi, i.b_hi, scratch, saved_count, x64_enc.adcRR);
                },
                .sub_wrap128 => |i| {
                    try emitBin2(&buf, allocator, plan, i.dst_lo, i.a_lo, i.b_lo, scratch, saved_count, x64_enc.subRR);
                    try emitBin2(&buf, allocator, plan, i.dst_hi, i.a_hi, i.b_hi, scratch, saved_count, x64_enc.sbbRR);
                },
                .sadd_trap128, .uadd_trap128 => |i| {
                    try emitBin2(&buf, allocator, plan, i.dst_lo, i.a_lo, i.b_lo, scratch, saved_count, x64_enc.addRR);
                    try emitBin2(&buf, allocator, plan, i.dst_hi, i.a_hi, i.b_hi, scratch, saved_count, x64_enc.adcRR);
                    const cc: u4 = if (inst == .sadd_trap128) 0x0 else 0x2; // JO or JC
                    try x64Push(&buf, allocator, x64_enc.jccRel32(cc, 0));
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = i.trap_block });
                },
                .ssub_trap128, .usub_trap128 => |i| {
                    try emitBin2(&buf, allocator, plan, i.dst_lo, i.a_lo, i.b_lo, scratch, saved_count, x64_enc.subRR);
                    try emitBin2(&buf, allocator, plan, i.dst_hi, i.a_hi, i.b_hi, scratch, saved_count, x64_enc.sbbRR);
                    const cc: u4 = if (inst == .ssub_trap128) 0x0 else 0x2; // JO or JB
                    try x64Push(&buf, allocator, x64_enc.jccRel32(cc, 0));
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = i.trap_block });
                },
                .cmp128 => |i| {
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (i.cond == .eq or i.cond == .ne) {
                        // Compute `(a_lo ^ b_lo) | (a_hi ^ b_hi) == 0` / `!= 0`.
                        try emitBin2(&buf, allocator, plan, i.dst, i.a_lo, i.b_lo, scratch, saved_count, x64_enc.xorRR);
                        const bhi_loc = plan.locationOf(i.b_hi);
                        const ahi = try getReg.load(&buf, allocator, plan, i.a_hi, scratch, saved_count);
                        if (ahi != scratch) try x64Push(&buf, allocator, x64_enc.movRR(scratch, ahi));
                        if (bhi_loc == .spill) {
                            try x64Push(&buf, allocator, x64_enc.pushReg(0));
                            try x64Push(&buf, allocator, x64_enc.loadDisp32(0, 5, spillDisp(saved_count, bhi_loc.spill)));
                            try x64Push(&buf, allocator, x64_enc.xorRR(scratch, 0));
                            try x64Push(&buf, allocator, x64_enc.popReg(0));
                        } else {
                            const bhi: u4 = @intCast(bhi_loc.reg);
                            try x64Push(&buf, allocator, x64_enc.xorRR(scratch, bhi));
                        }
                        if (dr == scratch) {
                            // Spilled `dst` currently holds `a_lo ^ b_lo` in its spill slot.
                            try x64Push(&buf, allocator, x64_enc.pushReg(0));
                            try x64Push(&buf, allocator, x64_enc.loadDisp32(0, 5, spillDisp(saved_count, plan.locationOf(i.dst).spill)));
                            try x64Push(&buf, allocator, x64_enc.orRR(scratch, 0));
                            try x64Push(&buf, allocator, x64_enc.popReg(0));
                        } else {
                            try x64Push(&buf, allocator, x64_enc.orRR(dr, scratch));
                        }
                        try x64Push(&buf, allocator, x64_enc.setcc(x64CondCode(i.cond), dr));
                        try x64Push(&buf, allocator, x64_enc.movzx8To64(dr, dr));
                        try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                    } else {
                        const swap = i.cond == .gt_s or i.cond == .le_s or i.cond == .gt_u or i.cond == .le_u;
                        const eff_cond = if (swap) i.cond.swapOperands() else i.cond;
                        const a_lo_vr = if (swap) i.b_lo else i.a_lo;
                        const a_hi_vr = if (swap) i.b_hi else i.a_hi;
                        const b_lo_vr = if (swap) i.a_lo else i.b_lo;
                        const b_hi_vr = if (swap) i.a_hi else i.b_hi;

                        if (plan.locationOf(a_lo_vr) == .spill and plan.locationOf(b_lo_vr) == .spill) {
                            try x64Push(&buf, allocator, x64_enc.pushReg(0));
                            const a_lo = try getReg.load(&buf, allocator, plan, a_lo_vr, scratch, saved_count);
                            const blo = try getReg.load(&buf, allocator, plan, b_lo_vr, 0, saved_count);
                            try x64Push(&buf, allocator, x64_enc.cmpRR(a_lo, blo));
                            try x64Push(&buf, allocator, x64_enc.popReg(0)); // POP preserves CF!
                        } else {
                            const a_lo = try getReg.load(&buf, allocator, plan, a_lo_vr, scratch, saved_count);
                            const blo = try getReg.load(&buf, allocator, plan, b_lo_vr, scratch, saved_count);
                            try x64Push(&buf, allocator, x64_enc.cmpRR(a_lo, blo));
                        }

                        const ahi = try getReg.load(&buf, allocator, plan, a_hi_vr, scratch, saved_count);
                        if (ahi != scratch) try x64Push(&buf, allocator, x64_enc.movRR(scratch, ahi));
                        if (plan.locationOf(b_hi_vr) == .spill) {
                            try x64Push(&buf, allocator, x64_enc.pushReg(0));
                            try x64Push(&buf, allocator, x64_enc.loadDisp32(0, 5, spillDisp(saved_count, plan.locationOf(b_hi_vr).spill)));
                            try x64Push(&buf, allocator, x64_enc.sbbRR(scratch, 0));
                            try x64Push(&buf, allocator, x64_enc.popReg(0)); // POP preserves CF/OF/SF!
                        } else {
                            const bhi: u4 = @intCast(plan.locationOf(b_hi_vr).reg);
                            try x64Push(&buf, allocator, x64_enc.sbbRR(scratch, bhi));
                        }
                        try x64Push(&buf, allocator, x64_enc.setcc(x64CondCode(eff_cond), dr));
                        try x64Push(&buf, allocator, x64_enc.movzx8To64(dr, dr));
                        try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                    }
                },
                .bit_and => |i| try emitBin2(&buf, allocator, plan, i.dst, i.lhs, i.rhs, scratch, saved_count, x64_enc.andRR),
                .bit_bic => |i| {
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    const rr = try getReg.load(&buf, allocator, plan, i.rhs, scratch, saved_count);
                    if (rr != scratch) try x64Push(&buf, allocator, x64_enc.movRR(scratch, rr));
                    try x64Push(&buf, allocator, x64_enc.negR(scratch));
                    try x64Push(&buf, allocator, x64_enc.subImm32(scratch, 1));
                    const lr = try getReg.load(&buf, allocator, plan, i.lhs, dr, saved_count);
                    if (dr == scratch) {
                        try x64Push(&buf, allocator, x64_enc.andRR(scratch, lr));
                    } else {
                        if (dr != lr) try x64Push(&buf, allocator, x64_enc.movRR(dr, lr));
                        try x64Push(&buf, allocator, x64_enc.andRR(dr, scratch));
                    }
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .bit_or => |i| try emitBin2(&buf, allocator, plan, i.dst, i.lhs, i.rhs, scratch, saved_count, x64_enc.orRR),
                .bit_xor => |i| try emitBin2(&buf, allocator, plan, i.dst, i.lhs, i.rhs, scratch, saved_count, x64_enc.xorRR),
                .bit_and_imm => |i| {
                    const lr = try getReg.load(&buf, allocator, plan, i.lhs, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (dr != lr) try x64Push(&buf, allocator, x64_enc.movRR(dr, lr));
                    const s: i64 = @bitCast(i.imm);
                    if (s >= std.math.minInt(i32) and s <= std.math.maxInt(i32)) {
                        try x64Push(&buf, allocator, x64_enc.andImm32(dr, @intCast(s)));
                    } else if (i.imm <= std.math.maxInt(u32)) {
                        try x64EmitAnd32Imm32(&buf, allocator, dr, @intCast(i.imm));
                    } else if (dr != scratch) {
                        try x64Push(&buf, allocator, x64_enc.movImm64(scratch, i.imm));
                        try x64Push(&buf, allocator, x64_enc.andRR(dr, scratch));
                    } else {
                        try x64Push(&buf, allocator, x64_enc.pushReg(0));
                        try x64Push(&buf, allocator, x64_enc.movImm64(0, i.imm));
                        try x64Push(&buf, allocator, x64_enc.andRR(dr, 0));
                        try x64Push(&buf, allocator, x64_enc.popReg(0));
                    }
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .bit_or_imm => |i| {
                    const lr = try getReg.load(&buf, allocator, plan, i.lhs, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (dr != lr) try x64Push(&buf, allocator, x64_enc.movRR(dr, lr));
                    const s: i64 = @bitCast(i.imm);
                    if (s >= std.math.minInt(i32) and s <= std.math.maxInt(i32)) {
                        try x64EmitOrImm32(&buf, allocator, dr, @intCast(s));
                    } else if (dr != scratch) {
                        try x64Push(&buf, allocator, x64_enc.movImm64(scratch, i.imm));
                        try x64Push(&buf, allocator, x64_enc.orRR(dr, scratch));
                    } else {
                        try x64Push(&buf, allocator, x64_enc.pushReg(0));
                        try x64Push(&buf, allocator, x64_enc.movImm64(0, i.imm));
                        try x64Push(&buf, allocator, x64_enc.orRR(dr, 0));
                        try x64Push(&buf, allocator, x64_enc.popReg(0));
                    }
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .bit_xor_imm => |i| {
                    const lr = try getReg.load(&buf, allocator, plan, i.lhs, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (dr != lr) try x64Push(&buf, allocator, x64_enc.movRR(dr, lr));
                    const s: i64 = @bitCast(i.imm);
                    if (s >= std.math.minInt(i32) and s <= std.math.maxInt(i32)) {
                        try x64Push(&buf, allocator, x64_enc.xorImm32(dr, @intCast(s)));
                    } else if (dr != scratch) {
                        try x64Push(&buf, allocator, x64_enc.movImm64(scratch, i.imm));
                        try x64Push(&buf, allocator, x64_enc.xorRR(dr, scratch));
                    } else {
                        try x64Push(&buf, allocator, x64_enc.pushReg(0));
                        try x64Push(&buf, allocator, x64_enc.movImm64(0, i.imm));
                        try x64Push(&buf, allocator, x64_enc.xorRR(dr, 0));
                        try x64Push(&buf, allocator, x64_enc.popReg(0));
                    }
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .shl, .lsr, .asr, .ror => |i| {
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    const need_save_rcx = dr != 1;
                    if (need_save_rcx) try x64Push(&buf, allocator, x64_enc.pushReg(1));
                    // Load lhs into `scratch` first if `dr == 1` or `lhs == 1`, then load rhs into RCX (1).
                    const lr = try getReg.load(&buf, allocator, plan, i.lhs, scratch, saved_count);
                    const work_dst: u4 = if (dr == 1) scratch else dr;
                    if (work_dst != lr) try x64Push(&buf, allocator, x64_enc.movRR(work_dst, lr));
                    const rr = try getReg.load(&buf, allocator, plan, i.rhs, 1, saved_count);
                    if (rr != 1) try x64Push(&buf, allocator, x64_enc.movRR(1, rr));
                    if (inst == .shl) {
                        try x64Push(&buf, allocator, x64_enc.shlCl(work_dst));
                    } else if (inst == .lsr) {
                        try x64Push(&buf, allocator, x64_enc.shrCl(work_dst));
                    } else if (inst == .asr) {
                        try x64Push(&buf, allocator, x64_enc.sarCl(work_dst));
                    } else {
                        // REX.W + D3 /1: `ror r/m64, cl`.
                        var enc = x64_enc.shrCl(work_dst);
                        enc.bytes[2] = 0xC8 | @as(u8, @truncate(work_dst & 7));
                        try x64Push(&buf, allocator, enc);
                    }
                    if (work_dst != dr) try x64Push(&buf, allocator, x64_enc.movRR(dr, work_dst));
                    if (need_save_rcx) try x64Push(&buf, allocator, x64_enc.popReg(1));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .shl_imm => |i| {
                    const lr = try getReg.load(&buf, allocator, plan, i.lhs, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (dr != lr) try x64Push(&buf, allocator, x64_enc.movRR(dr, lr));
                    try x64Push(&buf, allocator, x64_enc.shlImm(dr, i.shift));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .lsr_imm => |i| {
                    const lr = try getReg.load(&buf, allocator, plan, i.lhs, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (dr != lr) try x64Push(&buf, allocator, x64_enc.movRR(dr, lr));
                    try x64Push(&buf, allocator, x64_enc.shrImm(dr, i.shift));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .asr_imm => |i| {
                    const lr = try getReg.load(&buf, allocator, plan, i.lhs, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (dr != lr) try x64Push(&buf, allocator, x64_enc.movRR(dr, lr));
                    try x64Push(&buf, allocator, x64_enc.sarImm(dr, i.shift));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .ror_imm => |i| {
                    const sr = try getReg.load(&buf, allocator, plan, i.src, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (i.is_32bit) {
                        try x64Push(&buf, allocator, x64_enc.mov32RR(dr, sr));
                        if ((i.shift & 31) != 0) {
                            try x64EmitRorImm(&buf, allocator, dr, i.shift, true);
                        }
                    } else {
                        if (dr != sr) try x64Push(&buf, allocator, x64_enc.movRR(dr, sr));
                        if (i.shift != 0) {
                            try x64EmitRorImm(&buf, allocator, dr, i.shift, false);
                        }
                    }
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .madd => |i| {
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    const ar = try getReg.load(&buf, allocator, plan, i.mul_a, scratch, saved_count);
                    if (ar != scratch) try x64Push(&buf, allocator, x64_enc.movRR(scratch, ar));
                    if (plan.locationOf(i.mul_b) == .spill) {
                        try x64Push(&buf, allocator, x64_enc.pushReg(0));
                        try x64Push(&buf, allocator, x64_enc.loadDisp32(0, 5, spillDisp(saved_count, plan.locationOf(i.mul_b).spill)));
                        try x64Push(&buf, allocator, x64_enc.imulRR(scratch, 0));
                        try x64Push(&buf, allocator, x64_enc.popReg(0));
                    } else {
                        const br: u4 = @intCast(plan.locationOf(i.mul_b).reg);
                        try x64Push(&buf, allocator, x64_enc.imulRR(scratch, br));
                    }
                    if (plan.locationOf(i.addend) == .spill) {
                        try x64Push(&buf, allocator, x64_enc.pushReg(0));
                        try x64Push(&buf, allocator, x64_enc.loadDisp32(0, 5, spillDisp(saved_count, plan.locationOf(i.addend).spill)));
                        try x64Push(&buf, allocator, x64_enc.addRR(scratch, 0));
                        try x64Push(&buf, allocator, x64_enc.popReg(0));
                    } else {
                        const cr: u4 = @intCast(plan.locationOf(i.addend).reg);
                        try x64Push(&buf, allocator, x64_enc.addRR(scratch, cr));
                    }
                    if (dr != scratch) try x64Push(&buf, allocator, x64_enc.movRR(dr, scratch));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .msub => |i| {
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    const ar = try getReg.load(&buf, allocator, plan, i.mul_a, scratch, saved_count);
                    if (ar != scratch) try x64Push(&buf, allocator, x64_enc.movRR(scratch, ar));
                    if (plan.locationOf(i.mul_b) == .spill) {
                        try x64Push(&buf, allocator, x64_enc.pushReg(0));
                        try x64Push(&buf, allocator, x64_enc.loadDisp32(0, 5, spillDisp(saved_count, plan.locationOf(i.mul_b).spill)));
                        try x64Push(&buf, allocator, x64_enc.imulRR(scratch, 0));
                        try x64Push(&buf, allocator, x64_enc.popReg(0));
                    } else {
                        const br: u4 = @intCast(plan.locationOf(i.mul_b).reg);
                        try x64Push(&buf, allocator, x64_enc.imulRR(scratch, br));
                    }
                    // `-prod + minuend == minuend - prod` mod 2^64 without aliasing `minuend`.
                    try x64Push(&buf, allocator, x64_enc.negR(scratch));
                    if (plan.locationOf(i.minuend) == .spill) {
                        try x64Push(&buf, allocator, x64_enc.pushReg(0));
                        try x64Push(&buf, allocator, x64_enc.loadDisp32(0, 5, spillDisp(saved_count, plan.locationOf(i.minuend).spill)));
                        try x64Push(&buf, allocator, x64_enc.addRR(scratch, 0));
                        try x64Push(&buf, allocator, x64_enc.popReg(0));
                    } else {
                        const cr: u4 = @intCast(plan.locationOf(i.minuend).reg);
                        try x64Push(&buf, allocator, x64_enc.addRR(scratch, cr));
                    }
                    if (dr != scratch) try x64Push(&buf, allocator, x64_enc.movRR(dr, scratch));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .neg_wrap => |i| {
                    const sr = try getReg.load(&buf, allocator, plan, i.src, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (dr != sr) try x64Push(&buf, allocator, x64_enc.movRR(dr, sr));
                    try x64Push(&buf, allocator, x64_enc.negR(dr));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .bit_not => |i| {
                    const sr = try getReg.load(&buf, allocator, plan, i.src, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (dr != sr) try x64Push(&buf, allocator, x64_enc.movRR(dr, sr));
                    // Two's-complement identity: ~x == -x - 1 (uses zero extra scratch regs).
                    try x64Push(&buf, allocator, x64_enc.negR(dr));
                    try x64Push(&buf, allocator, x64_enc.subImm32(dr, 1));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .sneg_trap => |i| {
                    const sr = try getReg.load(&buf, allocator, plan, i.src, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (dr != sr) try x64Push(&buf, allocator, x64_enc.movRR(dr, sr));
                    try x64Push(&buf, allocator, x64_enc.negR(dr));
                    try x64Push(&buf, allocator, x64_enc.jccRel32(0x0, 0)); // JO
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = i.trap_block });
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .sabs_trap => |i| {
                    const sr = try getReg.load(&buf, allocator, plan, i.src, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (dr != sr) try x64Push(&buf, allocator, x64_enc.movRR(dr, sr));
                    try x64Push(&buf, allocator, x64_enc.andRR(dr, dr));
                    try x64Push(&buf, allocator, x64_enc.jccRel32(0x9, 0)); // JNS .done
                    const jns_patch = buf.items.len - 4;
                    const jns_next = buf.items.len;
                    try x64Push(&buf, allocator, x64_enc.negR(dr));
                    try x64Push(&buf, allocator, x64_enc.jccRel32(0x0, 0)); // JO trap
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = i.trap_block });
                    const jns_rel: i32 = @intCast(@as(i64, @intCast(buf.items.len)) - @as(i64, @intCast(jns_next)));
                    const jns_raw: [4]u8 = @bitCast(jns_rel);
                    @memcpy(buf.items[jns_patch .. jns_patch + 4], &jns_raw);
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .check_narrow => |i| {
                    const sr = try getReg.load(&buf, allocator, plan, i.src, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    const need_push = sr == scratch;
                    const tmp: u4 = if (need_push) 0 else scratch;
                    if (need_push) try x64Push(&buf, allocator, x64_enc.pushReg(0));
                    if (i.is_signed) {
                        if (i.bits == 8) {
                            try x64Push(&buf, allocator, x64_enc.movsx8To64(tmp, sr));
                        } else if (i.bits == 16) {
                            try x64Push(&buf, allocator, x64_enc.movsx16To64(tmp, sr));
                        } else {
                            try x64Push(&buf, allocator, x64_enc.movsx32To64(tmp, sr));
                        }
                    } else {
                        if (i.bits == 8) {
                            try x64Push(&buf, allocator, x64_enc.movzx8To64(tmp, sr));
                        } else if (i.bits == 16) {
                            try x64Push(&buf, allocator, x64_enc.movzx16To64(tmp, sr));
                        } else {
                            try x64Push(&buf, allocator, x64_enc.mov32RR(tmp, sr));
                        }
                    }
                    try x64Push(&buf, allocator, x64_enc.cmpRR(sr, tmp));
                    if (need_push) try x64Push(&buf, allocator, x64_enc.popReg(0)); // POP preserves RFLAGS + RSP alignment
                    try x64Push(&buf, allocator, x64_enc.jccRel32(0x5, 0)); // JNE trap
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = i.trap_block });
                    if (dr != sr) try x64Push(&buf, allocator, x64_enc.movRR(dr, sr));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .clz => |i| {
                    // Branchless baseline x86-64 CLZ64 (no ABM/LZCNT required):
                    //   BSR dr, sr       ; ZF=1 iff sr==0, else dr = 63 - clz(sr)
                    //   MOV tmp, 127     ; preserves ZF
                    //   CMOVE dr, tmp    ; dr = 127 if sr==0
                    //   XOR dr, 63       ; 127^63 = 64; b^63 = 63 - b
                    const sr = try getReg.load(&buf, allocator, plan, i.src, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    const need_push = dr == scratch;
                    const tmp: u4 = if (need_push) 0 else scratch;
                    if (need_push) try x64Push(&buf, allocator, x64_enc.pushReg(0));
                    try x64Push(&buf, allocator, x64_enc.bsrRR(dr, sr));
                    try x64Push(&buf, allocator, x64_enc.movImm64(tmp, 127));
                    try x64Push(&buf, allocator, x64_enc.cmovcc(0x4, dr, tmp));
                    try x64Push(&buf, allocator, x64_enc.xorImm32(dr, 63));
                    if (need_push) try x64Push(&buf, allocator, x64_enc.popReg(0));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .ctz => |i| {
                    // Branchless baseline x86-64 CTZ64 (no BMI1/TZCNT required):
                    //   BSF dr, sr       ; ZF=1 iff sr==0, else dr = ctz(sr)
                    //   MOV tmp, 64      ; preserves ZF
                    //   CMOVE dr, tmp    ; dr = 64 if sr==0
                    const sr = try getReg.load(&buf, allocator, plan, i.src, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    const need_push = dr == scratch;
                    const tmp: u4 = if (need_push) 0 else scratch;
                    if (need_push) try x64Push(&buf, allocator, x64_enc.pushReg(0));
                    try x64Push(&buf, allocator, x64_enc.bsfRR(dr, sr));
                    try x64Push(&buf, allocator, x64_enc.movImm64(tmp, 64));
                    try x64Push(&buf, allocator, x64_enc.cmovcc(0x4, dr, tmp));
                    if (need_push) try x64Push(&buf, allocator, x64_enc.popReg(0));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .zext => |i| {
                    const sr = try getReg.load(&buf, allocator, plan, i.src, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (i.from_bits == 8) {
                        try x64Push(&buf, allocator, x64_enc.movzx8To64(dr, sr));
                    } else if (i.from_bits == 16) {
                        try x64Push(&buf, allocator, x64_enc.movzx16To64(dr, sr));
                    } else if (i.from_bits == 32) {
                        try x64Push(&buf, allocator, x64_enc.mov32RR(dr, sr));
                    } else {
                        return error.UnsupportedStmt;
                    }
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .sext => |i| {
                    const sr = try getReg.load(&buf, allocator, plan, i.src, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (i.from_bits == 8) {
                        try x64Push(&buf, allocator, x64_enc.movsx8To64(dr, sr));
                    } else if (i.from_bits == 16) {
                        try x64Push(&buf, allocator, x64_enc.movsx16To64(dr, sr));
                    } else if (i.from_bits == 32) {
                        try x64Push(&buf, allocator, x64_enc.movsx32To64(dr, sr));
                    } else {
                        return error.UnsupportedStmt;
                    }
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .fadd => |i| {
                    if (i.is_f32) {
                        try emitFpBin2(&buf, allocator, plan, i.dst, i.lhs, i.rhs, fp_sc0, fp_sc1, saved_count, x64_enc.addssRR);
                    } else {
                        try emitFpBin2(&buf, allocator, plan, i.dst, i.lhs, i.rhs, fp_sc0, fp_sc1, saved_count, x64_enc.addsdRR);
                    }
                },
                .fsub => |i| {
                    if (i.is_f32) {
                        try emitFpBin2(&buf, allocator, plan, i.dst, i.lhs, i.rhs, fp_sc0, fp_sc1, saved_count, x64_enc.subssRR);
                    } else {
                        try emitFpBin2(&buf, allocator, plan, i.dst, i.lhs, i.rhs, fp_sc0, fp_sc1, saved_count, x64_enc.subsdRR);
                    }
                },
                .fmul => |i| {
                    if (i.is_f32) {
                        try emitFpBin2(&buf, allocator, plan, i.dst, i.lhs, i.rhs, fp_sc0, fp_sc1, saved_count, x64_enc.mulssRR);
                    } else {
                        try emitFpBin2(&buf, allocator, plan, i.dst, i.lhs, i.rhs, fp_sc0, fp_sc1, saved_count, x64_enc.mulsdRR);
                    }
                },
                .fdiv => |i| {
                    if (i.is_f32) {
                        try emitFpBin2(&buf, allocator, plan, i.dst, i.lhs, i.rhs, fp_sc0, fp_sc1, saved_count, x64_enc.divssRR);
                    } else {
                        try emitFpBin2(&buf, allocator, plan, i.dst, i.lhs, i.rhs, fp_sc0, fp_sc1, saved_count, x64_enc.divsdRR);
                    }
                },
                .fneg => |i| {
                    const mask: u64 = if (i.is_f32) 0x8000_0000 else 0x8000_0000_0000_0000;
                    const sfr = try getFReg.load(&buf, allocator, plan, i.src, fp_sc0, saved_count);
                    const dfr = getFReg.dstReg(plan, i.dst, fp_sc0);
                    try x64Push(&buf, allocator, x64_enc.movImm64(scratch, mask));
                    try x64Push(&buf, allocator, x64_enc.movqGprToXmm(fp_sc1, scratch));
                    if (dfr != sfr) try x64Push(&buf, allocator, x64_enc.movsdRR(dfr, sfr));
                    try x64Push(&buf, allocator, x64_enc.xorpdRR(dfr, fp_sc1));
                    try getFReg.commit(&buf, allocator, plan, i.dst, dfr, saved_count);
                },
                .fabs => |i| {
                    const mask: u64 = if (i.is_f32) 0x7FFF_FFFF else 0x7FFF_FFFF_FFFF_FFFF;
                    const sfr = try getFReg.load(&buf, allocator, plan, i.src, fp_sc0, saved_count);
                    const dfr = getFReg.dstReg(plan, i.dst, fp_sc0);
                    try x64Push(&buf, allocator, x64_enc.movImm64(scratch, mask));
                    try x64Push(&buf, allocator, x64_enc.movqGprToXmm(fp_sc1, scratch));
                    if (dfr != sfr) try x64Push(&buf, allocator, x64_enc.movsdRR(dfr, sfr));
                    try x64Push(&buf, allocator, x64_enc.andpdRR(dfr, fp_sc1));
                    try getFReg.commit(&buf, allocator, plan, i.dst, dfr, saved_count);
                },
                .fsqrt => |i| {
                    const sfr = try getFReg.load(&buf, allocator, plan, i.src, fp_sc0, saved_count);
                    const dfr = getFReg.dstReg(plan, i.dst, fp_sc0);
                    try x64Push(&buf, allocator, if (i.is_f32) x64_enc.sqrtssRR(dfr, sfr) else x64_enc.sqrtsdRR(dfr, sfr));
                    try getFReg.commit(&buf, allocator, plan, i.dst, dfr, saved_count);
                },
                .fcmp => |i| {
                    const lfr = try getFReg.load(&buf, allocator, plan, i.lhs, fp_sc0, saved_count);
                    const rfr = try getFReg.load(&buf, allocator, plan, i.rhs, fp_sc1, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    const swap = i.cond == .lt_s or i.cond == .lt_u or i.cond == .le_s or i.cond == .le_u;
                    const a_fr = if (swap) rfr else lfr;
                    const b_fr = if (swap) lfr else rfr;
                    try x64Push(&buf, allocator, if (i.is_f32) x64_enc.ucomissRR(a_fr, b_fr) else x64_enc.ucomisdRR(a_fr, b_fr));
                    switch (i.cond) {
                        .gt_s, .gt_u, .lt_s, .lt_u => {
                            try x64Push(&buf, allocator, x64_enc.setcc(0x7, dr)); // SETA (false on NaN)
                            try x64Push(&buf, allocator, x64_enc.movzx8To64(dr, dr));
                        },
                        .ge_s, .ge_u, .le_s, .le_u => {
                            try x64Push(&buf, allocator, x64_enc.setcc(0x3, dr)); // SETAE (false on NaN)
                            try x64Push(&buf, allocator, x64_enc.movzx8To64(dr, dr));
                        },
                        .eq => {
                            try x64Push(&buf, allocator, x64_enc.setcc(0x4, dr)); // SETE
                            try x64Push(&buf, allocator, x64_enc.movzx8To64(dr, dr));
                            const clr = x64_enc.xorRR(dr, dr);
                            try x64Push(&buf, allocator, x64_enc.jccRel32(0xB, @intCast(clr.len))); // JNP skip
                            try x64Push(&buf, allocator, clr);
                        },
                        .ne => {
                            try x64Push(&buf, allocator, x64_enc.setcc(0x5, dr)); // SETNE
                            try x64Push(&buf, allocator, x64_enc.movzx8To64(dr, dr));
                            const set1 = x64_enc.movImm64(dr, 1);
                            try x64Push(&buf, allocator, x64_enc.jccRel32(0xB, @intCast(set1.len))); // JNP skip
                            try x64Push(&buf, allocator, set1);
                        },
                    }
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .int_to_float => |i| {
                    const sr = try getReg.load(&buf, allocator, plan, i.src, scratch, saved_count);
                    const dfr = getFReg.dstReg(plan, i.dst, fp_sc0);
                    if (i.is_signed) {
                        try x64Push(&buf, allocator, if (i.dst_is_f32) x64_enc.cvtsi2ss(dfr, sr) else x64_enc.cvtsi2sd(dfr, sr));
                    } else {
                        // Exact IEEE-754 unsigned u64 -> f64/f32 via sticky-bit half-conversion for bit63 == 1.
                        try x64Push(&buf, allocator, x64_enc.andRR(sr, sr));
                        try x64Push(&buf, allocator, x64_enc.jccRel32(0x8, 0)); // JS .big
                        const js_patch = buf.items.len - 4;
                        const js_next_ip = buf.items.len;
                        try x64Push(&buf, allocator, if (i.dst_is_f32) x64_enc.cvtsi2ss(dfr, sr) else x64_enc.cvtsi2sd(dfr, sr));
                        try x64Push(&buf, allocator, x64_enc.jmpRel32(0)); // JMP .done
                        const jmp_patch = buf.items.len - 4;
                        const jmp_next_ip = buf.items.len;
                        const js_rel: i32 = @intCast(@as(i64, @intCast(buf.items.len)) - @as(i64, @intCast(js_next_ip)));
                        const js_raw: [4]u8 = @bitCast(js_rel);
                        @memcpy(buf.items[js_patch .. js_patch + 4], &js_raw);

                        const tmp: u4 = if (sr == 0) 1 else 0;
                        try x64Push(&buf, allocator, x64_enc.pushReg(tmp));
                        if (sr != scratch) try x64Push(&buf, allocator, x64_enc.movRR(scratch, sr));
                        try x64Push(&buf, allocator, x64_enc.movRR(tmp, scratch));
                        try x64Push(&buf, allocator, x64_enc.shrImm(scratch, 1));
                        try x64Push(&buf, allocator, x64_enc.andImm32(tmp, 1));
                        try x64Push(&buf, allocator, x64_enc.orRR(scratch, tmp));
                        try x64Push(&buf, allocator, x64_enc.popReg(tmp));
                        try x64Push(&buf, allocator, if (i.dst_is_f32) x64_enc.cvtsi2ss(dfr, scratch) else x64_enc.cvtsi2sd(dfr, scratch));
                        try x64Push(&buf, allocator, if (i.dst_is_f32) x64_enc.addssRR(dfr, dfr) else x64_enc.addsdRR(dfr, dfr));
                        const jmp_rel: i32 = @intCast(@as(i64, @intCast(buf.items.len)) - @as(i64, @intCast(jmp_next_ip)));
                        const jmp_raw: [4]u8 = @bitCast(jmp_rel);
                        @memcpy(buf.items[jmp_patch .. jmp_patch + 4], &jmp_raw);
                    }
                    try getFReg.commit(&buf, allocator, plan, i.dst, dfr, saved_count);
                },
                .float_to_float => |i| {
                    const sfr = try getFReg.load(&buf, allocator, plan, i.src, fp_sc0, saved_count);
                    const dfr = getFReg.dstReg(plan, i.dst, fp_sc0);
                    try x64Push(&buf, allocator, if (i.dst_is_f32) x64_enc.cvtsd2ss(dfr, sfr) else x64_enc.cvtss2sd(dfr, sfr));
                    try getFReg.commit(&buf, allocator, plan, i.dst, dfr, saved_count);
                },
                .float_to_bits => |i| {
                    const sfr = try getFReg.load(&buf, allocator, plan, i.src, fp_sc0, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    try x64Push(&buf, allocator, x64_enc.movqXmmToGpr(dr, sfr));
                    if (i.is_f32) try x64Push(&buf, allocator, x64_enc.mov32RR(dr, dr));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .bits_to_float => |i| {
                    const sr = try getReg.load(&buf, allocator, plan, i.src, scratch, saved_count);
                    const dfr = getFReg.dstReg(plan, i.dst, fp_sc0);
                    try x64Push(&buf, allocator, x64_enc.movqGprToXmm(dfr, sr));
                    try getFReg.commit(&buf, allocator, plan, i.dst, dfr, saved_count);
                },
                .small_str_is_inline => |i| {
                    const sr = try getReg.load(&buf, allocator, plan, i.word2, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (dr != sr) try x64Push(&buf, allocator, x64_enc.movRR(dr, sr));
                    try x64Push(&buf, allocator, x64_enc.shrImm(dr, 63));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .small_str_len => |i| {
                    const sr = try getReg.load(&buf, allocator, plan, i.word2, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    if (dr != sr) try x64Push(&buf, allocator, x64_enc.movRR(dr, sr));
                    try x64Push(&buf, allocator, x64_enc.shrImm(dr, 56));
                    try x64Push(&buf, allocator, x64_enc.andImm32(dr, 0x7F));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .cmp => |i| {
                    const lr = try getReg.load(&buf, allocator, plan, i.lhs, scratch, saved_count);
                    const rr = try getReg.load(&buf, allocator, plan, i.rhs, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    try x64Push(&buf, allocator, x64_enc.cmpRR(lr, rr));
                    try x64Push(&buf, allocator, x64_enc.setcc(x64CondCode(i.cond), dr));
                    try x64Push(&buf, allocator, x64_enc.movzx8To64(dr, dr));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .cmp_imm => |i| {
                    const lr = try getReg.load(&buf, allocator, plan, i.lhs, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    try x64Push(&buf, allocator, x64_enc.cmpImm32(lr, @as(i32, i.imm)));
                    try x64Push(&buf, allocator, x64_enc.setcc(x64CondCode(i.cond), dr));
                    try x64Push(&buf, allocator, x64_enc.movzx8To64(dr, dr));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .select => |i| {
                    const lr = try getReg.load(&buf, allocator, plan, i.lhs, scratch, saved_count);
                    const rr = try getReg.load(&buf, allocator, plan, i.rhs, scratch, saved_count);
                    try x64Push(&buf, allocator, x64_enc.cmpRR(lr, rr));
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    const tr = try getReg.load(&buf, allocator, plan, i.true_val, scratch, saved_count);
                    if (dr == tr) {
                        const fr = try getReg.load(&buf, allocator, plan, i.false_val, scratch, saved_count);
                        try x64Push(&buf, allocator, x64_enc.cmovcc(x64CondCode(i.cond.invert()), dr, fr));
                    } else {
                        const fr = try getReg.load(&buf, allocator, plan, i.false_val, dr, saved_count);
                        if (dr != fr) try x64Push(&buf, allocator, x64_enc.movRR(dr, fr));
                        try x64Push(&buf, allocator, x64_enc.cmovcc(x64CondCode(i.cond), dr, tr));
                    }
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .select_imm => |i| {
                    const lr = try getReg.load(&buf, allocator, plan, i.lhs, scratch, saved_count);
                    try x64Push(&buf, allocator, x64_enc.cmpImm32(lr, @as(i32, i.imm)));
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    const tr = try getReg.load(&buf, allocator, plan, i.true_val, scratch, saved_count);
                    if (dr == tr) {
                        const fr = try getReg.load(&buf, allocator, plan, i.false_val, scratch, saved_count);
                        try x64Push(&buf, allocator, x64_enc.cmovcc(x64CondCode(i.cond.invert()), dr, fr));
                    } else {
                        const fr = try getReg.load(&buf, allocator, plan, i.false_val, dr, saved_count);
                        if (dr != fr) try x64Push(&buf, allocator, x64_enc.movRR(dr, fr));
                        try x64Push(&buf, allocator, x64_enc.cmovcc(x64CondCode(i.cond), dr, tr));
                    }
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .select_bit => |i| {
                    const lr = try getReg.load(&buf, allocator, plan, i.lhs, scratch, saved_count);
                    var cc_set: u4 = undefined;
                    if (i.bit < 31) {
                        try x64EmitTestImm32(&buf, allocator, lr, @as(i32, 1) << @intCast(i.bit));
                        cc_set = 0x5; // NZ
                    } else {
                        try x64EmitBtImm8(&buf, allocator, lr, i.bit);
                        cc_set = 0x2; // C
                    }
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    const tr = try getReg.load(&buf, allocator, plan, i.on_set, scratch, saved_count);
                    if (dr == tr) {
                        const fr = try getReg.load(&buf, allocator, plan, i.on_clear, scratch, saved_count);
                        try x64Push(&buf, allocator, x64_enc.cmovcc(cc_set ^ 1, dr, fr));
                    } else {
                        const fr = try getReg.load(&buf, allocator, plan, i.on_clear, dr, saved_count);
                        if (dr != fr) try x64Push(&buf, allocator, x64_enc.movRR(dr, fr));
                        try x64Push(&buf, allocator, x64_enc.cmovcc(cc_set, dr, tr));
                    }
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .stack_addr => |i| {
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    const disp: i32 = local_base_disp + @as(i32, @intCast(i.slot_offset));
                    try x64Push(&buf, allocator, x64_enc.leaDisp32(dr, 5, disp));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .load_caller_arg => |i| {
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    try x64Push(&buf, allocator, x64_enc.loadDisp32(dr, 5, incoming_arg_base + @as(i32, @intCast(i.byte_offset))));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .caller_arg_addr => |i| {
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    try x64Push(&buf, allocator, x64_enc.leaDisp32(dr, 5, incoming_arg_base + i.byte_offset));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .load_addr => |i| {
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    try addr_patches.append(allocator, .{
                        .instr_offset = buf.items.len,
                        .dst_reg = dr,
                        .target = i.target,
                    });
                    const nops: [10]u8 = @splat(0x90); // 10B fixed NOP patch slot
                    try buf.appendSlice(allocator, &nops);
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .load_mem => |i| {
                    const br = try getReg.load(&buf, allocator, plan, i.base, scratch, saved_count);
                    if (i.kind.isFloat()) {
                        const dfr = getFReg.dstReg(plan, i.dst, fp_sc0);
                        try x64Push(&buf, allocator, if (i.kind == .f32)
                            x64_enc.movssLoadDisp32(dfr, br, i.offset_bytes)
                        else
                            x64_enc.movsdLoadDisp32(dfr, br, i.offset_bytes));
                        try getFReg.commit(&buf, allocator, plan, i.dst, dfr, saved_count);
                    } else {
                        const dr = getReg.dstReg(plan, i.dst, scratch);
                        const enc = switch (i.kind) {
                            .u8 => x64_enc.loadU8Disp32(dr, br, i.offset_bytes),
                            .i8 => x64_enc.loadI8Disp32(dr, br, i.offset_bytes),
                            .u16 => x64_enc.loadU16Disp32(dr, br, i.offset_bytes),
                            .i16 => x64_enc.loadI16Disp32(dr, br, i.offset_bytes),
                            .u32 => x64_enc.loadU32Disp32(dr, br, i.offset_bytes),
                            .i32 => x64_enc.loadI32Disp32(dr, br, i.offset_bytes),
                            .u64 => x64_enc.loadDisp32(dr, br, i.offset_bytes),
                            .f32, .f64 => unreachable, // handled by `if (i.kind.isFloat())` above
                        };
                        try x64Push(&buf, allocator, enc);
                        try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                    }
                },
                .store_mem => |i| {
                    if (i.kind.isFloat()) {
                        const br = try getReg.load(&buf, allocator, plan, i.base, scratch, saved_count);
                        const vfr = try getFReg.load(&buf, allocator, plan, i.value, fp_sc0, saved_count);
                        try x64Push(&buf, allocator, if (i.kind == .f32)
                            x64_enc.movssStoreDisp32(br, i.offset_bytes, vfr)
                        else
                            x64_enc.movsdStoreDisp32(br, i.offset_bytes, vfr));
                    } else if (plan.locationOf(i.base) == .spill and plan.locationOf(i.value) == .spill) {
                        try x64Push(&buf, allocator, x64_enc.pushReg(0));
                        const br = try getReg.load(&buf, allocator, plan, i.base, 0, saved_count);
                        const vr = try getReg.load(&buf, allocator, plan, i.value, scratch, saved_count);
                        const enc = switch (i.kind) {
                            .u8, .i8 => x64_enc.store8Disp32(br, i.offset_bytes, vr),
                            .u16, .i16 => x64_enc.store16Disp32(br, i.offset_bytes, vr),
                            .u32, .i32 => x64_enc.store32Disp32(br, i.offset_bytes, vr),
                            .u64 => x64_enc.storeDisp32(br, i.offset_bytes, vr),
                            .f32, .f64 => unreachable, // float handled in branch above
                        };
                        try x64Push(&buf, allocator, enc);
                        try x64Push(&buf, allocator, x64_enc.popReg(0));
                    } else {
                        const br = try getReg.load(&buf, allocator, plan, i.base, scratch, saved_count);
                        const vr = try getReg.load(&buf, allocator, plan, i.value, scratch, saved_count);
                        const enc = switch (i.kind) {
                            .u8, .i8 => x64_enc.store8Disp32(br, i.offset_bytes, vr),
                            .u16, .i16 => x64_enc.store16Disp32(br, i.offset_bytes, vr),
                            .u32, .i32 => x64_enc.store32Disp32(br, i.offset_bytes, vr),
                            .u64 => x64_enc.storeDisp32(br, i.offset_bytes, vr),
                            .f32, .f64 => unreachable, // float handled in branch above
                        };
                        try x64Push(&buf, allocator, enc);
                    }
                },
                .load_mem_idx => |i| {
                    const base_spilled = plan.locationOf(i.base) == .spill;
                    const idx_spilled = plan.locationOf(i.index) == .spill;
                    if (base_spilled and idx_spilled) {
                        try x64Push(&buf, allocator, x64_enc.pushReg(0));
                        const br = try getReg.load(&buf, allocator, plan, i.base, 0, saved_count);
                        const ir = try getReg.load(&buf, allocator, plan, i.index, scratch, saved_count);
                        if (i.kind.isFloat()) {
                            const dfr = getFReg.dstReg(plan, i.dst, fp_sc0);
                            try x64EmitLoadSib(&buf, allocator, dfr, br, ir, i.scale, i.kind);
                            try x64Push(&buf, allocator, x64_enc.popReg(0));
                            try getFReg.commit(&buf, allocator, plan, i.dst, dfr, saved_count);
                        } else {
                            const dr = getReg.dstReg(plan, i.dst, scratch);
                            if (dr == 0) {
                                try x64EmitLoadSib(&buf, allocator, scratch, br, ir, i.scale, i.kind);
                                try x64Push(&buf, allocator, x64_enc.popReg(0));
                                try x64Push(&buf, allocator, x64_enc.movRR(0, scratch));
                            } else {
                                try x64EmitLoadSib(&buf, allocator, dr, br, ir, i.scale, i.kind);
                                try x64Push(&buf, allocator, x64_enc.popReg(0));
                            }
                            try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                        }
                    } else {
                        const br = try getReg.load(&buf, allocator, plan, i.base, scratch, saved_count);
                        const ir = try getReg.load(&buf, allocator, plan, i.index, scratch, saved_count);
                        if (i.kind.isFloat()) {
                            const dfr = getFReg.dstReg(plan, i.dst, fp_sc0);
                            try x64EmitLoadSib(&buf, allocator, dfr, br, ir, i.scale, i.kind);
                            try getFReg.commit(&buf, allocator, plan, i.dst, dfr, saved_count);
                        } else {
                            const dr = getReg.dstReg(plan, i.dst, scratch);
                            try x64EmitLoadSib(&buf, allocator, dr, br, ir, i.scale, i.kind);
                            try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                        }
                    }
                },
                .store_mem_idx => |i| {
                    if (i.kind.isFloat()) {
                        const vfr = try getFReg.load(&buf, allocator, plan, i.value, fp_sc0, saved_count);
                        if (plan.locationOf(i.base) == .spill and plan.locationOf(i.index) == .spill) {
                            try x64Push(&buf, allocator, x64_enc.pushReg(0));
                            const br = try getReg.load(&buf, allocator, plan, i.base, 0, saved_count);
                            const ir = try getReg.load(&buf, allocator, plan, i.index, scratch, saved_count);
                            try x64EmitStoreSib(&buf, allocator, br, ir, i.scale, vfr, i.kind);
                            try x64Push(&buf, allocator, x64_enc.popReg(0));
                        } else {
                            const br = try getReg.load(&buf, allocator, plan, i.base, scratch, saved_count);
                            const ir = try getReg.load(&buf, allocator, plan, i.index, scratch, saved_count);
                            try x64EmitStoreSib(&buf, allocator, br, ir, i.scale, vfr, i.kind);
                        }
                    } else {
                        const n_spilled: u2 = @as(u2, @intFromBool(plan.locationOf(i.base) == .spill)) +
                            @as(u2, @intFromBool(plan.locationOf(i.index) == .spill)) +
                            @as(u2, @intFromBool(plan.locationOf(i.value) == .spill));
                        if (n_spilled <= 1) {
                            const br = try getReg.load(&buf, allocator, plan, i.base, scratch, saved_count);
                            const ir = try getReg.load(&buf, allocator, plan, i.index, scratch, saved_count);
                            const vr = try getReg.load(&buf, allocator, plan, i.value, scratch, saved_count);
                            try x64EmitStoreSib(&buf, allocator, br, ir, i.scale, vr, i.kind);
                        } else {
                            // Compute `base + (index << scale)` into `scratch`, then store via `push/pop RAX` if needed.
                            const ir = try getReg.load(&buf, allocator, plan, i.index, scratch, saved_count);
                            if (ir != scratch) try x64Push(&buf, allocator, x64_enc.movRR(scratch, ir));
                            if (i.scale != 0) try x64Push(&buf, allocator, x64_enc.shlImm(scratch, i.scale));
                            if (plan.locationOf(i.base) == .spill) {
                                try x64Push(&buf, allocator, x64_enc.pushReg(0));
                                try x64Push(&buf, allocator, x64_enc.loadDisp32(0, 5, spillDisp(saved_count, plan.locationOf(i.base).spill)));
                                try x64Push(&buf, allocator, x64_enc.addRR(scratch, 0));
                                try x64Push(&buf, allocator, x64_enc.popReg(0));
                            } else {
                                try x64Push(&buf, allocator, x64_enc.addRR(scratch, @intCast(plan.locationOf(i.base).reg)));
                            }
                            if (plan.locationOf(i.value) == .spill) {
                                try x64Push(&buf, allocator, x64_enc.pushReg(0));
                                try x64Push(&buf, allocator, x64_enc.loadDisp32(0, 5, spillDisp(saved_count, plan.locationOf(i.value).spill)));
                                const enc = switch (i.kind) {
                                    .u8, .i8 => x64_enc.store8Disp32(scratch, 0, 0),
                                    .u16, .i16 => x64_enc.store16Disp32(scratch, 0, 0),
                                    .u32, .i32 => x64_enc.store32Disp32(scratch, 0, 0),
                                    .u64 => x64_enc.storeDisp32(scratch, 0, 0),
                                    .f32, .f64 => unreachable, // float handled above
                                };
                                try x64Push(&buf, allocator, enc);
                                try x64Push(&buf, allocator, x64_enc.popReg(0));
                            } else {
                                const vr: u4 = @intCast(plan.locationOf(i.value).reg);
                                const enc = switch (i.kind) {
                                    .u8, .i8 => x64_enc.store8Disp32(scratch, 0, vr),
                                    .u16, .i16 => x64_enc.store16Disp32(scratch, 0, vr),
                                    .u32, .i32 => x64_enc.store32Disp32(scratch, 0, vr),
                                    .u64 => x64_enc.storeDisp32(scratch, 0, vr),
                                    .f32, .f64 => unreachable, // float handled above
                                };
                                try x64Push(&buf, allocator, enc);
                            }
                        }
                    }
                },
                .load_stack => |i| {
                    const disp: i32 = local_base_disp + @as(i32, @intCast(i.slot_offset));
                    if (i.kind.isFloat()) {
                        const dfr = getFReg.dstReg(plan, i.dst, fp_sc0);
                        try x64Push(&buf, allocator, if (i.kind == .f32)
                            x64_enc.movssLoadDisp32(dfr, 5, disp)
                        else
                            x64_enc.movsdLoadDisp32(dfr, 5, disp));
                        try getFReg.commit(&buf, allocator, plan, i.dst, dfr, saved_count);
                    } else {
                        const dr = getReg.dstReg(plan, i.dst, scratch);
                        const enc = switch (i.kind) {
                            .u8 => x64_enc.loadU8Disp32(dr, 5, disp),
                            .i8 => x64_enc.loadI8Disp32(dr, 5, disp),
                            .u16 => x64_enc.loadU16Disp32(dr, 5, disp),
                            .i16 => x64_enc.loadI16Disp32(dr, 5, disp),
                            .u32 => x64_enc.loadU32Disp32(dr, 5, disp),
                            .i32 => x64_enc.loadI32Disp32(dr, 5, disp),
                            .u64 => x64_enc.loadDisp32(dr, 5, disp),
                            .f32, .f64 => unreachable, // handled by `if (i.kind.isFloat())` above
                        };
                        try x64Push(&buf, allocator, enc);
                        try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                    }
                },
                .store_stack => |i| {
                    const disp: i32 = local_base_disp + @as(i32, @intCast(i.slot_offset));
                    if (i.kind.isFloat()) {
                        const vfr = try getFReg.load(&buf, allocator, plan, i.value, fp_sc0, saved_count);
                        try x64Push(&buf, allocator, if (i.kind == .f32)
                            x64_enc.movssStoreDisp32(5, disp, vfr)
                        else
                            x64_enc.movsdStoreDisp32(5, disp, vfr));
                    } else {
                        const vr = try getReg.load(&buf, allocator, plan, i.value, scratch, saved_count);
                        const enc = switch (i.kind) {
                            .u8, .i8 => x64_enc.store8Disp32(5, disp, vr),
                            .u16, .i16 => x64_enc.store16Disp32(5, disp, vr),
                            .u32, .i32 => x64_enc.store32Disp32(5, disp, vr),
                            .u64 => x64_enc.storeDisp32(5, disp, vr),
                            .f32, .f64 => unreachable, // handled by `if (i.kind.isFloat())` above
                        };
                        try x64Push(&buf, allocator, enc);
                    }
                },
                .load64 => |i| {
                    const br = try getReg.load(&buf, allocator, plan, i.base, scratch, saved_count);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    try x64Push(&buf, allocator, x64_enc.loadDisp32(dr, br, i.offset_bytes));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                },
                .store64 => |i| {
                    const br = try getReg.load(&buf, allocator, plan, i.base, scratch, saved_count);
                    const vr = try getReg.load(&buf, allocator, plan, i.value, scratch, saved_count);
                    try x64Push(&buf, allocator, x64_enc.storeDisp32(br, i.offset_bytes, vr));
                },
                .call_direct => |i| {
                    const call_abi = InternalAbi.abiSpec(isa, if (i.is_internal_roc_abi) .roc_internal else .c_abi);
                    const total_arg_sub: u32 = if (i.callee_arg_block_bytes > 0)
                        @as(u32, @intCast(shadow_space)) + i.callee_arg_block_bytes
                    else
                        0;
                    if (total_arg_sub > 0) {
                        try x64EmitSubRspProbed(&buf, allocator, total_arg_sub, scratch);
                        const base_disp: i32 = local_base_disp + @as(i32, @intCast(i.stack_args_slot_offset));
                        for (0..i.stack_args_word_count) |wk| {
                            const off_i32: i32 = @intCast(wk * 8);
                            try x64Push(&buf, allocator, x64_enc.loadDisp32(scratch, 5, base_disp + off_i32));
                            try x64Push(&buf, allocator, x64_enc.storeDisp32(4, shadow_space + off_i32, scratch));
                        }
                    }
                    if (i.is_internal_roc_abi) {
                        var g_srcs: [8]u4 = @splat(0);
                        var g_dsts: [8]u4 = @splat(0);
                        var g_cnt: usize = 0;
                        for (0..i.arg_count) |k| {
                            if (plan.locationOf(i.args[k]) == .reg) {
                                g_srcs[g_cnt] = @intCast(plan.locationOf(i.args[k]).reg);
                                g_dsts[g_cnt] = @intCast(call_abi.arg_regs[k]);
                                g_cnt += 1;
                            }
                        }
                        try x64EmitParallelMoves(&buf, allocator, g_srcs[0..g_cnt], g_dsts[0..g_cnt], scratch);
                        for (0..i.arg_count) |k| {
                            const ar: u4 = @intCast(call_abi.arg_regs[k]);
                            switch (plan.locationOf(i.args[k])) {
                                .freg => |sfr| try x64Push(&buf, allocator, x64_enc.movqXmmToGpr(ar, @intCast(sfr))),
                                .spill => |slot| try x64Push(&buf, allocator, x64_enc.loadDisp32(ar, 5, spillDisp(saved_count, slot))),
                                .reg, .vreg, .vspill, .unassigned => {},
                            }
                        }
                    } else {
                        var g_srcs: [8]u4 = @splat(0);
                        var g_dsts: [8]u4 = @splat(0);
                        var g_cnt: usize = 0;
                        var f_srcs: [8]u4 = @splat(0);
                        var f_dsts: [8]u4 = @splat(0);
                        var f_cnt: usize = 0;
                        var arg_slot: [8]u4 = @splat(0);
                        var gpr_i: usize = 0;
                        var fpr_i: usize = 0;
                        for (0..i.arg_count) |k| {
                            switch (func.vregClass(i.args[k])) {
                                .gpr => {
                                    const idx = if (is_windows) k else gpr_i;
                                    const dst_r: u4 = @intCast(call_abi.arg_regs[idx]);
                                    arg_slot[k] = dst_r;
                                    gpr_i += 1;
                                    if (plan.locationOf(i.args[k]) == .reg) {
                                        g_srcs[g_cnt] = @intCast(plan.locationOf(i.args[k]).reg);
                                        g_dsts[g_cnt] = dst_r;
                                        g_cnt += 1;
                                    }
                                },
                                .fpr => {
                                    const idx = if (is_windows) k else fpr_i;
                                    const dst_fr: u4 = @intCast(call_abi.fp_arg_regs[idx]);
                                    arg_slot[k] = dst_fr;
                                    fpr_i += 1;
                                    if (plan.locationOf(i.args[k]) == .freg) {
                                        f_srcs[f_cnt] = @intCast(plan.locationOf(i.args[k]).freg);
                                        f_dsts[f_cnt] = dst_fr;
                                        f_cnt += 1;
                                    }
                                },
                                .vec128 => unreachable, // vector args cross calls as GPR pairs or by pointer
                            }
                        }
                        try x64EmitParallelMoves(&buf, allocator, g_srcs[0..g_cnt], g_dsts[0..g_cnt], scratch);
                        try x64EmitParallelFpMoves(&buf, allocator, f_srcs[0..f_cnt], f_dsts[0..f_cnt], fp_sc0);
                        for (0..i.arg_count) |k| {
                            if (plan.locationOf(i.args[k]) == .spill) {
                                const slot = plan.locationOf(i.args[k]).spill;
                                switch (func.vregClass(i.args[k])) {
                                    .gpr => try x64Push(&buf, allocator, x64_enc.loadDisp32(arg_slot[k], 5, spillDisp(saved_count, slot))),
                                    .fpr => try x64Push(&buf, allocator, x64_enc.movsdLoadDisp32(arg_slot[k], 5, spillDisp(saved_count, slot))),
                                    .vec128 => unreachable, // vector args cross calls as GPR pairs or by pointer
                                }
                            }
                        }
                    }
                    try call_patches.append(allocator, .{
                        .instr_offset = buf.items.len,
                        .target_symbol_id = i.target_symbol_id,
                    });
                    try x64Push(&buf, allocator, x64_enc.callRel32(0));
                    if (total_arg_sub > 0) {
                        const caller_pop: i32 = if (i.is_internal_roc_abi) shadow_space else @intCast(total_arg_sub);
                        if (caller_pop > 0) {
                            try x64Push(&buf, allocator, x64_enc.addImm32(4, caller_pop));
                        }
                    }
                    var r_srcs: [3]u4 = @splat(0);
                    var r_dsts: [3]u4 = @splat(0);
                    var r_cnt: usize = 0;
                    var fr_srcs: [3]u4 = @splat(0);
                    var fr_dsts: [3]u4 = @splat(0);
                    var fr_cnt: usize = 0;
                    var g_ret_i: usize = 0;
                    var f_ret_i: usize = 0;
                    for (0..i.ret_count) |k| {
                        switch (func.vregClass(i.rets[k])) {
                            .gpr => {
                                const rr: u4 = @intCast(call_abi.ret_regs[g_ret_i]);
                                g_ret_i += 1;
                                switch (plan.locationOf(i.rets[k])) {
                                    .spill => |slot| try x64Push(&buf, allocator, x64_enc.storeDisp32(5, spillDisp(saved_count, slot), rr)),
                                    .reg => |dr| {
                                        r_srcs[r_cnt] = rr;
                                        r_dsts[r_cnt] = @intCast(dr);
                                        r_cnt += 1;
                                    },
                                    .freg, .vreg, .vspill, .unassigned => {},
                                }
                            },
                            .fpr => {
                                const frr: u4 = @intCast(call_abi.fp_ret_regs[f_ret_i]);
                                f_ret_i += 1;
                                switch (plan.locationOf(i.rets[k])) {
                                    .spill => |slot| try x64Push(&buf, allocator, x64_enc.movsdStoreDisp32(5, spillDisp(saved_count, slot), frr)),
                                    .freg => |dfr| {
                                        fr_srcs[fr_cnt] = frr;
                                        fr_dsts[fr_cnt] = @intCast(dfr);
                                        fr_cnt += 1;
                                    },
                                    .reg, .vreg, .vspill, .unassigned => {},
                                }
                            },
                            .vec128 => unreachable, // vector returns cross calls as GPR pairs or sret
                        }
                    }
                    try x64EmitParallelMoves(&buf, allocator, r_srcs[0..r_cnt], r_dsts[0..r_cnt], scratch);
                    try x64EmitParallelFpMoves(&buf, allocator, fr_srcs[0..fr_cnt], fr_dsts[0..fr_cnt], fp_sc0);
                },
                .call_rc_helper => |i| {
                    const rc_abi = InternalAbi.abiSpec(isa, .c_abi);
                    const arg0: u4 = @intCast(rc_abi.arg_regs[0]); // RDI (SysV) or RCX (Win64)
                    const arg1: u4 = @intCast(rc_abi.arg_regs[1]); // RSI (SysV) or RDX (Win64)
                    const vr = try getReg.load(&buf, allocator, plan, i.value_ptr, scratch, saved_count);
                    if (vr != arg0) try x64Push(&buf, allocator, x64_enc.movRR(arg0, vr));
                    if (i.is_incref) try x64Push(&buf, allocator, x64_enc.movImm64(arg1, @intCast(i.count)));
                    try rc_helper_patches.append(allocator, .{
                        .instr_offset = buf.items.len,
                        .target_key = i.target_key,
                    });
                    try x64Push(&buf, allocator, x64_enc.callRel32(0));
                },
                .call_builtin => |i| {
                    const call_abi = InternalAbi.abiSpec(isa, .c_abi);
                    var stack_arg_bytes: i32 = 0;
                    if (is_windows) {
                        const overflow_args = if (i.arg_count > call_abi.arg_regs.len) i.arg_count - call_abi.arg_regs.len else 0;
                        if (overflow_args > 0) {
                            stack_arg_bytes = @intCast(((32 + overflow_args * 8) + 15) & ~@as(usize, 15));
                            try x64Push(&buf, allocator, x64_enc.subImm32(4, stack_arg_bytes));
                            for (call_abi.arg_regs.len..i.arg_count) |k| {
                                const ov_disp: i32 = @intCast(32 + (k - call_abi.arg_regs.len) * 8);
                                switch (func.vregClass(i.args[k])) {
                                    .gpr => {
                                        const vr = try getReg.load(&buf, allocator, plan, i.args[k], scratch, saved_count);
                                        try x64Push(&buf, allocator, x64_enc.storeDisp32(4, ov_disp, vr));
                                    },
                                    .fpr => {
                                        const fr = try getFReg.load(&buf, allocator, plan, i.args[k], fp_sc0, saved_count);
                                        try x64Push(&buf, allocator, x64_enc.movsdStoreDisp32(4, ov_disp, fr));
                                    },
                                    .vec128 => unreachable, // builtin calls pass vector args as GPR pairs
                                }
                            }
                        }
                    } else {
                        var total_gprs: usize = 0;
                        for (0..i.arg_count) |k| {
                            if (func.vregClass(i.args[k]) == .gpr) total_gprs += 1;
                        }
                        const overflow_gprs = if (total_gprs > call_abi.arg_regs.len) total_gprs - call_abi.arg_regs.len else 0;
                        stack_arg_bytes = @intCast(((overflow_gprs * 8) + 15) & ~@as(usize, 15));
                        if (stack_arg_bytes > 0) {
                            try x64Push(&buf, allocator, x64_enc.subImm32(4, stack_arg_bytes));
                        }
                        if (overflow_gprs > 0) {
                            var ov_gpr_i: usize = 0;
                            for (0..i.arg_count) |k| {
                                if (func.vregClass(i.args[k]) == .gpr) {
                                    if (ov_gpr_i >= call_abi.arg_regs.len) {
                                        const ov_disp: i32 = @intCast((ov_gpr_i - call_abi.arg_regs.len) * 8);
                                        const vr = try getReg.load(&buf, allocator, plan, i.args[k], scratch, saved_count);
                                        try x64Push(&buf, allocator, x64_enc.storeDisp32(4, ov_disp, vr));
                                    }
                                    ov_gpr_i += 1;
                                }
                            }
                        }
                    }
                    var g_srcs: [8]u4 = @splat(0);
                    var g_dsts: [8]u4 = @splat(0);
                    var g_cnt: usize = 0;
                    var f_srcs: [8]u4 = @splat(0);
                    var f_dsts: [8]u4 = @splat(0);
                    var f_cnt: usize = 0;
                    var arg_slot: [16]u4 = @splat(0);
                    var arg_is_reg: [16]bool = @splat(false);
                    var gpr_i: usize = 0;
                    var fpr_i: usize = 0;
                    for (0..i.arg_count) |k| {
                        switch (func.vregClass(i.args[k])) {
                            .gpr => {
                                const idx = if (is_windows) k else gpr_i;
                                if (idx < call_abi.arg_regs.len) {
                                    const dst_r: u4 = @intCast(call_abi.arg_regs[idx]);
                                    arg_slot[k] = dst_r;
                                    arg_is_reg[k] = true;
                                    if (plan.locationOf(i.args[k]) == .reg) {
                                        g_srcs[g_cnt] = @intCast(plan.locationOf(i.args[k]).reg);
                                        g_dsts[g_cnt] = dst_r;
                                        g_cnt += 1;
                                    }
                                }
                                gpr_i += 1;
                            },
                            .fpr => {
                                const idx = if (is_windows) k else fpr_i;
                                if (idx < call_abi.fp_arg_regs.len) {
                                    const dst_fr: u4 = @intCast(call_abi.fp_arg_regs[idx]);
                                    arg_slot[k] = dst_fr;
                                    arg_is_reg[k] = true;
                                    if (plan.locationOf(i.args[k]) == .freg) {
                                        f_srcs[f_cnt] = @intCast(plan.locationOf(i.args[k]).freg);
                                        f_dsts[f_cnt] = dst_fr;
                                        f_cnt += 1;
                                    }
                                }
                                fpr_i += 1;
                            },
                            .vec128 => unreachable, // builtin calls pass vector args as GPR pairs
                        }
                    }
                    try x64EmitParallelMoves(&buf, allocator, g_srcs[0..g_cnt], g_dsts[0..g_cnt], scratch);
                    try x64EmitParallelFpMoves(&buf, allocator, f_srcs[0..f_cnt], f_dsts[0..f_cnt], fp_sc0);
                    for (0..i.arg_count) |k| {
                        if (arg_is_reg[k] and plan.locationOf(i.args[k]) == .spill) {
                            const slot = plan.locationOf(i.args[k]).spill;
                            switch (func.vregClass(i.args[k])) {
                                .gpr => try x64Push(&buf, allocator, x64_enc.loadDisp32(arg_slot[k], 5, spillDisp(saved_count, slot))),
                                .fpr => try x64Push(&buf, allocator, x64_enc.movsdLoadDisp32(arg_slot[k], 5, spillDisp(saved_count, slot))),
                                .vec128 => unreachable, // builtin calls pass vector args as GPR pairs
                            }
                        }
                    }
                    try builtin_call_patches.append(allocator, .{
                        .instr_offset = buf.items.len,
                        .builtin_fn = i.builtin_fn,
                    });
                    try x64Push(&buf, allocator, x64_enc.callRel32(0));
                    if (stack_arg_bytes > 0) {
                        try x64Push(&buf, allocator, x64_enc.addImm32(4, stack_arg_bytes));
                    }
                    var r_srcs: [2]u4 = @splat(0);
                    var r_dsts: [2]u4 = @splat(0);
                    var r_cnt: usize = 0;
                    var fr_srcs: [2]u4 = @splat(0);
                    var fr_dsts: [2]u4 = @splat(0);
                    var fr_cnt: usize = 0;
                    var g_ret_i: usize = 0;
                    var f_ret_i: usize = 0;
                    for (0..i.ret_count) |k| {
                        switch (func.vregClass(i.rets[k])) {
                            .gpr => {
                                const rr: u4 = @intCast(call_abi.ret_regs[g_ret_i]);
                                g_ret_i += 1;
                                switch (plan.locationOf(i.rets[k])) {
                                    .spill => |slot| try x64Push(&buf, allocator, x64_enc.storeDisp32(5, spillDisp(saved_count, slot), rr)),
                                    .reg => |dr| {
                                        r_srcs[r_cnt] = rr;
                                        r_dsts[r_cnt] = @intCast(dr);
                                        r_cnt += 1;
                                    },
                                    .freg, .vreg, .vspill, .unassigned => {},
                                }
                            },
                            .fpr => {
                                const frr: u4 = @intCast(call_abi.fp_ret_regs[f_ret_i]);
                                f_ret_i += 1;
                                switch (plan.locationOf(i.rets[k])) {
                                    .spill => |slot| try x64Push(&buf, allocator, x64_enc.movsdStoreDisp32(5, spillDisp(saved_count, slot), frr)),
                                    .freg => |dfr| {
                                        fr_srcs[fr_cnt] = frr;
                                        fr_dsts[fr_cnt] = @intCast(dfr);
                                        fr_cnt += 1;
                                    },
                                    .reg, .vreg, .vspill, .unassigned => {},
                                }
                            },
                            .vec128 => unreachable, // builtin calls return vectors as GPR pairs
                        }
                    }
                    try x64EmitParallelMoves(&buf, allocator, r_srcs[0..r_cnt], r_dsts[0..r_cnt], scratch);
                    try x64EmitParallelFpMoves(&buf, allocator, fr_srcs[0..fr_cnt], fr_dsts[0..fr_cnt], fp_sc0);
                },
                .call_runtime_symbol => |i| {
                    const call_abi = InternalAbi.abiSpec(isa, .c_abi);
                    var g_srcs: [4]u4 = @splat(0);
                    var g_dsts: [4]u4 = @splat(0);
                    var g_cnt: usize = 0;
                    for (0..i.arg_count) |k| {
                        if (plan.locationOf(i.args[k]) == .reg) {
                            g_srcs[g_cnt] = @intCast(plan.locationOf(i.args[k]).reg);
                            g_dsts[g_cnt] = @intCast(call_abi.arg_regs[k]);
                            g_cnt += 1;
                        }
                    }
                    try x64EmitParallelMoves(&buf, allocator, g_srcs[0..g_cnt], g_dsts[0..g_cnt], scratch);
                    for (0..i.arg_count) |k| {
                        if (plan.locationOf(i.args[k]) == .spill) {
                            const slot = plan.locationOf(i.args[k]).spill;
                            try x64Push(&buf, allocator, x64_enc.loadDisp32(@intCast(call_abi.arg_regs[k]), 5, spillDisp(saved_count, slot)));
                        }
                    }
                    try runtime_call_patches.append(allocator, .{
                        .instr_offset = buf.items.len,
                        .symbol = i.symbol,
                    });
                    try x64Push(&buf, allocator, x64_enc.callRel32(0));
                    if (i.ret_count > 0) {
                        const rr: u4 = @intCast(call_abi.ret_regs[0]);
                        switch (plan.locationOf(i.rets[0])) {
                            .spill => |slot| try x64Push(&buf, allocator, x64_enc.storeDisp32(5, spillDisp(saved_count, slot), rr)),
                            .reg => |dr| {
                                if (@as(u4, @intCast(dr)) != rr) {
                                    try x64Push(&buf, allocator, x64_enc.movRR(@intCast(dr), rr));
                                }
                            },
                            .freg, .vreg, .vspill, .unassigned => {},
                        }
                    }
                },
                .call_indirect => |i| {
                    const call_abi = InternalAbi.abiSpec(isa, if (i.is_c_abi) .c_abi else .roc_internal);
                    const target_reg: u4 = 0; // RAX is never an argument register in SysV/Win64 C ABI or roc_internal
                    var stack_arg_bytes: i32 = 0;
                    if (is_windows and i.arg_count > call_abi.arg_regs.len) {
                        const overflow_args = i.arg_count - call_abi.arg_regs.len;
                        stack_arg_bytes = @intCast(((32 + overflow_args * 8) + 15) & ~@as(usize, 15));
                        try x64Push(&buf, allocator, x64_enc.subImm32(4, stack_arg_bytes));
                        for (call_abi.arg_regs.len..i.arg_count) |k| {
                            const ov_disp: i32 = @intCast(32 + (k - call_abi.arg_regs.len) * 8);
                            switch (func.vregClass(i.args[k])) {
                                .gpr => {
                                    const vr = try getReg.load(&buf, allocator, plan, i.args[k], scratch, saved_count);
                                    try x64Push(&buf, allocator, x64_enc.storeDisp32(4, ov_disp, vr));
                                },
                                .fpr => {
                                    const fr = try getFReg.load(&buf, allocator, plan, i.args[k], fp_sc0, saved_count);
                                    try x64Push(&buf, allocator, x64_enc.movsdStoreDisp32(4, ov_disp, fr));
                                },
                                .vec128 => unreachable, // indirect calls pass vector args as GPR pairs or by pointer
                            }
                        }
                    }
                    var g_srcs: [8]u4 = @splat(0);
                    var g_dsts: [8]u4 = @splat(0);
                    var g_cnt: usize = 0;
                    var f_srcs: [8]u4 = @splat(0);
                    var f_dsts: [8]u4 = @splat(0);
                    var f_cnt: usize = 0;
                    var g_idx: usize = 0;
                    var f_idx: usize = 0;
                    if (plan.locationOf(i.callee) == .reg) {
                        g_srcs[g_cnt] = @intCast(plan.locationOf(i.callee).reg);
                        g_dsts[g_cnt] = target_reg;
                        g_cnt += 1;
                    }
                    for (0..i.arg_count) |k| {
                        const arg_vr = i.args[k];
                        const loc = plan.locationOf(arg_vr);
                        switch (func.vregClass(arg_vr)) {
                            .gpr => {
                                const idx = if (is_windows and i.is_c_abi) k else g_idx;
                                if (idx < call_abi.arg_regs.len and loc == .reg) {
                                    g_srcs[g_cnt] = @intCast(loc.reg);
                                    g_dsts[g_cnt] = @intCast(call_abi.arg_regs[idx]);
                                    g_cnt += 1;
                                }
                                g_idx += 1;
                            },
                            .fpr => {
                                const idx = if (is_windows and i.is_c_abi) k else f_idx;
                                if (idx < call_abi.fp_arg_regs.len and loc == .freg) {
                                    f_srcs[f_cnt] = @intCast(loc.freg);
                                    f_dsts[f_cnt] = @intCast(call_abi.fp_arg_regs[idx]);
                                    f_cnt += 1;
                                }
                                f_idx += 1;
                            },
                            .vec128 => unreachable, // indirect calls pass vector args as GPR pairs or by pointer
                        }
                    }
                    try x64EmitParallelMoves(&buf, allocator, g_srcs[0..g_cnt], g_dsts[0..g_cnt], scratch);
                    try x64EmitParallelFpMoves(&buf, allocator, f_srcs[0..f_cnt], f_dsts[0..f_cnt], fp_sc0);
                    if (plan.locationOf(i.callee) == .spill) {
                        try x64Push(&buf, allocator, x64_enc.loadDisp32(target_reg, 5, spillDisp(saved_count, plan.locationOf(i.callee).spill)));
                    }
                    g_idx = 0;
                    f_idx = 0;
                    for (0..i.arg_count) |k| {
                        const arg_vr = i.args[k];
                        const loc = plan.locationOf(arg_vr);
                        switch (func.vregClass(arg_vr)) {
                            .gpr => {
                                const idx = if (is_windows and i.is_c_abi) k else g_idx;
                                if (idx < call_abi.arg_regs.len and loc == .spill) {
                                    try x64Push(&buf, allocator, x64_enc.loadDisp32(@intCast(call_abi.arg_regs[idx]), 5, spillDisp(saved_count, loc.spill)));
                                }
                                g_idx += 1;
                            },
                            .fpr => {
                                const idx = if (is_windows and i.is_c_abi) k else f_idx;
                                if (idx < call_abi.fp_arg_regs.len and loc == .spill) {
                                    try x64Push(&buf, allocator, x64_enc.movsdLoadDisp32(@intCast(call_abi.fp_arg_regs[idx]), 5, spillDisp(saved_count, loc.spill)));
                                }
                                f_idx += 1;
                            },
                            .vec128 => unreachable, // indirect calls pass vector args as GPR pairs or by pointer
                        }
                    }
                    try x64Push(&buf, allocator, x64_enc.callReg(target_reg));
                    if (stack_arg_bytes > 0) {
                        try x64Push(&buf, allocator, x64_enc.addImm32(4, stack_arg_bytes));
                    }
                    var r_srcs: [3]u4 = @splat(0);
                    var r_dsts: [3]u4 = @splat(0);
                    var r_cnt: usize = 0;
                    var fr_srcs: [3]u4 = @splat(0);
                    var fr_dsts: [3]u4 = @splat(0);
                    var fr_cnt: usize = 0;
                    var rg_idx: usize = 0;
                    var rf_idx: usize = 0;
                    for (0..i.ret_count) |k| {
                        const ret_vr = i.rets[k];
                        const loc = plan.locationOf(ret_vr);
                        switch (func.vregClass(ret_vr)) {
                            .gpr => {
                                const rr: u4 = @intCast(call_abi.ret_regs[rg_idx]);
                                rg_idx += 1;
                                switch (loc) {
                                    .spill => |slot| try x64Push(&buf, allocator, x64_enc.storeDisp32(5, spillDisp(saved_count, slot), rr)),
                                    .reg => |dr| {
                                        r_srcs[r_cnt] = rr;
                                        r_dsts[r_cnt] = @intCast(dr);
                                        r_cnt += 1;
                                    },
                                    .freg, .vreg, .vspill, .unassigned => {},
                                }
                            },
                            .fpr => {
                                const frr: u4 = @intCast(call_abi.fp_ret_regs[rf_idx]);
                                rf_idx += 1;
                                switch (loc) {
                                    .spill => |slot| try x64Push(&buf, allocator, x64_enc.movsdStoreDisp32(5, spillDisp(saved_count, slot), frr)),
                                    .freg => |dr| {
                                        fr_srcs[fr_cnt] = frr;
                                        fr_dsts[fr_cnt] = @intCast(dr);
                                        fr_cnt += 1;
                                    },
                                    .reg, .vreg, .vspill, .unassigned => {},
                                }
                            },
                            .vec128 => unreachable, // indirect calls return vectors as GPR pairs or sret
                        }
                    }
                    try x64EmitParallelMoves(&buf, allocator, r_srcs[0..r_cnt], r_dsts[0..r_cnt], scratch);
                    try x64EmitParallelFpMoves(&buf, allocator, fr_srcs[0..fr_cnt], fr_dsts[0..fr_cnt], fp_sc0);
                },
                .vmov => |i| {
                    var temps: SimdEmit.X64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_disp = simd_scratch_disp,
                        .scratch_regs = .{ fp_sc0, fp_sc1 },
                        .protected_mask = getVec.regBit(plan, i.dst) | getVec.regBit(plan, i.src),
                    };
                    const sr = try getVec.loadWithTemps(&buf, allocator, plan, i.src, &temps, vec_spill_end);
                    const dr = try getVec.dstWithTemps(plan, i.dst, &temps);
                    try SimdEmit.x64VMov(&buf, allocator, dr, sr);
                    try getVec.commit(&buf, allocator, plan, i.dst, dr, vec_spill_end);
                    try temps.releaseAll();
                },
                .vconst => |i| {
                    var temps: SimdEmit.X64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_disp = simd_scratch_disp,
                        .scratch_regs = .{ fp_sc0, fp_sc1 },
                        .protected_mask = getVec.regBit(plan, i.dst),
                    };
                    const dr = try getVec.dstWithTemps(plan, i.dst, &temps);
                    try SimdEmit.x64VConst(&buf, allocator, is_baseline_v1, dr, i.lo, i.hi, scratch, &temps);
                    try getVec.commit(&buf, allocator, plan, i.dst, dr, vec_spill_end);
                    try temps.releaseAll();
                },
                .vload128 => |i| {
                    var temps: SimdEmit.X64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_disp = simd_scratch_disp,
                        .scratch_regs = .{ fp_sc0, fp_sc1 },
                        .protected_mask = getVec.regBit(plan, i.dst),
                    };
                    const br = try getReg.load(&buf, allocator, plan, i.base, scratch, saved_count);
                    const dr = try getVec.dstWithTemps(plan, i.dst, &temps);
                    try SimdEmit.x64VLoad(&buf, allocator, dr, br, i.offset_bytes);
                    try getVec.commit(&buf, allocator, plan, i.dst, dr, vec_spill_end);
                    try temps.releaseAll();
                },
                .vstore128 => |i| {
                    var temps: SimdEmit.X64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_disp = simd_scratch_disp,
                        .scratch_regs = .{ fp_sc0, fp_sc1 },
                        .protected_mask = getVec.regBit(plan, i.value),
                    };
                    const br = try getReg.load(&buf, allocator, plan, i.base, scratch, saved_count);
                    const vr = try getVec.loadWithTemps(&buf, allocator, plan, i.value, &temps, vec_spill_end);
                    try SimdEmit.x64VStore(&buf, allocator, br, i.offset_bytes, vr);
                    try temps.releaseAll();
                },
                .mem_copy => |i| {
                    const sz: u32 = i.size_bytes;
                    const src_loc = plan.locationOf(i.src);
                    const dst_loc = plan.locationOf(i.dst);
                    if (sz >= 16) {
                        const loop_bytes: u32 = sz & ~@as(u32, 31);
                        if (loop_bytes > 0 and src_loc == .reg and dst_loc == .reg) {
                            const sr: u4 = @intCast(src_loc.reg);
                            const dr: u4 = @intCast(dst_loc.reg);
                            try x64Push(&buf, allocator, x64_enc.movImm64(scratch, @intCast(loop_bytes)));
                            const loop_top: usize = buf.items.len;
                            try x64Push(&buf, allocator, x64_enc.subImm32(scratch, 32));
                            try SimdEmit.x64VLoadIdx8(&buf, allocator, fp_sc0, sr, scratch, 0);
                            try SimdEmit.x64VLoadIdx8(&buf, allocator, fp_sc1, sr, scratch, 16);
                            try SimdEmit.x64VStoreIdx8(&buf, allocator, dr, scratch, 0, fp_sc0);
                            try SimdEmit.x64VStoreIdx8(&buf, allocator, dr, scratch, 16, fp_sc1);
                            const rel: i32 = @as(i32, @intCast(loop_top)) - @as(i32, @intCast(buf.items.len + 6));
                            try x64Push(&buf, allocator, x64_enc.jccRel32(0x5, rel));
                        } else if (loop_bytes > 0) {
                            var off: u32 = 0;
                            while (off < loop_bytes) : (off += 32) {
                                const sr = try getReg.load(&buf, allocator, plan, i.src, scratch, saved_count);
                                try SimdEmit.x64VLoad(&buf, allocator, fp_sc0, sr, @intCast(off));
                                try SimdEmit.x64VLoad(&buf, allocator, fp_sc1, sr, @intCast(off + 16));
                                const dr = try getReg.load(&buf, allocator, plan, i.dst, scratch, saved_count);
                                try SimdEmit.x64VStore(&buf, allocator, dr, @intCast(off), fp_sc0);
                                try SimdEmit.x64VStore(&buf, allocator, dr, @intCast(off + 16), fp_sc1);
                            }
                        }
                        const rem: u32 = sz & 31;
                        if (rem > 0) {
                            if (rem > 16 and sz >= 32) {
                                const off: i32 = @intCast(sz - 32);
                                const sr = try getReg.load(&buf, allocator, plan, i.src, scratch, saved_count);
                                try SimdEmit.x64VLoad(&buf, allocator, fp_sc0, sr, off);
                                try SimdEmit.x64VLoad(&buf, allocator, fp_sc1, sr, off + 16);
                                const dr = try getReg.load(&buf, allocator, plan, i.dst, scratch, saved_count);
                                try SimdEmit.x64VStore(&buf, allocator, dr, off, fp_sc0);
                                try SimdEmit.x64VStore(&buf, allocator, dr, off + 16, fp_sc1);
                            } else if (rem > 16) {
                                const off2: i32 = @intCast(sz - 16);
                                const sr = try getReg.load(&buf, allocator, plan, i.src, scratch, saved_count);
                                try SimdEmit.x64VLoad(&buf, allocator, fp_sc0, sr, 0);
                                try SimdEmit.x64VLoad(&buf, allocator, fp_sc1, sr, off2);
                                const dr = try getReg.load(&buf, allocator, plan, i.dst, scratch, saved_count);
                                try SimdEmit.x64VStore(&buf, allocator, dr, 0, fp_sc0);
                                try SimdEmit.x64VStore(&buf, allocator, dr, off2, fp_sc1);
                            } else {
                                const off: i32 = @intCast(sz - 16);
                                const sr = try getReg.load(&buf, allocator, plan, i.src, scratch, saved_count);
                                try SimdEmit.x64VLoad(&buf, allocator, fp_sc0, sr, off);
                                const dr = try getReg.load(&buf, allocator, plan, i.dst, scratch, saved_count);
                                try SimdEmit.x64VStore(&buf, allocator, dr, off, fp_sc0);
                            }
                        }
                    } else if (sz > 0) {
                        return error.UnsupportedStmt;
                    }
                },
                .vsplat => |i| {
                    var temps: SimdEmit.X64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_disp = simd_scratch_disp,
                        .scratch_regs = .{ fp_sc0, fp_sc1 },
                        .protected_mask = getVec.regBit(plan, i.dst),
                    };
                    if (i.kind.isFloat()) {
                        const sr = try getFReg.load(&buf, allocator, plan, i.src, fp_sc0, saved_count);
                        temps.protected_mask |= (@as(u32, 1) << sr);
                        const dr = try getVec.dstWithTemps(plan, i.dst, &temps);
                        try SimdEmit.x64VSplatFloat(&buf, allocator, is_baseline_v1, dr, sr, i.kind);
                        try getVec.commit(&buf, allocator, plan, i.dst, dr, vec_spill_end);
                    } else {
                        const sr = try getReg.load(&buf, allocator, plan, i.src, scratch, saved_count);
                        const dr = try getVec.dstWithTemps(plan, i.dst, &temps);
                        try SimdEmit.x64VSplat(&buf, allocator, is_baseline_v1, dr, sr, i.kind);
                        try getVec.commit(&buf, allocator, plan, i.dst, dr, vec_spill_end);
                    }
                    try temps.releaseAll();
                },
                .vpack_f64x2 => |i| {
                    var temps: SimdEmit.X64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_disp = simd_scratch_disp,
                        .scratch_regs = .{ fp_sc0, fp_sc1 },
                        .protected_mask = getVec.regBit(plan, i.dst),
                    };
                    const lor = try getFReg.load(&buf, allocator, plan, i.lo, fp_sc0, saved_count);
                    const hir = try getFReg.load(&buf, allocator, plan, i.hi, fp_sc1, saved_count);
                    temps.protected_mask |= (@as(u32, 1) << lor) | (@as(u32, 1) << hir);
                    const dr = try getVec.dstWithTemps(plan, i.dst, &temps);
                    try SimdEmit.x64VPackF64x2(&buf, allocator, is_baseline_v1, dr, lor, hir, &temps);
                    try getVec.commit(&buf, allocator, plan, i.dst, dr, vec_spill_end);
                    try temps.releaseAll();
                },
                .vfrom_u128 => |i| {
                    var temps: SimdEmit.X64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_disp = simd_scratch_disp,
                        .scratch_regs = .{ fp_sc0, fp_sc1 },
                        .protected_mask = getVec.regBit(plan, i.dst),
                    };
                    const lo_spilled = plan.locationOf(i.lo) == .spill;
                    const hi_spilled = plan.locationOf(i.hi) == .spill;
                    const lor = try getReg.load(&buf, allocator, plan, i.lo, scratch, saved_count);
                    var saved_rax = false;
                    var hir: u4 = undefined;
                    if (lo_spilled and hi_spilled) {
                        saved_rax = true;
                        try x64Push(&buf, allocator, x64_enc.storeDisp32(5, simd_scratch_disp + 80, 0));
                        hir = try getReg.load(&buf, allocator, plan, i.hi, 0, saved_count);
                    } else {
                        hir = try getReg.load(&buf, allocator, plan, i.hi, scratch, saved_count);
                    }
                    const dr = try getVec.dstWithTemps(plan, i.dst, &temps);
                    try SimdEmit.x64VFromU128(&buf, allocator, dr, lor, hir, &temps);
                    if (saved_rax) {
                        try x64Push(&buf, allocator, x64_enc.loadDisp32(0, 5, simd_scratch_disp + 80));
                    }
                    try getVec.commit(&buf, allocator, plan, i.dst, dr, vec_spill_end);
                    try temps.releaseAll();
                },
                .vto_u128 => |i| {
                    var temps: SimdEmit.X64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_disp = simd_scratch_disp,
                        .scratch_regs = .{ fp_sc0, fp_sc1 },
                        .protected_mask = getVec.regBit(plan, i.src),
                    };
                    const sr = try getVec.loadWithTemps(&buf, allocator, plan, i.src, &temps, vec_spill_end);
                    const dlo = getReg.dstReg(plan, i.dst_lo, scratch);
                    try SimdEmit.x64VExtractLane(&buf, allocator, is_baseline_v1, dlo, sr, .u64x2, 0, &temps);
                    try getReg.commit(&buf, allocator, plan, i.dst_lo, dlo, saved_count);
                    const dhi = getReg.dstReg(plan, i.dst_hi, scratch);
                    try SimdEmit.x64VExtractLane(&buf, allocator, is_baseline_v1, dhi, sr, .u64x2, 1, &temps);
                    try getReg.commit(&buf, allocator, plan, i.dst_hi, dhi, saved_count);
                    try temps.releaseAll();
                },
                .vextract_lane => |i| {
                    var temps: SimdEmit.X64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_disp = simd_scratch_disp,
                        .scratch_regs = .{ fp_sc0, fp_sc1 },
                        .protected_mask = getVec.regBit(plan, i.src) | (if (i.kind.isFloat()) getVec.regBit(plan, i.dst) else 0),
                    };
                    const sr = try getVec.loadWithTemps(&buf, allocator, plan, i.src, &temps, vec_spill_end);
                    if (i.kind.isFloat()) {
                        const dr = getFReg.dstReg(plan, i.dst, fp_sc0);
                        try SimdEmit.x64VExtractLaneFloat(&buf, allocator, is_baseline_v1, dr, sr, i.kind, i.lane);
                        try getFReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                    } else {
                        const dr = getReg.dstReg(plan, i.dst, scratch);
                        try SimdEmit.x64VExtractLane(&buf, allocator, is_baseline_v1, dr, sr, i.kind, i.lane, &temps);
                        try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                    }
                    try temps.releaseAll();
                },
                .vbitmask => |i| {
                    var temps: SimdEmit.X64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_disp = simd_scratch_disp,
                        .scratch_regs = .{ fp_sc0, fp_sc1 },
                        .protected_mask = getVec.regBit(plan, i.src),
                    };
                    const sr = try getVec.loadWithTemps(&buf, allocator, plan, i.src, &temps, vec_spill_end);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    const need_alt = (dr == scratch);
                    const gsc: u4 = if (need_alt) 0 else scratch;
                    if (need_alt) try x64Push(&buf, allocator, x64_enc.storeDisp32(5, simd_scratch_disp + 80, gsc));
                    try SimdEmit.x64VBitmask(&buf, allocator, is_baseline_v1, dr, sr, i.kind, gsc, &temps);
                    if (need_alt) try x64Push(&buf, allocator, x64_enc.loadDisp32(gsc, 5, simd_scratch_disp + 80));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                    try temps.releaseAll();
                },
                .vsum_lanes => |i| {
                    var temps: SimdEmit.X64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_disp = simd_scratch_disp,
                        .scratch_regs = .{ fp_sc0, fp_sc1 },
                        .protected_mask = getVec.regBit(plan, i.src),
                    };
                    const sr = try getVec.loadWithTemps(&buf, allocator, plan, i.src, &temps, vec_spill_end);
                    const dr = getReg.dstReg(plan, i.dst, scratch);
                    const need_alt = (dr == scratch);
                    const gsc: u4 = if (need_alt) 0 else scratch;
                    if (need_alt) try x64Push(&buf, allocator, x64_enc.storeDisp32(5, simd_scratch_disp + 80, gsc));
                    try SimdEmit.x64VSumLanes(&buf, allocator, is_baseline_v1, dr, sr, i.kind, gsc, &temps);
                    if (need_alt) try x64Push(&buf, allocator, x64_enc.loadDisp32(gsc, 5, simd_scratch_disp + 80));
                    try getReg.commit(&buf, allocator, plan, i.dst, dr, saved_count);
                    try temps.releaseAll();
                },
                .vunop => |i| {
                    var temps: SimdEmit.X64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_disp = simd_scratch_disp,
                        .scratch_regs = .{ fp_sc0, fp_sc1 },
                        .protected_mask = getVec.regBit(plan, i.dst) | getVec.regBit(plan, i.src),
                    };
                    const sr = try getVec.loadWithTemps(&buf, allocator, plan, i.src, &temps, vec_spill_end);
                    const dr = try getVec.dstWithTemps(plan, i.dst, &temps);
                    try SimdEmit.x64VUnop(&buf, allocator, is_baseline_v1, i.op, dr, sr, i.kind, i.dst_kind, scratch, &temps);
                    try getVec.commit(&buf, allocator, plan, i.dst, dr, vec_spill_end);
                    try temps.releaseAll();
                },
                .vbinop => |i| {
                    var temps: SimdEmit.X64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_disp = simd_scratch_disp,
                        .scratch_regs = .{ fp_sc0, fp_sc1 },
                        .protected_mask = getVec.regBit(plan, i.dst) | getVec.regBit(plan, i.lhs) | getVec.regBit(plan, i.rhs),
                    };
                    const lr = try getVec.loadWithTemps(&buf, allocator, plan, i.lhs, &temps, vec_spill_end);
                    const rr = try getVec.loadWithTemps(&buf, allocator, plan, i.rhs, &temps, vec_spill_end);
                    const dr = try getVec.dstWithTemps(plan, i.dst, &temps);
                    try SimdEmit.x64VBinop(&buf, allocator, is_baseline_v1, i.op, dr, lr, rr, i.kind, i.dst_kind, scratch, &temps);
                    try getVec.commit(&buf, allocator, plan, i.dst, dr, vec_spill_end);
                    try temps.releaseAll();
                },
                .vbit_select => |i| {
                    var temps: SimdEmit.X64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_disp = simd_scratch_disp,
                        .scratch_regs = .{ fp_sc0, fp_sc1 },
                        .protected_mask = getVec.regBit(plan, i.dst) | getVec.regBit(plan, i.mask) | getVec.regBit(plan, i.on_true) | getVec.regBit(plan, i.on_false),
                    };
                    const mr = try getVec.loadWithTemps(&buf, allocator, plan, i.mask, &temps, vec_spill_end);
                    const tr = try getVec.loadWithTemps(&buf, allocator, plan, i.on_true, &temps, vec_spill_end);
                    const fr = try getVec.loadWithTemps(&buf, allocator, plan, i.on_false, &temps, vec_spill_end);
                    const dr = try getVec.dstWithTemps(plan, i.dst, &temps);
                    try SimdEmit.x64VBitSelect(&buf, allocator, is_baseline_v1, dr, mr, tr, fr, &temps);
                    try getVec.commit(&buf, allocator, plan, i.dst, dr, vec_spill_end);
                    try temps.releaseAll();
                },
                .vext_imm => |i| {
                    var temps: SimdEmit.X64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_disp = simd_scratch_disp,
                        .scratch_regs = .{ fp_sc0, fp_sc1 },
                        .protected_mask = getVec.regBit(plan, i.dst) | getVec.regBit(plan, i.lhs) | getVec.regBit(plan, i.rhs),
                    };
                    const lr = try getVec.loadWithTemps(&buf, allocator, plan, i.lhs, &temps, vec_spill_end);
                    const rr = try getVec.loadWithTemps(&buf, allocator, plan, i.rhs, &temps, vec_spill_end);
                    const dr = try getVec.dstWithTemps(plan, i.dst, &temps);
                    try SimdEmit.x64VExtImm(&buf, allocator, is_baseline_v1, dr, lr, rr, i.shift, &temps);
                    try getVec.commit(&buf, allocator, plan, i.dst, dr, vec_spill_end);
                    try temps.releaseAll();
                },
                .vshift => |i| {
                    var temps: SimdEmit.X64TempVecs = .{
                        .buf = &buf,
                        .allocator = allocator,
                        .scratch_disp = simd_scratch_disp,
                        .scratch_regs = .{ fp_sc0, fp_sc1 },
                        .protected_mask = getVec.regBit(plan, i.dst) | getVec.regBit(plan, i.vec),
                    };
                    const vr = try getVec.loadWithTemps(&buf, allocator, plan, i.vec, &temps, vec_spill_end);
                    const cr = try getReg.load(&buf, allocator, plan, i.count, scratch, saved_count);
                    const need_alt = (cr == scratch);
                    const gsc: u4 = if (need_alt) 0 else scratch;
                    if (need_alt) try x64Push(&buf, allocator, x64_enc.storeDisp32(5, simd_scratch_disp + 80, gsc));
                    const dr = try getVec.dstWithTemps(plan, i.dst, &temps);
                    try SimdEmit.x64VShift(&buf, allocator, is_baseline_v1, i.op, dr, vr, cr, i.kind, gsc, &temps);
                    if (need_alt) try x64Push(&buf, allocator, x64_enc.loadDisp32(gsc, 5, simd_scratch_disp + 80));
                    try getVec.commit(&buf, allocator, plan, i.dst, dr, vec_spill_end);
                    try temps.releaseAll();
                },
            }
        }

        switch (blk.term) {
            .jump => |target| {
                if (next_bid == null or next_bid.? != target) {
                    try x64Push(&buf, allocator, x64_enc.jmpRel32(0));
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = target });
                }
            },
            .branch_nz => |b| {
                const cr = try getReg.load(&buf, allocator, plan, b.cond, scratch, saved_count);
                try x64Push(&buf, allocator, x64_enc.andRR(cr, cr));
                if (next_bid != null and next_bid.? == b.if_zero) {
                    try x64Push(&buf, allocator, x64_enc.jccRel32(0x5, 0)); // JNE
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = b.if_nonzero });
                } else if (next_bid != null and next_bid.? == b.if_nonzero) {
                    try x64Push(&buf, allocator, x64_enc.jccRel32(0x4, 0)); // JE
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = b.if_zero });
                } else {
                    try x64Push(&buf, allocator, x64_enc.jccRel32(0x5, 0));
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = b.if_nonzero });
                    try x64Push(&buf, allocator, x64_enc.jmpRel32(0));
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = b.if_zero });
                }
            },
            .branch_cmp => |b| {
                const lr = try getReg.load(&buf, allocator, plan, b.lhs, scratch, saved_count);
                const rr = try getReg.load(&buf, allocator, plan, b.rhs, scratch, saved_count);
                try x64Push(&buf, allocator, x64_enc.cmpRR(lr, rr));
                const cc = x64CondCode(b.cond);
                if (next_bid != null and next_bid.? == b.if_false) {
                    try x64Push(&buf, allocator, x64_enc.jccRel32(cc, 0));
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = b.if_true });
                } else if (next_bid != null and next_bid.? == b.if_true) {
                    try x64Push(&buf, allocator, x64_enc.jccRel32(cc ^ 1, 0));
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = b.if_false });
                } else {
                    try x64Push(&buf, allocator, x64_enc.jccRel32(cc, 0));
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = b.if_true });
                    try x64Push(&buf, allocator, x64_enc.jmpRel32(0));
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = b.if_false });
                }
            },
            .branch_cmp_imm => |b| {
                const lr = try getReg.load(&buf, allocator, plan, b.lhs, scratch, saved_count);
                if (b.imm >= std.math.minInt(i32) and b.imm <= std.math.maxInt(i32)) {
                    try x64Push(&buf, allocator, x64_enc.cmpImm32(lr, @intCast(b.imm)));
                } else {
                    try x64Push(&buf, allocator, x64_enc.movImm64(scratch, @bitCast(b.imm)));
                    try x64Push(&buf, allocator, x64_enc.cmpRR(lr, scratch));
                }
                const cc = x64CondCode(b.cond);
                if (next_bid != null and next_bid.? == b.if_false) {
                    try x64Push(&buf, allocator, x64_enc.jccRel32(cc, 0));
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = b.if_true });
                } else if (next_bid != null and next_bid.? == b.if_true) {
                    try x64Push(&buf, allocator, x64_enc.jccRel32(cc ^ 1, 0));
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = b.if_false });
                } else {
                    try x64Push(&buf, allocator, x64_enc.jccRel32(cc, 0));
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = b.if_true });
                    try x64Push(&buf, allocator, x64_enc.jmpRel32(0));
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = b.if_false });
                }
            },
            .branch_bit => |b| {
                const lr = try getReg.load(&buf, allocator, plan, b.lhs, scratch, saved_count);
                var cc_set: u4 = undefined;
                if (b.bit < 31) {
                    try x64EmitTestImm32(&buf, allocator, lr, @as(i32, 1) << @intCast(b.bit));
                    cc_set = 0x5; // JNZ (ZF == 0 -> bit set)
                } else {
                    try x64EmitBtImm8(&buf, allocator, lr, b.bit);
                    cc_set = 0x2; // JC (CF == 1 -> bit set)
                }
                if (next_bid != null and next_bid.? == b.if_clear) {
                    try x64Push(&buf, allocator, x64_enc.jccRel32(cc_set, 0));
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = b.if_set });
                } else if (next_bid != null and next_bid.? == b.if_set) {
                    try x64Push(&buf, allocator, x64_enc.jccRel32(cc_set ^ 1, 0));
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = b.if_clear });
                } else {
                    try x64Push(&buf, allocator, x64_enc.jccRel32(cc_set, 0));
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = b.if_set });
                    try x64Push(&buf, allocator, x64_enc.jmpRel32(0));
                    try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = b.if_clear });
                }
            },
            .branch_fcmp => |b| {
                const lfr = try getFReg.load(&buf, allocator, plan, b.lhs, fp_sc0, saved_count);
                const rfr = try getFReg.load(&buf, allocator, plan, b.rhs, fp_sc1, saved_count);
                const t_blk = if (b.invert_result) b.if_false else b.if_true;
                const f_blk = if (b.invert_result) b.if_true else b.if_false;
                const swap = b.cond == .lt_s or b.cond == .lt_u or b.cond == .le_s or b.cond == .le_u;
                const a_fr = if (swap) rfr else lfr;
                const b_fr = if (swap) lfr else rfr;
                try x64Push(&buf, allocator, if (b.is_f32) x64_enc.ucomissRR(a_fr, b_fr) else x64_enc.ucomisdRR(a_fr, b_fr));
                switch (b.cond) {
                    .gt_s, .gt_u, .lt_s, .lt_u, .ge_s, .ge_u, .le_s, .le_u => {
                        const cc: u4 = if (b.cond == .gt_s or b.cond == .gt_u or b.cond == .lt_s or b.cond == .lt_u) 0x7 else 0x3; // JA / JAE
                        if (next_bid != null and next_bid.? == f_blk) {
                            try x64Push(&buf, allocator, x64_enc.jccRel32(cc, 0));
                            try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = t_blk });
                        } else if (next_bid != null and next_bid.? == t_blk) {
                            try x64Push(&buf, allocator, x64_enc.jccRel32(cc ^ 1, 0)); // JBE / JB (true on NaN)
                            try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = f_blk });
                        } else {
                            try x64Push(&buf, allocator, x64_enc.jccRel32(cc, 0));
                            try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = t_blk });
                            try x64Push(&buf, allocator, x64_enc.jmpRel32(0));
                            try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = f_blk });
                        }
                    },
                    .eq => {
                        try x64Push(&buf, allocator, x64_enc.jccRel32(0xA, 0)); // JP f_blk (NaN => false)
                        try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = f_blk });
                        try x64Push(&buf, allocator, x64_enc.jccRel32(0x4, 0)); // JE t_blk
                        try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = t_blk });
                        if (next_bid == null or next_bid.? != f_blk) {
                            try x64Push(&buf, allocator, x64_enc.jmpRel32(0));
                            try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = f_blk });
                        }
                    },
                    .ne => {
                        try x64Push(&buf, allocator, x64_enc.jccRel32(0xA, 0)); // JP t_blk (NaN => true)
                        try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = t_blk });
                        try x64Push(&buf, allocator, x64_enc.jccRel32(0x5, 0)); // JNE t_blk
                        try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = t_blk });
                        if (next_bid == null or next_bid.? != f_blk) {
                            try x64Push(&buf, allocator, x64_enc.jmpRel32(0));
                            try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = f_blk });
                        }
                    },
                }
            },
            .jump_table => |jt| {
                // Z3 #270: O(1) PIC dense jump table on x86-64 without clobbering any allocated reg.
                const lr = try getReg.load(&buf, allocator, plan, jt.lhs, scratch, saved_count);
                if (lr != scratch) try x64Push(&buf, allocator, x64_enc.movRR(scratch, lr));
                if (jt.min_val != 0) {
                    if (jt.min_val >= std.math.minInt(i32) and jt.min_val <= std.math.maxInt(i32)) {
                        try x64Push(&buf, allocator, x64_enc.subImm32(scratch, @intCast(jt.min_val)));
                    } else {
                        try x64Push(&buf, allocator, x64_enc.storeDisp32(5, jt_scratch_disp, 0));
                        try x64Push(&buf, allocator, x64_enc.movImm64(0, @bitCast(jt.min_val)));
                        try x64Push(&buf, allocator, x64_enc.subRR(scratch, 0));
                        try x64Push(&buf, allocator, x64_enc.loadDisp32(0, 5, jt_scratch_disp));
                    }
                }
                try x64Push(&buf, allocator, x64_enc.cmpImm32(scratch, @intCast(jt.targets_len)));
                try x64Push(&buf, allocator, x64_enc.jccRel32(0x3, 0)); // JAE default
                try fixups.append(allocator, .{ .rel32_offset = buf.items.len - 4, .next_ip = buf.items.len, .target = jt.default_block });
                // Save RAX to dedicated frame slot, compute PIC target in R11, restore RAX, JMP R11.
                try x64Push(&buf, allocator, x64_enc.storeDisp32(5, jt_scratch_disp, 0));
                // LEA RAX, [RIP + disp32] (7 bytes)
                const lea_disp_off = buf.items.len + 3;
                const lea_bytes = [_]u8{ 0x48, 0x8D, 0x05, 0, 0, 0, 0 };
                try buf.appendSlice(allocator, &lea_bytes);
                const lea_next_ip = buf.items.len;
                // MOVSXD R11, dword ptr [RAX + R11*4] (4 bytes)
                const movsxd_bytes = [_]u8{ 0x4E, 0x63, 0x1C, 0x98 };
                try buf.appendSlice(allocator, &movsxd_bytes);
                // ADD R11, RAX
                try x64Push(&buf, allocator, x64_enc.addRR(scratch, 0));
                // Restore RAX
                try x64Push(&buf, allocator, x64_enc.loadDisp32(0, 5, jt_scratch_disp));
                // JMP R11
                try x64Push(&buf, allocator, x64_enc.jmpReg(scratch));
                const table_base = buf.items.len;
                const lea_rel: i32 = @intCast(@as(i64, @intCast(table_base)) - @as(i64, @intCast(lea_next_ip)));
                const lea_rel_raw: [4]u8 = @bitCast(lea_rel);
                @memcpy(buf.items[lea_disp_off .. lea_disp_off + 4], &lea_rel_raw);
                const targets = func.jumpTableTargets(jt.targets_start, jt.targets_len);
                for (targets) |tgt| {
                    try jt_fixups.append(allocator, .{
                        .table_base = table_base,
                        .entry_offset = buf.items.len,
                        .target = tgt,
                    });
                    const zero4 = [_]u8{ 0, 0, 0, 0 };
                    try buf.appendSlice(allocator, &zero4);
                }
            },
            .ret => |r| {
                var g_srcs: [3]u4 = @splat(0);
                var g_dsts: [3]u4 = @splat(0);
                var g_cnt: usize = 0;
                var f_srcs: [3]u4 = @splat(0);
                var f_dsts: [3]u4 = @splat(0);
                var f_cnt: usize = 0;
                var ret_slot: [3]u4 = @splat(0);
                var g_ret_i: usize = 0;
                var f_ret_i: usize = 0;
                for (0..r.count) |k| {
                    switch (func.vregClass(r.values[k])) {
                        .gpr => {
                            const rr: u4 = @intCast(abi.ret_regs[g_ret_i]);
                            ret_slot[k] = rr;
                            g_ret_i += 1;
                            if (plan.locationOf(r.values[k]) == .reg) {
                                g_srcs[g_cnt] = @intCast(plan.locationOf(r.values[k]).reg);
                                g_dsts[g_cnt] = rr;
                                g_cnt += 1;
                            }
                        },
                        .fpr => {
                            const frr: u4 = @intCast(abi.fp_ret_regs[f_ret_i]);
                            ret_slot[k] = frr;
                            f_ret_i += 1;
                            if (plan.locationOf(r.values[k]) == .freg) {
                                f_srcs[f_cnt] = @intCast(plan.locationOf(r.values[k]).freg);
                                f_dsts[f_cnt] = frr;
                                f_cnt += 1;
                            }
                        },
                        .vec128 => unreachable, // vector returns cross ABI as GPR pairs or sret
                    }
                }
                try x64EmitParallelMoves(&buf, allocator, g_srcs[0..g_cnt], g_dsts[0..g_cnt], scratch);
                try x64EmitParallelFpMoves(&buf, allocator, f_srcs[0..f_cnt], f_dsts[0..f_cnt], fp_sc0);
                for (0..r.count) |k| {
                    if (plan.locationOf(r.values[k]) == .spill) {
                        const slot = plan.locationOf(r.values[k]).spill;
                        switch (func.vregClass(r.values[k])) {
                            .gpr => try x64Push(&buf, allocator, x64_enc.loadDisp32(ret_slot[k], 5, spillDisp(saved_count, slot))),
                            .fpr => try x64Push(&buf, allocator, x64_enc.movsdLoadDisp32(ret_slot[k], 5, spillDisp(saved_count, slot))),
                            .vec128 => unreachable, // vector returns cross ABI as GPR pairs or sret
                        }
                    }
                }
                if (needs_frame) {
                    if (is_windows) {
                        for (fp_saved[0..fp_saved_count], 0..) |xr, idx| {
                            const x_disp: i32 = -@as(i32, @intCast(fp_save_base + (idx + 1) * 16));
                            try SimdEmit.x64VLoad(&buf, allocator, xr, 5, x_disp);
                        }
                        for (saved[0..saved_count], 0..) |sr, idx| {
                            try x64Push(&buf, allocator, x64_enc.loadDisp32(sr, 5, -@as(i32, @intCast((idx + 1) * 8))));
                        }
                        try x64Push(&buf, allocator, x64_enc.movRR(4, 5)); // mov rsp, rbp
                        try x64Push(&buf, allocator, x64_enc.popReg(5)); // pop rbp
                    } else {
                        if (spill_sub_bytes > 0) {
                            try x64Push(&buf, allocator, x64_enc.addImm32(4, spill_sub_bytes));
                        }
                        var i: usize = saved_count;
                        while (i > 0) {
                            i -= 1;
                            try x64Push(&buf, allocator, x64_enc.popReg(saved[i]));
                        }
                        try x64Push(&buf, allocator, x64_enc.popReg(5));
                    }
                }
                if (func.callee_arg_pop_bytes == 0) {
                    try x64Push(&buf, allocator, x64_enc.ret());
                } else if (std.math.cast(u16, func.callee_arg_pop_bytes)) |pop16| {
                    try x64Push(&buf, allocator, x64_enc.retImm16(pop16));
                } else {
                    try x64Push(&buf, allocator, x64_enc.popReg(scratch));
                    try x64Push(&buf, allocator, x64_enc.addImm32(4, @intCast(func.callee_arg_pop_bytes)));
                    try x64Push(&buf, allocator, x64_enc.jmpReg(scratch));
                }
            },
            .tail_call => |tc| {
                const call_abi = InternalAbi.abiSpec(isa, .roc_internal);
                var g_srcs: [8]u4 = @splat(0);
                var g_dsts: [8]u4 = @splat(0);
                var g_cnt: usize = 0;
                for (0..tc.arg_count) |k| {
                    if (plan.locationOf(tc.args[k]) == .reg) {
                        g_srcs[g_cnt] = @intCast(plan.locationOf(tc.args[k]).reg);
                        g_dsts[g_cnt] = @intCast(call_abi.arg_regs[k]);
                        g_cnt += 1;
                    }
                }
                try x64EmitParallelMoves(&buf, allocator, g_srcs[0..g_cnt], g_dsts[0..g_cnt], scratch);
                for (0..tc.arg_count) |k| {
                    const ar: u4 = @intCast(call_abi.arg_regs[k]);
                    switch (plan.locationOf(tc.args[k])) {
                        .freg => |sfr| try x64Push(&buf, allocator, x64_enc.movqXmmToGpr(ar, @intCast(sfr))),
                        .spill => |slot| try x64Push(&buf, allocator, x64_enc.loadDisp32(ar, 5, spillDisp(saved_count, slot))),
                        .reg, .vreg, .vspill, .unassigned => {},
                    }
                }
                if (needs_frame) {
                    for (fp_saved[0..fp_saved_count], 0..) |xr, idx| {
                        const x_disp: i32 = -@as(i32, @intCast(fp_save_base + (idx + 1) * 16));
                        try SimdEmit.x64VLoad(&buf, allocator, xr, 5, x_disp);
                    }
                    for (saved[0..saved_count], 0..) |r, idx| {
                        try x64Push(&buf, allocator, x64_enc.loadDisp32(r, 5, -@as(i32, @intCast((idx + 1) * 8))));
                    }
                }
                const own_pop: u32 = func.callee_arg_pop_bytes;
                const callee_pop: u32 = tc.callee_arg_block_bytes;
                if (own_pop == 0 and callee_pop == 0) {
                    if (needs_frame) {
                        try x64Push(&buf, allocator, x64_enc.movRR(4, 5)); // mov rsp, rbp
                        try x64Push(&buf, allocator, x64_enc.popReg(5)); // pop rbp
                    }
                } else {
                    // RAX(0)=saved_rbp, R10(10)=ret_addr, R11(11)=tmp.
                    const delta: i32 = @as(i32, @intCast(own_pop)) - @as(i32, @intCast(callee_pop));
                    const src_disp: i32 = local_base_disp + @as(i32, @intCast(tc.staging_slot_offset));
                    const dst_disp: i32 = incoming_arg_base + delta;
                    const new_rsp_disp: i32 = 8 + delta;
                    const cur_rsp_disp: i32 = -@as(i32, @intCast(aligned_below_rbp));
                    if (new_rsp_disp < cur_rsp_disp) {
                        const extra_sub: u32 = (@as(u32, @intCast(cur_rsp_disp - new_rsp_disp)) + 15) & ~@as(u32, 15);
                        try x64EmitSubRspProbed(&buf, allocator, extra_sub, scratch);
                    }
                    try x64Push(&buf, allocator, x64_enc.loadDisp32(10, 5, 8)); // R10 = ret addr
                    try x64Push(&buf, allocator, x64_enc.loadDisp32(0, 5, 0)); // RAX = saved RBP
                    const copy_words: u32 = tc.copy_bytes / 8;
                    if (copy_words > 0) {
                        if (dst_disp >= src_disp) {
                            var wk: u32 = copy_words;
                            while (wk > 0) {
                                wk -= 1;
                                const off_i32: i32 = @intCast(wk * 8);
                                try x64Push(&buf, allocator, x64_enc.loadDisp32(scratch, 5, src_disp + off_i32));
                                try x64Push(&buf, allocator, x64_enc.storeDisp32(5, dst_disp + off_i32, scratch));
                            }
                        } else {
                            for (0..copy_words) |wk| {
                                const off_i32: i32 = @intCast(wk * 8);
                                try x64Push(&buf, allocator, x64_enc.loadDisp32(scratch, 5, src_disp + off_i32));
                                try x64Push(&buf, allocator, x64_enc.storeDisp32(5, dst_disp + off_i32, scratch));
                            }
                        }
                    }
                    try x64Push(&buf, allocator, x64_enc.leaDisp32(4, 5, new_rsp_disp)); // lea rsp, [rbp + 8 + delta]
                    try x64Push(&buf, allocator, x64_enc.storeDisp32(4, 0, 10)); // mov [rsp], r10
                    try x64Push(&buf, allocator, x64_enc.movRR(5, 0)); // mov rbp, rax
                }
                if (tc.is_self_call) {
                    const rel: i32 = -@as(i32, @intCast(buf.items.len + 5));
                    try x64Push(&buf, allocator, x64_enc.jmpRel32(rel));
                } else {
                    try addr_patches.append(allocator, .{
                        .instr_offset = buf.items.len,
                        .dst_reg = scratch,
                        .target = .{ .proc = @fromBackingInt(tc.target_symbol_id) },
                    });
                    const nops: [10]u8 = @splat(0x90);
                    try buf.appendSlice(allocator, &nops);
                    try x64Push(&buf, allocator, x64_enc.jmpReg(scratch));
                }
            },
            .trap => |code| {
                if (emit_trap_stubs) {
                    if (func.trapMessageEntry(code)) |entry| {
                        try trap_stubs.append(allocator, .{
                            .patch_offset = buf.items.len,
                            .message = entry.message,
                            .checked_error = entry.checked_error,
                        });
                        try x64Push(&buf, allocator, x64_enc.jmpRel32(0));
                    } else {
                        try x64Push(&buf, allocator, x64_enc.ud2());
                    }
                } else {
                    try x64Push(&buf, allocator, x64_enc.ud2());
                }
            },
        }
    }

    for (fixups.items) |fx| {
        const target_off = block_offsets[fx.target.index()];
        const rel: i32 = @intCast(@as(i64, @intCast(target_off)) - @as(i64, @intCast(fx.next_ip)));
        const raw: [4]u8 = @bitCast(rel);
        @memcpy(buf.items[fx.rel32_offset .. fx.rel32_offset + 4], &raw);
    }

    for (jt_fixups.items) |jtf| {
        const target_off = block_offsets[jtf.target.index()];
        const delta_i64: i64 = @as(i64, @intCast(target_off)) - @as(i64, @intCast(jtf.table_base));
        if (delta_i64 < std.math.minInt(i32) or delta_i64 > std.math.maxInt(i32)) return error.BranchOutOfRange;
        const raw: [4]u8 = @bitCast(@as(i32, @intCast(delta_i64)));
        @memcpy(buf.items[jtf.entry_offset .. jtf.entry_offset + 4], &raw);
    }

    return buf.toOwnedSlice(allocator);
}

// RISC-V RV64IM Emitter—Z3-proven flagless checked math via `rv64_enc`

fn emitRiscv64(
    allocator: Allocator,
    func: *const MachIR.Func,
    block_order: []const MachIR.BlockId,
    plan: *const RegAlloc.Plan,
) EmitError![]u8 {
    const abi = InternalAbi.abiSpec(.riscv64, func.calling_conv);
    const t5: u5 = @intCast(abi.scratch_regs[0]); // x30
    const t6: u5 = @intCast(abi.scratch_regs[1]); // x31

    var buf: std.ArrayList(u8) = .empty;
    errdefer buf.deinit(allocator);

    const regOf = struct {
        fn r(p: *const RegAlloc.Plan, vr: MachIR.VReg, fallback: u5) u5 {
            return switch (p.locationOf(vr)) {
                .reg => |id| @intCast(id),
                .freg, .vreg, .vspill, .spill, .unassigned => fallback,
            };
        }
    };

    for (block_order) |bid| {
        const blk = &func.blocks.items[bid.index()];
        for (blk.insts.items) |inst| {
            switch (inst) {
                .const_i64 => |i| {
                    const dr = regOf.r(plan, i.dst, t5);
                    try a64Emit32(&buf, allocator, rv64_enc.addi(@truncate(@as(u64, @bitCast(i.value))), 0, dr));
                },
                .mov => |i| {
                    const sr = regOf.r(plan, i.src, t5);
                    const dr = regOf.r(plan, i.dst, t5);
                    if (dr != sr) try a64Emit32(&buf, allocator, rv64_enc.addi(0, sr, dr));
                },
                .add_wrap => |i| try a64Emit32(&buf, allocator, rv64_enc.add(regOf.r(plan, i.rhs, t6), regOf.r(plan, i.lhs, t5), regOf.r(plan, i.dst, t5))),
                .add_wrap32 => |i| {
                    const rd = regOf.r(plan, i.dst, t5);
                    try a64Emit32(&buf, allocator, rv64_enc.add(regOf.r(plan, i.rhs, t6), regOf.r(plan, i.lhs, t5), rd));
                    try a64Emit32(&buf, allocator, rv64_enc.slli(32, rd, rd));
                    try a64Emit32(&buf, allocator, rv64_enc.srli(32, rd, rd));
                },
                .sub_wrap => |i| try a64Emit32(&buf, allocator, rv64_enc.sub(regOf.r(plan, i.rhs, t6), regOf.r(plan, i.lhs, t5), regOf.r(plan, i.dst, t5))),
                .mul_wrap => |i| try a64Emit32(&buf, allocator, rv64_enc.mul(regOf.r(plan, i.rhs, t6), regOf.r(plan, i.lhs, t5), regOf.r(plan, i.dst, t5))),
                .umulh => |i| try a64Emit32(&buf, allocator, rv64_enc.mulhu(regOf.r(plan, i.rhs, t6), regOf.r(plan, i.lhs, t5), regOf.r(plan, i.dst, t5))),
                .smulh => |i| try a64Emit32(&buf, allocator, rv64_enc.mulh(regOf.r(plan, i.rhs, t6), regOf.r(plan, i.lhs, t5), regOf.r(plan, i.dst, t5))),
                .add_imm => |i| try a64Emit32(&buf, allocator, rv64_enc.addi(i.imm, regOf.r(plan, i.lhs, t5), regOf.r(plan, i.dst, t5))),
                .sub_imm => |i| {
                    try a64Emit32(&buf, allocator, rv64_enc.addi(i.imm, 0, t6));
                    try a64Emit32(&buf, allocator, rv64_enc.sub(t6, regOf.r(plan, i.lhs, t5), regOf.r(plan, i.dst, t5)));
                },
                .add_shl_imm => |i| {
                    try a64Emit32(&buf, allocator, rv64_enc.slli(i.shift, regOf.r(plan, i.rhs, t6), t6));
                    try a64Emit32(&buf, allocator, rv64_enc.add(t6, regOf.r(plan, i.lhs, t5), regOf.r(plan, i.dst, t5)));
                },
                .sub_shl_imm => |i| {
                    try a64Emit32(&buf, allocator, rv64_enc.slli(i.shift, regOf.r(plan, i.rhs, t6), t6));
                    try a64Emit32(&buf, allocator, rv64_enc.sub(t6, regOf.r(plan, i.lhs, t5), regOf.r(plan, i.dst, t5)));
                },
                .cmp_trap => |i| {
                    try a64Emit32(&buf, allocator, rv64_enc.bne(0, 0, regOf.r(plan, i.rhs, t6), regOf.r(plan, i.lhs, t5), 0, 0));
                },
                // Z3-proven `riscv64.sadd_trap64`: ADD + SLT + SLTI + BNE
                .sadd_trap => |i| {
                    const lr = regOf.r(plan, i.lhs, t5);
                    const rr = regOf.r(plan, i.rhs, t6);
                    const dr = regOf.r(plan, i.dst, t5);
                    try a64Emit32(&buf, allocator, rv64_enc.add(rr, lr, dr));
                    try a64Emit32(&buf, allocator, rv64_enc.slt(lr, dr, t5));
                    try a64Emit32(&buf, allocator, rv64_enc.slti(0, rr, t6));
                    try a64Emit32(&buf, allocator, rv64_enc.bne(0, 0, t6, t5, 0, 0));
                },
                .sadd_trap_imm => |i| {
                    const lr = regOf.r(plan, i.lhs, t5);
                    const dr = regOf.r(plan, i.dst, t5);
                    try a64Emit32(&buf, allocator, rv64_enc.addi(i.imm, 0, t6));
                    try a64Emit32(&buf, allocator, rv64_enc.add(t6, lr, dr));
                    try a64Emit32(&buf, allocator, rv64_enc.slt(lr, dr, t5));
                    try a64Emit32(&buf, allocator, rv64_enc.bne(0, 0, 0, t5, 0, 0));
                },
                // Z3-proven `riscv64.uadd_trap64`: ADD + BLTU
                .uadd_trap => |i| {
                    const lr = regOf.r(plan, i.lhs, t5);
                    const rr = regOf.r(plan, i.rhs, t6);
                    const dr = regOf.r(plan, i.dst, t5);
                    try a64Emit32(&buf, allocator, rv64_enc.add(rr, lr, dr));
                    try a64Emit32(&buf, allocator, rv64_enc.bltu(0, 0, lr, dr, 0, 0));
                },
                .uadd_trap_imm => |i| {
                    const lr = regOf.r(plan, i.lhs, t5);
                    const dr = regOf.r(plan, i.dst, t5);
                    try a64Emit32(&buf, allocator, rv64_enc.addi(i.imm, lr, dr));
                    try a64Emit32(&buf, allocator, rv64_enc.bltu(0, 0, lr, dr, 0, 0));
                },
                // Z3-proven `riscv64.ssub_trap64`: SUB + SLT + SLTI + BNE
                .ssub_trap => |i| {
                    const lr = regOf.r(plan, i.lhs, t5);
                    const rr = regOf.r(plan, i.rhs, t6);
                    const dr = regOf.r(plan, i.dst, t5);
                    try a64Emit32(&buf, allocator, rv64_enc.sub(rr, lr, dr));
                    try a64Emit32(&buf, allocator, rv64_enc.slt(dr, lr, t5));
                    try a64Emit32(&buf, allocator, rv64_enc.slti(0, rr, t6));
                    try a64Emit32(&buf, allocator, rv64_enc.bne(0, 0, t6, t5, 0, 0));
                },
                .ssub_trap_imm => |i| {
                    const lr = regOf.r(plan, i.lhs, t5);
                    const dr = regOf.r(plan, i.dst, t5);
                    try a64Emit32(&buf, allocator, rv64_enc.addi(i.imm, 0, t6));
                    try a64Emit32(&buf, allocator, rv64_enc.sub(t6, lr, dr));
                    try a64Emit32(&buf, allocator, rv64_enc.slt(dr, lr, t5));
                    try a64Emit32(&buf, allocator, rv64_enc.bne(0, 0, 0, t5, 0, 0));
                },
                // Z3-proven `riscv64.usub_trap64`: BLTU + SUB
                .usub_trap => |i| {
                    const lr = regOf.r(plan, i.lhs, t5);
                    const rr = regOf.r(plan, i.rhs, t6);
                    const dr = regOf.r(plan, i.dst, t5);
                    try a64Emit32(&buf, allocator, rv64_enc.bltu(0, 0, rr, lr, 0, 0));
                    try a64Emit32(&buf, allocator, rv64_enc.sub(rr, lr, dr));
                },
                .usub_trap_imm => |i| {
                    const lr = regOf.r(plan, i.lhs, t5);
                    const dr = regOf.r(plan, i.dst, t5);
                    try a64Emit32(&buf, allocator, rv64_enc.addi(i.imm, 0, t6));
                    try a64Emit32(&buf, allocator, rv64_enc.bltu(0, 0, t6, lr, 0, 0));
                    try a64Emit32(&buf, allocator, rv64_enc.sub(t6, lr, dr));
                },
                // Z3-proven `riscv64.umul_trap64`: MUL + MULHU + BNE zero
                .umul_trap => |i| {
                    const lr = regOf.r(plan, i.lhs, t5);
                    const rr = regOf.r(plan, i.rhs, t6);
                    const dr = regOf.r(plan, i.dst, t5);
                    try a64Emit32(&buf, allocator, rv64_enc.mulhu(rr, lr, t6));
                    try a64Emit32(&buf, allocator, rv64_enc.mul(rr, lr, dr));
                    try a64Emit32(&buf, allocator, rv64_enc.bne(0, 0, 0, t6, 0, 0));
                },
                // Z3-proven `riscv64.smul_trap64`: MULH + MUL + SRAI #63 + BNE
                .smul_trap => |i| {
                    const lr = regOf.r(plan, i.lhs, t5);
                    const rr = regOf.r(plan, i.rhs, t6);
                    const dr = regOf.r(plan, i.dst, t5);
                    try a64Emit32(&buf, allocator, rv64_enc.mulh(rr, lr, t6));
                    try a64Emit32(&buf, allocator, rv64_enc.mul(rr, lr, dr));
                    try a64Emit32(&buf, allocator, rv64_enc.srai(63, dr, t5));
                    try a64Emit32(&buf, allocator, rv64_enc.bne(0, 0, t5, t6, 0, 0));
                },
                // Z3-proven `riscv64.sadd_trap128`
                .sadd_trap128 => |i| {
                    const a_lo = regOf.r(plan, i.a_lo, t5);
                    const blo = regOf.r(plan, i.b_lo, t6);
                    const dlo = regOf.r(plan, i.dst_lo, t5);
                    const ahi = regOf.r(plan, i.a_hi, t5);
                    const bhi = regOf.r(plan, i.b_hi, t6);
                    const dhi = regOf.r(plan, i.dst_hi, t5);
                    try a64Emit32(&buf, allocator, rv64_enc.add(blo, a_lo, dlo));
                    try a64Emit32(&buf, allocator, rv64_enc.sltu(a_lo, dlo, t5));
                    try a64Emit32(&buf, allocator, rv64_enc.add(bhi, ahi, dhi));
                    try a64Emit32(&buf, allocator, rv64_enc.add(t5, dhi, dhi));
                    try a64Emit32(&buf, allocator, rv64_enc.xorReg(bhi, ahi, t5));
                    try a64Emit32(&buf, allocator, rv64_enc.xori(0xFFF, t5, t5));
                    try a64Emit32(&buf, allocator, rv64_enc.xorReg(dhi, ahi, t6));
                    try a64Emit32(&buf, allocator, rv64_enc.andReg(t6, t5, t5));
                    try a64Emit32(&buf, allocator, rv64_enc.slti(0, t5, t5));
                    try a64Emit32(&buf, allocator, rv64_enc.bne(0, 0, 0, t5, 0, 0));
                },
                .bit_and => |i| try a64Emit32(&buf, allocator, rv64_enc.andReg(regOf.r(plan, i.rhs, t6), regOf.r(plan, i.lhs, t5), regOf.r(plan, i.dst, t5))),
                .bit_bic => |i| {
                    try a64Emit32(&buf, allocator, rv64_enc.xori(0xFFF, regOf.r(plan, i.rhs, t6), t6));
                    try a64Emit32(&buf, allocator, rv64_enc.andReg(t6, regOf.r(plan, i.lhs, t5), regOf.r(plan, i.dst, t5)));
                },
                .bit_or => |i| try a64Emit32(&buf, allocator, rv64_enc.orReg(regOf.r(plan, i.rhs, t6), regOf.r(plan, i.lhs, t5), regOf.r(plan, i.dst, t5))),
                .bit_xor => |i| try a64Emit32(&buf, allocator, rv64_enc.xorReg(regOf.r(plan, i.rhs, t6), regOf.r(plan, i.lhs, t5), regOf.r(plan, i.dst, t5))),
                .bit_and_imm => |i| try a64Emit32(&buf, allocator, rv64_enc.andi(@truncate(i.imm), regOf.r(plan, i.lhs, t5), regOf.r(plan, i.dst, t5))),
                .bit_or_imm => |i| {
                    try a64Emit32(&buf, allocator, rv64_enc.addi(@truncate(i.imm), 0, t6));
                    try a64Emit32(&buf, allocator, rv64_enc.orReg(t6, regOf.r(plan, i.lhs, t5), regOf.r(plan, i.dst, t5)));
                },
                .bit_xor_imm => |i| try a64Emit32(&buf, allocator, rv64_enc.xori(@truncate(i.imm), regOf.r(plan, i.lhs, t5), regOf.r(plan, i.dst, t5))),
                .shl => |i| try a64Emit32(&buf, allocator, rv64_enc.sll(regOf.r(plan, i.rhs, t6), regOf.r(plan, i.lhs, t5), regOf.r(plan, i.dst, t5))),
                .lsr => |i| try a64Emit32(&buf, allocator, rv64_enc.srl(regOf.r(plan, i.rhs, t6), regOf.r(plan, i.lhs, t5), regOf.r(plan, i.dst, t5))),
                .asr => |i| try a64Emit32(&buf, allocator, rv64_enc.sra(regOf.r(plan, i.rhs, t6), regOf.r(plan, i.lhs, t5), regOf.r(plan, i.dst, t5))),
                .ror => |i| {
                    const lr = regOf.r(plan, i.lhs, t5);
                    const rr = regOf.r(plan, i.rhs, t6);
                    const dr = regOf.r(plan, i.dst, t5);
                    try a64Emit32(&buf, allocator, rv64_enc.srl(rr, lr, dr));
                },
                .shl_imm => |i| try a64Emit32(&buf, allocator, rv64_enc.slli(i.shift, regOf.r(plan, i.lhs, t5), regOf.r(plan, i.dst, t5))),
                .lsr_imm => |i| try a64Emit32(&buf, allocator, rv64_enc.srli(i.shift, regOf.r(plan, i.lhs, t5), regOf.r(plan, i.dst, t5))),
                .asr_imm => |i| try a64Emit32(&buf, allocator, rv64_enc.srai(i.shift, regOf.r(plan, i.lhs, t5), regOf.r(plan, i.dst, t5))),
                .ror_imm => |i| {
                    const sr = regOf.r(plan, i.src, t5);
                    const dr = regOf.r(plan, i.dst, t5);
                    const w: u7 = if (i.is_32bit) 32 else 64;
                    const s: u6 = if (i.is_32bit) (i.shift & 31) else i.shift;
                    if (s == 0) {
                        if (dr != sr) try a64Emit32(&buf, allocator, rv64_enc.addi(0, sr, dr));
                    } else {
                        try a64Emit32(&buf, allocator, rv64_enc.srli(s, sr, t5));
                        try a64Emit32(&buf, allocator, rv64_enc.slli(@intCast(w - @as(u7, s)), sr, t6));
                        try a64Emit32(&buf, allocator, rv64_enc.orReg(t6, t5, dr));
                    }
                },
                .madd => |i| {
                    const dr = regOf.r(plan, i.dst, t5);
                    try a64Emit32(&buf, allocator, rv64_enc.mul(regOf.r(plan, i.mul_b, t6), regOf.r(plan, i.mul_a, t5), t5));
                    try a64Emit32(&buf, allocator, rv64_enc.add(t5, regOf.r(plan, i.addend, t6), dr));
                },
                .msub => |i| {
                    const dr = regOf.r(plan, i.dst, t5);
                    try a64Emit32(&buf, allocator, rv64_enc.mul(regOf.r(plan, i.mul_b, t6), regOf.r(plan, i.mul_a, t5), t5));
                    try a64Emit32(&buf, allocator, rv64_enc.sub(t5, regOf.r(plan, i.minuend, t6), dr));
                },
                .neg_wrap => |i| try a64Emit32(&buf, allocator, rv64_enc.sub(regOf.r(plan, i.src, t5), 0, regOf.r(plan, i.dst, t5))),
                .clz,
                .ctz,
                .add_wrap128,
                .sub_wrap128,
                .uadd_trap128,
                .ssub_trap128,
                .usub_trap128,
                .cmp128,
                .bit_not,
                .sneg_trap,
                .sabs_trap,
                .check_narrow,
                .const_f64,
                .const_f32,
                .fmov,
                .udiv_trap,
                .urem_trap,
                .sdiv_trap,
                .srem_trap,
                .udiv_unchecked,
                .urem_unchecked,
                .zext,
                .sext,
                .fadd,
                .fsub,
                .fmul,
                .fdiv,
                .fneg,
                .fabs,
                .fsqrt,
                .fcmp,
                .int_to_float,
                .float_to_float,
                .float_to_bits,
                .bits_to_float,
                .stack_addr,
                .load_caller_arg,
                .caller_arg_addr,
                .load_addr,
                .load_mem,
                .store_mem,
                .load_mem_idx,
                .store_mem_idx,
                .load_stack,
                .store_stack,
                .vmov,
                .vconst,
                .vload128,
                .vstore128,
                .mem_copy,
                .vsplat,
                .vpack_f64x2,
                .vfrom_u128,
                .vto_u128,
                .vextract_lane,
                .vbitmask,
                .vsum_lanes,
                .vunop,
                .vbinop,
                .vbit_select,
                .vext_imm,
                .vshift,
                => return error.UnsupportedStmt,
                .small_str_is_inline => |i| try a64Emit32(&buf, allocator, rv64_enc.srli(63, regOf.r(plan, i.word2, t5), regOf.r(plan, i.dst, t5))),
                .small_str_len => |i| {
                    const dr = regOf.r(plan, i.dst, t5);
                    try a64Emit32(&buf, allocator, rv64_enc.srli(56, regOf.r(plan, i.word2, t5), dr));
                    try a64Emit32(&buf, allocator, rv64_enc.andi(0x7F, dr, dr));
                },
                .cmp => |i| {
                    const lr = regOf.r(plan, i.lhs, t5);
                    const rr = regOf.r(plan, i.rhs, t6);
                    const dr = regOf.r(plan, i.dst, t5);
                    switch (i.cond) {
                        .lt_s => try a64Emit32(&buf, allocator, rv64_enc.slt(rr, lr, dr)),
                        .lt_u => try a64Emit32(&buf, allocator, rv64_enc.sltu(rr, lr, dr)),
                        .gt_s => try a64Emit32(&buf, allocator, rv64_enc.slt(lr, rr, dr)),
                        .gt_u => try a64Emit32(&buf, allocator, rv64_enc.sltu(lr, rr, dr)),
                        .le_s => {
                            try a64Emit32(&buf, allocator, rv64_enc.slt(lr, rr, dr));
                            try a64Emit32(&buf, allocator, rv64_enc.xori(1, dr, dr));
                        },
                        .le_u => {
                            try a64Emit32(&buf, allocator, rv64_enc.sltu(lr, rr, dr));
                            try a64Emit32(&buf, allocator, rv64_enc.xori(1, dr, dr));
                        },
                        .ge_s => {
                            try a64Emit32(&buf, allocator, rv64_enc.slt(rr, lr, dr));
                            try a64Emit32(&buf, allocator, rv64_enc.xori(1, dr, dr));
                        },
                        .ge_u => {
                            try a64Emit32(&buf, allocator, rv64_enc.sltu(rr, lr, dr));
                            try a64Emit32(&buf, allocator, rv64_enc.xori(1, dr, dr));
                        },
                        .eq => {
                            try a64Emit32(&buf, allocator, rv64_enc.xorReg(rr, lr, dr));
                            try a64Emit32(&buf, allocator, rv64_enc.sltiu(1, dr, dr));
                        },
                        .ne => {
                            try a64Emit32(&buf, allocator, rv64_enc.xorReg(rr, lr, dr));
                            try a64Emit32(&buf, allocator, rv64_enc.sltu(dr, 0, dr));
                        },
                    }
                },
                .cmp_imm => |i| {
                    const lr = regOf.r(plan, i.lhs, t5);
                    const dr = regOf.r(plan, i.dst, t5);
                    try a64Emit32(&buf, allocator, rv64_enc.addi(i.imm, 0, t6));
                    try a64Emit32(&buf, allocator, rv64_enc.slt(t6, lr, dr));
                },
                .select => |i| {
                    const dr = regOf.r(plan, i.dst, t5);
                    try a64Emit32(&buf, allocator, rv64_enc.addi(0, regOf.r(plan, i.true_val, t5), dr));
                },
                .select_imm => |i| {
                    const dr = regOf.r(plan, i.dst, t5);
                    try a64Emit32(&buf, allocator, rv64_enc.addi(0, regOf.r(plan, i.true_val, t5), dr));
                },
                .select_bit => |i| {
                    const dr = regOf.r(plan, i.dst, t5);
                    try a64Emit32(&buf, allocator, rv64_enc.addi(0, regOf.r(plan, i.on_set, t5), dr));
                },
                .load64 => |i| try a64Emit32(&buf, allocator, rv64_enc.ld(@truncate(@as(u32, @bitCast(i.offset_bytes))), regOf.r(plan, i.base, t5), regOf.r(plan, i.dst, t5))),
                .store64 => |i| {
                    const off: u12 = @truncate(@as(u32, @bitCast(i.offset_bytes)));
                    try a64Emit32(&buf, allocator, rv64_enc.sd(@truncate(off >> 5), regOf.r(plan, i.value, t6), regOf.r(plan, i.base, t5), @truncate(off)));
                },
                .call_direct, .call_rc_helper, .call_builtin, .call_runtime_symbol, .call_indirect => try a64Emit32(&buf, allocator, rv64_enc.jal(0, 0, 0, 0, 1)),
            }
        }
        switch (blk.term) {
            .jump => try a64Emit32(&buf, allocator, rv64_enc.jal(0, 0, 0, 0, 0)),
            .branch_nz => |b| try a64Emit32(&buf, allocator, rv64_enc.bne(0, 0, 0, regOf.r(plan, b.cond, t5), 0, 0)),
            .branch_cmp => |b| try a64Emit32(&buf, allocator, rv64_enc.bne(0, 0, regOf.r(plan, b.rhs, t6), regOf.r(plan, b.lhs, t5), 0, 0)),
            .branch_cmp_imm => |b| {
                try a64Emit32(&buf, allocator, rv64_enc.addi(@truncate(@as(u64, @bitCast(b.imm))), 0, t6));
                try a64Emit32(&buf, allocator, rv64_enc.bne(0, 0, t6, regOf.r(plan, b.lhs, t5), 0, 0));
            },
            .branch_bit => |b| {
                try a64Emit32(&buf, allocator, rv64_enc.srli(b.bit, regOf.r(plan, b.lhs, t5), t5));
                try a64Emit32(&buf, allocator, rv64_enc.andi(1, t5, t5));
                try a64Emit32(&buf, allocator, rv64_enc.bne(0, 0, 0, t5, 0, 0));
            },
            .jump_table => |jt| try a64Emit32(&buf, allocator, rv64_enc.jalr(0, regOf.r(plan, jt.lhs, t5), 0)),
            .branch_fcmp, .tail_call => return error.UnsupportedStmt,
            .ret => |r| {
                for (0..r.count) |k| {
                    const sr = regOf.r(plan, r.values[k], t5);
                    const rr: u5 = @intCast(abi.ret_regs[k]);
                    if (rr != sr) try a64Emit32(&buf, allocator, rv64_enc.addi(0, sr, rr));
                }
                try a64Emit32(&buf, allocator, rv64_enc.jalr(0, 1, 0)); // RET (jalr x0, 0(ra))
            },
            .trap => try a64Emit32(&buf, allocator, rv64_enc.ebreak()),
        }
    }
    return buf.toOwnedSlice(allocator);
}
