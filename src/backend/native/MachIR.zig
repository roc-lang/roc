//! Target-independent Virtual-Register Machine IR (`MachIR`) for Roc's
//! optimizing native compiler backend.
//!
//! Lowered from ARC-complete statement-only LIR (`CFStmt`), keeping:
//! - Typed virtual registers (`VReg`) partitioned into `.gpr` and `.fpr`
//!   register classes for scalar integers, floats (`f32`/`f64`), and scalarized
//!   multi-word Roc values (`Str` = 3 words, `List` = 3 words, `Dec`/`I128` = 2 words).
//! - Explicit checked-arithmetic & division trap ops backed by Z3-verified `.isle` rules
//!   (`sadd_trap64`, `uadd_trap64`, `ssub_trap64`, `usub_trap64`, `umul_trap64`,
//!   `smul_trap64`, `sadd_trap128`, `small_str_is_inline`, `small_str_len`).
//! - Immediate ALU/shift ops, branchless `select`, and fused compare-branch
//!   terminators produced by `MachOpt` and lowered across all native ISAs.
//! - Cold-block flags (`is_cold`) derived strictly from explicit LIR provenance
//!   (`default_is_cold`, `uninitialized_is_cold`, trap/crash blocks).
//! - Explicit RC helper calls as opaque call instructions—zero RC policy in backend.

const std = @import("std");
const Allocator = std.mem.Allocator;
const builtins = @import("builtins");
const lir = @import("lir");

/// Exhaustive native target ISA enum for the optimizing native compiler backend.
/// Every target-specific choice uses an exhaustive `switch (isa)` with no `else`.
pub const NativeIsa = enum {
    aarch64,
    aarch64_windows,
    x86_64,
    x86_64_windows,
    riscv64,

    /// Return whether this target uses the AArch64 instruction set (AAPCS64/Apple or Windows ARM64).
    pub fn isAArch64(self: NativeIsa) bool {
        return self == .aarch64 or self == .aarch64_windows;
    }

    /// Return whether this target uses the x86-64 instruction set (System V or Windows x64).
    pub fn isX86_64(self: NativeIsa) bool {
        return self == .x86_64 or self == .x86_64_windows;
    }
};

/// Register bank class of a `MachIR.VReg`.
pub const RegClass = enum(u8) {
    /// General-purpose integer/pointer register (`X0..X28`, `RAX..R15`, etc.).
    gpr,
    /// Scalar floating-point register (`D0..D31`/`S0..S31`, `XMM0..XMM15`, etc.).
    fpr,
    /// 128-bit SIMD vector register (`V0..V31`/`Q0..Q31`, `XMM0..XMM15`, caller-saved).
    vec128,
};

/// Virtual register identifier in `MachIR`.
pub const VReg = enum(u32) {
    none = std.math.maxInt(u32),
    _,

    /// Convert a valid `VReg` to its dense 0-based index.
    pub fn index(self: VReg) usize {
        std.debug.assert(self != .none);
        return @backingInt(self);
    }
};

/// Basic-block identifier in `MachIR`.
pub const BlockId = enum(u32) {
    entry = 0,
    _,

    /// Convert a `BlockId` to its dense 0-based index.
    pub fn index(self: BlockId) usize {
        return @backingInt(self);
    }
};

/// Integer/float comparison condition kind lowered per target ISA.
pub const CondKind = enum(u8) {
    eq,
    ne,
    lt_s,
    le_s,
    gt_s,
    ge_s,
    lt_u,
    le_u,
    gt_u,
    ge_u,

    /// Return the exact logical negation of this integer comparison predicate.
    /// Do NOT use on IEEE-754 float predicates when NaN may be present.
    pub fn invert(self: CondKind) CondKind {
        return switch (self) {
            .eq => .ne,
            .ne => .eq,
            .lt_s => .ge_s,
            .le_s => .gt_s,
            .gt_s => .le_s,
            .ge_s => .lt_s,
            .lt_u => .ge_u,
            .le_u => .gt_u,
            .gt_u => .le_u,
            .ge_u => .lt_u,
        };
    }

    /// Return the predicate with operands swapped (`lhs cond rhs` <=> `rhs swap(cond) lhs`).
    pub fn swapOperands(self: CondKind) CondKind {
        return switch (self) {
            .eq => .eq,
            .ne => .ne,
            .lt_s => .gt_s,
            .le_s => .ge_s,
            .gt_s => .lt_s,
            .ge_s => .le_s,
            .lt_u => .gt_u,
            .le_u => .ge_u,
            .gt_u => .lt_u,
            .ge_u => .le_u,
        };
    }
};

/// Memory access width and signedness kind for `load_mem` / `store_mem`.
pub const MemKind = enum(u8) {
    u8,
    i8,
    u16,
    i16,
    u32,
    i32,
    u64,
    f32,
    f64,

    /// Return the access size in bytes.
    pub fn byteSize(self: MemKind) u32 {
        return switch (self) {
            .u8, .i8 => 1,
            .u16, .i16 => 2,
            .u32, .i32, .f32 => 4,
            .u64, .f64 => 8,
        };
    }

    /// Return whether this memory access operates on an `.fpr` VReg.
    pub fn isFloat(self: MemKind) bool {
        return self == .f32 or self == .f64;
    }
};

/// Shared operand payload for two-input non-trapping integer ALU instructions.
pub const BinOperands = struct { dst: VReg, lhs: VReg, rhs: VReg };
/// Shared operand payload for one-register + 12-bit unsigned immediate ALU instructions.
pub const ImmBinOperands = struct { dst: VReg, lhs: VReg, imm: u12 };
/// Shared operand payload for checked arithmetic/division instructions branching to one trap block.
pub const TrapBinOperands = struct { dst: VReg, lhs: VReg, rhs: VReg, trap_block: BlockId };
/// Shared operand payload for checked arithmetic with a 12-bit unsigned immediate.
pub const TrapImmBinOperands = struct { dst: VReg, lhs: VReg, imm: u12, trap_block: BlockId };
/// Shared operand payload for shift-by-immediate instructions (`0..63`).
pub const ShiftImmOperands = struct { dst: VReg, lhs: VReg, shift: u6 };
/// Shared operand payload for unary register-to-register instructions.
pub const UnaryOperands = struct { dst: VReg, src: VReg };
/// Shared operand payload for narrow-width integer zero/sign extensions (`from_bits` in `{8, 16, 32}`).
pub const ExtendOperands = struct { dst: VReg, src: VReg, from_bits: u8 };
/// Shared operand payload for two-input scalar floating-point instructions (`f32` or `f64`).
pub const FloatBinOperands = struct { dst: VReg, lhs: VReg, rhs: VReg, is_f32: bool };
/// Shared operand payload for unary scalar floating-point instructions (`f32` or `f64`).
pub const FloatUnaryOperands = struct { dst: VReg, src: VReg, is_f32: bool };
/// Shared operand payload for two-input non-trapping 128-bit (2-word) integer ALU instructions.
pub const Bin128Operands = struct {
    dst_lo: VReg,
    dst_hi: VReg,
    a_lo: VReg,
    a_hi: VReg,
    b_lo: VReg,
    b_hi: VReg,
};
/// Shared operand payload for checked 128-bit (2-word) integer ALU instructions trapping on overflow.
pub const TrapBin128Operands = struct {
    dst_lo: VReg,
    dst_hi: VReg,
    a_lo: VReg,
    a_hi: VReg,
    b_lo: VReg,
    b_hi: VReg,
    trap_block: BlockId,
};
/// Target of a relocatable or patchable 64-bit runtime address materialized into a GPR.
pub const AddrTarget = union(enum) {
    /// Address of a static string/bytes rodata backing buffer.
    static_str: @FieldType(lir.LIR.StrLiteral, "backing"),
    /// Address of a static data rodata value.
    static_data: lir.LIR.StaticDataId,
    /// Address of an internal or linked LIR procedure (`proc_ref`).
    proc: lir.LIR.LirProcSpecId,
    /// Address of a compiled internal RC helper (`RcHelperVariant` encoded key).
    rc_helper: u64,
    /// Address of a static message interned in the image message pool.
    message: []const u8,
    /// Unit-local expect site ID (materialized as relocatable symbol field when needed).
    expect_site: u32,
    /// Address of a runtime builtin function (`builtins.builtin_registry.BuiltinFn`).
    builtin: builtins.builtin_registry.BuiltinFn,
};

/// Shared operand payload for 64-bit bitwise immediate instructions (Z3 #256).
pub const BitImmOperands = struct { dst: VReg, lhs: VReg, imm: u64 };

/// Shared operand payload for shifted add/sub (`lhs ± (rhs << shift)`; Z3 #271).
pub const ShiftBinOperands = struct { dst: VReg, lhs: VReg, rhs: VReg, shift: u6 };

/// Shared operand payload for branchless Roc small-Str queries on word 2.
pub const SmallStrOperands = struct { dst: VReg, word2: VReg };

/// Unary 128-bit integer or float SIMD operation kind.
pub const SimdUnaryOp = enum(u8) {
    neg_wrap,
    abs_wrap,
    not,
    reverse_lanes,
    widen_lo,
    widen_hi,
    pairwise_add_widen,
    fneg,
    fabs,
    fsqrt,
};

/// Binary 128-bit integer or float SIMD operation kind.
pub const SimdBinaryOp = enum(u8) {
    add_wrap,
    sub_wrap,
    add_sat,
    sub_sat,
    min,
    max,
    abs_diff,
    avg_rounded,
    and_,
    or_,
    xor_,
    eq_lanes,
    gt_lanes,
    gte_lanes,
    interleave_lo,
    interleave_hi,
    even_lanes,
    odd_lanes,
    mul_wrap,
    mul_high,
    mul_q15_sat,
    mul_wide_lo,
    mul_wide_hi,
    dot_pairs,
    dot_pairs_sat,
    sad,
    narrow_wrap,
    narrow_sat,
    table_lookup,
    clmul_lo,
    clmul_hi,
    fadd,
    fsub,
    fmul,
    fdiv,
};

/// Lane-wise shift kind for 128-bit integer SIMD vectors.
pub const SimdShiftOp = enum(u8) {
    shl_wrap,
    shr_wrap,
    shr_zf_wrap,
};

/// Target-independent machine instruction operating over virtual registers.
/// Every arithmetic/trap/Roc-primitive op maps 1-to-1 to a Z3-verified rule
/// in `isa/<target>/generated/lower.zig`.
pub const Inst = union(enum) {
    /// Materialize a 64-bit integer constant into GPR `dst`.
    const_i64: struct { dst: VReg, value: i64 },
    /// Materialize a 64-bit IEEE-754 float constant into FPR `dst`.
    const_f64: struct { dst: VReg, bits: u64 },
    /// Materialize a 32-bit IEEE-754 float constant into FPR `dst`.
    const_f32: struct { dst: VReg, bits: u32 },
    /// Virtual GPR copy (`dst = src`).
    mov: struct { dst: VReg, src: VReg },
    /// Virtual FPR copy (`dst = src`).
    fmov: UnaryOperands,
    /// Wrapping / proven-safe arithmetic.
    add_wrap: BinOperands,
    /// 32-bit wrapping add zero-extended to 64 bits (`(u32(lhs) +% u32(rhs))`, AArch64 `ADD Wd, Wn, Wm`; Z3 #277).
    add_wrap32: BinOperands,
    sub_wrap: BinOperands,
    mul_wrap: BinOperands,
    /// Unsigned high 64 bits of 64x64->128 product (`(u128(lhs) * u128(rhs)) >> 64`; Z3 #273).
    umulh: BinOperands,
    /// Signed high 64 bits of 64x64->128 product (`(i128(lhs) * i128(rhs)) >> 64`).
    smulh: BinOperands,
    /// Wrapping / proven-safe arithmetic with 12-bit unsigned immediate.
    add_imm: ImmBinOperands,
    sub_imm: ImmBinOperands,
    /// Shifted wrapping add/sub (`lhs + (rhs << shift)` and `lhs - (rhs << shift)`; Z3 #271).
    add_shl_imm: ShiftBinOperands,
    sub_shl_imm: ShiftBinOperands,
    /// Conditional compare-and-trap (`if (lhs cond rhs) goto trap_block`; Z3 #271).
    cmp_trap: struct {
        cond: CondKind,
        lhs: VReg,
        rhs: VReg,
        trap_block: BlockId,
    },
    /// Checked arithmetic trapping to `trap_block` on overflow/underflow.
    /// Lowered via Z3-proven rules (`sadd_trap64`, `uadd_trap64`, etc.).
    sadd_trap: TrapBinOperands,
    uadd_trap: TrapBinOperands,
    ssub_trap: TrapBinOperands,
    usub_trap: TrapBinOperands,
    umul_trap: TrapBinOperands,
    smul_trap: TrapBinOperands,
    /// Checked add/sub with a 12-bit unsigned immediate.
    sadd_trap_imm: TrapImmBinOperands,
    uadd_trap_imm: TrapImmBinOperands,
    ssub_trap_imm: TrapImmBinOperands,
    usub_trap_imm: TrapImmBinOperands,
    /// Checked unsigned 64-bit division/remainder (traps if `rhs == 0`).
    udiv_trap: TrapBinOperands,
    urem_trap: TrapBinOperands,
    /// Checked signed 64-bit division (traps if `rhs == 0` -> `zero_trap`,
    /// or `lhs == minInt(i64) && rhs == -1` -> `overflow_trap`).
    sdiv_trap: struct {
        dst: VReg,
        lhs: VReg,
        rhs: VReg,
        zero_trap: BlockId,
        overflow_trap: BlockId,
    },
    /// Checked signed 64-bit truncating remainder (`minInt(i64) % -1 == 0`,
    /// traps if `rhs == 0` -> `zero_trap`).
    srem_trap: TrapBinOperands,
    /// Unchecked 64-bit unsigned division / remainder when `rhs != 0` was proven/hoisted (Z3 #295).
    udiv_unchecked: BinOperands,
    urem_unchecked: BinOperands,
    /// Wrapping / proven-safe 128-bit (2-word) add/sub producing `(dst_lo, dst_hi)`.
    add_wrap128: Bin128Operands,
    sub_wrap128: Bin128Operands,
    /// Checked 128-bit signed/unsigned add/sub (`Dec` / `I128` / `U128`) producing `(dst_lo, dst_hi)`.
    sadd_trap128: TrapBin128Operands,
    uadd_trap128: TrapBin128Operands,
    ssub_trap128: TrapBin128Operands,
    usub_trap128: TrapBin128Operands,
    /// Branchless 128-bit signed/unsigned integer comparison producing 0 or 1 in GPR `dst`.
    cmp128: struct {
        dst: VReg,
        cond: CondKind,
        a_lo: VReg,
        a_hi: VReg,
        b_lo: VReg,
        b_hi: VReg,
    },
    /// Bitwise & shift ops.
    bit_and: BinOperands,
    bit_bic: BinOperands,
    bit_or: BinOperands,
    bit_xor: BinOperands,
    /// Bitwise immediate ops (Z3 #256: AArch64 logical bitmask imm / x86-64 imm32).
    bit_and_imm: BitImmOperands,
    bit_or_imm: BitImmOperands,
    bit_xor_imm: BitImmOperands,
    shl: BinOperands,
    lsr: BinOperands,
    asr: BinOperands,
    /// Bitwise 64-bit rotate-right by variable register shift (`RORV` / `ror r64, cl`; Z3 #340).
    ror: BinOperands,
    shl_imm: ShiftImmOperands,
    lsr_imm: ShiftImmOperands,
    asr_imm: ShiftImmOperands,
    /// Bitwise rotate-right by constant shift (`is_32bit` zero-extends 32-bit rotate to 64 bits; Z3 #257).
    ror_imm: struct { dst: VReg, src: VReg, shift: u6, is_32bit: bool },
    /// Integer fused multiply-add (`addend + mul_a * mul_b`) and multiply-sub (`minuend - mul_a * mul_b`; Z3 #258).
    madd: struct { dst: VReg, mul_a: VReg, mul_b: VReg, addend: VReg },
    msub: struct { dst: VReg, mul_a: VReg, mul_b: VReg, minuend: VReg },
    /// Unary integer operations & narrow-width extensions/checks (`from_bits` in `{8, 16, 32}`).
    neg_wrap: UnaryOperands,
    bit_not: UnaryOperands,
    clz: UnaryOperands,
    ctz: UnaryOperands,
    zext: ExtendOperands,
    sext: ExtendOperands,
    /// Checked 64-bit signed negation (traps on `minInt(i64)`).
    sneg_trap: struct { dst: VReg, src: VReg, trap_block: BlockId },
    /// Checked 64-bit signed absolute value (traps on `minInt(i64)`).
    sabs_trap: struct { dst: VReg, src: VReg, trap_block: BlockId },
    /// Checked narrow-width range verification (`zext`/`sext(src, bits) == src`, else trap).
    check_narrow: struct { dst: VReg, src: VReg, bits: u8, is_signed: bool, trap_block: BlockId },
    /// Scalar floating-point operations (`.fpr` class).
    fadd: FloatBinOperands,
    fsub: FloatBinOperands,
    fmul: FloatBinOperands,
    fdiv: FloatBinOperands,
    fneg: FloatUnaryOperands,
    fabs: FloatUnaryOperands,
    fsqrt: FloatUnaryOperands,
    /// IEEE-754 scalar float comparison producing 0 or 1 in GPR `dst`.
    fcmp: struct { dst: VReg, cond: CondKind, lhs: VReg, rhs: VReg, is_f32: bool },
    /// Integer-to-float conversion (GPR `src` -> FPR `dst`).
    int_to_float: struct { dst: VReg, src: VReg, is_signed: bool, dst_is_f32: bool },
    /// Float-to-float precision conversion (`f32 <-> f64`).
    float_to_float: struct { dst: VReg, src: VReg, dst_is_f32: bool },
    /// Bitwise float-to-integer reinterpretation (FPR `src` -> GPR `dst`).
    float_to_bits: struct { dst: VReg, src: VReg, is_f32: bool },
    /// Bitwise integer-to-float reinterpretation (GPR `src` -> FPR `dst`).
    bits_to_float: struct { dst: VReg, src: VReg, is_f32: bool },
    /// Branchless Roc small-Str inline check & length extraction (Z3-proven rules).
    small_str_is_inline: SmallStrOperands,
    small_str_len: SmallStrOperands,
    /// Integer comparison producing 0 or 1 in `dst`.
    cmp: struct { dst: VReg, cond: CondKind, lhs: VReg, rhs: VReg },
    /// Integer comparison against a 12-bit unsigned immediate producing 0 or 1 in `dst`.
    cmp_imm: struct { dst: VReg, cond: CondKind, lhs: VReg, imm: u12 },
    /// Branchless conditional select (`dst = (lhs cond rhs) ? true_val : false_val`).
    select: struct {
        dst: VReg,
        cond: CondKind,
        lhs: VReg,
        rhs: VReg,
        true_val: VReg,
        false_val: VReg,
    },
    /// Branchless conditional select against a 12-bit unsigned immediate.
    select_imm: struct {
        dst: VReg,
        cond: CondKind,
        lhs: VReg,
        imm: u12,
        true_val: VReg,
        false_val: VReg,
    },
    /// Branchless bit-test conditional select (`((lhs >> bit) & 1) != 0 ? on_set : on_clear`; Z3 #289).
    /// Lowers directly to `tst lhs, #(1<<bit); csel dst, on_set, on_clear, ne` on AArch64.
    select_bit: struct {
        dst: VReg,
        lhs: VReg,
        bit: u6,
        on_set: VReg,
        on_clear: VReg,
    },
    /// Compute the address of a local stack slot (`&locals[slot_offset]`) into GPR `dst`.
    stack_addr: struct { dst: VReg, slot_offset: u32 },
    /// Load a 64-bit word from the caller's outgoing argument block (`[caller_arg_base + byte_offset]`).
    load_caller_arg: struct { dst: VReg, byte_offset: u32 },
    /// Compute an address relative to the caller's outgoing argument block (`caller_arg_base + byte_offset`).
    caller_arg_addr: struct { dst: VReg, byte_offset: i32 },
    /// Materialize a relocatable/patchable 64-bit runtime address into GPR `dst`.
    /// Emitted as a fixed-size patchable sequence (`16B` on AArch64, `10B` on x86-64).
    load_addr: struct { dst: VReg, target: AddrTarget },
    /// Typed memory load/store at `[base + offset_bytes]` (int GPR or float FPR).
    load_mem: struct { dst: VReg, base: VReg, offset_bytes: i32, kind: MemKind },
    store_mem: struct { base: VReg, offset_bytes: i32, value: VReg, kind: MemKind },
    /// Indexed memory load/store at `[base + (index << scale)]` (Z3 #259).
    load_mem_idx: struct { dst: VReg, base: VReg, index: VReg, scale: u2, kind: MemKind },
    store_mem_idx: struct { base: VReg, index: VReg, scale: u2, value: VReg, kind: MemKind },
    /// Direct typed load/store from a local stack slot (`[local_base + slot_offset]`; Z3 #263).
    load_stack: struct { dst: VReg, slot_offset: u32, kind: MemKind },
    store_stack: struct { slot_offset: u32, value: VReg, kind: MemKind },
    /// Memory load/store at `[base + offset_bytes]`.
    load64: struct { dst: VReg, base: VReg, offset_bytes: i32 },
    store64: struct { base: VReg, offset_bytes: i32, value: VReg },
    /// Direct internal or C-ABI call (up to 8 register args, arbitrary overflow words staged
    /// in `locals[stack_args_slot_offset]`, up to 3 return words for Str/List/structs).
    /// When `callee_arg_block_bytes > 0` on an internal Roc call, the caller reserves that
    /// many bytes on the stack, copies `stack_args_word_count` words from the staging slot
    /// to `[SP + 0..]`, and the callee pops `callee_arg_block_bytes` on return.
    call_direct: struct {
        target_symbol_id: u32,
        is_internal_roc_abi: bool,
        args: [8]VReg = @splat(.none),
        arg_count: u8 = 0,
        rets: [3]VReg = @splat(.none),
        ret_count: u8 = 0,
        callee_arg_block_bytes: u32 = 0,
        stack_args_slot_offset: u32 = 0,
        stack_args_word_count: u16 = 0,
    },
    /// Opaque explicit LIR RC helper invocation (`incref`/`decref`/`free`).
    /// Backend never inspects or alters RC semantics: `value_ptr` is the address
    /// of the stack-backed value passed in `arg_regs[0]`, and `count` is passed
    /// in `arg_regs[1]` when `is_incref` is true.
    call_rc_helper: struct {
        target_key: u64,
        value_ptr: VReg,
        count: u32,
        is_incref: bool,
    },
    /// Direct C-ABI builtin call (`builtins.builtin_registry.BuiltinFn`).
    /// Always uses the platform C ABI (`InternalAbi.abiSpec(isa, .c_abi)`),
    /// supports up to 16 GPR/FPR arguments (spilling excess GPR args to 8-byte
    /// outgoing stack slots) and up to 2 return values, and emits a `BuiltinCallPatch`.
    call_builtin: struct {
        builtin_fn: builtins.builtin_registry.BuiltinFn,
        args: [16]VReg = @splat(.none),
        arg_count: u8 = 0,
        rets: [2]VReg = @splat(.none),
        ret_count: u8 = 0,
    },
    /// Direct C-ABI host runtime symbol call (`builtins.in_process_host.Symbol`),
    /// such as `roc_expect_failed`, `roc_expect_observed`, or `roc_alloc`.
    call_runtime_symbol: struct {
        symbol: builtins.in_process_host.Symbol,
        args: [4]VReg = @splat(.none),
        arg_count: u8 = 0,
        rets: [1]VReg = @splat(.none),
        ret_count: u8 = 0,
    },
    /// Indirect call through a function pointer in GPR `callee` (`BLR` / `CALL reg`).
    call_indirect: struct {
        callee: VReg,
        args: [8]VReg = @splat(.none),
        arg_count: u8 = 0,
        rets: [3]VReg = @splat(.none),
        ret_count: u8 = 0,
        is_c_abi: bool = true,
    },
    /// Virtual 128-bit SIMD vector move (`dst = src`).
    vmov: UnaryOperands,
    /// Materialize a 128-bit constant `(lo, hi)` into `.vec128` `dst`.
    vconst: struct { dst: VReg, lo: u64, hi: u64 },
    /// Unaligned 128-bit vector load `dst = *(base + offset_bytes)`.
    vload128: struct { dst: VReg, base: VReg, offset_bytes: i32 },
    /// Unaligned 128-bit vector store `*(base + offset_bytes) = value`.
    vstore128: struct { base: VReg, offset_bytes: i32, value: VReg },
    /// Bulk byte copy `memcpy(dst, src, size_bytes)` for non-overlapping or self-identical regions.
    mem_copy: struct { dst: VReg, src: VReg, size_bytes: u32 },
    /// Broadcast a GPR lane scalar into all lanes of `.vec128` `dst`.
    vsplat: struct { dst: VReg, src: VReg, kind: builtins.simd.Kind },
    /// Pack two `.fp64` scalar registers `(lo, hi)` into `.vec128` `dst` (`f64x2`: lane 0 = `lo`, lane 1 = `hi`).
    vpack_f64x2: struct { dst: VReg, lo: VReg, hi: VReg },
    /// Construct a `.vec128` from two 64-bit GPR words `(lo, hi)`.
    vfrom_u128: struct { dst: VReg, lo: VReg, hi: VReg },
    /// Extract a `.vec128` into two 64-bit GPR words `(dst_lo, dst_hi)`.
    vto_u128: struct { dst_lo: VReg, dst_hi: VReg, src: VReg },
    /// Extract a compile-time-constant lane `lane` from `.vec128` into GPR `dst` (zero-extended).
    vextract_lane: struct { dst: VReg, src: VReg, kind: builtins.simd.Kind, lane: u4 },
    /// Extract the high bit of every lane of `.vec128` into a GPR bitmask.
    vbitmask: struct { dst: VReg, src: VReg, kind: builtins.simd.Kind },
    /// Horizontal sum of all lanes of `.vec128` into GPR `dst`.
    vsum_lanes: struct { dst: VReg, src: VReg, kind: builtins.simd.Kind },
    /// Unary 128-bit SIMD operation (`dst` early-clobber: never aliases `src`).
    vunop: struct {
        op: SimdUnaryOp,
        dst: VReg,
        src: VReg,
        kind: builtins.simd.Kind,
        dst_kind: builtins.simd.Kind,
    },
    /// Binary 128-bit SIMD operation (`dst` early-clobber: never aliases `lhs` or `rhs`).
    vbinop: struct {
        op: SimdBinaryOp,
        dst: VReg,
        lhs: VReg,
        rhs: VReg,
        kind: builtins.simd.Kind,
        dst_kind: builtins.simd.Kind,
    },
    /// Bitwise select `(mask & on_true) | (~mask & on_false)` (`dst` early-clobber).
    vbit_select: struct {
        dst: VReg,
        mask: VReg,
        on_true: VReg,
        on_false: VReg,
    },
    /// Concatenate `lhs || rhs` and shift right by `shift` bytes (`1..15`, `EXT`/`VPALIGNR`).
    vext_imm: struct {
        dst: VReg,
        lhs: VReg,
        rhs: VReg,
        shift: u4,
    },
    /// Lane-wise SIMD shift by GPR count `count` (`dst` early-clobber).
    vshift: struct {
        op: SimdShiftOp,
        dst: VReg,
        vec: VReg,
        count: VReg,
        kind: builtins.simd.Kind,
    },

    /// Exact def/use operand inventory for one `MachIR.Inst`.
    pub const Operands = struct {
        defs: [3]VReg = @splat(.none),
        def_count: u8 = 0,
        uses: [16]VReg = @splat(.none),
        use_count: u8 = 0,
        is_call: bool = false,
        /// When true, defs interfere with uses (RegAlloc guarantees defs never
        /// share a physical register with any input operand of this instruction).
        early_clobber_defs: bool = false,

        /// Return the slice of defined virtual registers.
        pub fn defSlice(self: *const Operands) []const VReg {
            return self.defs[0..self.def_count];
        }

        /// Return the slice of used virtual registers.
        pub fn useSlice(self: *const Operands) []const VReg {
            return self.uses[0..self.use_count];
        }
    };

    /// Exact def/use operand inventory consumed by liveness, RegAlloc, RegAllocCertify, and MachOpt.
    pub fn operands(self: Inst) Operands {
        var out = Operands{};
        switch (self) {
            .const_i64 => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
            },
            .const_f64 => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
            },
            .const_f32 => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
            },
            .mov => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.src;
                out.use_count = 1;
            },
            .fmov => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.src;
                out.use_count = 1;
            },
            .add_wrap, .add_wrap32, .sub_wrap, .mul_wrap, .umulh, .smulh, .udiv_unchecked, .urem_unchecked, .bit_and, .bit_bic, .bit_or, .bit_xor, .shl, .lsr, .asr, .ror => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.lhs;
                out.uses[1] = i.rhs;
                out.use_count = 2;
            },
            .add_imm, .sub_imm => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.lhs;
                out.use_count = 1;
            },
            .add_shl_imm, .sub_shl_imm => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.lhs;
                out.uses[1] = i.rhs;
                out.use_count = 2;
            },
            .cmp_trap => |i| {
                out.uses[0] = i.lhs;
                out.uses[1] = i.rhs;
                out.use_count = 2;
            },
            .shl_imm, .lsr_imm, .asr_imm => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.lhs;
                out.use_count = 1;
            },
            .bit_and_imm, .bit_or_imm, .bit_xor_imm => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.lhs;
                out.use_count = 1;
            },
            .ror_imm => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.src;
                out.use_count = 1;
            },
            .madd => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.mul_a;
                out.uses[1] = i.mul_b;
                out.uses[2] = i.addend;
                out.use_count = 3;
            },
            .msub => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.mul_a;
                out.uses[1] = i.mul_b;
                out.uses[2] = i.minuend;
                out.use_count = 3;
            },
            .neg_wrap, .bit_not, .clz, .ctz => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.src;
                out.use_count = 1;
            },
            .zext, .sext => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.src;
                out.use_count = 1;
            },
            .sneg_trap => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.src;
                out.use_count = 1;
            },
            .sabs_trap => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.src;
                out.use_count = 1;
            },
            .check_narrow => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.src;
                out.use_count = 1;
            },
            .fadd, .fsub, .fmul, .fdiv => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.lhs;
                out.uses[1] = i.rhs;
                out.use_count = 2;
            },
            .fneg, .fabs, .fsqrt => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.src;
                out.use_count = 1;
            },
            .fcmp => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.lhs;
                out.uses[1] = i.rhs;
                out.use_count = 2;
            },
            .int_to_float => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.src;
                out.use_count = 1;
            },
            .float_to_float => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.src;
                out.use_count = 1;
            },
            .float_to_bits => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.src;
                out.use_count = 1;
            },
            .bits_to_float => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.src;
                out.use_count = 1;
            },
            .sadd_trap, .uadd_trap, .ssub_trap, .usub_trap, .udiv_trap => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.lhs;
                out.uses[1] = i.rhs;
                out.use_count = 2;
            },
            .urem_trap, .srem_trap => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.lhs;
                out.uses[1] = i.rhs;
                out.use_count = 2;
                out.early_clobber_defs = true;
            },
            .sdiv_trap => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.lhs;
                out.uses[1] = i.rhs;
                out.use_count = 2;
            },
            .sadd_trap_imm, .uadd_trap_imm, .ssub_trap_imm, .usub_trap_imm => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.lhs;
                out.use_count = 1;
            },
            .umul_trap, .smul_trap => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.lhs;
                out.uses[1] = i.rhs;
                out.use_count = 2;
                out.early_clobber_defs = true;
            },
            .add_wrap128, .sub_wrap128 => |i| {
                out.defs[0] = i.dst_lo;
                out.defs[1] = i.dst_hi;
                out.def_count = 2;
                out.uses[0] = i.a_lo;
                out.uses[1] = i.a_hi;
                out.uses[2] = i.b_lo;
                out.uses[3] = i.b_hi;
                out.use_count = 4;
                out.early_clobber_defs = true;
            },
            .sadd_trap128, .uadd_trap128, .ssub_trap128, .usub_trap128 => |i| {
                out.defs[0] = i.dst_lo;
                out.defs[1] = i.dst_hi;
                out.def_count = 2;
                out.uses[0] = i.a_lo;
                out.uses[1] = i.a_hi;
                out.uses[2] = i.b_lo;
                out.uses[3] = i.b_hi;
                out.use_count = 4;
                out.early_clobber_defs = true;
            },
            .cmp128 => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.a_lo;
                out.uses[1] = i.a_hi;
                out.uses[2] = i.b_lo;
                out.uses[3] = i.b_hi;
                out.use_count = 4;
                out.early_clobber_defs = true;
            },
            .small_str_is_inline, .small_str_len => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.word2;
                out.use_count = 1;
            },
            .cmp => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.lhs;
                out.uses[1] = i.rhs;
                out.use_count = 2;
            },
            .cmp_imm => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.lhs;
                out.use_count = 1;
            },
            .select => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.lhs;
                out.uses[1] = i.rhs;
                out.uses[2] = i.true_val;
                out.uses[3] = i.false_val;
                out.use_count = 4;
            },
            .select_imm => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.lhs;
                out.uses[1] = i.true_val;
                out.uses[2] = i.false_val;
                out.use_count = 3;
            },
            .select_bit => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.lhs;
                out.uses[1] = i.on_set;
                out.uses[2] = i.on_clear;
                out.use_count = 3;
            },
            .stack_addr => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
            },
            .load_caller_arg => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
            },
            .caller_arg_addr => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
            },
            .load_addr => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
            },
            .load_mem => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.base;
                out.use_count = 1;
            },
            .store_mem => |i| {
                out.uses[0] = i.base;
                out.uses[1] = i.value;
                out.use_count = 2;
            },
            .load_mem_idx => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.base;
                out.uses[1] = i.index;
                out.use_count = 2;
            },
            .store_mem_idx => |i| {
                out.uses[0] = i.base;
                out.uses[1] = i.index;
                out.uses[2] = i.value;
                out.use_count = 3;
            },
            .load_stack => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
            },
            .store_stack => |i| {
                out.uses[0] = i.value;
                out.use_count = 1;
            },
            .load64 => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.base;
                out.use_count = 1;
            },
            .store64 => |i| {
                out.uses[0] = i.base;
                out.uses[1] = i.value;
                out.use_count = 2;
            },
            .call_direct => |i| {
                out.is_call = true;
                out.def_count = i.ret_count;
                for (0..i.ret_count) |k| out.defs[k] = i.rets[k];
                out.use_count = i.arg_count;
                for (0..i.arg_count) |k| out.uses[k] = i.args[k];
            },
            .call_rc_helper => |i| {
                out.is_call = true;
                out.uses[0] = i.value_ptr;
                out.use_count = 1;
            },
            .call_builtin => |i| {
                out.is_call = true;
                out.def_count = i.ret_count;
                for (0..i.ret_count) |k| out.defs[k] = i.rets[k];
                out.use_count = i.arg_count;
                for (0..i.arg_count) |k| out.uses[k] = i.args[k];
            },
            .call_runtime_symbol => |i| {
                out.is_call = true;
                out.def_count = i.ret_count;
                for (0..i.ret_count) |k| out.defs[k] = i.rets[k];
                out.use_count = i.arg_count;
                for (0..i.arg_count) |k| out.uses[k] = i.args[k];
            },
            .call_indirect => |i| {
                out.is_call = true;
                out.def_count = i.ret_count;
                for (0..i.ret_count) |k| out.defs[k] = i.rets[k];
                out.uses[0] = i.callee;
                for (0..i.arg_count) |k| out.uses[1 + k] = i.args[k];
                out.use_count = 1 + i.arg_count;
            },
            .vmov => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.src;
                out.use_count = 1;
            },
            .vconst => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
            },
            .vload128 => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.base;
                out.use_count = 1;
            },
            .vstore128 => |i| {
                out.uses[0] = i.base;
                out.uses[1] = i.value;
                out.use_count = 2;
            },
            .mem_copy => |i| {
                out.uses[0] = i.dst;
                out.uses[1] = i.src;
                out.use_count = 2;
            },
            .vsplat => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.src;
                out.use_count = 1;
            },
            .vpack_f64x2 => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.lo;
                out.uses[1] = i.hi;
                out.use_count = 2;
            },
            .vfrom_u128 => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.lo;
                out.uses[1] = i.hi;
                out.use_count = 2;
            },
            .vto_u128 => |i| {
                out.defs[0] = i.dst_lo;
                out.defs[1] = i.dst_hi;
                out.def_count = 2;
                out.uses[0] = i.src;
                out.use_count = 1;
                out.early_clobber_defs = true;
            },
            .vextract_lane => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.src;
                out.use_count = 1;
            },
            .vbitmask => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.src;
                out.use_count = 1;
            },
            .vsum_lanes => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.src;
                out.use_count = 1;
            },
            .vunop => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.src;
                out.use_count = 1;
                out.early_clobber_defs = true;
            },
            .vbinop => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.lhs;
                out.uses[1] = i.rhs;
                out.use_count = 2;
                // Only ops whose AArch64 or x86-64 lowering writes `dst` before its
                // final read of `lhs`/`rhs` require `early_clobber_defs = true`.
                // Single-instruction / `x64PackedBin`-lowered ops allow `dst` to
                // coalesce with a dying `lhs` or `rhs` (eliminating loop `vmov`s).
                out.early_clobber_defs = switch (i.op) {
                    .add_wrap,
                    .sub_wrap,
                    .add_sat,
                    .sub_sat,
                    .avg_rounded,
                    .and_,
                    .or_,
                    .xor_,
                    .eq_lanes,
                    .interleave_lo,
                    .interleave_hi,
                    .fadd,
                    .fsub,
                    .fmul,
                    .fdiv,
                    => false,
                    .min,
                    .max,
                    .abs_diff,
                    .gt_lanes,
                    .gte_lanes,
                    .even_lanes,
                    .odd_lanes,
                    .mul_wrap,
                    .mul_high,
                    .mul_q15_sat,
                    .mul_wide_lo,
                    .mul_wide_hi,
                    .dot_pairs,
                    .dot_pairs_sat,
                    .sad,
                    .narrow_wrap,
                    .narrow_sat,
                    .table_lookup,
                    .clmul_lo,
                    .clmul_hi,
                    => true,
                };
            },
            .vbit_select => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.mask;
                out.uses[1] = i.on_true;
                out.uses[2] = i.on_false;
                out.use_count = 3;
                out.early_clobber_defs = true;
            },
            .vext_imm => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.lhs;
                out.uses[1] = i.rhs;
                out.use_count = 2;
                out.early_clobber_defs = true;
            },
            .vshift => |i| {
                out.defs[0] = i.dst;
                out.def_count = 1;
                out.uses[0] = i.vec;
                out.uses[1] = i.count;
                out.use_count = 2;
                out.early_clobber_defs = true;
            },
        }
        return out;
    }

    /// Return all cold trap target blocks referenced by this instruction (0, 1, or 2).
    pub fn trapBlocks(self: Inst, buf: *[2]BlockId) []const BlockId {
        switch (self) {
            .sadd_trap,
            .uadd_trap,
            .ssub_trap,
            .usub_trap,
            .umul_trap,
            .smul_trap,
            .udiv_trap,
            .urem_trap,
            .srem_trap,
            => |i| {
                buf[0] = i.trap_block;
                return buf[0..1];
            },
            .sadd_trap_imm, .uadd_trap_imm, .ssub_trap_imm, .usub_trap_imm => |i| {
                buf[0] = i.trap_block;
                return buf[0..1];
            },
            .sdiv_trap => |i| {
                buf[0] = i.zero_trap;
                buf[1] = i.overflow_trap;
                return buf[0..2];
            },
            .sadd_trap128, .uadd_trap128, .ssub_trap128, .usub_trap128 => |i| {
                buf[0] = i.trap_block;
                return buf[0..1];
            },
            .sneg_trap => |i| {
                buf[0] = i.trap_block;
                return buf[0..1];
            },
            .sabs_trap => |i| {
                buf[0] = i.trap_block;
                return buf[0..1];
            },
            .check_narrow => |i| {
                buf[0] = i.trap_block;
                return buf[0..1];
            },
            .cmp_trap => |i| {
                buf[0] = i.trap_block;
                return buf[0..1];
            },
            .udiv_unchecked,
            .urem_unchecked,
            .const_i64,
            .const_f64,
            .const_f32,
            .mov,
            .fmov,
            .add_wrap,
            .add_wrap32,
            .sub_wrap,
            .mul_wrap,
            .umulh,
            .smulh,
            .madd,
            .msub,
            .add_wrap128,
            .sub_wrap128,
            .cmp128,
            .add_imm,
            .sub_imm,
            .add_shl_imm,
            .sub_shl_imm,
            .bit_and,
            .bit_bic,
            .bit_or,
            .bit_xor,
            .bit_and_imm,
            .bit_or_imm,
            .bit_xor_imm,
            .shl,
            .lsr,
            .asr,
            .ror,
            .shl_imm,
            .lsr_imm,
            .asr_imm,
            .ror_imm,
            .neg_wrap,
            .bit_not,
            .clz,
            .ctz,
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
            .small_str_is_inline,
            .small_str_len,
            .cmp,
            .cmp_imm,
            .select,
            .select_imm,
            .select_bit,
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
            .load64,
            .store64,
            .call_direct,
            .call_rc_helper,
            .call_builtin,
            .call_runtime_symbol,
            .call_indirect,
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
            => return buf[0..0],
        }
    }

    /// True if this instruction is side-effect-free (no traps, memory writes, or calls)
    /// and can be deleted when its defined `VReg` is unused.
    pub fn isPure(self: Inst) bool {
        return switch (self) {
            .const_i64,
            .const_f64,
            .const_f32,
            .mov,
            .fmov,
            .add_wrap,
            .add_wrap32,
            .sub_wrap,
            .mul_wrap,
            .umulh,
            .smulh,
            .madd,
            .msub,
            .add_wrap128,
            .sub_wrap128,
            .cmp128,
            .add_imm,
            .sub_imm,
            .add_shl_imm,
            .sub_shl_imm,
            .bit_and,
            .bit_bic,
            .bit_or,
            .bit_xor,
            .bit_and_imm,
            .bit_or_imm,
            .bit_xor_imm,
            .shl,
            .lsr,
            .asr,
            .ror,
            .shl_imm,
            .lsr_imm,
            .asr_imm,
            .ror_imm,
            .neg_wrap,
            .bit_not,
            .clz,
            .ctz,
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
            .small_str_is_inline,
            .small_str_len,
            .cmp,
            .cmp_imm,
            .select,
            .select_imm,
            .select_bit,
            .stack_addr,
            .caller_arg_addr,
            .load_addr,
            .vmov,
            .vconst,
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
            => true,
            .sadd_trap,
            .uadd_trap,
            .ssub_trap,
            .usub_trap,
            .umul_trap,
            .smul_trap,
            .sadd_trap_imm,
            .uadd_trap_imm,
            .ssub_trap_imm,
            .usub_trap_imm,
            .udiv_trap,
            .urem_trap,
            .sdiv_trap,
            .srem_trap,
            .udiv_unchecked,
            .urem_unchecked,
            .sadd_trap128,
            .uadd_trap128,
            .ssub_trap128,
            .usub_trap128,
            .sneg_trap,
            .sabs_trap,
            .check_narrow,
            .cmp_trap,
            .load_caller_arg,
            .load_mem,
            .store_mem,
            .load_mem_idx,
            .store_mem_idx,
            .load_stack,
            .store_stack,
            .load64,
            .store64,
            .vload128,
            .vstore128,
            .mem_copy,
            .call_direct,
            .call_rc_helper,
            .call_builtin,
            .call_runtime_symbol,
            .call_indirect,
            => false,
        };
    }

    /// Whether this instruction can write to memory (stack or heap) or invoke a callee
    /// that may write to memory. Used by `MachOpt.hoistLoopInvariants` to prove
    /// store-free, call-free loops unconditionally leave every stack slot invariant.
    pub fn writesMemory(self: Inst) bool {
        return switch (self) {
            .store_mem,
            .store_mem_idx,
            .store_stack,
            .store64,
            .vstore128,
            .mem_copy,
            .call_direct,
            .call_rc_helper,
            .call_builtin,
            .call_runtime_symbol,
            .call_indirect,
            => true,
            .const_i64,
            .const_f64,
            .const_f32,
            .mov,
            .fmov,
            .add_wrap,
            .add_wrap32,
            .sub_wrap,
            .mul_wrap,
            .umulh,
            .smulh,
            .madd,
            .msub,
            .add_wrap128,
            .sub_wrap128,
            .cmp128,
            .add_imm,
            .sub_imm,
            .add_shl_imm,
            .sub_shl_imm,
            .bit_and,
            .bit_bic,
            .bit_or,
            .bit_xor,
            .bit_and_imm,
            .bit_or_imm,
            .bit_xor_imm,
            .shl,
            .lsr,
            .asr,
            .ror,
            .shl_imm,
            .lsr_imm,
            .asr_imm,
            .ror_imm,
            .neg_wrap,
            .bit_not,
            .clz,
            .ctz,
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
            .small_str_is_inline,
            .small_str_len,
            .cmp,
            .cmp_imm,
            .select,
            .select_imm,
            .select_bit,
            .stack_addr,
            .caller_arg_addr,
            .load_addr,
            .vmov,
            .vconst,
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
            .sadd_trap,
            .uadd_trap,
            .ssub_trap,
            .usub_trap,
            .umul_trap,
            .smul_trap,
            .sadd_trap_imm,
            .uadd_trap_imm,
            .ssub_trap_imm,
            .usub_trap_imm,
            .udiv_trap,
            .urem_trap,
            .sdiv_trap,
            .srem_trap,
            .udiv_unchecked,
            .urem_unchecked,
            .sadd_trap128,
            .uadd_trap128,
            .ssub_trap128,
            .usub_trap128,
            .sneg_trap,
            .sabs_trap,
            .check_narrow,
            .cmp_trap,
            .load_caller_arg,
            .load_mem,
            .load_mem_idx,
            .load_stack,
            .load64,
            .vload128,
            => false,
        };
    }

    /// Whether this instruction is a cheap, zero-operand pure definition that can
    /// be rematerialized directly at use sites instead of occupying a spill slot.
    pub fn isRematerializable(self: Inst) bool {
        return switch (self) {
            .const_i64, .const_f64, .const_f32, .stack_addr, .load_addr => true,
            .mov,
            .fmov,
            .add_wrap,
            .add_wrap32,
            .sub_wrap,
            .mul_wrap,
            .umulh,
            .smulh,
            .madd,
            .msub,
            .add_imm,
            .sub_imm,
            .add_shl_imm,
            .sub_shl_imm,
            .sadd_trap,
            .uadd_trap,
            .ssub_trap,
            .usub_trap,
            .umul_trap,
            .smul_trap,
            .sadd_trap_imm,
            .uadd_trap_imm,
            .ssub_trap_imm,
            .usub_trap_imm,
            .udiv_trap,
            .urem_trap,
            .sdiv_trap,
            .srem_trap,
            .udiv_unchecked,
            .urem_unchecked,
            .add_wrap128,
            .sub_wrap128,
            .sadd_trap128,
            .uadd_trap128,
            .ssub_trap128,
            .usub_trap128,
            .cmp128,
            .sneg_trap,
            .sabs_trap,
            .check_narrow,
            .cmp_trap,
            .bit_and,
            .bit_bic,
            .bit_or,
            .bit_xor,
            .bit_and_imm,
            .bit_or_imm,
            .bit_xor_imm,
            .shl,
            .lsr,
            .asr,
            .ror,
            .shl_imm,
            .lsr_imm,
            .asr_imm,
            .ror_imm,
            .neg_wrap,
            .bit_not,
            .clz,
            .ctz,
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
            .small_str_is_inline,
            .small_str_len,
            .cmp,
            .cmp_imm,
            .select,
            .select_imm,
            .select_bit,
            .load_mem,
            .store_mem,
            .load_mem_idx,
            .store_mem_idx,
            .load_stack,
            .store_stack,
            .load64,
            .store64,
            .load_caller_arg,
            .caller_arg_addr,
            .call_direct,
            .call_rc_helper,
            .call_builtin,
            .call_runtime_symbol,
            .call_indirect,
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
            => false,
        };
    }

    /// Return a copy of a rematerializable instruction writing to `new_dst`.
    pub fn cloneRematWithDst(self: Inst, new_dst: VReg) Inst {
        return switch (self) {
            .const_i64 => |i| .{ .const_i64 = .{ .dst = new_dst, .value = i.value } },
            .const_f64 => |i| .{ .const_f64 = .{ .dst = new_dst, .bits = i.bits } },
            .const_f32 => |i| .{ .const_f32 = .{ .dst = new_dst, .bits = i.bits } },
            .stack_addr => |i| .{ .stack_addr = .{ .dst = new_dst, .slot_offset = i.slot_offset } },
            .load_addr => |i| .{ .load_addr = .{ .dst = new_dst, .target = i.target } },
            .mov,
            .fmov,
            .add_wrap,
            .add_wrap32,
            .sub_wrap,
            .mul_wrap,
            .umulh,
            .smulh,
            .madd,
            .msub,
            .add_imm,
            .sub_imm,
            .add_shl_imm,
            .sub_shl_imm,
            .sadd_trap,
            .uadd_trap,
            .ssub_trap,
            .usub_trap,
            .umul_trap,
            .smul_trap,
            .sadd_trap_imm,
            .uadd_trap_imm,
            .ssub_trap_imm,
            .usub_trap_imm,
            .udiv_trap,
            .urem_trap,
            .sdiv_trap,
            .srem_trap,
            .udiv_unchecked,
            .urem_unchecked,
            .add_wrap128,
            .sub_wrap128,
            .sadd_trap128,
            .uadd_trap128,
            .ssub_trap128,
            .usub_trap128,
            .cmp128,
            .sneg_trap,
            .sabs_trap,
            .check_narrow,
            .cmp_trap,
            .bit_and,
            .bit_bic,
            .bit_or,
            .bit_xor,
            .bit_and_imm,
            .bit_or_imm,
            .bit_xor_imm,
            .shl,
            .lsr,
            .asr,
            .ror,
            .shl_imm,
            .lsr_imm,
            .asr_imm,
            .ror_imm,
            .neg_wrap,
            .bit_not,
            .clz,
            .ctz,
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
            .small_str_is_inline,
            .small_str_len,
            .cmp,
            .cmp_imm,
            .select,
            .select_imm,
            .select_bit,
            .load_mem,
            .store_mem,
            .load_mem_idx,
            .store_mem_idx,
            .load_stack,
            .store_stack,
            .load64,
            .store64,
            .load_caller_arg,
            .caller_arg_addr,
            .call_direct,
            .call_rc_helper,
            .call_builtin,
            .call_runtime_symbol,
            .call_indirect,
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
            => unreachable, // cloneRematWithDst only called when isRematerializable() is true
        };
    }

    /// Approximate execution latency in cycles used by scheduling.
    pub fn latency(self: Inst) u8 {
        return switch (self) {
            .mul_wrap, .umulh, .smulh, .umul_trap, .smul_trap, .madd, .msub, .fadd, .fsub, .int_to_float, .float_to_float, .vunop, .vbinop, .vbit_select, .vext_imm, .vshift, .vbitmask, .vsum_lanes => 3,
            .load64, .load_mem, .load_mem_idx, .load_stack, .load_caller_arg, .vload128, .fmul => 4,
            .store64, .store_mem, .store_mem_idx, .store_stack, .vstore128, .vconst, .vsplat, .vpack_f64x2, .vfrom_u128, .vto_u128, .vextract_lane, .float_to_bits, .bits_to_float, .check_narrow, .sabs_trap, .add_wrap128, .sub_wrap128, .cmp128, .load_addr => 2,
            .call_direct, .call_rc_helper, .call_builtin, .call_runtime_symbol, .call_indirect, .mem_copy, .udiv_trap, .urem_trap, .sdiv_trap, .srem_trap, .udiv_unchecked, .urem_unchecked => 8,
            .fdiv, .fsqrt => 10,
            .const_i64,
            .const_f64,
            .const_f32,
            .mov,
            .fmov,
            .vmov,
            .add_wrap,
            .add_wrap32,
            .sub_wrap,
            .add_imm,
            .sub_imm,
            .add_shl_imm,
            .sub_shl_imm,
            .sadd_trap,
            .uadd_trap,
            .ssub_trap,
            .usub_trap,
            .sadd_trap_imm,
            .uadd_trap_imm,
            .ssub_trap_imm,
            .usub_trap_imm,
            .sadd_trap128,
            .uadd_trap128,
            .ssub_trap128,
            .usub_trap128,
            .sneg_trap,
            .bit_and,
            .bit_bic,
            .bit_or,
            .bit_xor,
            .bit_and_imm,
            .bit_or_imm,
            .bit_xor_imm,
            .shl,
            .lsr,
            .asr,
            .ror,
            .shl_imm,
            .lsr_imm,
            .asr_imm,
            .ror_imm,
            .neg_wrap,
            .bit_not,
            .clz,
            .ctz,
            .zext,
            .sext,
            .fneg,
            .fabs,
            .fcmp,
            .small_str_is_inline,
            .small_str_len,
            .cmp,
            .cmp_imm,
            .select,
            .select_imm,
            .select_bit,
            .cmp_trap,
            .stack_addr,
            .caller_arg_addr,
            => 1,
        };
    }
};

/// Control-flow terminator of a `MachIR.Block`.
pub const Terminator = union(enum) {
    jump: BlockId,
    /// Branch to `if_nonzero` when `cond != 0`, else `if_zero`.
    branch_nz: struct {
        cond: VReg,
        if_nonzero: BlockId,
        if_zero: BlockId,
    },
    /// Fused register-register integer compare and branch (`if (lhs cond rhs) goto if_true else if_false`).
    branch_cmp: struct {
        cond: CondKind,
        lhs: VReg,
        rhs: VReg,
        if_true: BlockId,
        if_false: BlockId,
    },
    /// Fused register-immediate integer compare and branch (`if (lhs cond imm) goto if_true else if_false`).
    branch_cmp_imm: struct {
        cond: CondKind,
        lhs: VReg,
        imm: i64,
        if_true: BlockId,
        if_false: BlockId,
    },
    /// Fused single-bit test and branch (`if (((lhs >> bit) & 1) != 0) goto if_set else if_clear`; Z3 #255).
    branch_bit: struct {
        lhs: VReg,
        bit: u6,
        if_set: BlockId,
        if_clear: BlockId,
    },
    /// Fused IEEE-754 float compare and branch. When `invert_result` is true,
    /// branches to `if_true` on `!(lhs cond rhs)` (preserving exact NaN semantics).
    branch_fcmp: struct {
        cond: CondKind,
        lhs: VReg,
        rhs: VReg,
        is_f32: bool,
        invert_result: bool = false,
        if_true: BlockId,
        if_false: BlockId,
    },
    /// Dense integer jump table (`idx = lhs -% min_val; if idx <u targets_len goto table[idx] else default_block`; Z3 #270).
    /// `Func.jump_table_targets[targets_start .. targets_start + targets_len]` holds the arm targets,
    /// followed immediately at `[targets_start + targets_len]` by `default_block` so `Func.termSuccs`
    /// returns all successors in one contiguous slice without allocation.
    jump_table: struct {
        lhs: VReg,
        min_val: i64,
        targets_start: u32,
        targets_len: u32,
        default_block: BlockId,
    },
    /// Return 1 to 3 scalarized words (e.g., scalar=1, Dec=2, Str/List=3).
    ret: struct {
        values: [3]VReg = @splat(.none),
        count: u8 = 0,
    },
    /// Frame-replacing direct tail call in the internal Roc calling convention.
    /// Tears down the current frame (and optionally rebuilds the outgoing argument
    /// block from `locals[staging_slot_offset..][0..copy_bytes]`) before branching
    /// directly to `target_symbol_id`.
    tail_call: struct {
        target_symbol_id: u32,
        is_self_call: bool = false,
        args: [8]VReg = @splat(.none),
        arg_count: u8 = 0,
        callee_arg_block_bytes: u32 = 0,
        staging_slot_offset: u32 = 0,
        copy_bytes: u32 = 0,
    },
    /// Deterministic software trap or runtime crash (indexes `Func.trap_messages` when in range).
    trap: u16,

    /// Return the fixed-size array of VRegs read by this terminator.
    pub fn uses(self: Terminator) [8]VReg {
        var out: [8]VReg = @splat(.none);
        switch (self) {
            .branch_nz => |b| out[0] = b.cond,
            .branch_cmp => |b| {
                out[0] = b.lhs;
                out[1] = b.rhs;
            },
            .branch_cmp_imm => |b| out[0] = b.lhs,
            .branch_bit => |b| out[0] = b.lhs,
            .jump_table => |jt| out[0] = jt.lhs,
            .branch_fcmp => |b| {
                out[0] = b.lhs;
                out[1] = b.rhs;
            },
            .ret => |r| {
                for (0..r.count) |k| out[k] = r.values[k];
            },
            .tail_call => |tc| {
                for (0..tc.arg_count) |k| out[k] = tc.args[k];
            },
            .jump, .trap => {},
        }
        return out;
    }

    /// Return the number of active VReg uses in `uses()`.
    pub fn useCount(self: Terminator) u8 {
        return switch (self) {
            .branch_nz, .branch_cmp_imm, .branch_bit, .jump_table => 1,
            .branch_cmp, .branch_fcmp => 2,
            .ret => |r| r.count,
            .tail_call => |tc| tc.arg_count,
            .jump, .trap => 0,
        };
    }

    /// Return the successor blocks of this terminator.
    pub fn succs(self: Terminator, buf: *[2]BlockId) []const BlockId {
        return switch (self) {
            .jump => |t| {
                buf[0] = t;
                return buf[0..1];
            },
            .branch_nz => |b| {
                buf[0] = b.if_nonzero;
                buf[1] = b.if_zero;
                return buf[0..2];
            },
            .branch_cmp => |b| {
                buf[0] = b.if_true;
                buf[1] = b.if_false;
                return buf[0..2];
            },
            .branch_cmp_imm => |b| {
                buf[0] = b.if_true;
                buf[1] = b.if_false;
                return buf[0..2];
            },
            .branch_bit => |b| {
                buf[0] = b.if_set;
                buf[1] = b.if_clear;
                return buf[0..2];
            },
            .branch_fcmp => |b| {
                buf[0] = b.if_true;
                buf[1] = b.if_false;
                return buf[0..2];
            },
            .ret, .tail_call, .trap => buf[0..0],
            .jump_table => unreachable, // use Func.termSuccs for terminators that may include jump tables
        };
    }
};

/// Metadata for a single disjoint local aggregate stack slot allocated via `Func.allocStackSlot`.
pub const StackSlotMeta = struct {
    offset: u32,
    size: u32,
    align_bytes: u32 = 16,
};

/// Metadata for an interned cold runtime crash trap in `Func.trap_messages`.
pub const TrapMessage = struct {
    message: []const u8,
    checked_error: bool = false,
};

/// One basic block in a `MachIR.Func`.
pub const Block = struct {
    id: BlockId,
    insts: std.ArrayList(Inst) = .empty,
    term: Terminator = .{ .trap = 0 },
    /// Explicitly marked cold from LIR provenance (traps, crash, cold switch defaults).
    is_cold: bool = false,

    /// Release the instruction list owned by this block.
    pub fn deinit(self: *Block, allocator: Allocator) void {
        self.insts.deinit(allocator);
    }
};

/// Calling convention selected for a `MachIR.Func`.
pub const CallingConv = enum {
    /// Standard platform C ABI (host/platform entrypoints and packed adapters).
    c_abi,
    /// Closed-world `.lss` internal calling convention (register-heavy for Str/List/Dec).
    roc_internal,
};

/// Complete virtual-register machine function ready for optimization, scheduling,
/// register allocation, and multi-ISA emission.
pub const Func = struct {
    allocator: Allocator,
    calling_conv: CallingConv = .c_abi,
    params: std.ArrayList(VReg) = .empty,
    ret_words: u8 = 1,
    vreg_count: u32 = 0,
    /// Optional per-VReg register class table (indices beyond `.len` default to `.gpr`).
    vreg_classes: std.ArrayList(RegClass) = .empty,
    /// Total byte size of local aggregate stack slots (`stack_addr` targets).
    local_stack_bytes: u32 = 0,
    /// Disjoint allocated local stack slot extents (sorted by `offset`) for exact SROA & LICM.
    stack_slots: std.ArrayList(StackSlotMeta) = .empty,
    /// Bytes of caller-allocated incoming `ArgBlock` this procedure must pop on return.
    callee_arg_pop_bytes: u32 = 0,
    blocks: std.ArrayList(Block) = .empty,
    /// Optional runtime crash messages indexed by `Terminator.trap` codes.
    trap_messages: std.ArrayList(TrapMessage) = .empty,
    /// Contiguous target arrays for `Terminator.jump_table` (`targets[0..len]` + trailing `default_block`).
    jump_table_targets: std.ArrayList(BlockId) = .empty,

    /// Initialize an empty `MachIR.Func`.
    pub fn init(allocator: Allocator, calling_conv: CallingConv) Func {
        return .{
            .allocator = allocator,
            .calling_conv = calling_conv,
        };
    }

    /// Release all memory owned by this `MachIR.Func`.
    pub fn deinit(self: *Func) void {
        self.params.deinit(self.allocator);
        self.vreg_classes.deinit(self.allocator);
        for (self.blocks.items) |*b| b.deinit(self.allocator);
        self.blocks.deinit(self.allocator);
        self.trap_messages.deinit(self.allocator);
        self.jump_table_targets.deinit(self.allocator);
        self.stack_slots.deinit(self.allocator);
    }

    /// Deep-copy this `MachIR.Func` so pre-RA transforms (splitting, rematerialization,
    /// scheduling) can safely mutate a copy when callers supply a `*const Func`.
    pub fn clone(self: *const Func, allocator: Allocator) Allocator.Error!Func {
        var copy = Func.init(allocator, self.calling_conv);
        errdefer copy.deinit();
        copy.ret_words = self.ret_words;
        copy.vreg_count = self.vreg_count;
        copy.local_stack_bytes = self.local_stack_bytes;
        copy.callee_arg_pop_bytes = self.callee_arg_pop_bytes;
        try copy.params.appendSlice(allocator, self.params.items);
        try copy.vreg_classes.appendSlice(allocator, self.vreg_classes.items);
        try copy.trap_messages.appendSlice(allocator, self.trap_messages.items);
        try copy.jump_table_targets.appendSlice(allocator, self.jump_table_targets.items);
        try copy.stack_slots.appendSlice(allocator, self.stack_slots.items);
        try copy.blocks.ensureTotalCapacity(allocator, self.blocks.items.len);
        for (self.blocks.items) |blk| {
            var new_blk = Block{
                .id = blk.id,
                .term = blk.term,
                .is_cold = blk.is_cold,
            };
            errdefer new_blk.deinit(allocator);
            try new_blk.insts.appendSlice(allocator, blk.insts.items);
            copy.blocks.appendAssumeCapacity(new_blk);
        }
        return copy;
    }

    /// Allocate a fresh `.gpr` virtual register identifier.
    pub fn newVReg(self: *Func) VReg {
        const id: VReg = @fromBackingInt(@intCast(self.vreg_count));
        self.vreg_count += 1;
        return id;
    }

    /// Allocate a fresh `.fpr` virtual register identifier.
    pub fn newFReg(self: *Func) Allocator.Error!VReg {
        const idx: usize = self.vreg_count;
        const id: VReg = @fromBackingInt(@intCast(self.vreg_count));
        self.vreg_count += 1;
        while (self.vreg_classes.items.len < idx) {
            try self.vreg_classes.append(self.allocator, .gpr);
        }
        try self.vreg_classes.append(self.allocator, .fpr);
        return id;
    }

    /// Allocate a fresh `.vec128` 128-bit SIMD virtual register identifier.
    pub fn newVecReg(self: *Func) Allocator.Error!VReg {
        const idx: usize = self.vreg_count;
        const id: VReg = @fromBackingInt(@intCast(self.vreg_count));
        self.vreg_count += 1;
        while (self.vreg_classes.items.len < idx) {
            try self.vreg_classes.append(self.allocator, .gpr);
        }
        try self.vreg_classes.append(self.allocator, .vec128);
        return id;
    }

    /// Allocate a fresh aligned local stack slot and return its byte offset within the local area.
    pub fn allocStackSlot(self: *Func, size_bytes: u32, align_bytes: u32) Allocator.Error!u32 {
        const a: u32 = @max(align_bytes, 1);
        const aligned = (self.local_stack_bytes + a - 1) & ~(a - 1);
        self.local_stack_bytes = aligned + size_bytes;
        try self.stack_slots.append(self.allocator, .{ .offset = aligned, .size = size_bytes, .align_bytes = a });
        return aligned;
    }

    /// Binary-search the disjoint `stack_slots` array for the slot containing `byte_off`.
    pub fn stackSlotContaining(self: *const Func, byte_off: u32) ?usize {
        const slots = self.stack_slots.items;
        var lo: usize = 0;
        var hi: usize = slots.len;
        while (lo < hi) {
            const mid = lo + (hi - lo) / 2;
            const s = slots[mid];
            if (byte_off < s.offset) {
                hi = mid;
            } else if (byte_off >= s.offset + s.size) {
                lo = mid + 1;
            } else {
                return mid;
            }
        }
        return null;
    }

    /// Return the register class (`.gpr` or `.fpr`) of `vr`.
    pub fn vregClass(self: *const Func, vr: VReg) RegClass {
        const idx = vr.index();
        if (idx < self.vreg_classes.items.len) return self.vreg_classes.items[idx];
        return .gpr;
    }

    /// Append a new empty basic block and return its `BlockId`.
    pub fn newBlock(self: *Func, is_cold: bool) Allocator.Error!BlockId {
        const id: BlockId = @fromBackingInt(@intCast(@as(u32, @intCast(self.blocks.items.len))));
        try self.blocks.append(self.allocator, .{ .id = id, .is_cold = is_cold });
        return id;
    }

    /// Append `inst` to `block`.
    pub fn appendInst(self: *Func, block: BlockId, inst: Inst) Allocator.Error!void {
        try self.blocks.items[block.index()].insts.append(self.allocator, inst);
    }

    /// Set the control-flow terminator of `block`.
    pub fn setTerm(self: *Func, block: BlockId, term: Terminator) void {
        self.blocks.items[block.index()].term = term;
    }

    /// Record a dense jump-table target list (`targets[0..len]` plus trailing `default_block`)
    /// and return its start index in `Func.jump_table_targets`.
    pub fn addJumpTable(self: *Func, targets: []const BlockId, default_block: BlockId) Allocator.Error!u32 {
        const start: u32 = @intCast(self.jump_table_targets.items.len);
        try self.jump_table_targets.ensureUnusedCapacity(self.allocator, targets.len + 1);
        self.jump_table_targets.appendSliceAssumeCapacity(targets);
        self.jump_table_targets.appendAssumeCapacity(default_block);
        return start;
    }

    /// Return the arm target slice `[0..targets_len)` of a `Terminator.jump_table`.
    pub fn jumpTableTargets(self: *const Func, start: u32, len: u32) []const BlockId {
        return self.jump_table_targets.items[start .. start + len];
    }

    /// Return all CFG successor blocks of `term` (supporting both 0..2-way branches and dense jump tables).
    pub fn termSuccs(self: *const Func, term: Terminator, buf: *[2]BlockId) []const BlockId {
        return switch (term) {
            .jump_table => |jt| self.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1],
            .jump, .branch_nz, .branch_cmp, .branch_cmp_imm, .branch_bit, .branch_fcmp, .ret, .tail_call, .trap => term.succs(buf),
        };
    }

    /// Intern a crash message and return its trap code.
    pub fn internTrapMessage(self: *Func, message: []const u8) Allocator.Error!u16 {
        return self.internTrapMessageWithChecked(message, false);
    }

    /// Intern a crash message (distinguishing checked-error vs ordinary crashes) and return its trap code.
    pub fn internTrapMessageWithChecked(self: *Func, message: []const u8, checked_error: bool) Allocator.Error!u16 {
        for (self.trap_messages.items, 0..) |existing, i| {
            if (existing.checked_error == checked_error and std.mem.eql(u8, existing.message, message)) return @intCast(i);
        }
        const idx: u16 = @intCast(self.trap_messages.items.len);
        try self.trap_messages.append(self.allocator, .{ .message = message, .checked_error = checked_error });
        return idx;
    }

    /// Look up the runtime crash message for a `Terminator.trap` code, if present.
    pub fn trapMessage(self: *const Func, code: u16) ?[]const u8 {
        if (code < self.trap_messages.items.len) return self.trap_messages.items[code].message;
        return null;
    }

    /// Look up the full runtime crash metadata for a `Terminator.trap` code, if present.
    pub fn trapMessageEntry(self: *const Func, code: u16) ?TrapMessage {
        if (code < self.trap_messages.items.len) return self.trap_messages.items[code];
        return null;
    }
};
