//! Target-agnostic lowering of a hosted-call signature into register/memory placements,
//! computed from the per-target C-ABI classifiers (`aarch64.zig`, `arm32.zig`, `x86_64.zig`,
//! `wasm.zig`).
//!
//! A `LoweredCall` says, for the return value and each argument, whether it travels in
//! registers (which bytes go in which register file, and which pieces form one LLVM
//! carrier) or "indirect" (memory). Each consumer interprets "indirect" for its own world:
//!   - the LLVM backend emits a pointer parameter, adding `byval` only for targets whose C
//!     ABI passes that memory-class argument as a stack copy rather than a pointer;
//!   - the dev backend and the interpreter's call trampoline place the bytes in the stack
//!     argument area or pass a pointer to a copy, per the target.
//!
//! This is the single place the classification is turned into placements, shared by every
//! consumer so they agree by construction.

const std = @import("std");
const base = @import("base");
const collections = @import("collections");

const layout = @import("../layout.zig");
const store_mod = @import("../store.zig");
const aarch64 = @import("aarch64.zig");
const arm32 = @import("arm32.zig");
const x86_64 = @import("x86_64.zig");
const wasm = @import("wasm.zig");

const Store = store_mod.Store;
const Idx = layout.Idx;

/// Which register file a piece of a value travels in.
pub const RegClass = enum { integer, float, vector };

/// How a caller must widen a value into the argument register that carries it.
/// C promotes integer types narrower than `int` at a call boundary, which clang
/// expresses as the `zeroext`/`signext` parameter attributes and which an
/// ABI-correct callee is entitled to rely on. Every other value leaves the
/// register's remaining bits unspecified.
pub const RegExtension = enum { none, zero, sign };

/// One register's worth of a value: which register file, the byte offset within the value's
/// in-memory representation that this register carries, and how many bytes (1..16; >8 only for
/// a 128-bit value in a single SSE register).
pub const RegPiece = struct {
    class: RegClass,
    offset: u32,
    size: u8,
    /// Exact lane shape for a vector-register piece. Keeping this in the ABI
    /// lowering prevents consumers from reconstructing vector type information
    /// from byte size, which would lose the natural C signature.
    vector_kind: ?layout.Vector = null,
    /// Widening this piece's bytes must receive on their way into the register.
    /// Only a narrow integer scalar carries one; a piece of an aggregate does
    /// not, exactly as in the C signature the platform host is compiled from.
    extend: RegExtension = .none,
};

/// How LLVM must preserve the logical register pieces as one C-ABI carrier.
/// Physical-call consumers use `pieces`; LLVM consumers must additionally use
/// this carrier instead of reconstructing argument grouping from the pieces.
pub const RegisterCarrier = union(enum) {
    /// Arguments are separate LLVM parameters. A multi-piece scalar return is
    /// one LLVM struct because LLVM functions have only one return value.
    piecewise,
    /// All pieces are one LLVM struct, including a one-piece aggregate return.
    structure,
    /// All pieces are one naturally aligned LLVM integer (for example AAPCS64
    /// `i128`, and a SysV `i128` argument that does not fit in the remaining
    /// registers). This preserves atomic allocation and the base AAPCS64
    /// even-register rule.
    integer,
    /// All pieces are one homogeneous LLVM array. The optional byte alignment
    /// is the ELF AArch64 `alignstack` parameter attribute required by HFAs
    /// and transparent vector aggregates.
    array: ?u8,
    /// An AAPCS32 composite passed in core registers: one LLVM array of
    /// integers this many bytes wide (4 or 8), as clang passes a composite of
    /// up to 64 bytes (a larger one it passes `byval`, which the ARM backend
    /// places the same way). An 8-byte-aligned composite is `[N x i64]`,
    /// which starts it at an even core register (C.3) and an 8-aligned stack
    /// slot (C.7); any other is `[N x i32]`. The pieces stay word-sized (the
    /// last may be shorter), which is what physical-call consumers place.
    words: u8,
};

/// Logical register pieces for one value plus their indivisible LLVM form.
pub const RegisterPlacement = struct {
    pieces: []const RegPiece,
    carrier: RegisterCarrier = .piecewise,
};

/// How a single value (an argument or the return) is passed.
pub const Placement = union(enum) {
    /// Zero-sized: not passed at all.
    none,
    /// Passed/returned in these registers, in order.
    registers: RegisterPlacement,
    /// Passed in memory: by `byval`/`sret` pointer or stack copy, per the consumer/target.
    indirect,
};

/// The full lowering of a hosted call's signature.
pub const LoweredCall = struct {
    /// Whether `*RocOps` is prepended as the leading integer-register argument.
    leading_ops: bool,
    ret: Placement,
    /// One placement per source argument, in order (not counting the leading `*RocOps`).
    args: []const Placement,
};

/// One register piece after the target ABI has assigned a concrete argument
/// register number. Register numbers are indices in the target's integer or
/// SIMD argument-register file; on Win64 both files use the shared argument
/// position as the index. On AAPCS32 a float or vector piece's index is the
/// number of its first S register (s0-s15), so an f64 in d1 has index 2.
pub const AssignedRegPiece = struct {
    piece: RegPiece,
    register_index: u8,
};

/// A by-value argument in the outgoing stack argument area. `offset` is
/// relative to the start of that area (and excludes Win64 shadow space).
pub const StackValue = struct {
    offset: u32,
    size: u32,
    alignment: u8,
    /// Widening the slot's contents must receive, for an ABI whose overflow
    /// slots carry a promoted C scalar rather than the value's own bytes.
    extend: RegExtension = .none,
};

/// Where an ABI-mandated pointer to an indirectly passed argument travels.
pub const PointerLocation = union(enum) {
    register: u8,
    stack: u32,
};

/// Physical argument placement after register exhaustion, all-or-nothing
/// aggregate allocation (or AAPCS32's C.5 split), stack alignment, and Win64
/// shared argument positions have been applied.
pub const PhysicalArg = union(enum) {
    none,
    registers: []const AssignedRegPiece,
    stack_value: StackValue,
    indirect: PointerLocation,
    /// A composite whose first words go in the last core registers and whose
    /// remaining bytes start the stack argument area (AAPCS32 rule C.5; no
    /// other target splits a value).
    split: Split,
};

/// A value split between core registers and the stack; see `PhysicalArg.split`.
pub const Split = struct {
    /// The register pieces, covering the value's first bytes.
    registers: []const AssignedRegPiece,
    /// The rest of the value: `stack.size` bytes, starting at byte
    /// `value_offset` of the value, placed at `stack.offset`.
    stack: StackValue,
    value_offset: u32,
};

/// Fully assigned physical argument locations and outgoing stack size for a call.
pub const PhysicalCall = struct {
    args: []const PhysicalArg,
    /// Bytes occupied by the outgoing stack argument area, excluding Win64's
    /// mandatory 32-byte shadow space.
    stack_size: u32,
};

/// The host targets whose C ABI we lower for. AArch64 has distinct LLVM carrier
/// attributes on ELF, Mach-O, and Windows, and Apple removes the base AAPCS64
/// even-register rule. X86-64 splits System V vs Windows; wasm's pointer width
/// is reflected in the store's `targetUsize`.
pub const Target = enum {
    /// AAPCS64 on ELF targets.
    aarch64,
    aarch64_macho,
    aarch64_windows,
    x86_64_sysv,
    x86_64_windows,
    /// AAPCS32, VFP (hard-float) variant.
    arm32,
    wasm32,
    /// WebAssembly 1.0 C ABI, with vector arguments scalarized by lane.
    wasm32v1,
    wasm64,
};

/// Select the explicit AArch64 C-ABI variant for an operating system.
pub fn aarch64Target(os: std.Target.Os.Tag) Target {
    return switch (os) {
        .driverkit, .ios, .maccatalyst, .macos, .tvos, .visionos, .watchos => .aarch64_macho,
        .windows => .aarch64_windows,
        .wiiu,
        .@"switch",
        .gba,
        .psx,
        .tios,
        .ashetos,
        .freestanding,
        .other,
        .contiki,
        .fuchsia,
        .hermit,
        .managarm,
        .haiku,
        .hurd,
        .illumos,
        .plan9,
        .rtems,
        .serenity,
        .dragonfly,
        .uefi,
        .linux,
        .freebsd,
        .openbsd,
        .netbsd,
        .@"3ds",
        .ps3,
        .ps4,
        .ps5,
        .psp,
        .vita,
        .emscripten,
        .wasi,
        .amdhsa,
        .amdpal,
        .cuda,
        .mesa3d,
        .nvcl,
        .opencl,
        .opengl,
        .vulkan,
        => .aarch64,
    };
}

fn isAarch64(target: Target) bool {
    return switch (target) {
        .aarch64, .aarch64_macho, .aarch64_windows => true,
        .x86_64_sysv, .x86_64_windows, .arm32, .wasm32, .wasm32v1, .wasm64 => false,
    };
}

/// Lower a hosted call's signature for `target`. `arg_idxs`/`ret_idx` are layout indices;
/// `needs_ops` (from `needsRocOps`) decides the leading `*RocOps`. Allocations for the
/// returned slices come from `arena`.
pub fn lower(
    arena: std.mem.Allocator,
    store: *const Store,
    target: Target,
    arg_idxs: []const Idx,
    ret_idx: Idx,
    needs_ops: bool,
) std.mem.Allocator.Error!LoweredCall {
    const args = try arena.alloc(Placement, arg_idxs.len);
    for (arg_idxs, args) |arg_idx, *placement| {
        placement.* = try placementFor(arena, store, target, arg_idx, .arg);
    }
    const ret = try placementFor(arena, store, target, ret_idx, .ret);

    // Clang's SysV IR ABI changes a register-class aggregate parameter to a
    // byval pointer when the complete aggregate no longer fits in the
    // remaining INTEGER/SSE register pools. Scalar IR parameters stay scalar
    // and LLVM performs their eventual stack placement itself. Apply the
    // aggregate rule here so generated LLVM signatures exactly match C.
    if (target == .x86_64_sysv) {
        var gp_used: u8 = if (ret == .indirect) 1 else 0;
        if (needs_ops) gp_used += 1;
        var sse_used: u8 = 0;
        for (args, arg_idxs) |*placement, arg_idx| {
            switch (placement.*) {
                .none, .indirect => {},
                .registers => |registers| {
                    const counts = pieceCounts(registers.pieces);
                    const fits = gp_used + counts.gp <= sysv_gp_registers and
                        sse_used + counts.sse <= simd_argument_registers;
                    if (fits) {
                        gp_used += counts.gp;
                        sse_used += counts.sse;
                    } else if (isCAbiAggregate(store, arg_idx)) {
                        placement.* = .indirect;
                    } else if (isCAbiI128Scalar(store, arg_idx)) {
                        // Clang uses two i64 parameters while both INTEGER
                        // eightbytes fit, but one atomic i128 parameter when
                        // the scalar must go to the stack.
                        placement.registers.carrier = .integer;
                    }
                },
            }
        }
    }

    return .{
        .leading_ops = needs_ops,
        .ret = ret,
        .args = args,
    };
}

// Argument-register file sizes of each platform C ABI. Classification here and
// the dev backend's argument-register lists both consume these counts; each
// register list comptime-asserts its length against them.

/// System V x86-64 general-purpose argument registers.
pub const sysv_gp_registers: u8 = 6;
/// AAPCS64 general-purpose argument registers.
pub const aarch64_gp_registers: u8 = 8;
/// SSE (System V) and SIMD/FP (AAPCS64) argument registers.
pub const simd_argument_registers: u8 = 8;
/// Windows x64 argument positions, shared between general and SSE registers.
pub const win64_argument_registers: u8 = 4;
/// AAPCS32 core argument registers, r0-r3.
pub const arm32_core_registers: u8 = 4;
/// AAPCS32 VFP argument registers, counted as single-precision s0-s15.
pub const arm32_vfp_s_registers: u8 = 16;
/// The most parameters a wasm function type can declare and still load: the
/// limit the WebAssembly JS API sets for every engine it hosts. Wasm itself has
/// no argument registers, so this is the budget `markRegisterOverflow` spends.
pub const wasm_max_function_params: u32 = 1000;

/// Marks each argument of `lowered` that the target's argument registers
/// cannot hold, for a parameter list that ends with `trailing_pointers`
/// pointer parameters which must themselves travel in registers. Arguments
/// are assigned in order and a marked argument takes no register, so later
/// ones may still fit. An indirect argument's pointer counts as one integer
/// argument.
pub fn markRegisterOverflow(target: Target, lowered: LoweredCall, trailing_pointers: u32, overflow: []bool) void {
    std.debug.assert(overflow.len == lowered.args.len);
    @memset(overflow, false);
    switch (target) {
        .x86_64_windows => {
            // Every argument, and an indirect result's pointer, takes one
            // shared position.
            var used: u32 = @intFromBool(lowered.ret == .indirect) + @intFromBool(lowered.leading_ops);
            const limit = win64_argument_registers -| trailing_pointers;
            for (lowered.args, overflow) |placement, *overflows| {
                if (placement == .none) continue;
                if (used < limit) used += 1 else overflows.* = true;
            }
        },
        .x86_64_sysv, .aarch64, .aarch64_macho, .aarch64_windows => {
            // AAPCS64 passes an indirect result's pointer in x8, outside the
            // argument registers.
            const indirect_ret_gp: u32 = if (target == .x86_64_sysv) @intFromBool(lowered.ret == .indirect) else 0;
            const gp_registers: u32 = if (target == .x86_64_sysv) sysv_gp_registers else aarch64_gp_registers;
            const gp_limit = gp_registers -| trailing_pointers;
            var gp_used: u32 = indirect_ret_gp + @intFromBool(lowered.leading_ops);
            var simd_used: u32 = 0;
            for (lowered.args, overflow) |placement, *overflows| {
                var first_gp = gp_used;
                const counts: PieceCounts = switch (placement) {
                    .none => continue,
                    .indirect => .{ .gp = 1, .sse = 0 },
                    .registers => |registers| counts: {
                        const counts = pieceCounts(registers.pieces);
                        // AAPCS64 starts a 16-byte-aligned value spanning
                        // integer registers at an even register; Apple's
                        // variant drops that rule.
                        const even_start = switch (registers.carrier) {
                            .integer => true,
                            .array => |alignment| alignment == 16,
                            .piecewise, .structure => false,
                            .words => unreachable, // only arm32 classifies a composite as words
                        };
                        if (even_start and counts.gp > 1 and (target == .aarch64 or target == .aarch64_windows)) {
                            first_gp = std.mem.alignForward(u32, gp_used, 2);
                        }
                        break :counts counts;
                    },
                };
                if (first_gp + counts.gp <= gp_limit and simd_used + counts.sse <= simd_argument_registers) {
                    if (counts.gp != 0) gp_used = first_gp + counts.gp;
                    simd_used += counts.sse;
                } else {
                    overflows.* = true;
                }
            }
        },
        .wasm32, .wasm32v1, .wasm64 => {
            var used: u32 = @as(u32, @intFromBool(lowered.ret == .indirect)) + @intFromBool(lowered.leading_ops) + trailing_pointers;
            for (lowered.args, overflow) |placement, *overflows| {
                const count = wasmPlacementParamCount(placement);
                if (count == 0) continue;
                if (used + count <= wasm_max_function_params) used += count else overflows.* = true;
            }
        },
        .arm32 => {
            // The trailing pointers must fit beside an indirect result's
            // pointer: a procedure with a dynamic result has no such pointer.
            std.debug.assert(@as(u32, @intFromBool(lowered.ret == .indirect)) + @intFromBool(lowered.leading_ops) + trailing_pointers <= arm32_core_registers);
            var registers_left: Arm32ArgumentRegisters = .init(lowered, trailing_pointers);
            for (lowered.args, overflow) |placement, *overflows| {
                const registers = switch (placement) {
                    .none => continue,
                    .indirect => unreachable, // arm32.classifyType gives memory only to results; AAPCS32 passes every argument by value
                    .registers => |registers| registers,
                };
                // A composite whose last words AAPCS32 would put on the stack
                // (C.5) needs stack too, so an argument fits whole or not at all.
                overflows.* = switch (registers.pieces[0].class) {
                    .float, .vector => registers_left.takeVfp(registers.pieces),
                    .integer => registers_left.takeCore(@intCast(registers.pieces.len), arm32DoublewordAligned(registers)),
                } == null;
            }
        },
    }
}

/// The wasm parameters one lowered argument takes.
fn wasmPlacementParamCount(placement: Placement) u32 {
    return switch (placement) {
        .none => 0,
        .indirect => 1,
        .registers => |registers| @intCast(registers.pieces.len),
    };
}

/// The parameters the wasm function type of a C-ABI signature declares. A
/// count past `wasm_max_function_params` is a signature no engine loads, and
/// nothing can move its arguments into memory, because the other side of the
/// boundary fixes the signature.
pub fn wasmCAbiParamCount(lowered: LoweredCall) u32 {
    var count: u32 = @as(u32, @intFromBool(lowered.ret == .indirect)) + @intFromBool(lowered.leading_ops);
    for (lowered.args) |placement| count += wasmPlacementParamCount(placement);
    return count;
}

const PieceCounts = struct { gp: u8, sse: u8 };

fn pieceCounts(pieces: []const RegPiece) PieceCounts {
    var counts: PieceCounts = .{ .gp = 0, .sse = 0 };
    for (pieces) |piece| switch (piece.class) {
        .integer => counts.gp += 1,
        .float, .vector => counts.sse += 1,
    };
    return counts;
}

/// Whether the generated C type is an aggregate rather than a transparent
/// scalar/vector leaf. This distinction matters only to the SysV LLVM IR
/// signature when register exhaustion forces a byval parameter.
/// The layout a transparent single-variant union (one without a runtime
/// discriminant) stands for; glue exposes such a union as its payload.
fn unwrapTransparentUnion(store: *const Store, start: Idx) Idx {
    var idx = start;
    while (true) {
        const lay = store.getLayout(idx);
        if (lay.tag != .tag_union) return idx;
        const info = store.getTagUnionInfo(lay);
        if (info.variants.len != 1 or info.data.discriminant_size != 0) return idx;
        idx = info.variants.get(0).payload_layout;
    }
}

fn isCAbiAggregate(store: *const Store, start: Idx) bool {
    const idx = unwrapTransparentUnion(store, start);
    const lay = store.getLayout(idx);
    return switch (lay.tag) {
        .struct_, .closure => true,
        // Glue exposes this layout as a pointer typedef.
        .erased_callable => false,
        // Glue exposes Dec as `struct RocDec { __int128 num; }`, not as a C
        // scalar. SysV therefore changes it to aligned `byval` when its two
        // INTEGER eightbytes do not both fit.
        .scalar => lay.getScalar().tag == .frac and lay.getScalar().getFrac() == .dec,
        // A union with a runtime discriminant is a C struct.
        .tag_union => true,
        .box, .box_of_zst, .list, .list_of_zst, .zst, .hole, .ptr, .dynamic => false,
    };
}

fn isCAbiI128Scalar(store: *const Store, start: Idx) bool {
    const idx = unwrapTransparentUnion(store, start);
    const lay = store.getLayout(idx);
    return switch (lay.tag) {
        .scalar => lay.getScalar().tag == .int and store.layoutSize(lay) == 16,
        // A union with a runtime discriminant is a C struct.
        .tag_union => false,
        .box, .box_of_zst, .list, .list_of_zst, .struct_, .closure, .erased_callable, .zst, .hole, .ptr, .dynamic => false,
    };
}

fn cAbiI128VectorKind(store: *const Store, start: Idx) ?layout.Vector {
    const idx = unwrapTransparentUnion(store, start);
    const lay = store.getLayout(idx);
    return switch (lay.tag) {
        .scalar => if (lay.getScalar().tag == .int and store.layoutSize(lay) == 16)
            if (idx.isSigned()) .i64x2 else .u64x2
        else
            null,
        // A union with a runtime discriminant is a C struct.
        .tag_union => null,
        .box, .box_of_zst, .list, .list_of_zst, .struct_, .closure, .erased_callable, .zst, .hole, .ptr, .dynamic => null,
    };
}

/// Assign the logical C-ABI placements from `lowered` to concrete native
/// argument registers and stack slots. This is used by consumers that marshal
/// physical calls themselves (the dev backend and interpreter trampoline).
/// LLVM and wasm consume `LoweredCall` directly because their own backends
/// perform the final physical assignment.
pub fn assignPhysicalArgs(
    arena: std.mem.Allocator,
    store: *const Store,
    target: Target,
    lowered: LoweredCall,
    arg_idxs: []const Idx,
) std.mem.Allocator.Error!PhysicalCall {
    std.debug.assert(lowered.args.len == arg_idxs.len);
    switch (target) {
        .arm32 => return assignPhysicalArgsArm32(arena, store, lowered, arg_idxs),
        .x86_64_sysv, .x86_64_windows, .aarch64, .aarch64_macho, .aarch64_windows => {},
        .wasm32, .wasm32v1, .wasm64 => unreachable, // wasm backends assign their own arguments from LoweredCall
    }

    const args = try arena.alloc(PhysicalArg, lowered.args.len);
    var gp_used: u32 = 0;
    var sse_used: u32 = 0;
    var win_position: u32 = 0;
    var stack_size: u32 = 0;

    if (lowered.ret == .indirect) switch (target) {
        .x86_64_sysv, .x86_64_windows => {
            gp_used = 1;
            win_position = 1;
        },
        .aarch64, .aarch64_macho, .aarch64_windows => {}, // AAPCS64 uses the dedicated x8 indirect-result register.
        .arm32, .wasm32, .wasm32v1, .wasm64 => unreachable, // the switch at the top returned for these targets
    };
    if (lowered.leading_ops) switch (target) {
        .x86_64_windows => {
            gp_used += 1;
            win_position += 1;
        },
        .x86_64_sysv, .aarch64, .aarch64_macho, .aarch64_windows => gp_used += 1,
        .arm32, .wasm32, .wasm32v1, .wasm64 => unreachable, // the switch at the top returned for these targets
    };

    for (lowered.args, arg_idxs, args) |placement, arg_idx, *assigned| {
        const size_align = store.layoutSizeAlign(store.getLayout(arg_idx));
        const natural_alignment: u8 = @intCast(@min(@as(u32, 16), @max(@as(u32, 1), size_align.alignment.toByteUnits())));
        const value_alignment: u8 = if (target == .aarch64_macho) natural_alignment else @max(8, natural_alignment);
        const stack_slot_alignment: u8 = if (target == .aarch64_macho) 1 else 8;

        switch (placement) {
            .none => assigned.* = .none,
            .indirect => switch (target) {
                .x86_64_sysv => assigned.* = .{ .stack_value = assignStackValue(
                    &stack_size,
                    size_align.size,
                    value_alignment,
                    stack_slot_alignment,
                ) },
                .aarch64, .aarch64_macho, .aarch64_windows => {
                    if (gp_used < aarch64_gp_registers) {
                        assigned.* = .{ .indirect = .{ .register = @intCast(gp_used) } };
                        gp_used += 1;
                    } else {
                        assigned.* = .{ .indirect = .{ .stack = assignStackPointer(&stack_size) } };
                    }
                },
                .x86_64_windows => {
                    if (win_position < win64_argument_registers) {
                        assigned.* = .{ .indirect = .{ .register = @intCast(win_position) } };
                    } else {
                        assigned.* = .{ .indirect = .{ .stack = assignWinStackSlot(&stack_size, win_position) } };
                    }
                    win_position += 1;
                    gp_used = win_position;
                },
                .arm32, .wasm32, .wasm32v1, .wasm64 => unreachable, // the switch at the top returned for these targets
            },
            .registers => |registers| switch (target) {
                .x86_64_windows => {
                    const pieces = registers.pieces;
                    std.debug.assert(pieces.len == 1);
                    if (win_position < win64_argument_registers) {
                        const regs = try arena.alloc(AssignedRegPiece, 1);
                        regs[0] = .{ .piece = pieces[0], .register_index = @intCast(win_position) };
                        assigned.* = .{ .registers = regs };
                    } else {
                        assigned.* = .{ .stack_value = .{
                            .offset = assignWinStackSlot(&stack_size, win_position),
                            .size = size_align.size,
                            .alignment = 8,
                            .extend = pieces[0].extend,
                        } };
                    }
                    win_position += 1;
                    gp_used = win_position;
                },
                .x86_64_sysv, .aarch64, .aarch64_macho, .aarch64_windows => {
                    const pieces = registers.pieces;
                    const counts = pieceCounts(pieces);
                    const aarch64_target = isAarch64(target);
                    const gp_limit: u32 = if (aarch64_target) aarch64_gp_registers else sysv_gp_registers;
                    // AAPCS64 rule C.8 rounds NGRN to an even register before
                    // allocating a 16-byte-aligned, multi-register argument.
                    // Apple's arm64 ABI explicitly removes that rule.
                    const first_gp = if (aarch64_target and target != .aarch64_macho and counts.gp > 1 and value_alignment == 16)
                        std.mem.alignForward(u32, gp_used, 2)
                    else
                        gp_used;
                    if (first_gp + counts.gp <= gp_limit and sse_used + counts.sse <= simd_argument_registers) {
                        const regs = try arena.alloc(AssignedRegPiece, pieces.len);
                        var next_gp = first_gp;
                        var next_sse = sse_used;
                        for (pieces, regs) |piece, *reg| switch (piece.class) {
                            .integer => {
                                reg.* = .{ .piece = piece, .register_index = @intCast(next_gp) };
                                next_gp += 1;
                            },
                            .float, .vector => {
                                reg.* = .{ .piece = piece, .register_index = @intCast(next_sse) };
                                next_sse += 1;
                            },
                        };
                        gp_used = next_gp;
                        sse_used = next_sse;
                        assigned.* = .{ .registers = regs };
                    } else {
                        // SysV and AAPCS64 allocate every register piece of one
                        // argument atomically. If either register pool cannot
                        // hold the complete argument, no registers are consumed.
                        var overflow = assignStackValue(
                            &stack_size,
                            size_align.size,
                            value_alignment,
                            stack_slot_alignment,
                        );
                        // Apple's packed overflow slot holds exactly the
                        // value's own bytes, so nothing is promoted into it.
                        if (target != .aarch64_macho and pieces.len == 1) overflow.extend = pieces[0].extend;
                        assigned.* = .{ .stack_value = overflow };
                        if (aarch64_target and counts.sse != 0) {
                            // AAPCS64 rule C.5 closes the SIMD register pool once
                            // an HFA cannot be allocated in full.
                            sse_used = simd_argument_registers;
                        }
                        if (aarch64_target and counts.gp != 0) {
                            // AAPCS64 rule C.13 similarly closes the general
                            // register pool when a multiword value cannot fit.
                            gp_used = aarch64_gp_registers;
                        }
                    }
                },
                .arm32, .wasm32, .wasm32v1, .wasm64 => unreachable, // the switch at the top returned for these targets
            },
        }
    }

    return .{
        .args = args,
        .stack_size = std.mem.alignForward(u32, stack_size, 8),
    };
}

/// The AAPCS32 VFP argument registers still free while a call's arguments are
/// assigned in order (IHI0042, section 6.5). An argument these cannot hold
/// leaves them as they were: what it closes depends on whether it then goes on
/// the stack, which only the caller knows.
const Arm32ArgumentRegisters = struct {
    /// The next core register, r0 to r3.
    next_core: u32,
    /// The first core register arguments may not take.
    core_limit: u32,
    /// Bit i set: s(i) is taken.
    vfp_used: u32 = 0,

    /// The registers left once an indirect result's pointer has taken r0,
    /// `*RocOps` the next core register, and `reserved_core` more are set
    /// aside.
    fn init(lowered: LoweredCall, reserved_core: u32) Arm32ArgumentRegisters {
        return .{
            .next_core = @as(u32, @intFromBool(lowered.ret == .indirect)) + @intFromBool(lowered.leading_ops),
            .core_limit = arm32_core_registers -| reserved_core,
        };
    }

    /// Where a core-register argument starts: at an even register when it is
    /// doubleword aligned (C.3).
    fn coreStart(self: Arm32ArgumentRegisters, doubleword: bool) u32 {
        return if (doubleword) std.mem.alignForward(u32, self.next_core, 2) else self.next_core;
    }

    /// Take `words` consecutive core registers (C.4) and return the first.
    fn takeCore(self: *Arm32ArgumentRegisters, words: u32, doubleword: bool) ?u32 {
        const first = self.coreStart(doubleword);
        if (first + words > self.core_limit) return null;
        self.next_core = first + words;
        return first;
    }

    /// Take the lowest free run of VFP registers that holds `pieces`, floats
    /// or vectors of one size, and return its first S register (C.1). The run
    /// may fill a gap an earlier argument's alignment left.
    fn takeVfp(self: *Arm32ArgumentRegisters, pieces: []const RegPiece) ?u32 {
        const slots: u32 = pieces[0].size / 4;
        const total = slots * @as(u32, @intCast(pieces.len));
        const run = (@as(u32, 1) << @intCast(total)) - 1;
        var first: u32 = 0;
        while (first + total <= arm32_vfp_s_registers) : (first += slots) {
            if (self.vfp_used & (run << @intCast(first)) != 0) continue;
            self.vfp_used |= run << @intCast(first);
            return first;
        }
        return null;
    }
};

/// Whether AAPCS32 aligns a core-register argument to eight bytes, by the
/// carrier `arm32RegistersPlacement` gave it.
fn arm32DoublewordAligned(registers: RegisterPlacement) bool {
    return switch (registers.carrier) {
        .integer => true, // a 64-bit integer
        .words => |width| width == 8,
        .piecewise => false, // one word
        .array, .structure => unreachable, // arm32 gives core-register arguments no such carrier
    };
}

/// AAPCS32 VFP argument assignment (IHI0042, section 6.5):
/// - core registers r0-r3, where a doubleword-aligned value starts at an even
///   register (C.3) and a composite may be split between the last core
///   registers and the stack while nothing is on the stack yet (C.5);
/// - VFP registers s0-s15 for floats, float aggregates and vectors, with
///   back-filling, where a value that cannot be allocated closes them (C.2);
/// - four-byte stack slots, eight-aligned for a doubleword-aligned value.
fn assignPhysicalArgsArm32(
    arena: std.mem.Allocator,
    store: *const Store,
    lowered: LoweredCall,
    arg_idxs: []const Idx,
) std.mem.Allocator.Error!PhysicalCall {
    const args = try arena.alloc(PhysicalArg, lowered.args.len);
    var registers_left: Arm32ArgumentRegisters = .init(lowered, 0);
    var stack_size: u32 = 0;

    for (lowered.args, arg_idxs, args) |placement, arg_idx, *assigned| {
        const size_align = store.layoutSizeAlign(store.getLayout(arg_idx));
        const doubleword = size_align.alignment.toByteUnits() >= 8;
        const value_alignment: u8 = if (doubleword) 8 else 4;
        const pieces = switch (placement) {
            .none => {
                assigned.* = .none;
                continue;
            },
            .indirect => unreachable, // arm32.classifyType gives memory only to results; AAPCS32 passes every argument by value
            .registers => |registers| registers,
        }.pieces;

        switch (pieces[0].class) {
            .float, .vector => {
                // A VFP candidate: every piece is one float or vector of one size.
                const slots: u32 = pieces[0].size / 4;
                if (registers_left.takeVfp(pieces)) |first| {
                    const regs = try arena.alloc(AssignedRegPiece, pieces.len);
                    for (pieces, regs, 0..) |piece, *reg, i| {
                        reg.* = .{ .piece = piece, .register_index = @intCast(first + slots * @as(u32, @intCast(i))) };
                    }
                    assigned.* = .{ .registers = regs };
                } else {
                    // C.2: a candidate that cannot be allocated closes the
                    // VFP registers and goes on the stack.
                    registers_left.vfp_used = (@as(u32, 1) << arm32_vfp_s_registers) - 1;
                    assigned.* = .{ .stack_value = assignStackValue(&stack_size, size_align.size, value_alignment, 4) };
                }
            },
            .integer => {
                const words: u32 = @intCast(pieces.len);
                if (registers_left.takeCore(words, doubleword)) |first| {
                    const regs = try arena.alloc(AssignedRegPiece, pieces.len);
                    for (pieces, regs, 0..) |piece, *reg, i| reg.* = .{ .piece = piece, .register_index = @intCast(first + i) };
                    assigned.* = .{ .registers = regs };
                    continue;
                }
                // C.5: while the stack is empty, the first words fill the
                // last core registers and the rest starts the stack
                // argument area. A 64-bit integer never gets here with a
                // register left: C.3 starts it at r0, r2 or r4, and at r0
                // or r2 it fits.
                const first = registers_left.coreStart(doubleword);
                if (first < arm32_core_registers and stack_size == 0) {
                    const in_registers = arm32_core_registers - first;
                    const regs = try arena.alloc(AssignedRegPiece, in_registers);
                    for (pieces[0..in_registers], regs, 0..) |piece, *reg, i| reg.* = .{ .piece = piece, .register_index = @intCast(first + i) };
                    const value_offset: u32 = in_registers * 4;
                    const rest: u32 = size_align.size - value_offset;
                    stack_size = std.mem.alignForward(u32, rest, 4);
                    registers_left.next_core = arm32_core_registers;
                    assigned.* = .{ .split = .{
                        .registers = regs,
                        .stack = .{ .offset = 0, .size = rest, .alignment = 4 },
                        .value_offset = value_offset,
                    } };
                    continue;
                }
                // C.6-C.8: the value goes on the stack and the core registers close.
                registers_left.next_core = arm32_core_registers;
                var overflow = assignStackValue(&stack_size, size_align.size, value_alignment, 4);
                if (pieces.len == 1) overflow.extend = pieces[0].extend;
                assigned.* = .{ .stack_value = overflow };
            },
        }
    }

    return .{
        .args = args,
        .stack_size = std.mem.alignForward(u32, stack_size, 8),
    };
}

fn assignStackValue(stack_size: *u32, size: u32, alignment: u8, slot_alignment: u8) StackValue {
    stack_size.* = std.mem.alignForward(u32, stack_size.*, alignment);
    const offset = stack_size.*;
    stack_size.* += std.mem.alignForward(u32, size, slot_alignment);
    return .{ .offset = offset, .size = size, .alignment = alignment };
}

fn assignStackPointer(stack_size: *u32) u32 {
    const offset = std.mem.alignForward(u32, stack_size.*, 8);
    stack_size.* = offset + 8;
    return offset;
}

fn assignWinStackSlot(stack_size: *u32, position: u32) u32 {
    std.debug.assert(position >= win64_argument_registers);
    const offset: u32 = (position - win64_argument_registers) * 8;
    stack_size.* = @max(stack_size.*, offset + 8);
    return offset;
}

const Context = enum { arg, ret };

fn placementFor(
    arena: std.mem.Allocator,
    store: *const Store,
    target: Target,
    idx: Idx,
    ctx: Context,
) std.mem.Allocator.Error!Placement {
    const lay = store.getLayout(idx);
    if (store.layoutSize(lay) == 0) return .none;

    const extend = narrowScalarExtension(store, idx);
    return switch (target) {
        .aarch64, .aarch64_macho, .aarch64_windows => placementAarch64(arena, store, target, idx, ctx, extend),
        .x86_64_sysv => placementSysV(arena, store, idx, ctx, extend),
        .x86_64_windows => placementWin64(arena, store, idx, ctx, extend),
        .arm32 => placementArm32(arena, store, idx, ctx, extend),
        .wasm32, .wasm64 => placementWasm(arena, store, idx, ctx, true),
        .wasm32v1 => placementWasm(arena, store, idx, ctx, false),
    };
}

/// The widening a C caller owes `idx`'s value. C integer types narrower than
/// `int` are promoted at the call boundary, so a host compiled from the
/// generated C signature reads the complete register and needs its upper bits
/// to carry the promotion rather than whatever the caller happened to leave
/// there. Aggregates keep C's "unspecified upper bits" rule; glue exposes them
/// as structs, which clang never marks `zeroext`/`signext`.
fn narrowScalarExtension(store: *const Store, start: Idx) RegExtension {
    const idx = unwrapTransparentUnion(store, start);
    const lay = store.getLayout(idx);
    if (store.layoutSize(lay) >= 4) return .none;

    return switch (lay.tag) {
        .scalar => switch (lay.getScalar().tag) {
            .int => switch (lay.getScalar().getInt()) {
                .i8, .i16 => .sign,
                .u8, .u16 => .zero,
                .u32, .i32, .u64, .i64, .u128, .i128 => .none,
            },
            .frac, .vector, .str, .opaque_ptr => .none,
        },
        .tag_union => blk: {
            const info = store.getTagUnionInfo(lay);
            // Glue exposes a payload-free tag union as its unsigned
            // discriminant integer; anything carrying a payload is a struct.
            for (0..info.variants.len) |i| {
                if (store.layoutSize(store.getLayout(info.variants.get(i).payload_layout)) != 0) break :blk .none;
            }
            break :blk .zero;
        },
        .struct_, .closure, .erased_callable, .box, .box_of_zst, .list, .list_of_zst, .zst, .hole, .ptr, .dynamic => .none,
    };
}

fn onePiece(
    arena: std.mem.Allocator,
    class: RegClass,
    offset: u32,
    size: u8,
    extend: RegExtension,
) std.mem.Allocator.Error!Placement {
    const pieces = try arena.alloc(RegPiece, 1);
    pieces[0] = .{ .class = class, .offset = offset, .size = size, .extend = extend };
    return .{ .registers = .{ .pieces = pieces } };
}

/// Split a `size`-byte integer value into 8-byte general-purpose register pieces.
fn integerPieces(
    arena: std.mem.Allocator,
    size: u32,
    carrier: RegisterCarrier,
    extend: RegExtension,
) std.mem.Allocator.Error!Placement {
    const count = (size + 7) / 8;
    // Only a value narrower than one register can owe a promotion, and such a
    // value is always a single piece.
    std.debug.assert(extend == .none or count == 1);
    const pieces = try arena.alloc(RegPiece, count);
    var i: u32 = 0;
    while (i < count) : (i += 1) {
        pieces[i] = .{
            .class = .integer,
            .offset = @intCast(i * 8),
            .size = @intCast(@min(8, size - i * 8)),
            .extend = extend,
        };
    }
    return .{ .registers = .{ .pieces = pieces, .carrier = carrier } };
}

fn placementArm32(
    arena: std.mem.Allocator,
    store: *const Store,
    idx: Idx,
    ctx: Context,
    extend: RegExtension,
) std.mem.Allocator.Error!Placement {
    const size_align = store.layoutSizeAlign(store.getLayout(idx));
    const size = size_align.size;
    switch (try arm32.classifyType(arena, store, idx, if (ctx == .arg) .arg else .ret)) {
        .memory => return .indirect,
        .words => |words| {
            const pieces = try arena.alloc(RegPiece, words.count);
            for (pieces, 0..) |*piece, i| {
                const offset: u32 = @intCast(i * 4);
                piece.* = .{
                    .class = .integer,
                    .offset = offset,
                    .size = @intCast(@min(4, size - offset)),
                    .extend = if (words.count == 1) extend else .none,
                };
            }
            // A 64-bit integer is one atomic carrier (C.3). A composite of
            // more than one word is an array of words that C.5 may split,
            // 8 bytes wide when the composite needs 8-byte alignment.
            const carrier: RegisterCarrier = if (words.count == 1)
                .piecewise
            else if (words.fundamental)
                .integer
            else
                .{ .words = if (size_align.alignment.toByteUnits() >= 8) 8 else 4 };
            return .{ .registers = .{ .pieces = pieces, .carrier = carrier } };
        },
        .float_array => |float_array| {
            const elem_bytes: u8 = @intCast(float_array.elem_bits / 8);
            const pieces = try arena.alloc(RegPiece, float_array.count);
            for (pieces, 0..) |*piece, i| {
                piece.* = .{ .class = .float, .offset = @as(u32, @intCast(i)) * elem_bytes, .size = elem_bytes };
            }
            return .{ .registers = .{ .pieces = pieces, .carrier = if (float_array.count == 1) .piecewise else .structure } };
        },
        .vector => |kind| {
            const pieces = try arena.alloc(RegPiece, 1);
            pieces[0] = .{ .class = .vector, .offset = 0, .size = 16, .vector_kind = kind };
            return .{ .registers = .{ .pieces = pieces } };
        },
    }
}

fn placementAarch64(
    arena: std.mem.Allocator,
    store: *const Store,
    target: Target,
    idx: Idx,
    ctx: Context,
    extend: RegExtension,
) std.mem.Allocator.Error!Placement {
    // A transparent single-variant union passes exactly as its payload.
    const payload_idx = unwrapTransparentUnion(store, idx);
    const lay = store.getLayout(payload_idx);
    const size = store.layoutSize(lay);
    switch (try aarch64.classifyType(arena, store, payload_idx)) {
        .memory => return .indirect,
        .integer => return onePiece(arena, .integer, 0, @intCast(size), extend),
        .double_integer => return integerPieces(arena, size, .{ .array = null }, .none),
        .float_array => |fa| {
            const elem_bytes: u8 = @intCast(fa.elem_bits / 8);
            const pieces = try arena.alloc(RegPiece, fa.count);
            var i: u8 = 0;
            while (i < fa.count) : (i += 1) {
                pieces[i] = .{ .class = .float, .offset = @as(u32, i) * elem_bytes, .size = elem_bytes };
            }
            return .{ .registers = .{
                .pieces = pieces,
                .carrier = if (ctx == .arg)
                    .{ .array = if (target == .aarch64) @max(elem_bytes, 8) else null }
                else
                    .structure,
            } };
        },
        .vector => |kind| {
            // A transparent single-vector aggregate travels exactly like the
            // vector itself, but keeps clang's aggregate carrier: a one-element
            // array argument (with the ELF alignstack attribute) and a
            // struct-valued return.
            const pieces = try arena.alloc(RegPiece, 1);
            pieces[0] = .{ .class = .vector, .offset = 0, .size = 16, .vector_kind = kind };
            return .{ .registers = .{
                .pieces = pieces,
                .carrier = if (ctx == .arg)
                    .{ .array = if (target == .aarch64) 16 else null }
                else
                    .structure,
            } };
        },
        .byval => switch (lay.tag) {
            .scalar => {
                const scalar = lay.getScalar();
                if (scalar.tag == .frac) {
                    return switch (scalar.getFrac()) {
                        .f32 => onePiece(arena, .float, 0, 4, .none),
                        .f64 => onePiece(arena, .float, 0, 8, .none),
                        .dec => integerPieces(arena, size, .integer, .none),
                    };
                }
                if (scalar.tag == .vector) {
                    const pieces = try arena.alloc(RegPiece, 1);
                    pieces[0] = .{ .class = .vector, .offset = 0, .size = 16, .vector_kind = scalar.getVector() };
                    return .{ .registers = .{ .pieces = pieces } };
                }
                return integerPieces(arena, size, if (size == 16) .integer else .piecewise, extend);
            },
            .box, .box_of_zst, .ptr, .dynamic => return integerPieces(arena, size, .piecewise, .none),
            .list, .list_of_zst, .struct_, .tag_union, .closure, .erased_callable, .zst, .hole => unreachable, // aarch64.classifyType returns byval only for scalar and pointer-like layouts
        },
    }
}

fn placementSysV(
    arena: std.mem.Allocator,
    store: *const Store,
    idx: Idx,
    ctx: Context,
    extend: RegExtension,
) std.mem.Allocator.Error!Placement {
    const size = store.layoutSize(store.getLayout(idx));
    const classes = try x86_64.classifySystemV(arena, store, idx, if (ctx == .ret) .ret else .arg);
    if (classes[0] == .memory) return .indirect;

    var pieces = std.ArrayList(RegPiece).empty;
    var i: usize = 0;
    while (i < classes.len) : (i += 1) {
        if (classes[i] == .none) break;
        const offset: u32 = @intCast(i * 8);
        const piece_size: u8 = @intCast(@min(@as(u32, 8), size - offset));
        switch (classes[i]) {
            .integer => try pieces.append(arena, .{
                .class = .integer,
                .offset = offset,
                .size = piece_size,
                .extend = if (offset == 0) extend else .none,
            }),
            .sse, .float, .float_combine => {
                if (i + 1 < classes.len and classes[i + 1] == .sseup) {
                    try pieces.append(arena, .{
                        .class = .vector,
                        .offset = offset,
                        .size = @intCast(@min(@as(u32, 16), size - offset)),
                        .vector_kind = try findVectorKind(arena, store, idx) orelse
                            base.invariant("layout ABI invariant violated: System V SSE+SSEUP eightbytes have no vector member", .{}),
                    });
                    i += 1;
                } else {
                    try pieces.append(arena, .{ .class = .float, .offset = offset, .size = piece_size });
                }
            },
            // x87/win_i128 do not occur for Roc types under System V; a bare
            // SSEUP is invalid after the classifier's cleanup.
            .sseup, .x87, .x87up, .none, .memory, .win_i128 => return .indirect,
        }
    }
    return .{ .registers = .{
        .pieces = try pieces.toOwnedSlice(arena),
    } };
}

fn placementWin64(
    arena: std.mem.Allocator,
    store: *const Store,
    idx: Idx,
    ctx: Context,
    extend: RegExtension,
) std.mem.Allocator.Error!Placement {
    const size = store.layoutSize(store.getLayout(idx));
    switch (x86_64.classifyWindows(store, idx)) {
        .memory, .sseup, .x87, .x87up, .none, .float, .float_combine => return .indirect,
        .integer => return onePiece(arena, .integer, 0, @intCast(size), extend),
        .sse => return onePiece(arena, .float, 0, @intCast(@min(@as(u32, 16), size)), .none),
        // Win64 passes a scalar 128-bit integer in memory but returns it in
        // XMM0 as <2 x i64>. Generated RocDec is a C aggregate instead, so it
        // is indirect in both directions.
        .win_i128 => if (ctx == .ret and !isCAbiAggregate(store, idx)) {
            if (try findVectorKind(arena, store, idx)) |kind| {
                const pieces = try arena.alloc(RegPiece, 1);
                pieces[0] = .{ .class = .vector, .offset = 0, .size = 16, .vector_kind = kind };
                return .{ .registers = .{ .pieces = pieces } };
            }
            const pieces = try arena.alloc(RegPiece, 1);
            pieces[0] = .{
                .class = .vector,
                .offset = 0,
                .size = 16,
                .vector_kind = cAbiI128VectorKind(store, idx) orelse unreachable, // win_i128 that is no C aggregate and holds no vector is a 16-byte int scalar
            };
            return .{ .registers = .{ .pieces = pieces } };
        } else return .indirect,
    }
}

fn placementWasm(arena: std.mem.Allocator, store: *const Store, idx: Idx, ctx: Context, simd_enabled: bool) std.mem.Allocator.Error!Placement {
    switch (wasm.classifyType(store, idx)) {
        .indirect => return .indirect,
        .direct => |direct_idx| {
            const size = store.layoutSize(store.getLayout(direct_idx));
            const dlay = store.getLayout(direct_idx);
            const is_float = dlay.tag == .scalar and dlay.getScalar().tag == .frac and dlay.getScalar().getFrac() != .dec;
            const is_vector = dlay.tag == .scalar and dlay.getScalar().tag == .vector;
            const class: RegClass = if (is_vector) .vector else if (is_float) .float else .integer;
            if (wasm.lowerAsDoubleI64(store, direct_idx)) {
                // A value wider than 64 bits is passed as two i64s and, since
                // a wasm C function returns at most one value, returned
                // through a result pointer.
                if (ctx == .ret) return .indirect;
                return integerPieces(arena, size, .piecewise, .none);
            }
            if (is_vector and !simd_enabled) {
                // LLVM's wasm MVP legalization passes each vector lane as a
                // scalar argument and writes vector returns through an sret pointer.
                if (ctx == .ret) return .indirect;
                const kind = dlay.getScalar().getVector();
                const width = kind.laneBits() / 8;
                const pieces = try arena.alloc(RegPiece, kind.laneCount());
                for (pieces, 0..) |*piece, lane| {
                    piece.* = .{ .class = .integer, .offset = @intCast(lane * width), .size = width };
                }
                return .{ .registers = .{ .pieces = pieces } };
            }
            if (is_vector) {
                const pieces = try arena.alloc(RegPiece, 1);
                pieces[0] = .{ .class = .vector, .offset = 0, .size = @intCast(size), .vector_kind = dlay.getScalar().getVector() };
                return .{ .registers = .{ .pieces = pieces } };
            }
            // Wasm classification unwraps transparent aggregates, so the
            // promotion follows the type actually passed.
            return onePiece(arena, class, 0, @intCast(size), narrowScalarExtension(store, direct_idx));
        },
    }
}

/// The first vector member of `idx` in field order, looking through
/// closures and transparent unions. Members are visited on an explicit
/// stack, so aggregate nesting never becomes native call depth.
fn findVectorKind(arena: std.mem.Allocator, store: *const Store, idx: Idx) std.mem.Allocator.Error!?layout.Vector {
    // Aggregates classify in a few members, so the worklist starts on the stack.
    var pending_buffer: [256]u8 align(@alignOf(usize)) = undefined;
    var pending_state = std.heap.BufferFirstAllocator.init(&pending_buffer, arena);
    const pending_allocator = pending_state.allocator();
    var pending: std.ArrayList(Idx) = .empty;
    defer pending.deinit(pending_allocator);
    try pending.append(pending_allocator, idx);
    while (pending.pop()) |current| {
        const lay = store.getLayout(current);
        switch (lay.tag) {
            .scalar => if (lay.getScalar().tag == .vector) return lay.getScalar().getVector(),
            .struct_ => {
                const struct_idx = lay.getStruct().idx;
                const count = store.getStructData(struct_idx).fields.count;
                var i = count;
                // Pushed last to first, so the first field is searched next.
                while (i > 0) {
                    i -= 1;
                    if (store.getStructFieldIsPadding(struct_idx, i)) continue;
                    try pending.append(pending_allocator, store.getStructFieldLayout(struct_idx, i));
                }
            },
            .closure => try pending.append(pending_allocator, lay.getClosure().captures_layout_idx),
            .tag_union => {
                const info = store.getTagUnionInfo(lay);
                if (info.variants.len == 1 and info.data.discriminant_size == 0) {
                    try pending.append(pending_allocator, info.variants.get(0).payload_layout);
                }
            },
            .box, .box_of_zst, .list, .list_of_zst, .erased_callable, .zst, .hole, .ptr, .dynamic => {},
        }
    }
    return null;
}

const testing = std.testing;

fn testStruct(store: *Store, field_idxs: []const Idx) std.mem.Allocator.Error!Idx {
    var fields: [16]layout.StructField = undefined;
    for (field_idxs, 0..) |field_idx, i| {
        fields[i] = .{ .index = @intCast(i), .layout = field_idx };
    }
    return store.putStructFields(fields[0..field_idxs.len]);
}

fn expectRegisters(expected: []const RegPiece, actual: Placement) error{ TestUnexpectedResult, TestExpectedEqual }!void {
    try testing.expect(actual == .registers);
    try testing.expectEqualSlices(RegPiece, expected, actual.registers.pieces);
}

test "AArch64 ABI target preserves operating-system variants" {
    try testing.expectEqual(Target.aarch64, aarch64Target(.linux));
    try testing.expectEqual(Target.aarch64_macho, aarch64Target(.macos));
    try testing.expectEqual(Target.aarch64_macho, aarch64Target(.ios));
    try testing.expectEqual(Target.aarch64_windows, aarch64Target(.windows));
}

test "lower aarch64: random_plant(i32) -> Plant is all registers, no ops" {
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();
    var arena_state = collections.SingleThreadArena.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    const plant = try testStruct(&store, &.{ .i32, .u32 });
    const call = try lower(arena, &store, .aarch64, &.{.i32}, plant, false);

    try testing.expect(!call.leading_ops);
    // i32 arg -> one integer register, 4 bytes.
    try testing.expectEqual(@as(usize, 1), call.args.len);
    try expectRegisters(&.{.{ .class = .integer, .offset = 0, .size = 4 }}, call.args[0]);
    // Plant return -> one integer register, 8 bytes.
    try expectRegisters(&.{.{ .class = .integer, .offset = 0, .size = 8 }}, call.ret);
}

test "lower aarch64: HFA and large aggregates" {
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();
    var arena_state = collections.SingleThreadArena.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    // { f64, f64 } -> two float registers.
    const two_f64 = try testStruct(&store, &.{ .f64, .f64 });
    const c1 = try lower(arena, &store, .aarch64, &.{}, two_f64, false);
    try expectRegisters(&.{
        .{ .class = .float, .offset = 0, .size = 8 },
        .{ .class = .float, .offset = 8, .size = 8 },
    }, c1.ret);

    // RocStr arg -> indirect (24 bytes); needs ops since Str is heap.
    const c2 = try lower(arena, &store, .aarch64, &.{.str}, .i32, true);
    try testing.expect(c2.leading_ops);
    try testing.expectEqual(Placement.indirect, c2.args[0]);
}

test "lower aarch64: pointer-shaped byval layouts use integer registers" {
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();
    var arena_state = collections.SingleThreadArena.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    // Idx 32 has the bit pattern that makes a box/ptr layout's raw data
    // decode as ScalarTag.frac with invalid precision if treated as scalar.
    const target_elem_idx_int: u32 = 32;
    var elem_idx_opt: ?Idx = null;
    var i: u32 = 0;
    while (store.layouts.len() <= target_elem_idx_int) : (i += 1) {
        const idx = try store.insertLayout(layout.Layout.list(@fromBackingInt(@intCast(i))));
        if (@backingInt(idx) == target_elem_idx_int) elem_idx_opt = idx;
    }
    const elem_idx = elem_idx_opt.?;

    const box_idx = try store.insertLayout(layout.Layout.box(elem_idx));
    const ptr_idx = try store.insertLayout(layout.Layout.ptr(elem_idx));
    const call = try lower(arena, &store, .aarch64, &.{ box_idx, ptr_idx }, box_idx, false);

    try expectRegisters(&.{.{ .class = .integer, .offset = 0, .size = 8 }}, call.args[0]);
    try expectRegisters(&.{.{ .class = .integer, .offset = 0, .size = 8 }}, call.args[1]);
    try expectRegisters(&.{.{ .class = .integer, .offset = 0, .size = 8 }}, call.ret);
}

test "lower x86_64 sysv: Plant in one int eightbyte, mixed struct splits" {
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();
    var arena_state = collections.SingleThreadArena.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    const plant = try testStruct(&store, &.{ .i32, .u32 });
    const c1 = try lower(arena, &store, .x86_64_sysv, &.{.i32}, plant, false);
    try expectRegisters(&.{.{ .class = .integer, .offset = 0, .size = 8 }}, c1.ret);

    const mixed = try testStruct(&store, &.{ .i64, .f64 });
    const c2 = try lower(arena, &store, .x86_64_sysv, &.{}, mixed, false);
    try expectRegisters(&.{
        .{ .class = .integer, .offset = 0, .size = 8 },
        .{ .class = .float, .offset = 8, .size = 8 },
    }, c2.ret);
}

test "lower native vectors preserve a single vector register piece" {
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();
    var arena_state = collections.SingleThreadArena.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    const sysv = try lower(arena, &store, .x86_64_sysv, &.{.u8x16}, .i32x4, false);
    try expectRegisters(&.{.{ .class = .vector, .offset = 0, .size = 16, .vector_kind = .u8x16 }}, sysv.args[0]);
    try expectRegisters(&.{.{ .class = .vector, .offset = 0, .size = 16, .vector_kind = .i32x4 }}, sysv.ret);

    const aarch = try lower(arena, &store, .aarch64, &.{.u16x8}, .u64x2, false);
    try expectRegisters(&.{.{ .class = .vector, .offset = 0, .size = 16, .vector_kind = .u16x8 }}, aarch.args[0]);
    try expectRegisters(&.{.{ .class = .vector, .offset = 0, .size = 16, .vector_kind = .u64x2 }}, aarch.ret);

    const wasm_call = try lower(arena, &store, .wasm32, &.{.i8x16}, .i64x2, false);
    try expectRegisters(&.{.{ .class = .vector, .offset = 0, .size = 16, .vector_kind = .i8x16 }}, wasm_call.args[0]);
    try expectRegisters(&.{.{ .class = .vector, .offset = 0, .size = 16, .vector_kind = .i64x2 }}, wasm_call.ret);

    const win = try lower(arena, &store, .x86_64_windows, &.{.u32x4}, .u32x4, false);
    try testing.expectEqual(Placement.indirect, win.args[0]);
    try expectRegisters(&.{.{ .class = .vector, .offset = 0, .size = 16, .vector_kind = .u32x4 }}, win.ret);
}

test "lower aarch64 vector aggregates" {
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();
    var arena_state = collections.SingleThreadArena.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    // A transparent single-vector aggregate is one Q-register value.
    const wrapper = try testStruct(&store, &.{.u8x16});
    const single = try lower(arena, &store, .aarch64, &.{wrapper}, wrapper, false);
    const expected = [_]RegPiece{
        .{ .class = .vector, .offset = 0, .size = 16, .vector_kind = .u8x16 },
    };
    try expectRegisters(&expected, single.args[0]);
    try expectRegisters(&expected, single.ret);

    // Aggregates with two or more vector members are memory-class in both
    // directions at the host boundary.
    const multi = try testStruct(&store, &.{ .u8x16, .u8x16, .u8x16 });
    const call = try lower(arena, &store, .aarch64, &.{multi}, multi, false);
    try testing.expectEqual(Placement.indirect, call.args[0]);
    try testing.expectEqual(Placement.indirect, call.ret);
}

test "lower transparent tag payloads with their C ABI leaf class" {
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();
    var arena_state = collections.SingleThreadArena.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    const vector_tag = try store.putTagUnion(&.{.i16x8});
    const float_tag = try store.putTagUnion(&.{.f64});

    const aarch = try lower(arena, &store, .aarch64, &.{ vector_tag, float_tag }, vector_tag, false);
    try expectRegisters(&.{.{ .class = .vector, .offset = 0, .size = 16, .vector_kind = .i16x8 }}, aarch.args[0]);
    try expectRegisters(&.{.{ .class = .float, .offset = 0, .size = 8 }}, aarch.args[1]);
    try expectRegisters(&.{.{ .class = .vector, .offset = 0, .size = 16, .vector_kind = .i16x8 }}, aarch.ret);

    const win = try lower(arena, &store, .x86_64_windows, &.{ vector_tag, float_tag }, vector_tag, false);
    try testing.expectEqual(Placement.indirect, win.args[0]);
    try expectRegisters(&.{.{ .class = .float, .offset = 0, .size = 8 }}, win.args[1]);
    try expectRegisters(&.{.{ .class = .vector, .offset = 0, .size = 16, .vector_kind = .i16x8 }}, win.ret);

    const sysv = try lower(arena, &store, .x86_64_sysv, &.{vector_tag}, vector_tag, false);
    try expectRegisters(&.{.{ .class = .vector, .offset = 0, .size = 16, .vector_kind = .i16x8 }}, sysv.args[0]);
    try expectRegisters(&.{.{ .class = .vector, .offset = 0, .size = 16, .vector_kind = .i16x8 }}, sysv.ret);
}

test "lower win64: 16-byte struct is indirect, Plant is one register" {
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();
    var arena_state = collections.SingleThreadArena.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    const plant = try testStruct(&store, &.{ .i32, .u32 });
    const c1 = try lower(arena, &store, .x86_64_windows, &.{}, plant, false);
    try expectRegisters(&.{.{ .class = .integer, .offset = 0, .size = 8 }}, c1.ret);

    const two_words = try testStruct(&store, &.{ .i64, .i64 });
    const c2 = try lower(arena, &store, .x86_64_windows, &.{two_words}, .i32, false);
    try testing.expectEqual(Placement.indirect, c2.args[0]);

    const scalar_i128 = try lower(arena, &store, .x86_64_windows, &.{.i128}, .i128, false);
    try testing.expectEqual(Placement.indirect, scalar_i128.args[0]);
    try expectRegisters(&.{.{
        .class = .vector,
        .offset = 0,
        .size = 16,
        .vector_kind = .i64x2,
    }}, scalar_i128.ret);

    const dec = try lower(arena, &store, .x86_64_windows, &.{.dec}, .dec, false);
    try testing.expectEqual(Placement.indirect, dec.args[0]);
    try testing.expectEqual(Placement.indirect, dec.ret);
}

test "lower wasm32: a value wider than 64 bits is passed as two i64s and returned indirectly" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();
    var arena_state = collections.SingleThreadArena.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    for ([_]Target{ .wasm32, .wasm32v1 }) |target| {
        for ([_]Idx{ .i128, .u128, .dec }) |wide| {
            const call = try lower(arena, &store, target, &.{wide}, wide, false);
            try testing.expectEqual(Placement.indirect, call.ret);
            try expectRegisters(&.{ .{ .class = .integer, .offset = 0, .size = 8 }, .{ .class = .integer, .offset = 8, .size = 8 } }, call.args[0]);
        }
    }
}

test "lower wasm32: single-variant tag union returns payload register" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();
    var arena_state = collections.SingleThreadArena.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    const box_idx = try store.insertLayout(layout.Layout.box(.u64));
    const wrapped_u64 = try store.putTagUnion(&.{.u64});
    const call = try lower(arena, &store, .wasm32, &.{ box_idx, box_idx }, wrapped_u64, false);

    try expectRegisters(&.{.{ .class = .integer, .offset = 0, .size = 8 }}, call.ret);
    try expectRegisters(&.{.{ .class = .integer, .offset = 0, .size = 4 }}, call.args[0]);
    try expectRegisters(&.{.{ .class = .integer, .offset = 0, .size = 4 }}, call.args[1]);
}

test "physical sysv allocation spills whole aggregates and aligns vectors" {
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();
    var arena_state = collections.SingleThreadArena.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    const pair = try testStruct(&store, &.{ .i64, .i64 });
    const arg_idxs = [_]Idx{
        .i64, .i64, .i64, .i64,   .i64, pair,
        .f64, .f64, .f64, .f64,   .f64, .f64,
        .f64, .f64, .i32, .u8x16,
    };
    const lowered = try lower(arena, &store, .x86_64_sysv, &arg_idxs, .i32, false);

    // Only one GP register remains at `pair`, so the complete two-eightbyte
    // aggregate becomes byval in the LLVM signature.
    try testing.expectEqual(Placement.indirect, lowered.args[5]);

    const physical = try assignPhysicalArgs(arena, &store, .x86_64_sysv, lowered, &arg_idxs);
    try testing.expect(physical.args[5] == .stack_value);
    try testing.expectEqual(@as(u32, 0), physical.args[5].stack_value.offset);
    // i32 uses the one GP register left after the aggregate rollback. All
    // eight SSE registers are occupied, so the vector is a 16-aligned stack
    // value following the 16-byte pair.
    try testing.expect(physical.args[14] == .registers);
    try testing.expectEqual(@as(u8, 5), physical.args[14].registers[0].register_index);
    try testing.expect(physical.args[15] == .stack_value);
    try testing.expectEqual(@as(u32, 16), physical.args[15].stack_value.offset);
    try testing.expectEqual(@as(u8, 16), physical.args[15].stack_value.alignment);
}

test "physical win64 allocation uses shared argument positions" {
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();
    var arena_state = collections.SingleThreadArena.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    const args = [_]Idx{ .i64, .f64, .u8x16, .i32 };
    // RocStr return is indirect and therefore occupies Win64 position zero.
    const lowered = try lower(arena, &store, .x86_64_windows, &args, .str, false);
    const physical = try assignPhysicalArgs(arena, &store, .x86_64_windows, lowered, &args);

    try testing.expectEqual(@as(u8, 1), physical.args[0].registers[0].register_index);
    try testing.expectEqual(@as(u8, 2), physical.args[1].registers[0].register_index);
    try testing.expectEqual(PointerLocation{ .register = 3 }, physical.args[2].indirect);
    try testing.expect(physical.args[3] == .stack_value);
    try testing.expectEqual(@as(u32, 0), physical.args[3].stack_value.offset);
    try testing.expectEqual(@as(u32, 8), physical.stack_size);
}

test "physical aarch64 allocation spills complete HFA and integer aggregates" {
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();
    var arena_state = collections.SingleThreadArena.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    const hfa2 = try testStruct(&store, &.{ .f64, .f64 });
    const pair = try testStruct(&store, &.{ .i64, .u64 });
    const args = [_]Idx{
        .f64, .f64,   .f64, .f64, .f64, .f64, .f64,
        hfa2, .i32x4, .i64, .i64, .i64, .i64, .i64,
        .i64, .i64,   pair, .u64,
    };
    const lowered = try lower(arena, &store, .aarch64, &args, .i32, false);
    const physical = try assignPhysicalArgs(arena, &store, .aarch64, lowered, &args);

    try testing.expect(physical.args[7] == .stack_value);
    try testing.expectEqual(@as(u32, 0), physical.args[7].stack_value.offset);
    try testing.expectEqual(@as(u8, 8), physical.args[7].stack_value.alignment);
    // Rule C.5 closes the SIMD pool, so the following direct vector also stacks.
    try testing.expect(physical.args[8] == .stack_value);
    try testing.expectEqual(@as(u32, 16), physical.args[8].stack_value.offset);
    try testing.expectEqual(@as(u8, 16), physical.args[8].stack_value.alignment);

    try testing.expect(physical.args[16] == .stack_value);
    try testing.expectEqual(@as(u32, 32), physical.args[16].stack_value.offset);
    // Rule C.13 closes the GP pool after the pair fails to fit in x7 alone.
    try testing.expect(physical.args[17] == .stack_value);
    try testing.expectEqual(@as(u32, 48), physical.args[17].stack_value.offset);
}

test "physical aarch64 multi-vector aggregate passes a pointer in a GP register" {
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();
    var arena_state = collections.SingleThreadArena.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    const hva2 = try testStruct(&store, &.{ .u8x16, .i16x8 });
    const args = [_]Idx{ hva2, .u8x16 };
    const lowered = try lower(arena, &store, .aarch64, &args, .i32, false);
    try testing.expectEqual(Placement.indirect, lowered.args[0]);

    const physical = try assignPhysicalArgs(arena, &store, .aarch64, lowered, &args);
    try testing.expectEqual(PointerLocation{ .register = 0 }, physical.args[0].indirect);
    // The pointer occupies a GP register, so the direct vector still takes q0.
    try testing.expectEqual(@as(u8, 0), physical.args[1].registers[0].register_index);
}

test "LLVM carriers preserve native multi-register argument identity" {
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();
    var arena_state = collections.SingleThreadArena.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    const pair = try testStruct(&store, &.{ .i64, .i64 });
    const wrapper = try testStruct(&store, &.{.u8x16});
    const hva = try testStruct(&store, &.{ .u8x16, .i16x8 });
    const f32_hfa = try testStruct(&store, &.{ .f32, .f32 });

    const aarch = try lower(arena, &store, .aarch64, &.{ .i128, pair, wrapper, f32_hfa, hva }, wrapper, false);
    try testing.expectEqual(RegisterCarrier.integer, aarch.args[0].registers.carrier);
    try testing.expectEqual(RegisterCarrier{ .array = null }, aarch.args[1].registers.carrier);
    try testing.expectEqual(RegisterCarrier{ .array = 16 }, aarch.args[2].registers.carrier);
    try testing.expectEqual(layout.Vector.u8x16, aarch.args[2].registers.pieces[0].vector_kind.?);
    try testing.expectEqual(RegisterCarrier{ .array = 8 }, aarch.args[3].registers.carrier);
    // A multi-vector aggregate is memory-class in both directions.
    try testing.expectEqual(Placement.indirect, aarch.args[4]);
    // AAPCS64 returns a transparent vector aggregate as one struct-valued LLVM result.
    try testing.expectEqual(RegisterCarrier.structure, aarch.ret.registers.carrier);
    try testing.expectEqual(layout.Vector.u8x16, aarch.ret.registers.pieces[0].vector_kind.?);

    const macho = try lower(arena, &store, .aarch64_macho, &.{ f32_hfa, wrapper }, wrapper, false);
    try testing.expectEqual(RegisterCarrier{ .array = null }, macho.args[0].registers.carrier);
    try testing.expectEqual(RegisterCarrier{ .array = null }, macho.args[1].registers.carrier);

    const windows = try lower(arena, &store, .aarch64_windows, &.{ f32_hfa, wrapper }, wrapper, false);
    try testing.expectEqual(RegisterCarrier{ .array = null }, windows.args[0].registers.carrier);
    try testing.expectEqual(RegisterCarrier{ .array = null }, windows.args[1].registers.carrier);

    const sysv_i128_args = [_]Idx{ .i64, .i64, .i64, .i64, .i64, .i128 };
    const sysv_i128 = try lower(arena, &store, .x86_64_sysv, &sysv_i128_args, .i32, false);
    try testing.expectEqual(RegisterCarrier.integer, sysv_i128.args[5].registers.carrier);

    const sysv_register_i128 = try lower(arena, &store, .x86_64_sysv, &.{.i128}, .i32, false);
    try testing.expectEqual(RegisterCarrier.piecewise, sysv_register_i128.args[0].registers.carrier);

    const wrapped_i128 = try store.putTagUnion(&.{.i128});
    const sysv_wrapped_args = [_]Idx{ .i64, .i64, .i64, .i64, .i64, wrapped_i128 };
    const sysv_wrapped = try lower(arena, &store, .x86_64_sysv, &sysv_wrapped_args, .i32, false);
    try testing.expectEqual(RegisterCarrier.integer, sysv_wrapped.args[5].registers.carrier);

    const sysv_dec_args = [_]Idx{ .i64, .i64, .i64, .i64, .i64, .dec };
    const sysv_dec = try lower(arena, &store, .x86_64_sysv, &sysv_dec_args, .i32, false);
    try testing.expectEqual(Placement.indirect, sysv_dec.args[5]);
}

test "physical aarch64 aligns 16-byte multiword arguments to even GP registers" {
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();
    var arena_state = collections.SingleThreadArena.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    const args = [_]Idx{ .i64, .i128 };
    const lowered = try lower(arena, &store, .aarch64, &args, .i32, false);
    const physical = try assignPhysicalArgs(arena, &store, .aarch64, lowered, &args);

    try testing.expectEqual(@as(u8, 0), physical.args[0].registers[0].register_index);
    try testing.expectEqual(@as(u8, 2), physical.args[1].registers[0].register_index);
    try testing.expectEqual(@as(u8, 3), physical.args[1].registers[1].register_index);

    const macho_lowered = try lower(arena, &store, .aarch64_macho, &args, .i32, false);
    const macho_physical = try assignPhysicalArgs(arena, &store, .aarch64_macho, macho_lowered, &args);
    try testing.expectEqual(@as(u8, 1), macho_physical.args[1].registers[0].register_index);
    try testing.expectEqual(@as(u8, 2), macho_physical.args[1].registers[1].register_index);

    const windows_lowered = try lower(arena, &store, .aarch64_windows, &args, .i32, false);
    const windows_physical = try assignPhysicalArgs(arena, &store, .aarch64_windows, windows_lowered, &args);
    try testing.expectEqual(@as(u8, 2), windows_physical.args[1].registers[0].register_index);
    try testing.expectEqual(@as(u8, 3), windows_physical.args[1].registers[1].register_index);
}

test "physical Apple arm64 stack arguments use compact natural alignment" {
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();
    var arena_state = collections.SingleThreadArena.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    const args = [_]Idx{ .i64, .i64, .i64, .i64, .i64, .i64, .i64, .i64, .u8, .u16, .u32 };
    const macho_lowered = try lower(arena, &store, .aarch64_macho, &args, .i32, false);
    const macho = try assignPhysicalArgs(arena, &store, .aarch64_macho, macho_lowered, &args);
    try testing.expectEqual(@as(u32, 0), macho.args[8].stack_value.offset);
    try testing.expectEqual(@as(u32, 2), macho.args[9].stack_value.offset);
    try testing.expectEqual(@as(u32, 4), macho.args[10].stack_value.offset);
    try testing.expectEqual(@as(u32, 8), macho.stack_size);

    const elf_lowered = try lower(arena, &store, .aarch64, &args, .i32, false);
    const elf = try assignPhysicalArgs(arena, &store, .aarch64, elf_lowered, &args);
    try testing.expectEqual(@as(u32, 0), elf.args[8].stack_value.offset);
    try testing.expectEqual(@as(u32, 8), elf.args[9].stack_value.offset);
    try testing.expectEqual(@as(u32, 16), elf.args[10].stack_value.offset);
    try testing.expectEqual(@as(u32, 24), elf.stack_size);
}

test "physical arm32: a 64-bit integer takes an even pair and closes the core registers (C.3)" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();
    var arena_state = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();
    const args = [_]Idx{ .u8, .u64, .u32 };
    const lowered = try lower(arena, &store, .arm32, &args, .i32, false);
    const physical = try assignPhysicalArgs(arena, &store, .arm32, lowered, &args);
    try testing.expectEqual(@as(u8, 0), physical.args[0].registers[0].register_index);
    try testing.expectEqual(RegExtension.zero, physical.args[0].registers[0].piece.extend);
    // r1 is skipped: the pair is r2:r3.
    try testing.expectEqual(@as(u8, 2), physical.args[1].registers[0].register_index);
    try testing.expectEqual(@as(u8, 3), physical.args[1].registers[1].register_index);
    try testing.expectEqual(@as(u32, 0), physical.args[2].stack_value.offset);
    try testing.expectEqual(@as(u32, 8), physical.stack_size);
}

test "physical arm32: a 64-bit integer that does not fit goes whole to the stack, 8-aligned (C.3)" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();
    var arena_state = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();
    const args = [_]Idx{ .u32, .u32, .u32, .i64, .u32 };
    const lowered = try lower(arena, &store, .arm32, &args, .i32, false);
    const physical = try assignPhysicalArgs(arena, &store, .arm32, lowered, &args);
    try testing.expectEqual(@as(u8, 2), physical.args[2].registers[0].register_index);
    // Only r3 is left, and a fundamental integer is never split.
    try testing.expectEqual(StackValue{ .offset = 0, .size = 8, .alignment = 8 }, physical.args[3].stack_value);
    // r3 stays unused: the core registers closed.
    try testing.expectEqual(@as(u32, 8), physical.args[4].stack_value.offset);
    try testing.expectEqual(@as(u32, 16), physical.stack_size);
}

test "physical arm32: a composite splits between r2-r3 and the stack (C.5)" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();
    var arena_state = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();
    const args = [_]Idx{ .u32, .u32, .str, .u32 };
    const lowered = try lower(arena, &store, .arm32, &args, .i32, false);
    const physical = try assignPhysicalArgs(arena, &store, .arm32, lowered, &args);
    const split = physical.args[2].split;
    try testing.expectEqual(@as(usize, 2), split.registers.len);
    try testing.expectEqual(@as(u8, 2), split.registers[0].register_index);
    try testing.expectEqual(@as(u8, 3), split.registers[1].register_index);
    try testing.expectEqual(@as(u32, 8), split.value_offset);
    try testing.expectEqual(StackValue{ .offset = 0, .size = 4, .alignment = 4 }, split.stack);
    // The next argument follows the split's stack bytes.
    try testing.expectEqual(@as(u32, 4), physical.args[3].stack_value.offset);
}

test "physical arm32: a 2 KiB composite fills r0-r3 and the rest goes on the stack (C.5)" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();
    var arena_state = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    const u64s: [16]Idx = @splat(.u64);
    const row = try testStruct(&store, &u64s);
    const rows: [16]Idx = @splat(row);
    const table = try testStruct(&store, &rows);
    const args = [_]Idx{ table, .u32 };
    const lowered = try lower(arena, &store, .arm32, &args, .i32, false);
    const physical = try assignPhysicalArgs(arena, &store, .arm32, lowered, &args);
    const split = physical.args[0].split;
    try testing.expectEqual(@as(usize, 4), split.registers.len);
    try testing.expectEqual(@as(u32, 16), split.value_offset);
    try testing.expectEqual(StackValue{ .offset = 0, .size = 2032, .alignment = 4 }, split.stack);
    try testing.expectEqual(@as(u32, 2032), physical.args[1].stack_value.offset);
    try testing.expectEqual(@as(u32, 2040), physical.stack_size);
}

test "arm32 words carriers are 8 bytes wide for an 8-aligned composite, else 4" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();
    var arena_state = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();
    // The C forms, from clang for arm-linux-musleabihf:
    //   struct { int32_t a; int64_t b; }  -> [2 x i64]
    //   struct { double a; float b; }     -> [2 x i64]
    //   struct { int32_t a, b, c; }       -> [3 x i32]
    const i32_i64 = try testStruct(&store, &.{ .i32, .i64 });
    const f64_f32 = try testStruct(&store, &.{ .f64, .f32 });
    const triple = try testStruct(&store, &.{ .i32, .i32, .i32 });
    const args = [_]Idx{ i32_i64, f64_f32, triple };
    const lowered = try lower(arena, &store, .arm32, &args, .i32, false);
    try testing.expectEqual(RegisterCarrier{ .words = 8 }, lowered.args[0].registers.carrier);
    try testing.expectEqual(RegisterCarrier{ .words = 8 }, lowered.args[1].registers.carrier);
    try testing.expectEqual(RegisterCarrier{ .words = 4 }, lowered.args[2].registers.carrier);
}

test "physical arm32: Dec starts at an even register and splits (C.3 then C.5)" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();
    var arena_state = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();
    const args = [_]Idx{ .u32, .dec };
    const lowered = try lower(arena, &store, .arm32, &args, .i32, false);
    try testing.expectEqual(@as(usize, 4), lowered.args[1].registers.pieces.len);
    try testing.expectEqual(RegisterCarrier{ .words = 8 }, lowered.args[1].registers.carrier);
    const physical = try assignPhysicalArgs(arena, &store, .arm32, lowered, &args);
    const split = physical.args[1].split;
    try testing.expectEqual(@as(u8, 2), split.registers[0].register_index);
    try testing.expectEqual(@as(u8, 3), split.registers[1].register_index);
    try testing.expectEqual(@as(u32, 8), split.value_offset);
    try testing.expectEqual(@as(u32, 8), split.stack.size);
    try testing.expectEqual(@as(u32, 8), physical.stack_size);
}

test "physical arm32: no split once an argument is on the stack (C.5)" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();
    var arena_state = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();
    const four_f64 = try testStruct(&store, &.{ .f64, .f64, .f64, .f64 });
    // The third HFA finds d0-d7 taken and goes to the stack first.
    const args = [_]Idx{ four_f64, four_f64, four_f64, .u32, .u32, .str, .u32 };
    const lowered = try lower(arena, &store, .arm32, &args, .i32, false);
    const physical = try assignPhysicalArgs(arena, &store, .arm32, lowered, &args);
    try testing.expectEqual(StackValue{ .offset = 0, .size = 32, .alignment = 8 }, physical.args[2].stack_value);
    try testing.expectEqual(@as(u8, 1), physical.args[4].registers[0].register_index);
    // r2-r3 are free, but the stack is not empty: the whole RocStr goes there
    // and the core registers close.
    try testing.expectEqual(StackValue{ .offset = 32, .size = 12, .alignment = 4 }, physical.args[5].stack_value);
    try testing.expectEqual(@as(u32, 44), physical.args[6].stack_value.offset);
    try testing.expectEqual(@as(u32, 48), physical.stack_size);
}

test "physical arm32: VFP arguments back-fill and an HFA that does not fit closes them (C.2)" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();
    var arena_state = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();
    const four_f64 = try testStruct(&store, &.{ .f64, .f64, .f64, .f64 });
    const args = [_]Idx{ .f32, .f64, .f32, four_f64, four_f64, .f32 };
    const lowered = try lower(arena, &store, .arm32, &args, .f64, false);
    const physical = try assignPhysicalArgs(arena, &store, .arm32, lowered, &args);
    try testing.expectEqual(@as(u8, 0), physical.args[0].registers[0].register_index); // s0
    try testing.expectEqual(@as(u8, 2), physical.args[1].registers[0].register_index); // d1 = s2-s3
    try testing.expectEqual(@as(u8, 1), physical.args[2].registers[0].register_index); // s1, back-filled
    try testing.expectEqual(@as(u8, 4), physical.args[3].registers[0].register_index); // d2-d5
    try testing.expectEqual(@as(u8, 10), physical.args[3].registers[3].register_index);
    // d6-d7 cannot hold four doubles: to the stack, and s0-s15 close, so
    // the f32 goes to the stack although s12-s15 are free.
    try testing.expect(physical.args[4] == .stack_value);
    try testing.expectEqual(@as(u32, 32), physical.args[5].stack_value.offset);
}

test "physical arm32: an f32 back-fills the register after three doubles" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();
    var arena_state = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    const three_f64 = try testStruct(&store, &.{ .f64, .f64, .f64 });
    const args = [_]Idx{ .f32, three_f64, .f32, .f32 };
    const lowered = try lower(arena, &store, .arm32, &args, .f64, false);
    const physical = try assignPhysicalArgs(arena, &store, .arm32, lowered, &args);
    try testing.expectEqual(@as(u8, 0), physical.args[0].registers[0].register_index); // s0
    // s1 is free, but a double needs an even S register: d1-d3 = s2-s7.
    try testing.expectEqual(@as(u8, 2), physical.args[1].registers[0].register_index);
    try testing.expectEqual(@as(u8, 6), physical.args[1].registers[2].register_index);
    try testing.expectEqual(@as(u8, 1), physical.args[2].registers[0].register_index); // s1, back-filled
    try testing.expectEqual(@as(u8, 8), physical.args[3].registers[0].register_index); // s8, after d3
}

test "physical arm32: a vector takes an aligned Q register, and an f32 back-fills below it" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();
    var arena_state = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();
    const args = [_]Idx{ .f32, .u8x16, .f32 };
    const lowered = try lower(arena, &store, .arm32, &args, .f32, false);
    const physical = try assignPhysicalArgs(arena, &store, .arm32, lowered, &args);
    try testing.expectEqual(@as(u8, 0), physical.args[0].registers[0].register_index); // s0
    // s1-s3 are free, but a vector needs a Q register: q1 = s4-s7.
    try testing.expectEqual(@as(u8, 4), physical.args[1].registers[0].register_index);
    try testing.expectEqual(@as(u8, 1), physical.args[2].registers[0].register_index); // s1, back-filled
}

test "physical arm32: a narrow integer on the stack keeps its extension" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();
    var arena_state = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();
    const args = [_]Idx{ .u8, .u8, .u8, .u8, .u8 };
    const lowered = try lower(arena, &store, .arm32, &args, .i32, false);
    const physical = try assignPhysicalArgs(arena, &store, .arm32, lowered, &args);
    try testing.expectEqual(@as(u8, 3), physical.args[3].registers[0].register_index);
    try testing.expectEqual(StackValue{ .offset = 0, .size = 1, .alignment = 4, .extend = .zero }, physical.args[4].stack_value);
}

test "physical arm32: an indirect result takes r0, then RocOps" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();
    var arena_state = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();
    const args = [_]Idx{.i32};
    const lowered = try lower(arena, &store, .arm32, &args, .str, true);
    try testing.expectEqual(Placement.indirect, lowered.ret);
    const physical = try assignPhysicalArgs(arena, &store, .arm32, lowered, &args);
    try testing.expectEqual(@as(u8, 2), physical.args[0].registers[0].register_index);
}

test "markRegisterOverflow spends wasm's parameter limit in order" {
    var args: [wasm_max_function_params + 2]Placement = undefined;
    @memset(&args, .indirect);
    args[0] = .none;
    var overflow: [args.len]bool = undefined;

    const within = args[0 .. wasm_max_function_params + 1];
    markRegisterOverflow(.wasm32, .{ .leading_ops = false, .ret = .none, .args = within }, 0, overflow[0..within.len]);
    for (overflow[0..within.len]) |overflowed| try std.testing.expect(!overflowed);
    try std.testing.expectEqual(@as(u32, wasm_max_function_params), wasmCAbiParamCount(.{ .leading_ops = false, .ret = .none, .args = within }));

    const lowered: LoweredCall = .{ .leading_ops = false, .ret = .indirect, .args = &args };
    try std.testing.expectEqual(@as(u32, wasm_max_function_params + 2), wasmCAbiParamCount(lowered));
    markRegisterOverflow(.wasm32, lowered, 1, &overflow);
    for (overflow, 0..) |overflowed, index| try std.testing.expectEqual(index >= wasm_max_function_params - 1, overflowed);
}

test "markRegisterOverflow leaves trailing pointers their registers" {
    const word: Placement = .{ .registers = .{ .pieces = &.{.{ .class = .integer, .offset = 0, .size = 8 }} } };
    const float: Placement = .{ .registers = .{ .pieces = &.{.{ .class = .float, .offset = 0, .size = 8 }} } };
    const wide: Placement = .{ .registers = .{
        .pieces = &.{ .{ .class = .integer, .offset = 0, .size = 8 }, .{ .class = .integer, .offset = 8, .size = 8 } },
        .carrier = .integer,
    } };
    var overflow: [8]bool = undefined;

    // SysV: six integer registers, one taken by an indirect result's pointer
    // and one reserved for a trailing pointer. A float still has an SSE
    // register after the integer registers run out.
    const sysv_args = [_]Placement{ word, word, word, word, word, float, .indirect, word };
    markRegisterOverflow(.x86_64_sysv, .{ .leading_ops = false, .ret = .indirect, .args = &sysv_args }, 1, &overflow);
    try std.testing.expectEqualSlices(bool, &.{ false, false, false, false, true, false, true, true }, &overflow);

    // Win64: four shared positions, whatever the class.
    const win_args = [_]Placement{ word, float, word, word, word, word, word, word };
    markRegisterOverflow(.x86_64_windows, .{ .leading_ops = false, .ret = .none, .args = &win_args }, 1, &overflow);
    try std.testing.expectEqualSlices(bool, &.{ false, false, false, true, true, true, true, true }, &overflow);

    // AAPCS64 starts a 128-bit integer at an even register; Apple's variant
    // does not, and neither passes an indirect result's pointer in x0-x7.
    const aarch64_args = [_]Placement{ word, wide, word, word, word, word, word };
    markRegisterOverflow(.aarch64, .{ .leading_ops = false, .ret = .indirect, .args = &aarch64_args }, 2, overflow[0..7]);
    try std.testing.expectEqualSlices(bool, &.{ false, false, false, false, true, true, true }, overflow[0..7]);
    markRegisterOverflow(.aarch64_macho, .{ .leading_ops = false, .ret = .indirect, .args = &aarch64_args }, 2, overflow[0..7]);
    try std.testing.expectEqualSlices(bool, &.{ false, false, false, false, false, true, true }, overflow[0..7]);
}

test "markRegisterOverflow spends arm32's core and VFP registers by the AAPCS32 rules" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();
    const f32x2 = try testStruct(&store, &.{ .f32, .f32 });

    const Case = struct {
        args: []const Idx,
        ret: Idx = .i32,
        trailing: u32 = 0,
        overflow: []const bool,
    };
    const cases = [_]Case{
        // Four words, then none; an argument passed in memory frees nothing.
        .{ .args = &.{ .i32, .u8, .i32, .i32, .i32 }, .overflow = &.{ false, false, false, false, true } },
        // C.3: a 64-bit integer starts at an even register, and the skipped
        // register is not filled later.
        .{ .args = &.{ .i32, .i64, .i32 }, .overflow = &.{ false, false, true } },
        // An argument that does not fit takes nothing, so a later one may fit.
        .{ .args = &.{ .i32, .i32, .i32, .i64, .i32 }, .overflow = &.{ false, false, false, true, false } },
        // A Str is three words and a U128 four, starting at an even register.
        // C.5 would split the second Str between r3 and the stack.
        .{ .args = &.{ .str, .str, .i32 }, .overflow = &.{ false, true, false } },
        .{ .args = &.{ .u128, .i32 }, .overflow = &.{ false, true } },
        .{ .args = &.{ .i32, .u128, .i32 }, .overflow = &.{ false, true, false } },
        // An indirect result's pointer takes r0.
        .{ .args = &.{ .i32, .i32, .i32, .i32 }, .ret = .str, .overflow = &.{ false, false, false, true } },
        .{ .args = &.{ .i64, .i32 }, .ret = .str, .overflow = &.{ false, true } },
        // Trailing pointers keep the last core registers, and only those.
        .{ .args = &.{ .i32, .i32, .i32, .f64 }, .trailing = 2, .overflow = &.{ false, false, true, false } },
        .{ .args = &.{ .i64, .i64 }, .trailing = 1, .overflow = &.{ false, true } },
        .{ .args = &.{ .i32, .f32 }, .trailing = 4, .overflow = &.{ true, false } },
        .{ .args = &.{ .i32, .f32 }, .ret = .str, .trailing = 3, .overflow = &.{ true, false } },
        // Eight doubles fill d0 to d7. Core registers are separate.
        .{
            .args = &.{ .f64, .f64, .f64, .f64, .f64, .f64, .f64, .f64, .f32, .i32 },
            .overflow = &.{ false, false, false, false, false, false, false, false, true, false },
        },
        // C.1: a float back-fills the S register a double's alignment skipped.
        .{
            .args = &.{ .f32, .f64, .f64, .f64, .f64, .f64, .f64, .f64, .f32, .f32 },
            .overflow = &.{ false, false, false, false, false, false, false, false, false, true },
        },
        // A pair of floats needs two adjacent S registers, so one free at
        // each end of the file does not hold it, but holds a float each.
        .{
            .args = &.{ .f32, .f64, .f64, .f64, .f64, .f64, .f64, .f32, f32x2, .f32, .f32, .f32 },
            .overflow = &.{ false, false, false, false, false, false, false, false, false, true, true, true },
        },
        // A vector is a Q register: four adjacent S registers.
        .{
            .args = &.{ .f32, .u8x16, .u8x16, .u8x16, .u8x16, .f32 },
            .overflow = &.{ false, false, false, false, true, false },
        },
    };

    var arena_state = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();
    for (cases) |case| {
        const lowered = try lower(arena, &store, .arm32, case.args, case.ret, false);
        const overflow = try arena.alloc(bool, case.args.len);
        markRegisterOverflow(.arm32, lowered, case.trailing, overflow);
        try testing.expectEqualSlices(bool, case.overflow, overflow);
    }
}

test "arm32 arguments that markRegisterOverflow leaves in registers are assigned no stack" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();
    var arena_state = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    const kinds = [_]Idx{ .u8, .i64, .str, .u128, .f32, .f64, .u8x16 };
    // Every list of up to four kinds, after enough floats that the VFP
    // registers can run out too.
    const prefix = [_]Idx{ .f32, .f64, .f64, .f64, .f64, .f64 };
    var list: [prefix.len + 4]Idx = undefined;
    @memcpy(list[0..prefix.len], &prefix);
    for (0..std.math.pow(usize, kinds.len, 4)) |number| {
        var digits = number;
        for (list[prefix.len..]) |*arg| {
            arg.* = kinds[digits % kinds.len];
            digits /= kinds.len;
        }
        for ([_]Idx{ .i32, .str }) |ret| {
            defer _ = arena_state.reset(.retain_capacity);
            const lowered = try lower(arena, &store, .arm32, &list, ret, false);
            var overflow: [list.len]bool = undefined;
            markRegisterOverflow(.arm32, lowered, 0, &overflow);

            var kept: std.ArrayList(Idx) = .empty;
            for (list, overflow) |arg, overflows| if (!overflows) try kept.append(arena, arg);
            const kept_lowered = try lower(arena, &store, .arm32, kept.items, ret, false);
            const physical = try assignPhysicalArgs(arena, &store, .arm32, kept_lowered, kept.items);
            try testing.expectEqual(@as(u32, 0), physical.stack_size);
        }
    }
}
