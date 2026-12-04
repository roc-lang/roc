//! Compositional typed LIR differential fuzzer, real-backend-contract 128-bit
//! SIMD reference interpreter, ARC certification oracle, and adversarial P0
//! regression suite for `loop_vectorize.zig` (Stage 2A.2).
//!
//! Per AGENTS.md:
//! - Generates small typed LIR loop constructs and composes them randomly
//!   (no catalog-style handwritten scenario emitters in the fuzzer).
//! - Enforces the exact cross-backend SIMD support matrix (LLVM, Dev, Wasm)
//!   and list refcount/COW semantics inside the reference interpreter.
//! - Runs real `Arc.insert` (including `ArcCertify` in Debug builds) on every
//!   rewritten SIMD procedure, then executes the ARC-inserted LIR with live
//!   refcounts (use-after-free, leaks, double frees and shared in-place
//!   mutation are hard errors).
//!
//! What this file does and does not establish:
//! - The fuzzer has a legal stream (the planner must accept) and an
//!   adversarial stream of illegal or borderline loops (the planner may reject;
//!   whatever it accepts must certify and execute bit-identically). The
//!   hand-built negative tests pin each legality rule deterministically.
//! - "Scalar" and "SIMD" semantics are both this file's reference interpreter.
//!   No real backend executes the rewritten LIR here, so a mistake shared by
//!   `evalScalarBin`/`evalSimdBin` and a backend is invisible to these tests.
//! - A shared (refcount > 1) in-place destination is outside the rewrite's
//!   scalar-equivalence contract: scalar `list_set_in_place_unsafe` writes
//!   through, the SIMD store copies on write. Such runs are compared against
//!   the scalar result on a private copy instead.

const std = @import("std");
const Allocator = std.mem.Allocator;
const testing = std.testing;
const base = @import("base");
const collections = @import("collections");
const layout_mod = @import("layout");
const core = @import("lir_core");
const LoopVectorize = @import("loop_vectorize.zig");
const Arc = @import("arc.zig");

const LIR = core.LIR;
const LirStore = core.LirStore;
const LowLevel = base.LowLevel;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;
const JoinPointId = LIR.JoinPointId;
const LirProcSpecId = LIR.LirProcSpecId;
const StmtOrigin = LIR.StmtOrigin;
const GuardedList = collections.GuardedList;

const ElemKind = LoopVectorize.ElemKind;
const ReductionOp = LoopVectorize.ReductionOp;

const InterpError = error{
    OutOfBounds,
    StepLimitExceeded,
    UninitializedLocal,
    UnsupportedStmt,
    UnsupportedOp,
    UnsupportedBackendSimdOp,
    SharedMutationUB,
    UseAfterFree,
    RefcountUnderflow,
    InvalidLayout,
    InvalidSwitch,
    IntegerOverflow,
} || Allocator.Error;

const InterpList = struct {
    elem_kind: ElemKind,
    bytes: []u8,
    len: usize,
    rc: u32 = 1,
    /// Set when a tracked-mode `decref` drops the last reference.
    freed: bool = false,
};

/// How the reference interpreter treats list refcounts.
const RcMode = enum {
    /// Pre-ARC LIR. No RC statements exist; every list keeps its initial
    /// refcount, and scalar `list_set_in_place_unsafe` writes through
    /// regardless of it.
    static,
    /// Post-`Arc.insert` LIR. `incref`/`decref` are executed, a copy-on-write
    /// store gives up its reference to the original, and touching a freed
    /// list or mutating a shared one in place is a hard error.
    tracked,
};

const InterpVal = union(enum) {
    uninit,
    scalar: u64,
    vec128: [16]u8,
    list_idx: usize,
};

const EvalResult = struct {
    ret_bits: u64,
    simd_ops_executed: usize,
    scalar_loads_executed: usize,
    /// `simd_load_16_unchecked` executions (one per load per vector iteration).
    simd_loads_executed: usize,
    simd_stores_executed: usize,
    /// SIMD stores that had to clone a shared list.
    cow_clones: usize,
    /// `incref`/`decref` statements executed (tracked mode only).
    rc_ops_executed: usize,
};

fn elemBitMask(kind: ElemKind) u64 {
    return switch (kind) {
        .u8, .i8 => 0xff,
        .u16, .i16 => 0xffff,
        .u32, .i32 => 0xffff_ffff,
        .u64, .i64 => 0xffff_ffff_ffff_ffff,
        .f32 => 0xffff_ffff,
        .f64 => 0xffff_ffff_ffff_ffff,
    };
}

fn signExtend(bits: u64, kind: ElemKind) i64 {
    return switch (kind) {
        .i8 => @as(i64, @as(i8, @bitCast(@as(u8, @truncate(bits))))),
        .i16 => @as(i64, @as(i16, @bitCast(@as(u16, @truncate(bits))))),
        .i32 => @as(i64, @as(i32, @bitCast(@as(u32, @truncate(bits))))),
        .i64 => @as(i64, @bitCast(bits)),
        .u8, .u16, .u32, .u64, .f32, .f64 => @as(i64, @bitCast(bits)),
    };
}

fn readLaneBits(buf: []const u8, byte_off: usize, kind: ElemKind) u64 {
    return switch (kind) {
        .u8, .i8 => buf[byte_off],
        .u16, .i16 => std.mem.readInt(u16, buf[byte_off..][0..2], .little),
        .u32, .i32, .f32 => std.mem.readInt(u32, buf[byte_off..][0..4], .little),
        .u64, .i64, .f64 => std.mem.readInt(u64, buf[byte_off..][0..8], .little),
    };
}

fn writeLaneBits(buf: []u8, byte_off: usize, kind: ElemKind, bits: u64) void {
    switch (kind) {
        .u8, .i8 => buf[byte_off] = @truncate(bits),
        .u16, .i16 => std.mem.writeInt(u16, buf[byte_off..][0..2], @truncate(bits), .little),
        .u32, .i32, .f32 => std.mem.writeInt(u32, buf[byte_off..][0..4], @truncate(bits), .little),
        .u64, .i64, .f64 => std.mem.writeInt(u64, buf[byte_off..][0..8], bits, .little),
    }
}

fn evalScalarBin(op: LowLevel, kind: ElemKind, a_raw: u64, b_raw: u64) InterpError!u64 {
    const mask = elemBitMask(kind);
    const a = a_raw & mask;
    const b = b_raw & mask;
    if (op == .num_int_add_wrap or op == .num_int_add_proven_cannot_overflow) {
        return (a +% b) & mask;
    }
    if (op == .num_int_add_crash_on_overflow) {
        if (kind.isUnsignedInt()) {
            const sum = (a +% b) & mask;
            if (sum < a) return error.IntegerOverflow;
            return sum;
        }
        return error.UnsupportedOp;
    }
    if (op == .num_int_sub_wrap or op == .num_int_sub_proven_cannot_overflow) {
        return (a -% b) & mask;
    }
    if (op == .num_int_mul_wrap or op == .num_int_mul_proven_cannot_overflow) {
        return (a *% b) & mask;
    }
    if (op == .num_bitwise_and) return (a & b) & mask;
    if (op == .num_bitwise_or) return (a | b) & mask;
    if (op == .num_bitwise_xor) return (a ^ b) & mask;
    if (op == .num_float_add) {
        if (kind == .f32) {
            const x: f32 = @bitCast(@as(u32, @truncate(a)));
            const y: f32 = @bitCast(@as(u32, @truncate(b)));
            return @as(u32, @bitCast(x + y));
        }
        if (kind == .f64) {
            const x: f64 = @bitCast(a);
            const y: f64 = @bitCast(b);
            return @bitCast(x + y);
        }
        return error.UnsupportedOp;
    }
    if (op == .num_float_sub) {
        if (kind == .f32) {
            const x: f32 = @bitCast(@as(u32, @truncate(a)));
            const y: f32 = @bitCast(@as(u32, @truncate(b)));
            return @as(u32, @bitCast(x - y));
        }
        if (kind == .f64) {
            const x: f64 = @bitCast(a);
            const y: f64 = @bitCast(b);
            return @bitCast(x - y);
        }
        return error.UnsupportedOp;
    }
    if (op == .num_float_mul) {
        if (kind == .f32) {
            const x: f32 = @bitCast(@as(u32, @truncate(a)));
            const y: f32 = @bitCast(@as(u32, @truncate(b)));
            return @as(u32, @bitCast(x * y));
        }
        if (kind == .f64) {
            const x: f64 = @bitCast(a);
            const y: f64 = @bitCast(b);
            return @bitCast(x * y);
        }
        return error.UnsupportedOp;
    }
    if (op == .num_div_by) {
        if (kind == .f32) {
            const x: f32 = @bitCast(@as(u32, @truncate(a)));
            const y: f32 = @bitCast(@as(u32, @truncate(b)));
            return @as(u32, @bitCast(x / y));
        }
        if (kind == .f64) {
            const x: f64 = @bitCast(a);
            const y: f64 = @bitCast(b);
            return @bitCast(x / y);
        }
        return error.UnsupportedOp;
    }
    if (op == .num_is_lt) {
        return if (kind.isSignedInt())
            (if (signExtend(a, kind) < signExtend(b, kind)) @as(u64, 1) else @as(u64, 0))
        else
            (if (a < b) @as(u64, 1) else @as(u64, 0));
    }
    return error.UnsupportedOp;
}

fn evalScalarUn(op: LowLevel, kind: ElemKind, a_raw: u64) InterpError!u64 {
    const mask = elemBitMask(kind);
    const a = a_raw & mask;
    if (kind == .f32) {
        const x: f32 = @bitCast(@as(u32, @truncate(a)));
        if (op == .num_negate) return @as(u32, @bitCast(-x));
        if (op == .num_abs) return @as(u32, @bitCast(@abs(x)));
        if (op == .num_sqrt) return @as(u32, @bitCast(@sqrt(x)));
        return error.UnsupportedOp;
    }
    if (kind == .f64) {
        const x: f64 = @bitCast(a);
        if (op == .num_negate) return @bitCast(-x);
        if (op == .num_abs) return @bitCast(@abs(x));
        if (op == .num_sqrt) return @bitCast(@sqrt(x));
        return error.UnsupportedOp;
    }
    if (op == .num_bitwise_not) return (~a) & mask;
    if (op == .num_negate) return (0 -% a) & mask;
    if (op == .num_abs) {
        if (kind.isSignedInt()) {
            const s = signExtend(a, kind);
            return if (s < 0) (0 -% a) & mask else a;
        }
        return a;
    }
    return error.UnsupportedOp;
}

fn vectorElemKind(layouts: *const layout_mod.Store, idx: layout_mod.Idx) ?ElemKind {
    const lay = layouts.getLayout(idx);
    if (lay.tag != .scalar) return null;
    const sc = lay.getScalar();
    if (sc.tag != .vector) return null;
    return switch (sc.getVector()) {
        .u8x16 => .u8,
        .i8x16 => .i8,
        .u16x8 => .u16,
        .i16x8 => .i16,
        .u32x4 => .u32,
        .i32x4 => .i32,
        .u64x2 => .u64,
        .i64x2 => .i64,
        .f32x4 => .f32,
        .f64x2 => .f64,
    };
}

/// Evaluates binary 128-bit SIMD ops while strictly enforcing the exact cross-backend
/// support matrix (Native + LLVM + Dev x86_64/AArch64 + Wasm).
fn evalSimdBin(op: LowLevel, kind: ElemKind, va: [16]u8, vb: [16]u8) InterpError![16]u8 {
    if (op == .simd_mul_wrap) {
        switch (kind) {
            .u16, .i16, .u32, .i32 => {},
            .u8, .i8, .u64, .i64, .f32, .f64 => return error.UnsupportedBackendSimdOp,
        }
    }
    if (op == .simd_fadd or op == .simd_fsub or op == .simd_fmul or op == .simd_fdiv) {
        if (!kind.isFloat()) return error.UnsupportedBackendSimdOp;
    } else if (kind.isFloat()) {
        return error.UnsupportedBackendSimdOp;
    }
    const lanes: usize = kind.lanes();
    const eb: usize = kind.elemBytes();
    var out: [16]u8 = @splat(0);
    for (0..lanes) |li| {
        const off = li * eb;
        const la = readLaneBits(&va, off, kind);
        const lb = readLaneBits(&vb, off, kind);
        const res: u64 = if (op == .simd_add_wrap)
            (la +% lb) & elemBitMask(kind)
        else if (op == .simd_sub_wrap)
            (la -% lb) & elemBitMask(kind)
        else if (op == .simd_mul_wrap)
            (la *% lb) & elemBitMask(kind)
        else if (op == .simd_and)
            (la & lb) & elemBitMask(kind)
        else if (op == .simd_or)
            (la | lb) & elemBitMask(kind)
        else if (op == .simd_xor)
            (la ^ lb) & elemBitMask(kind)
        else if (op == .simd_gt_lanes)
            if (kind.isSignedInt())
                (if (signExtend(la, kind) > signExtend(lb, kind)) elemBitMask(kind) else @as(u64, 0))
            else
                (if (la > lb) elemBitMask(kind) else @as(u64, 0))
        else if (op == .simd_fadd)
            try evalScalarBin(.num_float_add, kind, la, lb)
        else if (op == .simd_fsub)
            try evalScalarBin(.num_float_sub, kind, la, lb)
        else if (op == .simd_fmul)
            try evalScalarBin(.num_float_mul, kind, la, lb)
        else if (op == .simd_fdiv)
            try evalScalarBin(.num_div_by, kind, la, lb)
        else
            return error.UnsupportedOp;
        writeLaneBits(&out, off, kind, res);
    }
    return out;
}

/// Evaluates unary 128-bit SIMD ops while strictly enforcing the exact cross-backend
/// support matrix (rejects unsigned `simd_abs_wrap`, `i64x2` `simd_abs_wrap`,
/// and unsigned `simd_neg_wrap`).
fn evalSimdUn(op: LowLevel, kind: ElemKind, va: [16]u8) InterpError![16]u8 {
    if (op == .simd_fneg or op == .simd_fabs or op == .simd_fsqrt) {
        if (!kind.isFloat()) return error.UnsupportedBackendSimdOp;
    } else if (kind.isFloat()) {
        return error.UnsupportedBackendSimdOp;
    }
    if (op == .simd_neg_wrap and !kind.isSignedInt()) {
        return error.UnsupportedBackendSimdOp;
    }
    if (op == .simd_abs_wrap) {
        switch (kind) {
            .i8, .i16, .i32 => {},
            .u8, .u16, .u32, .u64, .i64, .f32, .f64 => return error.UnsupportedBackendSimdOp,
        }
    }
    const lanes: usize = kind.lanes();
    const eb: usize = kind.elemBytes();
    var out: [16]u8 = @splat(0);
    for (0..lanes) |li| {
        const off = li * eb;
        const la = readLaneBits(&va, off, kind);
        const mask = elemBitMask(kind);
        const res: u64 = if (op == .simd_not)
            (~la) & mask
        else if (op == .simd_neg_wrap)
            (0 -% la) & mask
        else if (op == .simd_abs_wrap) blk: {
            const s = signExtend(la, kind);
            break :blk if (s < 0) (0 -% la) & mask else la;
        } else if (op == .simd_fneg)
            try evalScalarUn(.num_negate, kind, la)
        else if (op == .simd_fabs)
            try evalScalarUn(.num_abs, kind, la)
        else if (op == .simd_fsqrt)
            try evalScalarUn(.num_sqrt, kind, la)
        else
            return error.UnsupportedOp;
        writeLaneBits(&out, off, kind, res);
    }
    return out;
}

/// Evaluates an LIR procedure with strict bounds, backend SIMD contract, and
/// refcount/COW checks.
fn evalProc(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    proc_id: LirProcSpecId,
    arg_vals: []const InterpVal,
    lists: *std.ArrayList(InterpList),
    rc_mode: RcMode,
) InterpError!EvalResult {
    const spec = store.getProcSpec(proc_id);
    const root = spec.body.get() orelse return error.UnsupportedStmt;

    const total_locals = store.getLocals().len;
    const env = try allocator.alloc(InterpVal, total_locals);
    defer allocator.free(env);
    @memset(env, .uninit);

    const proc_args = store.getLocalSpan(spec.args);
    if (proc_args.len != arg_vals.len) return error.InvalidLayout;
    for (0..proc_args.len) |i| {
        env[@backingInt(GuardedList.at(proc_args, i))] = arg_vals[i];
    }

    var join_map = std.AutoHashMap(u32, CFStmtId).init(allocator);
    defer join_map.deinit();

    var cur = root;
    var simd_ops: usize = 0;
    var scalar_loads: usize = 0;
    var simd_loads: usize = 0;
    var simd_stores: usize = 0;
    var cow_clones: usize = 0;
    var rc_ops: usize = 0;
    var steps: usize = 0;
    while (steps < 200_000) : (steps += 1) {
        const cf = store.getCFStmt(cur);
        switch (cf) {
            .join => |j| {
                try join_map.put(@backingInt(j.id), j.body);
                cur = j.remainder;
            },
            .jump => |jp| {
                cur = join_map.get(@backingInt(jp.target)) orelse return error.UnsupportedStmt;
            },
            .set_local => |sl| {
                const v = env[@backingInt(sl.value)];
                if (v == .uninit) return error.UninitializedLocal;
                env[@backingInt(sl.target)] = v;
                cur = sl.next;
            },
            .assign_ref => |ar| {
                if (ar.op.kind != .local) return error.UnsupportedStmt;
                const v = env[@backingInt(ar.op.source)];
                if (v == .uninit) return error.UninitializedLocal;
                env[@backingInt(ar.target)] = v;
                cur = ar.next;
            },
            .assign_literal => |lit| {
                const bits: u64 = switch (lit.value) {
                    .i64_literal => |il| @as(u64, @bitCast(il.value)),
                    .f32_literal => |fv| @as(u32, @bitCast(fv)),
                    .f64_literal => |fv| @as(u64, @bitCast(fv)),
                    .i128_literal, .dec_literal, .str_literal, .static_data, .bytes_literal, .proc_ref => return error.UnsupportedStmt,
                };
                env[@backingInt(lit.target)] = .{ .scalar = bits };
                cur = lit.next;
            },
            .assign_low_level => |ll| {
                const args = store.getLocalSpan(ll.args);
                if (ll.op == .list_len) {
                    const lv = env[@backingInt(GuardedList.at(args, 0))];
                    if (lv != .list_idx) return error.InvalidLayout;
                    if (lists.items[lv.list_idx].freed) return error.UseAfterFree;
                    env[@backingInt(ll.target)] = .{ .scalar = lists.items[lv.list_idx].len };
                } else if (ll.op == .list_get_unsafe) {
                    const lv = env[@backingInt(GuardedList.at(args, 0))];
                    const iv = env[@backingInt(GuardedList.at(args, 1))];
                    if (lv != .list_idx or iv != .scalar) return error.InvalidLayout;
                    const lst = &lists.items[lv.list_idx];
                    if (lst.freed) return error.UseAfterFree;
                    if (iv.scalar >= lst.len) return error.OutOfBounds;
                    const off: usize = @intCast(iv.scalar * lst.elem_kind.elemBytes());
                    env[@backingInt(ll.target)] = .{ .scalar = readLaneBits(lst.bytes, off, lst.elem_kind) };
                    scalar_loads += 1;
                } else if (ll.op == .list_set_in_place_unsafe) {
                    const lv = env[@backingInt(GuardedList.at(args, 0))];
                    const iv = env[@backingInt(GuardedList.at(args, 1))];
                    const vv = env[@backingInt(GuardedList.at(args, 2))];
                    if (lv != .list_idx or iv != .scalar or vv != .scalar) return error.InvalidLayout;
                    const lst = &lists.items[lv.list_idx];
                    if (lst.freed) return error.UseAfterFree;
                    // With live refcounts, an in-place store into a shared list is
                    // a violated uniqueness precondition, not a defined result.
                    if (rc_mode == .tracked and lst.rc > 1) return error.SharedMutationUB;
                    if (iv.scalar >= lst.len) return error.OutOfBounds;
                    const off: usize = @intCast(iv.scalar * lst.elem_kind.elemBytes());
                    writeLaneBits(lst.bytes, off, lst.elem_kind, vv.scalar);
                    env[@backingInt(ll.target)] = lv;
                } else if (ll.op == .simd_load_16_unchecked) {
                    const lv = env[@backingInt(GuardedList.at(args, 0))];
                    const iv = env[@backingInt(GuardedList.at(args, 1))];
                    if (lv != .list_idx or iv != .scalar) return error.InvalidLayout;
                    const lst = &lists.items[lv.list_idx];
                    if (lst.freed) return error.UseAfterFree;
                    // Enforce Dev backend assertion (`elem_size` in {1, 2, 4}).
                    if (!lst.elem_kind.canEmitSimdLoadNow()) return error.UnsupportedBackendSimdOp;
                    const eb: usize = lst.elem_kind.elemBytes();
                    const byte_off: usize = @intCast(iv.scalar * eb);
                    if (byte_off + 16 > lst.bytes.len) return error.OutOfBounds;
                    var v: [16]u8 = @splat(0);
                    @memcpy(&v, lst.bytes[byte_off..][0..16]);
                    env[@backingInt(ll.target)] = .{ .vec128 = v };
                    simd_ops += 1;
                    simd_loads += 1;
                } else if (ll.op == .simd_store_16_in_place_unchecked) {
                    const vv = env[@backingInt(GuardedList.at(args, 0))];
                    const lv = env[@backingInt(GuardedList.at(args, 1))];
                    const iv = env[@backingInt(GuardedList.at(args, 2))];
                    if (vv != .vec128 or lv != .list_idx or iv != .scalar) return error.InvalidLayout;
                    const src_lst = &lists.items[lv.list_idx];
                    if (src_lst.freed) return error.UseAfterFree;
                    if (rc_mode == .tracked and src_lst.rc > 1) return error.SharedMutationUB;
                    if (!src_lst.elem_kind.canEmitSimdStoreNow()) return error.UnsupportedBackendSimdOp;
                    const eb: usize = src_lst.elem_kind.elemBytes();
                    const byte_off: usize = @intCast(iv.scalar * eb);
                    if (byte_off + 16 > src_lst.bytes.len) return error.OutOfBounds;
                    @memcpy(src_lst.bytes[byte_off..][0..16], &vv.vec128);
                    env[@backingInt(ll.target)] = lv;
                    simd_ops += 1;
                    simd_stores += 1;
                } else if (ll.op == .simd_store_16_unchecked) {
                    const vv = env[@backingInt(GuardedList.at(args, 0))];
                    const lv = env[@backingInt(GuardedList.at(args, 1))];
                    const boff = env[@backingInt(GuardedList.at(args, 2))];
                    if (vv != .vec128 or lv != .list_idx or boff != .scalar) return error.InvalidLayout;
                    const extra_unique: u64 = if (ll.extra == .none) 0 else store.stmtRow(ll.extra).unique_args;
                    const src_lst = &lists.items[lv.list_idx];
                    if (src_lst.freed) return error.UseAfterFree;
                    // Enforce `dev_wrappers.zig` 1-byte `listClone` element width contract.
                    if (!src_lst.elem_kind.canEmitSimdStoreNow()) return error.UnsupportedBackendSimdOp;
                    const byte_off: usize = @intCast(boff.scalar);
                    if (byte_off + 16 > src_lst.bytes.len) return error.OutOfBounds;

                    if (src_lst.rc > 1) {
                        if ((extra_unique & (@as(u64, 1) << 1)) != 0) {
                            return error.SharedMutationUB;
                        }
                        // Model runtime COW clone when `unique_args` bit 1 is not set.
                        const cloned_bytes = try allocator.dupe(u8, src_lst.bytes);
                        errdefer allocator.free(cloned_bytes);
                        @memcpy(cloned_bytes[byte_off..][0..16], &vv.vec128);
                        const new_idx = lists.items.len;
                        const cloned: InterpList = .{
                            .elem_kind = src_lst.elem_kind,
                            .bytes = cloned_bytes,
                            .len = src_lst.len,
                            .rc = 1,
                        };
                        // The store consumed its reference to the original.
                        if (rc_mode == .tracked) src_lst.rc -= 1;
                        try lists.append(allocator, cloned);
                        cow_clones += 1;
                        env[@backingInt(ll.target)] = .{ .list_idx = new_idx };
                    } else {
                        @memcpy(src_lst.bytes[byte_off..][0..16], &vv.vec128);
                        env[@backingInt(ll.target)] = lv;
                    }
                    simd_ops += 1;
                    simd_stores += 1;
                } else if (ll.op == .simd_splat) {
                    const sv = env[@backingInt(GuardedList.at(args, 0))];
                    if (sv != .scalar) return error.InvalidLayout;
                    const ek = vectorElemKind(layouts, store.getLocal(ll.target).layout_idx) orelse return error.InvalidLayout;
                    const lanes: usize = ek.lanes();
                    const eb: usize = ek.elemBytes();
                    var out: [16]u8 = @splat(0);
                    for (0..lanes) |li| {
                        writeLaneBits(&out, li * eb, ek, sv.scalar);
                    }
                    env[@backingInt(ll.target)] = .{ .vec128 = out };
                    simd_ops += 1;
                } else if (ll.op == .simd_sum_lanes_wrap) {
                    const vv = env[@backingInt(GuardedList.at(args, 0))];
                    if (vv != .vec128) return error.InvalidLayout;
                    const ek = vectorElemKind(layouts, store.getLocal(GuardedList.at(args, 0)).layout_idx) orelse return error.InvalidLayout;
                    // Strictly enforce `BuiltinLowLevel.zig:535-536`: only U64x2 / I64x2.
                    if (ek != .u64 and ek != .i64) return error.UnsupportedBackendSimdOp;
                    var total: u64 = 0;
                    for (0..2) |li| {
                        total +%= readLaneBits(&vv.vec128, li * 8, ek);
                    }
                    env[@backingInt(ll.target)] = .{ .scalar = total };
                    simd_ops += 1;
                } else if (ll.op == .simd_get_lane_unchecked) {
                    const vv = env[@backingInt(GuardedList.at(args, 0))];
                    const lane_v = env[@backingInt(GuardedList.at(args, 1))];
                    if (vv != .vec128 or lane_v != .scalar) return error.InvalidLayout;
                    const ek = vectorElemKind(layouts, store.getLocal(GuardedList.at(args, 0)).layout_idx) orelse return error.InvalidLayout;
                    if (lane_v.scalar >= ek.lanes()) return error.OutOfBounds;
                    const off: usize = @intCast(lane_v.scalar * ek.elemBytes());
                    env[@backingInt(ll.target)] = .{ .scalar = readLaneBits(&vv.vec128, off, ek) };
                    simd_ops += 1;
                } else if (ll.op == .simd_bitmask) {
                    const vv = env[@backingInt(GuardedList.at(args, 0))];
                    if (vv != .vec128) return error.InvalidLayout;
                    const ek = vectorElemKind(layouts, store.getLocal(GuardedList.at(args, 0)).layout_idx) orelse return error.InvalidLayout;
                    const lanes: usize = ek.lanes();
                    const eb: usize = ek.elemBytes();
                    const msb_shift: u6 = @intCast(eb * 8 - 1);
                    var mask_out: u64 = 0;
                    for (0..lanes) |li| {
                        const lane = readLaneBits(&vv.vec128, li * eb, ek);
                        mask_out |= ((lane >> msb_shift) & 1) << @intCast(li);
                    }
                    env[@backingInt(ll.target)] = .{ .scalar = mask_out };
                    simd_ops += 1;
                } else if (ll.op == .simd_add_wrap or ll.op == .simd_sub_wrap or ll.op == .simd_mul_wrap or
                    ll.op == .simd_and or ll.op == .simd_or or ll.op == .simd_xor or ll.op == .simd_gt_lanes or
                    ll.op == .simd_fadd or ll.op == .simd_fsub or ll.op == .simd_fmul or ll.op == .simd_fdiv)
                {
                    const va = env[@backingInt(GuardedList.at(args, 0))];
                    const vb = env[@backingInt(GuardedList.at(args, 1))];
                    if (va != .vec128 or vb != .vec128) return error.InvalidLayout;
                    const ek = vectorElemKind(layouts, store.getLocal(ll.target).layout_idx) orelse return error.InvalidLayout;
                    env[@backingInt(ll.target)] = .{ .vec128 = try evalSimdBin(ll.op, ek, va.vec128, vb.vec128) };
                    simd_ops += 1;
                } else if (ll.op == .simd_not or ll.op == .simd_neg_wrap or ll.op == .simd_abs_wrap or
                    ll.op == .simd_fneg or ll.op == .simd_fabs or ll.op == .simd_fsqrt)
                {
                    const va = env[@backingInt(GuardedList.at(args, 0))];
                    if (va != .vec128) return error.InvalidLayout;
                    const ek = vectorElemKind(layouts, store.getLocal(ll.target).layout_idx) orelse return error.InvalidLayout;
                    env[@backingInt(ll.target)] = .{ .vec128 = try evalSimdUn(ll.op, ek, va.vec128) };
                    simd_ops += 1;
                } else if (args.len == 2) {
                    const va = env[@backingInt(GuardedList.at(args, 0))];
                    const vb = env[@backingInt(GuardedList.at(args, 1))];
                    if (va == .uninit or vb == .uninit) return error.UninitializedLocal;
                    if (va != .scalar or vb != .scalar) return error.InvalidLayout;
                    const arg_ek = ElemKind.fromScalarLayout(layouts, store.getLocal(GuardedList.at(args, 0)).layout_idx) orelse
                        return error.InvalidLayout;
                    const res = try evalScalarBin(ll.op, arg_ek, va.scalar, vb.scalar);
                    env[@backingInt(ll.target)] = .{ .scalar = res };
                } else if (args.len == 1) {
                    const va = env[@backingInt(GuardedList.at(args, 0))];
                    if (va == .uninit) return error.UninitializedLocal;
                    if (va != .scalar) return error.InvalidLayout;
                    const arg_ek = ElemKind.fromScalarLayout(layouts, store.getLocal(GuardedList.at(args, 0)).layout_idx) orelse
                        return error.InvalidLayout;
                    const res = try evalScalarUn(ll.op, arg_ek, va.scalar);
                    env[@backingInt(ll.target)] = .{ .scalar = res };
                } else {
                    return error.UnsupportedOp;
                }
                cur = ll.next;
            },
            .switch_stmt => |sw| {
                const cv = env[@backingInt(sw.cond)];
                if (cv != .scalar) return error.InvalidSwitch;
                const branches = store.getCFSwitchBranches(sw.branches);
                var next_stmt = sw.default_branch;
                for (0..branches.len) |bi| {
                    const br = GuardedList.at(branches, bi);
                    if (br.value == cv.scalar) {
                        next_stmt = br.body;
                        break;
                    }
                }
                cur = next_stmt;
            },
            .ret => |r| {
                const rv = env[@backingInt(r.value)];
                const ret_bits: u64 = switch (rv) {
                    .scalar => |s| s,
                    .list_idx => |idx| @intCast(idx),
                    .uninit, .vec128 => return error.InvalidLayout,
                };
                if (rv == .list_idx and lists.items[rv.list_idx].freed) return error.UseAfterFree;
                return .{
                    .ret_bits = ret_bits,
                    .simd_ops_executed = simd_ops,
                    .scalar_loads_executed = scalar_loads,
                    .simd_loads_executed = simd_loads,
                    .simd_stores_executed = simd_stores,
                    .cow_clones = cow_clones,
                    .rc_ops_executed = rc_ops,
                };
            },
            .incref => |inc| {
                // RC statements only exist after `Arc.insert`.
                if (rc_mode != .tracked) return error.UnsupportedStmt;
                const v = env[@backingInt(inc.value)];
                if (v != .list_idx) return error.InvalidLayout;
                const lst = &lists.items[v.list_idx];
                if (lst.freed) return error.UseAfterFree;
                lst.rc += inc.count;
                rc_ops += 1;
                cur = inc.next;
            },
            .decref => |dec| {
                if (rc_mode != .tracked) return error.UnsupportedStmt;
                const v = env[@backingInt(dec.value)];
                if (v != .list_idx) return error.InvalidLayout;
                const lst = &lists.items[v.list_idx];
                if (lst.freed or lst.rc == 0) return error.RefcountUnderflow;
                lst.rc -= 1;
                if (lst.rc == 0) lst.freed = true;
                rc_ops += 1;
                cur = dec.next;
            },
            .init_uninitialized,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .store_struct,
            .store_tag,
            .debug,
            .expect,
            .expect_err,
            .dyn,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .decref_if_initialized,
            .free,
            .arena_enter,
            .arena_exit,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .crash,
            => return error.UnsupportedStmt,
        }
    }
    return error.StepLimitExceeded;
}

// ---------------------------------------------------------------------------
// Loop description, LIR builder, and plan forger
// ---------------------------------------------------------------------------
//
// Every loop in this file's fuzzer and hand-built negative tests is described
// by a `LoopSpec` and lowered by `buildLoop`. Building the same spec twice
// yields identical LIR, which is what lets one program be executed as scalar
// LIR, rewritten SIMD LIR, and (from a second copy) ARC-inserted scalar LIR.

const max_body_ops = 12;

/// A scalar value read by a body op.
const ValRef = union(enum) {
    /// The loop-invariant scalar procedure argument.
    inv,
    /// The target local of body op `k`.
    op: u8,
    /// An accumulator join parameter read directly. Legal only as the
    /// accumulator operand of its own reduction update.
    acc: u8,
    /// A reduction's updated result local. Legal only in the backedge
    /// `set_local`; any other read is a loop-carried dependence.
    red_result: u8,
};

/// Which list a body load reads.
const ListRef = enum {
    /// The destination join parameter when the loop stores, else the list argument.
    primary,
    /// The list argument itself, even when it was moved into the destination parameter.
    raw_xs,
    /// A pre-header `assign_ref` alias of the list argument.
    alias,
    /// A second, unrelated list argument.
    second,
};

/// Which index a body load uses.
const IndexRef = enum {
    iv,
    /// The loop-invariant `u64` start argument (in bounds whenever the body runs).
    start_arg,
    /// `iv + 1`, computed in the body (the spec must set `limit_minus_one`).
    iv_plus_one,
};

const BodyOpSpec = union(enum) {
    load: struct { list: ListRef, index: IndexRef },
    lit: u64,
    copy: ValRef,
    un: struct { op: LowLevel, a: ValRef },
    bin: struct { op: LowLevel, a: ValRef, b: ValRef },
    red: struct { slot: u8, op: ReductionOp, rhs: ValRef, acc_on_right: bool },
    store: struct { val: ValRef },
};

const LiveOut = enum {
    none,
    /// The exit region xors a body-defined local into the returned value.
    exit_reads_body_local,
    /// With an outer loop: the inner loop's own `remainder` reads a body-defined
    /// local left over from the previous outer iteration.
    reentry_reads_body_local,
};

const LoopSpec = struct {
    ek: ElemKind,
    ops: [max_body_ops]BodyOpSpec = undefined,
    n_ops: usize = 0,
    step_literal: i64 = 1,
    step_op: LowLevel = .num_int_add_wrap,
    true_is_branch: bool = true,
    init_acc: [2]u64 = .{ 0, 0 },
    /// Loop limit is `list_len(xs) - 1` instead of `list_len(xs)`.
    limit_minus_one: bool = false,
    live_out: LiveOut = .none,
    live_out_op: u8 = 0,
    /// Trip count of an outer counted loop around this loop; 0 means none.
    outer_trips: u8 = 0,

    fn push(self: *LoopSpec, op: BodyOpSpec) u8 {
        std.debug.assert(self.n_ops < max_body_ops);
        self.ops[self.n_ops] = op;
        self.n_ops += 1;
        return @intCast(self.n_ops - 1);
    }

    fn redCount(self: *const LoopSpec) usize {
        var n: usize = 0;
        for (self.ops[0..self.n_ops]) |op| {
            if (op == .red) n += 1;
        }
        return n;
    }

    fn hasStore(self: *const LoopSpec) bool {
        for (self.ops[0..self.n_ops]) |op| {
            if (op == .store) return true;
        }
        return false;
    }

    fn loadsFrom(self: *const LoopSpec, list: ListRef) bool {
        for (self.ops[0..self.n_ops]) |op| {
            if (op == .load and op.load.list == list) return true;
        }
        return false;
    }

    fn usesIndex(self: *const LoopSpec, index: IndexRef) bool {
        for (self.ops[0..self.n_ops]) |op| {
            if (op == .load and op.load.index == index) return true;
        }
        return false;
    }

    /// True when the loop stores in place while another local still names the
    /// same list, so the destination is necessarily shared (refcount 2).
    fn destinationIsAliased(self: *const LoopSpec) bool {
        return self.hasStore() and (self.loadsFrom(.alias) or self.loadsFrom(.raw_xs));
    }
};

const BuiltLoop = struct {
    store: LirStore,
    layouts: layout_mod.Store,
    proc_id: LirProcSpecId,
    spec: LoopSpec,
    n_reds: usize,
    has_store: bool,
    ret_is_list: bool,
    uses_second: bool,

    join_stmt: CFStmtId,
    join_id: JoinPointId,
    cond_stmt: CFStmtId,
    header_switch: CFStmtId,
    body_head: CFStmtId,
    exit_head: CFStmtId,
    backedge_jump: CFStmtId,
    entry_jump: CFStmtId,
    step_stmt: CFStmtId,

    iv: LocalId,
    limit: LocalId,
    start_arg: LocalId,
    iv_next: LocalId,
    acc: [2]LocalId,
    acc_init_src: [2]LocalId,
    dst: LocalId,
    dst_next: LocalId,
    dst_init_src: LocalId,

    op_stmt: [max_body_ops]CFStmtId,
    op_target: [max_body_ops]LocalId,
    /// load: list local; red: accumulator; store: destination; others: first operand.
    op_a0: [max_body_ops]LocalId,
    /// load: index local; red: rhs; store: value; bin: second operand.
    op_a1: [max_body_ops]LocalId,

    fn deinit(self: *BuiltLoop) void {
        self.store.deinit();
        self.layouts.deinit();
    }
};

fn addSet(store: *LirStore, target: LocalId, value: LocalId, next: CFStmtId) Allocator.Error!CFStmtId {
    return store.addCFStmt(.{ .set_local = .{
        .target = target,
        .value = value,
        .mode = .initialize_join_param,
        .next = next,
    } }, .test_fixture);
}

fn addIntLit(store: *LirStore, target: LocalId, value: i64, lay: layout_mod.Idx, next: CFStmtId) Allocator.Error!CFStmtId {
    return store.addCFStmt(.{ .assign_literal = .{
        .target = target,
        .value = .{ .i64_literal = .{ .value = value, .layout_idx = lay } },
        .next = next,
    } }, .test_fixture);
}

fn addRefCopy(store: *LirStore, target: LocalId, source: LocalId, next: CFStmtId) Allocator.Error!CFStmtId {
    return store.addCFStmt(.{ .assign_ref = .{
        .target = target,
        .op = .{ .kind = .local, .source = source },
        .next = next,
    } }, .test_fixture);
}

/// Builds the exit value computation and `ret` for `n_reds` accumulators (or the
/// destination list when there are none), optionally xoring in one extra local.
fn addExitRet(
    store: *LirStore,
    n_reds: usize,
    accs: [2]LocalId,
    dst_l: LocalId,
    scalar_lay: layout_mod.Idx,
    extra_xor: ?LocalId,
) Allocator.Error!CFStmtId {
    const origin: StmtOrigin = .test_fixture;
    if (n_reds == 0) {
        return store.addCFStmt(.{ .ret = .{ .value = dst_l } }, origin);
    }
    const comb = if (n_reds == 2) try store.addLocal(.{ .layout_idx = scalar_lay }) else accs[0];
    const fin = if (extra_xor != null) try store.addLocal(.{ .layout_idx = scalar_lay }) else comb;
    var head = try store.addCFStmt(.{ .ret = .{ .value = fin } }, origin);
    if (extra_xor) |t| {
        head = try store.addLowLevelStmt(fin, .num_bitwise_xor, &.{ comb, t }, head, origin);
    }
    if (n_reds == 2) {
        head = try store.addLowLevelStmt(comb, .num_bitwise_xor, &.{ accs[0], accs[1] }, head, origin);
    }
    return head;
}

/// Lowers a `LoopSpec` to one LIR procedure `(xs, inv, start[, ys])`.
fn buildLoop(allocator: Allocator, spec: LoopSpec) Allocator.Error!BuiltLoop {
    var store = LirStore.init(allocator);
    errdefer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, .u64);
    errdefer layouts.deinit();

    const ek = spec.ek;
    const scalar_lay = ek.toScalarLayoutIdx();
    const list_lay = try layouts.insertLayout(layout_mod.Layout.list(scalar_lay));
    const origin: StmtOrigin = .test_fixture;
    const inner_join: JoinPointId = @fromBackingInt(1);
    const outer_join: JoinPointId = @fromBackingInt(2);

    const n_reds = spec.redCount();
    const has_store = spec.hasStore();
    const uses_second = spec.loadsFrom(.second);
    const uses_alias = spec.loadsFrom(.alias);
    const uses_plus_one = spec.usesIndex(.iv_plus_one);
    const has_outer = spec.outer_trips > 0;
    std.debug.assert(n_reds <= 2);
    std.debug.assert(!uses_plus_one or spec.limit_minus_one);

    const xs_arg = try store.addLocal(.{ .layout_idx = list_lay });
    const inv_arg = try store.addLocal(.{ .layout_idx = scalar_lay });
    const start_arg = try store.addLocal(.{ .layout_idx = .u64 });
    const ys_arg = if (uses_second) try store.addLocal(.{ .layout_idx = list_lay }) else xs_arg;

    const limit = try store.addLocal(.{ .layout_idx = .u64 });
    const iv = try store.addLocal(.{ .layout_idx = .u64 });
    const cond = try store.addLocal(.{ .layout_idx = .bool });
    const one = try store.addLocal(.{ .layout_idx = .u64 });
    const iv_next = try store.addLocal(.{ .layout_idx = .u64 });
    const one_pre = if (spec.limit_minus_one) try store.addLocal(.{ .layout_idx = .u64 }) else one;
    const len_l = if (spec.limit_minus_one) try store.addLocal(.{ .layout_idx = .u64 }) else limit;
    const alias_l = if (uses_alias) try store.addLocal(.{ .layout_idx = list_lay }) else xs_arg;

    var acc: [2]LocalId = .{ inv_arg, inv_arg };
    var acc_init: [2]LocalId = .{ inv_arg, inv_arg };
    var acc_next: [2]LocalId = .{ inv_arg, inv_arg };
    for (0..n_reds) |s| {
        acc[s] = try store.addLocal(.{ .layout_idx = scalar_lay });
        acc_init[s] = try store.addLocal(.{ .layout_idx = scalar_lay });
        acc_next[s] = try store.addLocal(.{ .layout_idx = scalar_lay });
    }
    const dst = if (has_store) try store.addLocal(.{ .layout_idx = list_lay }) else xs_arg;
    const dst_next = if (has_store) try store.addLocal(.{ .layout_idx = list_lay }) else xs_arg;

    var op_stmt: [max_body_ops]CFStmtId = undefined;
    var op_target: [max_body_ops]LocalId = undefined;
    var op_a0: [max_body_ops]LocalId = undefined;
    var op_a1: [max_body_ops]LocalId = undefined;
    var slot_seen: [2]bool = .{ false, false };
    for (spec.ops[0..spec.n_ops], 0..) |op, k| {
        op_target[k] = switch (op) {
            .red => |r| blk: {
                std.debug.assert(r.slot < n_reds and !slot_seen[r.slot]);
                slot_seen[r.slot] = true;
                break :blk acc_next[r.slot];
            },
            .store => dst_next,
            .load, .lit, .copy, .un, .bin => try store.addLocal(.{ .layout_idx = scalar_lay }),
        };
    }

    const Resolver = struct {
        inv: LocalId,
        targets: *const [max_body_ops]LocalId,
        accs: [2]LocalId,
        acc_nexts: [2]LocalId,
        fn get(self: @This(), ref: ValRef) LocalId {
            return switch (ref) {
                .inv => self.inv,
                .op => |k| self.targets[k],
                .acc => |s| self.accs[s],
                .red_result => |s| self.acc_nexts[s],
            };
        }
    };
    const rs = Resolver{ .inv = inv_arg, .targets = &op_target, .accs = acc, .acc_nexts = acc_next };

    // Inner loop body, built back to front.
    const backedge_jump = try store.addCFStmt(.{ .jump = .{ .target = inner_join } }, origin);
    var body: CFStmtId = backedge_jump;
    if (has_store) body = try addSet(&store, dst, dst_next, body);
    {
        var s = n_reds;
        while (s > 0) {
            s -= 1;
            body = try addSet(&store, acc[s], acc_next[s], body);
        }
    }
    body = try addSet(&store, iv, iv_next, body);
    const step_stmt = try store.addLowLevelStmt(iv_next, spec.step_op, &.{ iv, one }, body, origin);
    body = try addIntLit(&store, one, spec.step_literal, .u64, step_stmt);

    {
        var k = spec.n_ops;
        while (k > 0) {
            k -= 1;
            switch (spec.ops[k]) {
                .load => |ld| {
                    const list_l = switch (ld.list) {
                        .primary => if (has_store) dst else xs_arg,
                        .raw_xs => xs_arg,
                        .alias => alias_l,
                        .second => ys_arg,
                    };
                    const idx_l = switch (ld.index) {
                        .iv => iv,
                        .start_arg => start_arg,
                        .iv_plus_one => try store.addLocal(.{ .layout_idx = .u64 }),
                    };
                    op_a0[k] = list_l;
                    op_a1[k] = idx_l;
                    op_stmt[k] = try store.addLowLevelStmt(op_target[k], .list_get_unsafe, &.{ list_l, idx_l }, body, origin);
                    body = op_stmt[k];
                    if (ld.index == .iv_plus_one) {
                        body = try store.addLowLevelStmt(idx_l, .num_int_add_wrap, &.{ iv, one_pre }, body, origin);
                    }
                },
                .lit => |bits| {
                    op_a0[k] = inv_arg;
                    op_a1[k] = inv_arg;
                    op_stmt[k] = if (scalar_lay == .f32)
                        try store.addCFStmt(.{ .assign_literal = .{
                            .target = op_target[k],
                            .value = .{ .f32_literal = @bitCast(@as(u32, @truncate(bits))) },
                            .next = body,
                        } }, origin)
                    else if (scalar_lay == .f64)
                        try store.addCFStmt(.{ .assign_literal = .{
                            .target = op_target[k],
                            .value = .{ .f64_literal = @bitCast(bits) },
                            .next = body,
                        } }, origin)
                    else
                        try addIntLit(&store, op_target[k], @bitCast(bits), scalar_lay, body);
                    body = op_stmt[k];
                },
                .copy => |src| {
                    op_a0[k] = rs.get(src);
                    op_a1[k] = inv_arg;
                    op_stmt[k] = try addRefCopy(&store, op_target[k], op_a0[k], body);
                    body = op_stmt[k];
                },
                .un => |u| {
                    op_a0[k] = rs.get(u.a);
                    op_a1[k] = inv_arg;
                    op_stmt[k] = try store.addLowLevelStmt(op_target[k], u.op, &.{op_a0[k]}, body, origin);
                    body = op_stmt[k];
                },
                .bin => |b| {
                    op_a0[k] = rs.get(b.a);
                    op_a1[k] = rs.get(b.b);
                    op_stmt[k] = try store.addLowLevelStmt(op_target[k], b.op, &.{ op_a0[k], op_a1[k] }, body, origin);
                    body = op_stmt[k];
                },
                .red => |r| {
                    op_a0[k] = acc[r.slot];
                    op_a1[k] = rs.get(r.rhs);
                    const args: [2]LocalId = if (r.acc_on_right) .{ op_a1[k], op_a0[k] } else .{ op_a0[k], op_a1[k] };
                    op_stmt[k] = try store.addLowLevelStmt(op_target[k], r.op.toScalarOp(), &args, body, origin);
                    body = op_stmt[k];
                },
                .store => |st| {
                    op_a0[k] = dst;
                    op_a1[k] = rs.get(st.val);
                    op_stmt[k] = try store.addLowLevelStmt(op_target[k], .list_set_in_place_unsafe, &.{ dst, iv, op_a1[k] }, body, origin);
                    body = op_stmt[k];
                },
            }
        }
    }
    const body_head = body;

    const live_t = op_target[spec.live_out_op];
    const exit_reads = spec.live_out == .exit_reads_body_local and n_reds > 0;
    const reentry = has_outer and spec.live_out == .reentry_reads_body_local and n_reds > 0;

    // Outer-loop state (only emitted when `has_outer`).
    var oacc: [2]LocalId = .{ inv_arg, inv_arg };
    var oi: LocalId = iv;
    var oi_next: LocalId = iv;
    var ocond: LocalId = cond;
    var zero_o: LocalId = one;
    var one_o: LocalId = one;
    var outer_n: LocalId = one;
    var odst: LocalId = xs_arg;
    if (has_outer) {
        oi = try store.addLocal(.{ .layout_idx = .u64 });
        oi_next = try store.addLocal(.{ .layout_idx = .u64 });
        ocond = try store.addLocal(.{ .layout_idx = .bool });
        zero_o = try store.addLocal(.{ .layout_idx = .u64 });
        one_o = try store.addLocal(.{ .layout_idx = .u64 });
        outer_n = try store.addLocal(.{ .layout_idx = .u64 });
        for (0..n_reds) |s| oacc[s] = try store.addLocal(.{ .layout_idx = scalar_lay });
        if (has_store) odst = try store.addLocal(.{ .layout_idx = list_lay });
    }

    // Exit region of the inner loop.
    var exit_head: CFStmtId = undefined;
    var outer_exit: CFStmtId = undefined;
    if (!has_outer) {
        exit_head = try addExitRet(&store, n_reds, acc, dst, scalar_lay, if (exit_reads) live_t else null);
    } else {
        outer_exit = try addExitRet(&store, n_reds, oacc, odst, scalar_lay, null);
        var ob = try store.addCFStmt(.{ .jump = .{ .target = outer_join } }, origin);
        if (has_store) ob = try addSet(&store, odst, dst, ob);
        const x0 = if (exit_reads) try store.addLocal(.{ .layout_idx = scalar_lay }) else acc[0];
        var s = n_reds;
        while (s > 0) {
            s -= 1;
            ob = try addSet(&store, oacc[s], if (s == 0) x0 else acc[s], ob);
        }
        ob = try addSet(&store, oi, oi_next, ob);
        ob = try store.addLowLevelStmt(oi_next, .num_int_add_wrap, &.{ oi, one_o }, ob, origin);
        if (exit_reads) {
            ob = try store.addLowLevelStmt(x0, .num_bitwise_xor, &.{ acc[0], live_t }, ob, origin);
        }
        exit_head = ob;
    }

    const header_switch = if (spec.true_is_branch)
        try store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = body_head }}),
            .default_branch = exit_head,
        } }, origin)
    else
        try store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = exit_head }}),
            .default_branch = body_head,
        } }, origin);
    const cond_stmt = try store.addLowLevelStmt(cond, .num_is_lt, &.{ iv, limit }, header_switch, origin);

    // Inner loop `remainder`: join parameter initialization, then the entry jump.
    const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = inner_join } }, origin);
    var rem: CFStmtId = entry_jump;
    const dst_init_src = if (has_outer) odst else xs_arg;
    if (has_store) rem = try addSet(&store, dst, dst_init_src, rem);
    const reentry_copy = if (reentry) try store.addLocal(.{ .layout_idx = scalar_lay }) else inv_arg;
    var acc_init_src: [2]LocalId = .{ inv_arg, inv_arg };
    {
        var s = n_reds;
        while (s > 0) {
            s -= 1;
            acc_init_src[s] = if (reentry and s == n_reds - 1)
                reentry_copy
            else if (has_outer)
                oacc[s]
            else
                acc_init[s];
            rem = try addSet(&store, acc[s], acc_init_src[s], rem);
        }
    }
    rem = try addSet(&store, iv, start_arg, rem);
    if (reentry) rem = try addRefCopy(&store, reentry_copy, live_t, rem);

    var join_params: [4]LocalId = undefined;
    var n_params: usize = 0;
    join_params[n_params] = iv;
    n_params += 1;
    for (0..n_reds) |s| {
        join_params[n_params] = acc[s];
        n_params += 1;
    }
    if (has_store) {
        join_params[n_params] = dst;
        n_params += 1;
    }
    const join_stmt = try store.addCFStmt(.{ .join = .{
        .id = inner_join,
        .params = try store.addLocalSpan(join_params[0..n_params]),
        .body = cond_stmt,
        .remainder = rem,
    } }, origin);

    var top: CFStmtId = join_stmt;
    if (has_outer) {
        const outer_switch = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = ocond,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = join_stmt }}),
            .default_branch = outer_exit,
        } }, origin);
        const outer_cond_stmt = try store.addLowLevelStmt(ocond, .num_is_lt, &.{ oi, outer_n }, outer_switch, origin);

        var orem = try store.addCFStmt(.{ .jump = .{ .target = outer_join } }, origin);
        if (has_store) orem = try addSet(&store, odst, xs_arg, orem);
        var s = n_reds;
        while (s > 0) {
            s -= 1;
            orem = try addSet(&store, oacc[s], acc_init[s], orem);
        }
        orem = try addSet(&store, oi, zero_o, orem);

        var outer_params: [4]LocalId = undefined;
        var n_outer: usize = 0;
        outer_params[n_outer] = oi;
        n_outer += 1;
        for (0..n_reds) |r| {
            outer_params[n_outer] = oacc[r];
            n_outer += 1;
        }
        if (has_store) {
            outer_params[n_outer] = odst;
            n_outer += 1;
        }
        top = try store.addCFStmt(.{ .join = .{
            .id = outer_join,
            .params = try store.addLocalSpan(outer_params[0..n_outer]),
            .body = outer_cond_stmt,
            .remainder = orem,
        } }, origin);
        top = try addIntLit(&store, outer_n, spec.outer_trips, .u64, top);
        top = try addIntLit(&store, one_o, 1, .u64, top);
        top = try addIntLit(&store, zero_o, 0, .u64, top);
        // The body local read on loop re-entry must hold a value before the
        // first outer iteration, or the scalar program itself is undefined.
        if (reentry) top = try addIntLit(&store, live_t, @bitCast(@as(u64, 0x5a) & elemBitMask(ek)), scalar_lay, top);
    }

    // Pre-header.
    {
        var s = n_reds;
        while (s > 0) {
            s -= 1;
            top = try addIntLit(&store, acc_init[s], @bitCast(spec.init_acc[s] & elemBitMask(ek)), scalar_lay, top);
        }
    }
    if (uses_alias) top = try addRefCopy(&store, alias_l, xs_arg, top);
    if (spec.limit_minus_one) {
        top = try store.addLowLevelStmt(limit, .num_int_sub_wrap, &.{ len_l, one_pre }, top, origin);
        top = try addIntLit(&store, one_pre, 1, .u64, top);
        top = try store.addLowLevelStmt(len_l, .list_len, &.{xs_arg}, top, origin);
    } else {
        top = try store.addLowLevelStmt(limit, .list_len, &.{xs_arg}, top, origin);
    }

    const n_locals = store.getLocals().len;
    var all_locals: std.ArrayList(LocalId) = .empty;
    defer all_locals.deinit(allocator);
    try all_locals.ensureTotalCapacity(allocator, n_locals);
    for (0..n_locals) |i| {
        all_locals.appendAssumeCapacity(@fromBackingInt(@intCast(i)));
    }

    const ret_is_list = n_reds == 0;
    const proc_args: []const LocalId = if (uses_second)
        &.{ xs_arg, inv_arg, start_arg, ys_arg }
    else
        &.{ xs_arg, inv_arg, start_arg };
    const proc_id = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = .{ .bytes = @splat(0) },
        .args = try store.addLocalSpan(proc_args),
        .frame_locals = try store.addLocalSpan(all_locals.items),
        .ret_layout = if (ret_is_list) list_lay else scalar_lay,
        .body = .some(top),
    }, .none);

    return .{
        .store = store,
        .layouts = layouts,
        .proc_id = proc_id,
        .spec = spec,
        .n_reds = n_reds,
        .has_store = has_store,
        .ret_is_list = ret_is_list,
        .uses_second = uses_second,
        .join_stmt = join_stmt,
        .join_id = inner_join,
        .cond_stmt = cond_stmt,
        .header_switch = header_switch,
        .body_head = body_head,
        .exit_head = exit_head,
        .backedge_jump = backedge_jump,
        .entry_jump = entry_jump,
        .step_stmt = step_stmt,
        .iv = iv,
        .limit = limit,
        .start_arg = start_arg,
        .iv_next = iv_next,
        .acc = acc,
        .acc_init_src = acc_init_src,
        .dst = dst,
        .dst_next = dst_next,
        .dst_init_src = dst_init_src,
        .op_stmt = op_stmt,
        .op_target = op_target,
        .op_a0 = op_a0,
        .op_a1 = op_a1,
    };
}

/// Writes the plan `analyzeProc` would have to produce to vectorize `b`'s loop,
/// straight from the spec and without consulting the planner. For a legal loop
/// `verifyPlan` accepts it field for field (the hand-built tests check that);
/// for an illegal loop it is the forged plan a buggy planner would emit.
fn forgePlan(allocator: Allocator, b: *const BuiltLoop, can_rewrite_now: bool) Allocator.Error!LoopVectorize.Plan {
    const spec = &b.spec;
    std.debug.assert(spec.outer_trips == 0 and !spec.usesIndex(.iv_plus_one));
    const ek = spec.ek;
    const scalar_lay = ek.toScalarLayoutIdx();

    var loads: std.ArrayList(LoopVectorize.LoadSite) = .empty;
    errdefer loads.deinit(allocator);
    var stores: std.ArrayList(LoopVectorize.StoreSlot) = .empty;
    errdefer stores.deinit(allocator);
    var reductions: std.ArrayList(LoopVectorize.ReductionSlot) = .empty;
    errdefer reductions.deinit(allocator);
    var body_ops: std.ArrayList(LoopVectorize.BodyOp) = .empty;
    errdefer body_ops.deinit(allocator);

    var dst_read = false;
    for (spec.ops[0..spec.n_ops], 0..) |op, k| {
        const stmt = b.op_stmt[k];
        const target = b.op_target[k];
        switch (op) {
            .load => {
                if (b.has_store and @backingInt(b.op_a0[k]) == @backingInt(b.dst)) dst_read = true;
                try loads.append(allocator, .{ .stmt = stmt, .target = target, .list_local = b.op_a0[k], .elem_kind = ek });
                try body_ops.append(allocator, .{
                    .stmt = stmt,
                    .kind = .load,
                    .op = .list_get_unsafe,
                    .target = target,
                    .arg0 = b.op_a0[k],
                    .arg1 = b.op_a1[k],
                    .literal_value = null,
                });
            },
            .lit => |bits| try body_ops.append(allocator, .{
                .stmt = stmt,
                .kind = .literal,
                .op = null,
                .target = target,
                .arg0 = null,
                .arg1 = null,
                .literal_value = .{ .i64_literal = .{ .value = @bitCast(bits), .layout_idx = scalar_lay } },
            }),
            .copy => try body_ops.append(allocator, .{
                .stmt = stmt,
                .kind = .copy_local,
                .op = null,
                .target = target,
                .arg0 = b.op_a0[k],
                .arg1 = null,
                .literal_value = null,
            }),
            .un => |u| try body_ops.append(allocator, .{
                .stmt = stmt,
                .kind = .unary,
                .op = u.op,
                .target = target,
                .arg0 = b.op_a0[k],
                .arg1 = null,
                .literal_value = null,
            }),
            .bin => |bn| try body_ops.append(allocator, .{
                .stmt = stmt,
                .kind = .binary,
                .op = bn.op,
                .target = target,
                .arg0 = b.op_a0[k],
                .arg1 = b.op_a1[k],
                .literal_value = null,
            }),
            .red => |r| {
                try reductions.append(allocator, .{
                    .param_index = @intCast(1 + r.slot),
                    .param_local = b.op_a0[k],
                    .op = r.op,
                    .elem_kind = ek,
                    .update_stmt = stmt,
                    .rhs_local = b.op_a1[k],
                    .result_local = target,
                });
                try body_ops.append(allocator, .{
                    .stmt = stmt,
                    .kind = .reduction_update,
                    .op = r.op.toScalarOp(),
                    .target = target,
                    .arg0 = b.op_a0[k],
                    .arg1 = b.op_a1[k],
                    .literal_value = null,
                });
            },
            .store => {
                try stores.append(allocator, .{
                    .param_index = @intCast(1 + b.n_reds),
                    .param_local = b.dst,
                    .store_stmt = stmt,
                    .value_local = b.op_a1[k],
                    .result_local = target,
                    .elem_kind = ek,
                    .same_index_inplace = dst_read,
                });
                try body_ops.append(allocator, .{
                    .stmt = stmt,
                    .kind = .store,
                    .op = .list_set_in_place_unsafe,
                    .target = target,
                    .arg0 = b.dst,
                    .arg1 = b.op_a1[k],
                    .literal_value = null,
                });
            },
        }
    }

    const n_params = 1 + b.n_reds + @as(usize, if (b.has_store) 1 else 0);
    const param_inits = try allocator.alloc(LocalId, n_params);
    errdefer allocator.free(param_inits);
    param_inits[0] = b.start_arg;
    for (0..b.n_reds) |s| param_inits[1 + s] = b.acc_init_src[s];
    if (b.has_store) param_inits[1 + b.n_reds] = b.dst_init_src;

    const owned_loads = try loads.toOwnedSlice(allocator);
    errdefer allocator.free(owned_loads);
    const owned_stores = try stores.toOwnedSlice(allocator);
    errdefer allocator.free(owned_stores);
    const owned_reductions = try reductions.toOwnedSlice(allocator);
    errdefer allocator.free(owned_reductions);
    const owned_body_ops = try body_ops.toOwnedSlice(allocator);
    errdefer allocator.free(owned_body_ops);

    const candidates = try allocator.alloc(LoopVectorize.VectorLoopCandidate, 1);
    candidates[0] = .{
        .proc = b.proc_id,
        .join_stmt = b.join_stmt,
        .join_id = b.join_id,
        .cond_stmt = b.cond_stmt,
        .header_switch = b.header_switch,
        .true_is_branch = spec.true_is_branch,
        .iv_param_index = 0,
        .iv_local = b.iv,
        .limit_local = b.limit,
        .start_local = b.start_arg,
        .step_stmt = b.step_stmt,
        .step_result_local = b.iv_next,
        .body_head = b.body_head,
        .exit_head = b.exit_head,
        .backedge_jump = b.backedge_jump,
        .entry_jump = b.entry_jump,
        .loop_kind = if (b.has_store) .int_elemwise_map else .int_reduction,
        .elem_kind = ek,
        .lanes = ek.lanes(),
        .overflow_mode = .none,
        .proven_in_bounds = true,
        .can_rewrite_now = can_rewrite_now,
        .loads = owned_loads,
        .stores = owned_stores,
        .reductions = owned_reductions,
        .body_ops = owned_body_ops,
        .param_inits = param_inits,
    };
    return .{ .candidates = candidates };
}

// ---------------------------------------------------------------------------
// Program execution helpers
// ---------------------------------------------------------------------------

/// Concrete inputs for one execution of a built loop procedure.
const ProgramData = struct {
    xs_bytes: []const u8,
    ys_bytes: []const u8,
    len: usize,
    inv_bits: u64,
    start_val: u64,
    /// Initial refcount of `xs`: 1 = the procedure holds the only reference,
    /// 2 = one more owner exists outside the procedure.
    xs_rc: u32 = 1,
};

const RunOutcome = struct {
    res: EvalResult,
    lists: std.ArrayList(InterpList),

    fn deinit(self: *RunOutcome, allocator: Allocator) void {
        for (self.lists.items) |l| allocator.free(l.bytes);
        self.lists.deinit(allocator);
    }

    fn retBytes(self: *const RunOutcome) []const u8 {
        return self.lists.items[@intCast(self.res.ret_bits)].bytes;
    }

    /// Final contents of the in-place destination: the copy-on-write clone if
    /// one was made, else the argument list itself.
    fn destinationBytes(self: *const RunOutcome) []const u8 {
        return self.lists.items[self.lists.items.len - 1].bytes;
    }
};

fn runProgram(allocator: Allocator, b: *const BuiltLoop, data: ProgramData, rc_mode: RcMode) InterpError!RunOutcome {
    var lists: std.ArrayList(InterpList) = .empty;
    errdefer {
        for (lists.items) |l| allocator.free(l.bytes);
        lists.deinit(allocator);
    }
    {
        const xs_copy = try allocator.dupe(u8, data.xs_bytes);
        errdefer allocator.free(xs_copy);
        try lists.append(allocator, .{ .elem_kind = b.spec.ek, .bytes = xs_copy, .len = data.len, .rc = data.xs_rc });
    }
    if (b.uses_second) {
        const ys_copy = try allocator.dupe(u8, data.ys_bytes);
        errdefer allocator.free(ys_copy);
        try lists.append(allocator, .{ .elem_kind = b.spec.ek, .bytes = ys_copy, .len = data.len, .rc = 1 });
    }
    const args4 = [_]InterpVal{
        .{ .list_idx = 0 },
        .{ .scalar = data.inv_bits },
        .{ .scalar = data.start_val },
        .{ .list_idx = 1 },
    };
    const args: []const InterpVal = if (b.uses_second) args4[0..4] else args4[0..3];
    const res = try evalProc(allocator, &b.store, &b.layouts, b.proc_id, args, &lists, rc_mode);
    return .{ .res = res, .lists = lists };
}

/// Bit-exact agreement of two runs: the returned scalar (or the returned
/// list's bytes) and the final contents of every argument list.
fn outcomesAgree(b: *const BuiltLoop, a: *const RunOutcome, c: *const RunOutcome) bool {
    if (b.ret_is_list) {
        if (!std.mem.eql(u8, a.retBytes(), c.retBytes())) return false;
    } else if (a.res.ret_bits != c.res.ret_bits) {
        return false;
    }
    const n_args: usize = if (b.uses_second) 2 else 1;
    for (0..n_args) |i| {
        if (!std.mem.eql(u8, a.lists.items[i].bytes, c.lists.items[i].bytes)) return false;
    }
    return true;
}

/// After a post-ARC run every list must hold exactly the references that
/// outlive the procedure: the caller's extra owners plus the returned value.
/// Anything else is a leak, a double free, or a freed-but-returned list.
fn expectRefcountsBalanced(b: *const BuiltLoop, out: *const RunOutcome, xs_rc: u32) error{TestExpectedEqual}!void {
    for (out.lists.items, 0..) |l, i| {
        // Index 0 is `xs`; `ys` (index 1) and copy-on-write clones have no outside owner.
        var want: u32 = if (i == 0) xs_rc - 1 else 0;
        if (b.ret_is_list and i == out.res.ret_bits) want += 1;
        try testing.expectEqual(want, l.rc);
        try testing.expectEqual(want == 0, l.freed);
    }
}

// ---------------------------------------------------------------------------
// Random spec generation: a legal stream and an adversarial stream
// ---------------------------------------------------------------------------

/// One deliberately illegal or borderline feature injected into a generated loop.
const Variant = enum {
    /// Loads from a second list whose length the loop limit says nothing about.
    second_list,
    /// Loads through a pre-header alias (or the moved-from argument) of the list.
    aliased_list,
    /// Induction step literal 2 or 3.
    step_not_one,
    /// A load indexed by something other than the induction variable.
    non_iv_index,
    /// The accumulator or a reduction result read by another body op.
    acc_read_in_body,
    /// A body-defined local read after the loop.
    live_out_value,
    /// A counted outer loop around the loop.
    outer_loop,
    /// Outer loop whose next iteration reads a body-defined local on re-entry.
    outer_reentry_live_out,
};

const all_variants = [_]Variant{
    .second_list,
    .aliased_list,
    .step_not_one,
    .non_iv_index,
    .acc_read_in_body,
    .live_out_value,
    .outer_loop,
    .outer_reentry_live_out,
};
const variant_count = all_variants.len;

fn pickRedOp(rng: std.Random) ReductionOp {
    const ops = [_]ReductionOp{ .add_wrap, .bit_xor, .bit_or, .bit_and };
    return ops[rng.intRangeLessThan(usize, 0, ops.len)];
}

fn pickPureBinOp(rng: std.Random, ek: ElemKind, friendly: bool) LowLevel {
    if (ek.isFloat()) {
        const float_ops = [_]LowLevel{
            .num_float_add,
            .num_float_sub,
            .num_float_mul,
            .num_div_by,
        };
        return float_ops[rng.intRangeLessThan(usize, 0, float_ops.len)];
    }
    const ops = [_]LowLevel{
        .num_int_add_wrap,
        .num_int_sub_wrap,
        .num_int_mul_wrap,
        .num_bitwise_and,
        .num_bitwise_or,
        .num_bitwise_xor,
    };
    const op = ops[rng.intRangeLessThan(usize, 0, ops.len)];
    if (friendly and op == .num_int_mul_wrap) {
        switch (ek) {
            .u16, .i16, .u32, .i32 => {},
            .u8, .i8, .u64, .i64, .f32, .f64 => return .num_int_sub_wrap,
        }
    }
    return op;
}

fn pickPureUnOp(rng: std.Random, ek: ElemKind, friendly: bool) LowLevel {
    if (ek.isFloat()) {
        const float_ops = [_]LowLevel{ .num_negate, .num_abs, .num_sqrt };
        return float_ops[rng.intRangeLessThan(usize, 0, float_ops.len)];
    }
    const ops = [_]LowLevel{ .num_bitwise_not, .num_negate, .num_abs };
    const op = ops[rng.intRangeLessThan(usize, 0, ops.len)];
    if (friendly) {
        if (op == .num_negate and !ek.isSignedInt()) return .num_bitwise_not;
        if (op == .num_abs) {
            switch (ek) {
                .i8, .i16, .i32 => {},
                .u8, .u16, .u32, .u64, .i64, .f32, .f64 => return .num_bitwise_not,
            }
        }
    }
    return op;
}

/// Composes a random typed counted-loop spec from small primitives: a
/// stride-1 load, a random expression DAG (literals, `assign_ref` copies,
/// unary/binary ops), zero to two reductions, and an optional in-place store.
///
/// `friendly` biases element kind and op choice toward what `rewritePlan` can
/// emit today so most programs are actually executed as SIMD; without it all
/// eight integer widths and every op are drawn uniformly, which also exercises
/// the "planned but not rewritable yet" gating.
///
/// With `variant == null` the loop is legal and the planner must accept it.
fn randomSpec(rng: std.Random, friendly: bool, variant: ?Variant) LoopSpec {
    const Mode = struct { reds: usize, store: bool };
    const modes = [_]Mode{
        .{ .reds = 1, .store = false },
        .{ .reds = 2, .store = false },
        .{ .reds = 0, .store = true },
        .{ .reds = 1, .store = true },
    };
    var mode = modes[rng.intRangeLessThan(usize, 0, modes.len)];

    const AccRead = enum { none, acc_in_expr, store_red_result, red_feeds_red };
    var acc_read: AccRead = .none;
    if (variant) |v| switch (v) {
        .aliased_list => mode = if (rng.intRangeLessThan(u8, 0, 10) < 7) modes[3] else modes[rng.intRangeLessThan(usize, 0, 2)],
        .acc_read_in_body => switch (rng.intRangeLessThan(u8, 0, 3)) {
            0 => {
                acc_read = .acc_in_expr;
                if (mode.reds == 0) mode = modes[3];
            },
            1 => {
                acc_read = .store_red_result;
                mode = modes[3];
            },
            else => {
                acc_read = .red_feeds_red;
                mode = modes[1];
            },
        },
        .live_out_value, .outer_reentry_live_out => {
            if (mode.reds == 0) mode = modes[3];
        },
        .second_list, .step_not_one, .non_iv_index, .outer_loop => {},
    };

    const all_kinds = [_]ElemKind{ .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64 };
    const map_kinds = [_]ElemKind{ .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .f32, .f64 };
    const ek: ElemKind = if (mode.store and mode.reds == 0)
        map_kinds[rng.intRangeLessThan(usize, 0, map_kinds.len)]
    else if (!friendly)
        all_kinds[rng.intRangeLessThan(usize, 0, all_kinds.len)]
    else if (mode.store)
        all_kinds[rng.intRangeLessThan(usize, 0, 2)]
    else
        all_kinds[rng.intRangeLessThan(usize, 0, 6)];

    var spec = LoopSpec{ .ek = ek };
    var pool: [max_body_ops + 1]ValRef = undefined;
    var pool_len: usize = 0;
    pool[pool_len] = .inv;
    pool_len += 1;

    var first_list: ListRef = .primary;
    var first_index: IndexRef = .iv;
    var extra_second_load = false;
    if (variant) |v| switch (v) {
        .second_list => {
            if (rng.boolean()) first_list = .second else extra_second_load = true;
        },
        .aliased_list => {
            if (!mode.store) first_list = .alias;
        },
        .non_iv_index => {
            if (rng.intRangeLessThan(u8, 0, 4) == 0) {
                first_index = .iv_plus_one;
                spec.limit_minus_one = true;
            } else {
                first_index = .start_arg;
            }
        },
        .step_not_one, .acc_read_in_body, .live_out_value, .outer_loop, .outer_reentry_live_out => {},
    };

    const first_load = spec.push(.{ .load = .{ .list = first_list, .index = first_index } });
    pool[pool_len] = .{ .op = first_load };
    pool_len += 1;
    if (extra_second_load or rng.intRangeLessThan(u8, 0, 5) == 0) {
        const k = spec.push(.{ .load = .{ .list = if (extra_second_load) .second else .primary, .index = .iv } });
        pool[pool_len] = .{ .op = k };
        pool_len += 1;
    }

    const dag_depth = rng.intRangeAtMost(usize, 1, 4);
    for (0..dag_depth) |_| {
        const choice = rng.intRangeLessThan(u8, 0, 10);
        const k = if (choice < 2)
            spec.push(.{ .lit = rng.int(u64) & elemBitMask(ek) })
        else if (choice == 2)
            spec.push(.{ .copy = pool[rng.intRangeLessThan(usize, 0, pool_len)] })
        else if (choice < 5)
            spec.push(.{ .un = .{
                .op = pickPureUnOp(rng, ek, friendly),
                .a = pool[rng.intRangeLessThan(usize, 0, pool_len)],
            } })
        else
            spec.push(.{ .bin = .{
                .op = pickPureBinOp(rng, ek, friendly),
                .a = pool[rng.intRangeLessThan(usize, 0, pool_len)],
                .b = pool[rng.intRangeLessThan(usize, 0, pool_len)],
            } });
        pool[pool_len] = .{ .op = k };
        pool_len += 1;
    }

    var final_val = pool[pool_len - 1];
    const alt_val = pool[rng.intRangeLessThan(usize, 1, pool_len)];

    if (acc_read == .acc_in_expr) {
        const k = spec.push(.{ .bin = .{
            .op = if (rng.boolean()) .num_bitwise_xor else .num_int_add_wrap,
            .a = .{ .acc = 0 },
            .b = final_val,
        } });
        final_val = .{ .op = k };
    }

    // An aliased read is only observable after the in-place store, so that
    // variant moves the first reduction behind the store and feeds it a late load.
    const late_alias = variant != null and variant.? == .aliased_list and mode.store and mode.reds >= 1;

    if (mode.reds >= 1 and !late_alias) {
        _ = spec.push(.{ .red = .{
            .slot = 0,
            .op = pickRedOp(rng),
            .rhs = final_val,
            .acc_on_right = rng.intRangeLessThan(u8, 0, 4) == 0,
        } });
    }
    if (mode.reds == 2) {
        _ = spec.push(.{ .red = .{
            .slot = 1,
            .op = pickRedOp(rng),
            .rhs = if (acc_read == .red_feeds_red) .{ .red_result = 0 } else alt_val,
            .acc_on_right = rng.intRangeLessThan(u8, 0, 4) == 0,
        } });
    }
    if (mode.store) {
        _ = spec.push(.{ .store = .{
            .val = if (acc_read == .store_red_result) .{ .red_result = 0 } else final_val,
        } });
    }
    if (late_alias) {
        const k = spec.push(.{ .load = .{ .list = if (rng.boolean()) .alias else .raw_xs, .index = .iv } });
        _ = spec.push(.{ .red = .{ .slot = 0, .op = pickRedOp(rng), .rhs = .{ .op = k }, .acc_on_right = false } });
    }

    spec.step_op = if (rng.boolean()) .num_int_add_proven_cannot_overflow else .num_int_add_wrap;
    spec.true_is_branch = rng.boolean();
    spec.init_acc = .{ rng.int(u64) & elemBitMask(ek), rng.int(u64) & elemBitMask(ek) };

    if (variant) |v| switch (v) {
        .step_not_one => spec.step_literal = rng.intRangeAtMost(i64, 2, 3),
        .live_out_value => {
            spec.live_out = .exit_reads_body_local;
            spec.live_out_op = if (rng.boolean() and final_val == .op) final_val.op else first_load;
            if (rng.intRangeLessThan(u8, 0, 4) == 0) spec.outer_trips = rng.intRangeAtMost(u8, 1, 3);
        },
        .outer_loop => spec.outer_trips = rng.intRangeAtMost(u8, 1, 3),
        .outer_reentry_live_out => {
            spec.outer_trips = rng.intRangeAtMost(u8, 2, 3);
            spec.live_out = .reentry_reads_body_local;
            spec.live_out_op = first_load;
        },
        .second_list, .aliased_list, .non_iv_index, .acc_read_in_body => {},
    };
    return spec;
}

// ---------------------------------------------------------------------------
// Differential fuzzer
// ---------------------------------------------------------------------------

/// Regression switch for a miscompile fixed after commit 3e63e7763f; keep it
/// `false`.
///
/// At that commit the planner accepted an inner loop whose `remainder` reads a
/// body-defined local from the previous outer iteration
/// (`Variant.outer_reentry_live_out`); the rewritten loop then left that local
/// stale whenever the SIMD main loop consumed every element, and scalar and
/// SIMD results differed. The planner now scans the loop's own `remainder`
/// when an outer loop re-enters it. Setting this to `true` counts such
/// divergences in `FuzzCounters.known_reentry_miscompiles` instead of failing,
/// which is only useful for bisecting against the old pass.
const tolerate_known_reentry_live_out_miscompile = false;

/// What the differential fuzzer actually covered. Every field is a count of
/// generated programs.
const FuzzCounters = struct {
    programs: usize = 0,
    legal_programs: usize = 0,
    adversarial_programs: usize = 0,
    /// Accepted by the planner (and certified) but outside what `rewritePlan`
    /// can emit today; these are never executed.
    accepted_not_rewritable: usize = 0,
    /// Rewritten to SIMD and executed through both oracles.
    rewritten_and_executed: usize = 0,
    /// Executed at least one `simd_load_16_unchecked` (a real vector iteration).
    executed_simd_load: usize = 0,
    /// Executed at least one `simd_store_16_unchecked`.
    executed_simd_store: usize = 0,
    /// Executed a vector iteration from a non-zero start index.
    executed_simd_nonzero_start: usize = 0,
    /// Executed a vector iteration inside an outer loop.
    executed_simd_in_outer_loop: usize = 0,
    /// Adversarial programs the planner rejected.
    adversarial_rejected: usize = 0,
    /// Adversarial programs the planner accepted (borderline-legal variants).
    adversarial_accepted: usize = 0,
    /// Adversarial programs whose scalar execution is itself undefined.
    adversarial_scalar_undefined: usize = 0,
    adversarial_by_variant: [variant_count]usize = @splat(0),
    rejected_by_variant: [variant_count]usize = @splat(0),
    /// Read-only loops run over a list that has a second owner (refcount 2).
    shared_readonly_runs: usize = 0,
    /// In-place loops run over a shared destination, where the SIMD store must
    /// copy-on-write (compared against the scalar result on a private copy).
    shared_destination_runs: usize = 0,
    /// Shared-destination runs in which the copy-on-write clone actually happened.
    shared_destination_cow_clones: usize = 0,
    /// Rewritten programs whose ARC-inserted LIR was executed with live refcounts.
    post_arc_simd_runs: usize = 0,
    /// Scalar programs whose ARC-inserted LIR was executed with live refcounts.
    post_arc_scalar_runs: usize = 0,
    known_reentry_miscompiles: usize = 0,
};

fn isScalarUndefined(err: InterpError) bool {
    return err == error.OutOfBounds or err == error.UninitializedLocal or err == error.StepLimitExceeded;
}

/// Generates `n_programs` loop procedures from one PRNG seed and checks each
/// against the planner, the certifier, the rewriter, ARC, and the reference
/// interpreter.
///
/// Legal stream: the planner must accept and the certifier must agree.
/// Adversarial stream: the planner may reject; if it accepts, the certifier
/// must agree and scalar and SIMD execution must be bit-identical, exactly as
/// for a legal loop. An over-accepting planner therefore fails here.
fn runDifferentialFuzz(seed: u64, n_programs: usize, c: *FuzzCounters) (Allocator.Error || InterpError || LoopVectorize.VerifyError || error{ TestUnexpectedResult, TestExpectedEqual, ScalarSimdMismatch })!void {
    const allocator = testing.allocator;
    var prng = std.Random.DefaultPrng.init(seed);
    const rng = prng.random();

    const edge_lens = [_]usize{ 0, 1, 2, 3, 4, 7, 8, 9, 15, 16, 17, 31, 32, 33, 63, 64, 65 };

    for (0..n_programs) |program_index| {
        const adversarial = program_index % 5 >= 3;
        const variant: ?Variant = if (adversarial)
            all_variants[rng.intRangeLessThan(usize, 0, variant_count)]
        else
            null;
        const friendly = rng.intRangeLessThan(u8, 0, 4) != 0;
        const spec = randomSpec(rng, friendly, variant);

        errdefer std.debug.print(
            "differential fuzz failure: seed=0x{x} program_index={d} variant={s} elem={s} ops={d} outer_trips={d}\n",
            .{ seed, program_index, if (variant) |v| @tagName(v) else "legal", @tagName(spec.ek), spec.n_ops, spec.outer_trips },
        );

        c.programs += 1;
        if (adversarial) {
            c.adversarial_programs += 1;
            c.adversarial_by_variant[@backingInt(variant.?)] += 1;
        } else {
            c.legal_programs += 1;
        }

        var built = try buildLoop(allocator, spec);
        defer built.deinit();

        var plan = try LoopVectorize.analyzeProc(allocator, &built.store, &built.layouts, built.proc_id);
        defer plan.deinit(allocator);

        if (plan.candidates.len == 0) {
            // Rejecting a legal loop is a coverage regression; rejecting an
            // adversarial one is always sound.
            try testing.expect(adversarial);
            c.adversarial_rejected += 1;
            c.rejected_by_variant[@backingInt(variant.?)] += 1;
            continue;
        }
        try testing.expectEqual(@as(usize, 1), plan.candidates.len);
        if (adversarial) c.adversarial_accepted += 1;

        // Whatever the planner accepts, the certifier must independently accept.
        try LoopVectorize.verifyPlan(allocator, &built.store, &built.layouts, &plan);

        if (!plan.candidates[0].can_rewrite_now) {
            try testing.expectEqual(@as(usize, 0), try LoopVectorize.rewritePlan(allocator, &built.store, &plan));
            c.accepted_not_rewritable += 1;
            continue;
        }

        var list_len = if (program_index < edge_lens.len * 4)
            edge_lens[program_index % edge_lens.len]
        else
            rng.intRangeAtMost(usize, 0, 65);
        if (spec.limit_minus_one and list_len == 0) list_len = 1;

        const eb: usize = spec.ek.elemBytes();
        const xs_bytes = try allocator.alloc(u8, list_len * eb);
        defer allocator.free(xs_bytes);
        rng.bytes(xs_bytes);
        const ys_bytes = try allocator.alloc(u8, list_len * eb);
        defer allocator.free(ys_bytes);
        rng.bytes(ys_bytes);

        const start_val: u64 = switch (rng.intRangeLessThan(u8, 0, 12)) {
            0, 1, 2, 3, 4, 5 => 0,
            6, 7, 8 => if (list_len > 0) rng.intRangeLessThan(u64, 0, list_len) else 0,
            9 => list_len,
            10 => list_len + rng.intRangeAtMost(u64, 1, 5),
            11 => std.math.maxInt(u64) - 3,
            else => unreachable, // intRangeLessThan(0, 12) only yields 0..11
        };

        // Ownership of `xs`:
        // - a destination that another local of the procedure still names is
        //   shared by construction (only reachable if the planner over-accepts);
        // - otherwise a quarter of read-only loops get a second outside owner;
        // - otherwise a sixth of in-place loops get one too, see `shared_dst`.
        const share_roll = rng.intRangeLessThan(u8, 0, 12);
        const aliased_dst = spec.destinationIsAliased();
        const shared_readonly = !built.has_store and share_roll < 3;

        const data = ProgramData{
            .xs_bytes = xs_bytes,
            .ys_bytes = ys_bytes,
            .len = list_len,
            .inv_bits = rng.int(u64) & elemBitMask(spec.ek),
            .start_val = start_val,
            .xs_rc = if (aliased_dst or shared_readonly) 2 else 1,
        };

        // 1) Scalar oracle before the rewrite.
        var scalar = runProgram(allocator, &built, data, .static) catch |err| {
            if (adversarial and isScalarUndefined(err)) {
                c.adversarial_scalar_undefined += 1;
                continue;
            }
            return err;
        };
        defer scalar.deinit(allocator);

        // 2) Rewrite to a 128-bit SIMD main loop + scalar epilogue.
        try testing.expectEqual(@as(usize, 1), try LoopVectorize.rewritePlan(allocator, &built.store, &plan));
        c.rewritten_and_executed += 1;

        // 3) SIMD oracle after the rewrite.
        var simd = try runProgram(allocator, &built, data, .static);
        defer simd.deinit(allocator);

        const step_elems: usize = spec.ek.lanes() * @as(usize, plan.candidates[0].unrollFactor());
        const vector_iterations_expected = start_val < list_len and (list_len - start_val) >= step_elems;
        if (vector_iterations_expected) try testing.expect(simd.res.simd_loads_executed > 0);
        if (simd.res.simd_loads_executed > 0) {
            c.executed_simd_load += 1;
            if (start_val != 0) c.executed_simd_nonzero_start += 1;
            if (spec.outer_trips > 0) c.executed_simd_in_outer_loop += 1;
        }
        if (simd.res.simd_stores_executed > 0) c.executed_simd_store += 1;

        // 4) Bit-exact differential assertions.
        if (!outcomesAgree(&built, &scalar, &simd)) {
            if (tolerate_known_reentry_live_out_miscompile and spec.live_out == .reentry_reads_body_local) {
                c.known_reentry_miscompiles += 1;
                continue;
            }
            std.debug.print("scalar ret=0x{x} simd ret=0x{x}\n", .{ scalar.res.ret_bits, simd.res.ret_bits });
            return error.ScalarSimdMismatch;
        } else {
            try testing.expectEqual(@as(usize, 0), simd.res.cow_clones);
        }
        if (shared_readonly) c.shared_readonly_runs += 1;

        // 5) Real ARC insertion (+ ArcCertify in Debug) on the rewritten SIMD LIR,
        //    then execute the ARC-inserted LIR with live refcounts.
        _ = try Arc.insert(&built.store, &built.layouts, .{
            .roots = &.{built.proc_id},
            .prove_uniqueness = true,
        });
        if (aliased_dst) continue;

        var simd_arc = try runProgram(allocator, &built, data, .tracked);
        defer simd_arc.deinit(allocator);
        try testing.expect(outcomesAgree(&built, &scalar, &simd_arc));
        try expectRefcountsBalanced(&built, &simd_arc, data.xs_rc);
        // A uniquely owned destination must be updated in place: a clone here
        // means the rewrite made ARC keep a second reference alive.
        try testing.expectEqual(@as(usize, 0), simd_arc.res.cow_clones);
        c.post_arc_simd_runs += 1;

        // 6) The same for the scalar program, from a second identical build.
        //    This validates the refcount-tracking oracle against ARC on code the
        //    vectorizer never touched; one program in three is enough for that.
        if (program_index % 3 != 0) continue;
        var scalar_built = try buildLoop(allocator, spec);
        defer scalar_built.deinit();
        _ = try Arc.insert(&scalar_built.store, &scalar_built.layouts, .{
            .roots = &.{scalar_built.proc_id},
            .prove_uniqueness = true,
        });
        var scalar_arc = try runProgram(allocator, &scalar_built, data, .tracked);
        defer scalar_arc.deinit(allocator);
        try testing.expect(outcomesAgree(&built, &scalar, &scalar_arc));
        try expectRefcountsBalanced(&scalar_built, &scalar_arc, data.xs_rc);
        c.post_arc_scalar_runs += 1;
    }
}

/// Coverage floors for the fixed seed below, set roughly a quarter under the
/// counts measured at commit 3e63e7763f so that a legitimate planner change
/// has room, while a generator or oracle that silently stops exercising a
/// path fails the test.
const fuzz_floor = struct {
    const rewritten: usize = 250;
    const simd_load: usize = 140;
    const simd_store: usize = 50;
    const nonzero_start: usize = 25;
    const in_outer_loop: usize = 4;
    const adversarial_rejected: usize = 180;
    const adversarial_accepted: usize = 8;
    const not_rewritable: usize = 5;
    const shared_readonly: usize = 30;
    const post_arc: usize = 220;
    const post_arc_scalar: usize = 70;
    const per_variant: usize = 15;
};

test "differential fuzzer: 600 random loop programs from one PRNG seed (legal + adversarial), scalar vs 128-bit SIMD oracle, pre- and post-ARC" {
    var c: FuzzCounters = .{};
    try runDifferentialFuzz(0x2026_1203_b3a7_c2a2, 600, &c);

    // Coverage floors, so the fuzzer cannot silently stop testing anything.
    try testing.expectEqual(@as(usize, 600), c.programs);
    try testing.expectEqual(c.programs, c.legal_programs + c.adversarial_programs);
    try testing.expectEqual(c.adversarial_programs, c.adversarial_rejected + c.adversarial_accepted);
    try testing.expect(c.rewritten_and_executed >= fuzz_floor.rewritten);
    try testing.expect(c.executed_simd_load >= fuzz_floor.simd_load);
    try testing.expect(c.executed_simd_store >= fuzz_floor.simd_store);
    try testing.expect(c.executed_simd_nonzero_start >= fuzz_floor.nonzero_start);
    try testing.expect(c.executed_simd_in_outer_loop >= fuzz_floor.in_outer_loop);
    try testing.expect(c.adversarial_rejected >= fuzz_floor.adversarial_rejected);
    try testing.expect(c.adversarial_accepted >= fuzz_floor.adversarial_accepted);
    try testing.expect(c.accepted_not_rewritable >= fuzz_floor.not_rewritable);
    try testing.expect(c.shared_readonly_runs >= fuzz_floor.shared_readonly);
    try testing.expect(c.post_arc_simd_runs >= fuzz_floor.post_arc);
    try testing.expect(c.post_arc_scalar_runs >= fuzz_floor.post_arc_scalar);
    // Every adversarial variant must be generated, and every variant that is
    // illegal by construction must be rejected at least once.
    for (c.adversarial_by_variant) |n| try testing.expect(n >= fuzz_floor.per_variant);
    const always_illegal = [_]Variant{ .step_not_one, .non_iv_index, .acc_read_in_body, .live_out_value };
    for (always_illegal) |v| {
        try testing.expectEqual(c.adversarial_by_variant[@backingInt(v)], c.rejected_by_variant[@backingInt(v)]);
    }
    if (!tolerate_known_reentry_live_out_miscompile) {
        try testing.expectEqual(@as(usize, 0), c.known_reentry_miscompiles);
    }
}

// Adversarial P0 regression tests pinning every exploit from the independent review.

test "adversarial P0-3: killed limit, killed list, killed stride, and non-dominating diamond are all rejected" {
    const allocator = testing.allocator;
    const origin: StmtOrigin = .test_fixture;
    const join_id: JoinPointId = @fromBackingInt(1);

    const Kind = enum { kill_limit, kill_list, kill_one, diamond_len };
    inline for ([_]Kind{ .kill_limit, .kill_list, .kill_one, .diamond_len }) |k| {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();

        const list_u32 = try layouts.insertLayout(layout_mod.Layout.list(.u32));
        const xs = try store.addLocal(.{ .layout_idx = list_u32 });
        const flag = try store.addLocal(.{ .layout_idx = .bool });
        const limit = try store.addLocal(.{ .layout_idx = .u64 });
        const zero_iv = try store.addLocal(.{ .layout_idx = .u64 });
        const zero_acc = try store.addLocal(.{ .layout_idx = .u32 });
        const one = try store.addLocal(.{ .layout_idx = .u64 });
        const iv = try store.addLocal(.{ .layout_idx = .u64 });
        const acc = try store.addLocal(.{ .layout_idx = .u32 });
        const cond = try store.addLocal(.{ .layout_idx = .bool });
        const elem = try store.addLocal(.{ .layout_idx = .u32 });
        const acc_next = try store.addLocal(.{ .layout_idx = .u32 });
        const iv_next = try store.addLocal(.{ .layout_idx = .u64 });

        const backedge = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
        const set_acc_b = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = acc_next, .mode = .initialize_join_param, .next = backedge } }, origin);
        const set_iv_b = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = iv_next, .mode = .initialize_join_param, .next = set_acc_b } }, origin);
        const step_stmt = try store.addLowLevelStmt(iv_next, .num_int_add_wrap, &.{ iv, one }, set_iv_b, origin);
        const add_stmt = try store.addLowLevelStmt(acc_next, .num_int_add_wrap, &.{ acc, elem }, step_stmt, origin);
        const load_stmt = try store.addLowLevelStmt(elem, .list_get_unsafe, &.{ xs, iv }, add_stmt, origin);

        const exit_ret = try store.addCFStmt(.{ .ret = .{ .value = acc } }, origin);
        const hdr_sw = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = load_stmt }}),
            .default_branch = exit_ret,
        } }, origin);
        const cond_stmt = try store.addLowLevelStmt(cond, .num_is_lt, &.{ iv, limit }, hdr_sw, origin);

        const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
        const set_acc_0 = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = zero_acc, .mode = .initialize_join_param, .next = entry_jump } }, origin);
        const set_iv_0 = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = zero_iv, .mode = .initialize_join_param, .next = set_acc_0 } }, origin);
        const join_stmt = try store.addCFStmt(.{ .join = .{
            .id = join_id,
            .params = try store.addLocalSpan(&.{ iv, acc }),
            .body = cond_stmt,
            .remainder = set_iv_0,
        } }, origin);
        const init_acc = try store.addCFStmt(.{ .assign_literal = .{ .target = zero_acc, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u32 } }, .next = join_stmt } }, origin);
        const init_iv = try store.addCFStmt(.{ .assign_literal = .{ .target = zero_iv, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = init_acc } }, origin);
        var pre = init_iv;

        switch (k) {
            .kill_limit => {
                pre = try store.addCFStmt(.{ .assign_literal = .{ .target = limit, .value = .{ .i64_literal = .{ .value = 999_999, .layout_idx = .u64 } }, .next = pre } }, origin);
                pre = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = pre } }, origin);
                pre = try store.addLowLevelStmt(limit, .list_len, &.{xs}, pre, origin);
            },
            .kill_list => {
                pre = try store.addCFStmt(.{ .assign_list = .{ .target = xs, .elems = try store.addLocalSpan(&.{}), .next = pre } }, origin);
                pre = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = pre } }, origin);
                pre = try store.addLowLevelStmt(limit, .list_len, &.{xs}, pre, origin);
            },
            .kill_one => {
                pre = try store.addLowLevelStmt(one, .num_int_add_wrap, &.{ one, one }, pre, origin);
                pre = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = pre } }, origin);
                pre = try store.addLowLevelStmt(limit, .list_len, &.{xs}, pre, origin);
            },
            .diamond_len => {
                // `limit = list_len(xs)` ONLY on true branch; default branch sets `limit = 9999`!
                const br_true = try store.addLowLevelStmt(limit, .list_len, &.{xs}, pre, origin);
                const br_false = try store.addCFStmt(.{ .assign_literal = .{ .target = limit, .value = .{ .i64_literal = .{ .value = 9999, .layout_idx = .u64 } }, .next = pre } }, origin);
                const sw = try store.addCFStmt(.{ .switch_stmt = .{
                    .cond = flag,
                    .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = br_true }}),
                    .default_branch = br_false,
                } }, origin);
                pre = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = sw } }, origin);
            },
        }

        const proc_id = try store.addProcSpec(.{
            .name = LIR.Symbol.fromRaw(1),
            .identity = .{ .bytes = @splat(0) },
            .args = try store.addLocalSpan(&.{ xs, flag }),
            .ret_layout = .u32,
            .body = .some(pre),
        }, .none);

        var plan = try LoopVectorize.analyzeProc(allocator, &store, &layouts, proc_id);
        defer plan.deinit(allocator);
        try testing.expectEqual(@as(usize, 0), plan.candidates.len);
    }
}

test "adversarial P0-4..P0-9: iv_next use, live-out body local, limit overwrite, in-place iv, use-before-def, clobbered remainder" {
    const allocator = testing.allocator;
    const origin: StmtOrigin = .test_fixture;
    const join_id: JoinPointId = @fromBackingInt(1);

    const Exploit = enum {
        use_iv_next_in_body,
        live_out_body_local,
        overwrite_limit_in_body,
        mutate_iv_before_load,
        use_before_def_loop_carried,
        step_one_after_step_stmt,
        clobber_init_in_remainder,
    };

    inline for ([_]Exploit{
        .use_iv_next_in_body,
        .live_out_body_local,
        .overwrite_limit_in_body,
        .mutate_iv_before_load,
        .use_before_def_loop_carried,
        .step_one_after_step_stmt,
        .clobber_init_in_remainder,
    }) |ex| {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();

        const list_u64 = try layouts.insertLayout(layout_mod.Layout.list(.u64));
        const xs = try store.addLocal(.{ .layout_idx = list_u64 });
        const limit = try store.addLocal(.{ .layout_idx = .u64 });
        const zero_iv = try store.addLocal(.{ .layout_idx = .u64 });
        const acc_init = try store.addLocal(.{ .layout_idx = .u64 });
        const nine_hundred = try store.addLocal(.{ .layout_idx = .u64 });
        const carried = try store.addLocal(.{ .layout_idx = .u64 });
        const iv = try store.addLocal(.{ .layout_idx = .u64 });
        const acc = try store.addLocal(.{ .layout_idx = .u64 });
        const cond = try store.addLocal(.{ .layout_idx = .bool });
        const elem = try store.addLocal(.{ .layout_idx = .u64 });
        const tmp = try store.addLocal(.{ .layout_idx = .u64 });
        const acc_next = try store.addLocal(.{ .layout_idx = .u64 });
        const one = try store.addLocal(.{ .layout_idx = .u64 });
        const iv_next = try store.addLocal(.{ .layout_idx = .u64 });

        const backedge = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
        var body: CFStmtId = undefined;
        var exit_ret: CFStmtId = try store.addCFStmt(.{ .ret = .{ .value = acc } }, origin);

        switch (ex) {
            .use_iv_next_in_body => {
                const s_acc = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = acc_next, .mode = .initialize_join_param, .next = backedge } }, origin);
                const s_iv = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = iv_next, .mode = .initialize_join_param, .next = s_acc } }, origin);
                const add_acc = try store.addLowLevelStmt(acc_next, .num_int_add_wrap, &.{ acc, tmp }, s_iv, origin);
                const add_ivn = try store.addLowLevelStmt(tmp, .num_int_add_wrap, &.{ elem, iv_next }, add_acc, origin);
                const ld = try store.addLowLevelStmt(elem, .list_get_unsafe, &.{ xs, iv }, add_ivn, origin);
                const step = try store.addLowLevelStmt(iv_next, .num_int_add_wrap, &.{ iv, one }, ld, origin);
                body = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = step } }, origin);
            },
            .live_out_body_local => {
                exit_ret = try store.addCFStmt(.{ .ret = .{ .value = elem } }, origin);
                const s_acc = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = acc_next, .mode = .initialize_join_param, .next = backedge } }, origin);
                const s_iv = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = iv_next, .mode = .initialize_join_param, .next = s_acc } }, origin);
                const step = try store.addLowLevelStmt(iv_next, .num_int_add_wrap, &.{ iv, one }, s_iv, origin);
                const l1 = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = step } }, origin);
                const add_acc = try store.addLowLevelStmt(acc_next, .num_int_add_wrap, &.{ acc, elem }, l1, origin);
                body = try store.addLowLevelStmt(elem, .list_get_unsafe, &.{ xs, iv }, add_acc, origin);
            },
            .overwrite_limit_in_body => {
                const s_acc = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = acc_next, .mode = .initialize_join_param, .next = backedge } }, origin);
                const s_iv = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = iv_next, .mode = .initialize_join_param, .next = s_acc } }, origin);
                const kill_lim = try store.addCFStmt(.{ .assign_literal = .{ .target = limit, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = s_iv } }, origin);
                const step = try store.addLowLevelStmt(iv_next, .num_int_add_wrap, &.{ iv, one }, kill_lim, origin);
                const l1 = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = step } }, origin);
                const add_acc = try store.addLowLevelStmt(acc_next, .num_int_add_wrap, &.{ acc, elem }, l1, origin);
                body = try store.addLowLevelStmt(elem, .list_get_unsafe, &.{ xs, iv }, add_acc, origin);
            },
            .mutate_iv_before_load => {
                const s_acc = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = acc_next, .mode = .initialize_join_param, .next = backedge } }, origin);
                const s_iv = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = iv, .mode = .initialize_join_param, .next = s_acc } }, origin);
                const add_acc = try store.addLowLevelStmt(acc_next, .num_int_add_wrap, &.{ acc, elem }, s_iv, origin);
                const ld = try store.addLowLevelStmt(elem, .list_get_unsafe, &.{ xs, iv }, add_acc, origin);
                const step = try store.addLowLevelStmt(iv, .num_int_add_wrap, &.{ iv, one }, ld, origin);
                body = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = step } }, origin);
            },
            .use_before_def_loop_carried => {
                const s_acc = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = acc_next, .mode = .initialize_join_param, .next = backedge } }, origin);
                const s_iv = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = iv_next, .mode = .initialize_join_param, .next = s_acc } }, origin);
                const step = try store.addLowLevelStmt(iv_next, .num_int_add_wrap, &.{ iv, one }, s_iv, origin);
                const l1 = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = step } }, origin);
                // Define `carried` AFTER reading it in `acc_next = acc + carried`!
                const ld = try store.addLowLevelStmt(carried, .list_get_unsafe, &.{ xs, iv }, l1, origin);
                body = try store.addLowLevelStmt(acc_next, .num_int_add_wrap, &.{ acc, carried }, ld, origin);
            },
            .step_one_after_step_stmt => {
                const s_acc = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = acc_next, .mode = .initialize_join_param, .next = backedge } }, origin);
                const s_iv = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = iv_next, .mode = .initialize_join_param, .next = s_acc } }, origin);
                // Define `one = 1` AFTER `iv_next = iv + one`!
                const l1 = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = s_iv } }, origin);
                const step = try store.addLowLevelStmt(iv_next, .num_int_add_wrap, &.{ iv, one }, l1, origin);
                const add_acc = try store.addLowLevelStmt(acc_next, .num_int_add_wrap, &.{ acc, elem }, step, origin);
                body = try store.addLowLevelStmt(elem, .list_get_unsafe, &.{ xs, iv }, add_acc, origin);
            },
            .clobber_init_in_remainder => {
                const s_acc = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = acc_next, .mode = .initialize_join_param, .next = backedge } }, origin);
                const s_iv = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = iv_next, .mode = .initialize_join_param, .next = s_acc } }, origin);
                const step = try store.addLowLevelStmt(iv_next, .num_int_add_wrap, &.{ iv, one }, s_iv, origin);
                const l1 = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = step } }, origin);
                const add_acc = try store.addLowLevelStmt(acc_next, .num_int_add_wrap, &.{ acc, elem }, l1, origin);
                body = try store.addLowLevelStmt(elem, .list_get_unsafe, &.{ xs, iv }, add_acc, origin);
            },
        }

        const hdr_sw = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = body }}),
            .default_branch = exit_ret,
        } }, origin);
        const cond_stmt = try store.addLowLevelStmt(cond, .num_is_lt, &.{ iv, limit }, hdr_sw, origin);

        var rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
        if (ex == .clobber_init_in_remainder) {
            // Non-param `set_local` clobbering `acc_init` in `j.remainder`!
            rem = try store.addCFStmt(.{ .set_local = .{ .target = acc_init, .value = nine_hundred, .mode = .initialize_join_param, .next = rem } }, origin);
        }
        rem = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = acc_init, .mode = .initialize_join_param, .next = rem } }, origin);
        rem = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = zero_iv, .mode = .initialize_join_param, .next = rem } }, origin);

        const join_stmt = try store.addCFStmt(.{ .join = .{
            .id = join_id,
            .params = try store.addLocalSpan(&.{ iv, acc }),
            .body = cond_stmt,
            .remainder = rem,
        } }, origin);

        var entry = try store.addCFStmt(.{ .assign_literal = .{ .target = nine_hundred, .value = .{ .i64_literal = .{ .value = 900, .layout_idx = .u64 } }, .next = join_stmt } }, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = carried, .value = .{ .i64_literal = .{ .value = 42, .layout_idx = .u64 } }, .next = entry } }, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 5, .layout_idx = .u64 } }, .next = entry } }, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = acc_init, .value = .{ .i64_literal = .{ .value = 10, .layout_idx = .u64 } }, .next = entry } }, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero_iv, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = entry } }, origin);
        entry = try store.addLowLevelStmt(limit, .list_len, &.{xs}, entry, origin);

        const proc_id = try store.addProcSpec(.{
            .name = LIR.Symbol.fromRaw(1),
            .identity = .{ .bytes = @splat(0) },
            .args = try store.addLocalSpan(&.{xs}),
            .ret_layout = .u64,
            .body = .some(entry),
        }, .none);

        var plan = try LoopVectorize.analyzeProc(allocator, &store, &layouts, proc_id);
        defer plan.deinit(allocator);
        try testing.expectEqual(@as(usize, 0), plan.candidates.len);
    }
}

test "adversarial P0 (re-review): post-set_local overwrite of captured param_init in j.remainder is rejected" {
    const allocator = testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();

    const origin: StmtOrigin = .test_fixture;
    const join_id: JoinPointId = @fromBackingInt(1);
    const list_u8 = try layouts.insertLayout(layout_mod.Layout.list(.u8));

    const xs_short = try store.addLocal(.{ .layout_idx = list_u8 });
    const xs_long = try store.addLocal(.{ .layout_idx = list_u8 });
    const limit = try store.addLocal(.{ .layout_idx = .u64 });
    const tmp_list = try store.addLocal(.{ .layout_idx = list_u8 });
    const zero_iv = try store.addLocal(.{ .layout_idx = .u64 });
    const iv = try store.addLocal(.{ .layout_idx = .u64 });
    const dst = try store.addLocal(.{ .layout_idx = list_u8 });
    const cond = try store.addLocal(.{ .layout_idx = .bool });
    const elem = try store.addLocal(.{ .layout_idx = .u8 });
    const c1 = try store.addLocal(.{ .layout_idx = .u8 });
    const sum = try store.addLocal(.{ .layout_idx = .u8 });
    const dst_next = try store.addLocal(.{ .layout_idx = list_u8 });
    const one = try store.addLocal(.{ .layout_idx = .u64 });
    const iv_next = try store.addLocal(.{ .layout_idx = .u64 });

    const backedge = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
    const s_dst_b = try store.addCFStmt(.{ .set_local = .{ .target = dst, .value = dst_next, .mode = .initialize_join_param, .next = backedge } }, origin);
    const s_iv_b = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = iv_next, .mode = .initialize_join_param, .next = s_dst_b } }, origin);
    const step = try store.addLowLevelStmt(iv_next, .num_int_add_wrap, &.{ iv, one }, s_iv_b, origin);
    const l1 = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = step } }, origin);
    const st_stmt = try store.addLowLevelStmt(dst_next, .list_set_in_place_unsafe, &.{ dst, iv, sum }, l1, origin);
    const add_stmt = try store.addLowLevelStmt(sum, .num_int_add_wrap, &.{ elem, c1 }, st_stmt, origin);
    const lc1 = try store.addCFStmt(.{ .assign_literal = .{ .target = c1, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u8 } }, .next = add_stmt } }, origin);
    const ld_stmt = try store.addLowLevelStmt(elem, .list_get_unsafe, &.{ dst, iv }, lc1, origin);

    const exit_ret = try store.addCFStmt(.{ .ret = .{ .value = dst } }, origin);
    const hdr_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ld_stmt }}),
        .default_branch = exit_ret,
    } }, origin);
    const cond_stmt = try store.addLowLevelStmt(cond, .num_is_lt, &.{ iv, limit }, hdr_sw, origin);

    // Exploit in `j.remainder`: capture `tmp_list` (which holds `xs_short`), then overwrite
    // `tmp_list = xs_long` BEFORE `entry_jump`!
    const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
    const hijack = try store.addCFStmt(.{ .assign_ref = .{ .target = tmp_list, .op = .{ .kind = .local, .source = xs_long }, .next = entry_jump } }, origin);
    const s_dst_0 = try store.addCFStmt(.{ .set_local = .{ .target = dst, .value = tmp_list, .mode = .initialize_join_param, .next = hijack } }, origin);
    const s_iv_0 = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = zero_iv, .mode = .initialize_join_param, .next = s_dst_0 } }, origin);

    const join_stmt = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{ iv, dst }),
        .body = cond_stmt,
        .remainder = s_iv_0,
    } }, origin);
    const init_iv = try store.addCFStmt(.{ .assign_literal = .{ .target = zero_iv, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = join_stmt } }, origin);
    const init_tmp = try store.addCFStmt(.{ .assign_ref = .{ .target = tmp_list, .op = .{ .kind = .local, .source = xs_short }, .next = init_iv } }, origin);
    const len_stmt = try store.addLowLevelStmt(limit, .list_len, &.{xs_long}, init_tmp, origin);

    const proc_id = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = .{ .bytes = @splat(0) },
        .args = try store.addLocalSpan(&.{ xs_short, xs_long }),
        .ret_layout = list_u8,
        .body = .some(len_stmt),
    }, .none);

    var plan = try LoopVectorize.analyzeProc(allocator, &store, &layouts, proc_id);
    defer plan.deinit(allocator);
    try testing.expectEqual(@as(usize, 0), plan.candidates.len);
}

test "adversarial P1 (re-review): outer-loop backedge kill is rejected while clean 2D inner loop vectorizes and ARC-certifies" {
    const allocator = testing.allocator;
    const origin: StmtOrigin = .test_fixture;
    const outer_join: JoinPointId = @fromBackingInt(1);
    const inner_join: JoinPointId = @fromBackingInt(2);

    inline for ([_]bool{ true, false }) |kill_on_outer_backedge| {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();

        const list_u32 = try layouts.insertLayout(layout_mod.Layout.list(.u32));
        const xs = try store.addLocal(.{ .layout_idx = list_u32 });
        const outer_lim = try store.addLocal(.{ .layout_idx = .u64 });
        const inner_lim = try store.addLocal(.{ .layout_idx = .u64 });
        const zero_u64 = try store.addLocal(.{ .layout_idx = .u64 });
        const zero_u32 = try store.addLocal(.{ .layout_idx = .u32 });
        const one_u64 = try store.addLocal(.{ .layout_idx = .u64 });
        const outer_i = try store.addLocal(.{ .layout_idx = .u64 });
        const outer_acc = try store.addLocal(.{ .layout_idx = .u32 });
        const outer_cond = try store.addLocal(.{ .layout_idx = .bool });
        const outer_i_next = try store.addLocal(.{ .layout_idx = .u64 });
        const iv = try store.addLocal(.{ .layout_idx = .u64 });
        const acc = try store.addLocal(.{ .layout_idx = .u32 });
        const inner_cond = try store.addLocal(.{ .layout_idx = .bool });
        const elem = try store.addLocal(.{ .layout_idx = .u32 });
        const acc_next = try store.addLocal(.{ .layout_idx = .u32 });
        const iv_next = try store.addLocal(.{ .layout_idx = .u64 });

        // Outer loop backedge (reached from inner loop `exit_head`)
        var outer_back: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = outer_join } }, origin);
        outer_back = try store.addCFStmt(.{ .set_local = .{ .target = outer_acc, .value = acc, .mode = .initialize_join_param, .next = outer_back } }, origin);
        outer_back = try store.addCFStmt(.{ .set_local = .{ .target = outer_i, .value = outer_i_next, .mode = .initialize_join_param, .next = outer_back } }, origin);
        outer_back = try store.addLowLevelStmt(outer_i_next, .num_int_add_wrap, &.{ outer_i, one_u64 }, outer_back, origin);
        if (kill_on_outer_backedge) {
            // Mutate `xs` to an empty list on the outer-loop backedge so `inner_lim = list_len(xs)`
            // computed before the outer loop is INVALID on outer iteration 1!
            outer_back = try store.addCFStmt(.{ .assign_list = .{ .target = xs, .elems = try store.addLocalSpan(&.{}), .next = outer_back } }, origin);
        }

        // Inner counted reduction loop
        const inner_back = try store.addCFStmt(.{ .jump = .{ .target = inner_join } }, origin);
        const s_acc_b = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = acc_next, .mode = .initialize_join_param, .next = inner_back } }, origin);
        const s_iv_b = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = iv_next, .mode = .initialize_join_param, .next = s_acc_b } }, origin);
        const inner_step = try store.addLowLevelStmt(iv_next, .num_int_add_wrap, &.{ iv, one_u64 }, s_iv_b, origin);
        const inner_add = try store.addLowLevelStmt(acc_next, .num_int_add_wrap, &.{ acc, elem }, inner_step, origin);
        const inner_ld = try store.addLowLevelStmt(elem, .list_get_unsafe, &.{ xs, iv }, inner_add, origin);

        const inner_sw = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = inner_cond,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = inner_ld }}),
            .default_branch = outer_back,
        } }, origin);
        const inner_cond_stmt = try store.addLowLevelStmt(inner_cond, .num_is_lt, &.{ iv, inner_lim }, inner_sw, origin);

        const inner_entry = try store.addCFStmt(.{ .jump = .{ .target = inner_join } }, origin);
        const s_acc_0 = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = outer_acc, .mode = .initialize_join_param, .next = inner_entry } }, origin);
        const s_iv_0 = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = zero_u64, .mode = .initialize_join_param, .next = s_acc_0 } }, origin);
        const inner_join_stmt = try store.addCFStmt(.{ .join = .{
            .id = inner_join,
            .params = try store.addLocalSpan(&.{ iv, acc }),
            .body = inner_cond_stmt,
            .remainder = s_iv_0,
        } }, origin);

        const outer_ret = try store.addCFStmt(.{ .ret = .{ .value = outer_acc } }, origin);
        const outer_sw = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = outer_cond,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = inner_join_stmt }}),
            .default_branch = outer_ret,
        } }, origin);
        const outer_cond_stmt = try store.addLowLevelStmt(outer_cond, .num_is_lt, &.{ outer_i, outer_lim }, outer_sw, origin);

        const outer_entry = try store.addCFStmt(.{ .jump = .{ .target = outer_join } }, origin);
        const s_oacc_0 = try store.addCFStmt(.{ .set_local = .{ .target = outer_acc, .value = zero_u32, .mode = .initialize_join_param, .next = outer_entry } }, origin);
        const s_oi_0 = try store.addCFStmt(.{ .set_local = .{ .target = outer_i, .value = zero_u64, .mode = .initialize_join_param, .next = s_oacc_0 } }, origin);
        const outer_join_stmt = try store.addCFStmt(.{ .join = .{
            .id = outer_join,
            .params = try store.addLocalSpan(&.{ outer_i, outer_acc }),
            .body = outer_cond_stmt,
            .remainder = s_oi_0,
        } }, origin);

        var entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one_u64, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = outer_join_stmt } }, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero_u32, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u32 } }, .next = entry } }, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero_u64, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = entry } }, origin);
        entry = try store.addLowLevelStmt(inner_lim, .list_len, &.{xs}, entry, origin);

        const n_locals = store.getLocals().len;
        var all_locals: std.ArrayList(LocalId) = .empty;
        defer all_locals.deinit(allocator);
        for (0..n_locals) |i| try all_locals.append(allocator, @fromBackingInt(@intCast(i)));

        const proc_id = try store.addProcSpec(.{
            .name = LIR.Symbol.fromRaw(1),
            .identity = .{ .bytes = @splat(0) },
            .args = try store.addLocalSpan(&.{ xs, outer_lim }),
            .frame_locals = try store.addLocalSpan(all_locals.items),
            .ret_layout = .u32,
            .body = .some(entry),
        }, .none);

        var plan = try LoopVectorize.analyzeProc(allocator, &store, &layouts, proc_id);
        defer plan.deinit(allocator);

        if (kill_on_outer_backedge) {
            try testing.expectEqual(@as(usize, 0), plan.candidates.len);
        } else {
            try testing.expectEqual(@as(usize, 1), plan.candidates.len);
            try testing.expect(plan.candidates[0].can_rewrite_now);
            try LoopVectorize.verifyPlan(allocator, &store, &layouts, &plan);
            try testing.expectEqual(@as(usize, 1), try LoopVectorize.rewritePlan(allocator, &store, &plan));
            _ = try Arc.insert(&store, &layouts, .{ .roots = &.{proc_id}, .prove_uniqueness = true });
        }
    }
}

// ---------------------------------------------------------------------------
// Hand-built negative tests: one illegal loop per legality rule
// ---------------------------------------------------------------------------
//
// The random fuzzer above only finds an over-accepting planner when its
// adversarial stream happens to hit the right shape. These tests pin each
// legality rule deterministically. For every rule they check, in order:
//   1. the legal sibling loop is accepted, and the plan `forgePlan` writes for
//      it by hand passes `verifyPlan` (so the forged plans below are faithful);
//   2. the planner rejects the illegal loop;
//   3. the certifier rejects the plan a buggy planner would have emitted;
//   4. where the rewriter can express it, rewriting from that forged plan
//      makes scalar and SIMD execution observably differ.

const NegativeCase = enum {
    /// Load through an alias of the destination list, after the in-place store.
    aliased_load_after_store,
    /// Induction step `iv + 2`.
    step_two,
    /// Load indexed by a loop-invariant local instead of the induction variable.
    load_index_not_iv,
    /// The reduction's updated result is stored into the list (prefix sum).
    prefix_sum,
    /// The exit region reads a local defined in the loop body.
    live_out_body_local,
};

fn negativeSpec(case: NegativeCase, legal: bool) LoopSpec {
    var spec = LoopSpec{ .ek = .u8, .init_acc = .{ 7, 0 } };
    const e = spec.push(.{ .load = .{
        .list = .primary,
        .index = if (case == .load_index_not_iv and !legal) .start_arg else .iv,
    } });
    const add: ReductionOp = .add_wrap;
    switch (case) {
        .aliased_load_after_store => {
            if (legal) {
                const e2 = spec.push(.{ .load = .{ .list = .primary, .index = .iv } });
                const v = spec.push(.{ .bin = .{ .op = .num_int_add_wrap, .a = .{ .op = e }, .b = .inv } });
                _ = spec.push(.{ .store = .{ .val = .{ .op = v } } });
                _ = spec.push(.{ .red = .{ .slot = 0, .op = add, .rhs = .{ .op = e2 }, .acc_on_right = false } });
            } else {
                const v = spec.push(.{ .bin = .{ .op = .num_int_add_wrap, .a = .{ .op = e }, .b = .inv } });
                _ = spec.push(.{ .store = .{ .val = .{ .op = v } } });
                const late = spec.push(.{ .load = .{ .list = .alias, .index = .iv } });
                _ = spec.push(.{ .red = .{ .slot = 0, .op = add, .rhs = .{ .op = late }, .acc_on_right = false } });
            }
        },
        .step_two => {
            _ = spec.push(.{ .red = .{ .slot = 0, .op = add, .rhs = .{ .op = e }, .acc_on_right = false } });
            if (!legal) spec.step_literal = 2;
        },
        .load_index_not_iv => {
            _ = spec.push(.{ .red = .{ .slot = 0, .op = add, .rhs = .{ .op = e }, .acc_on_right = false } });
        },
        .prefix_sum => {
            _ = spec.push(.{ .red = .{ .slot = 0, .op = add, .rhs = .{ .op = e }, .acc_on_right = false } });
            _ = spec.push(.{ .store = .{ .val = if (legal) .{ .op = e } else .{ .red_result = 0 } } });
        },
        .live_out_body_local => {
            _ = spec.push(.{ .red = .{ .slot = 0, .op = add, .rhs = .{ .op = e }, .acc_on_right = false } });
            if (!legal) {
                spec.live_out = .exit_reads_body_local;
                spec.live_out_op = e;
            }
        },
    }
    return spec;
}

fn negativeCertifierError(case: NegativeCase) LoopVectorize.VerifyError {
    return switch (case) {
        .aliased_load_after_store => error.AliasingOrHazardViolation,
        .step_two => error.InvalidInductionStep,
        .load_index_not_iv => error.NonContiguousAccess,
        .prefix_sum => error.AliasingOrHazardViolation,
        .live_out_body_local => error.LiveOutBodyLocal,
    };
}

fn patternedBytes(comptime n: usize) [n]u8 {
    var out: [n]u8 = undefined;
    for (&out, 0..) |*x, i| x.* = @truncate(i * 7 + 3);
    return out;
}

test "hand-built negatives: aliasing, step != 1, non-iv index, prefix-sum dependence and live-out are rejected by planner and certifier" {
    const allocator = testing.allocator;
    const xs = patternedBytes(32);

    const cases = [_]NegativeCase{
        .aliased_load_after_store,
        .step_two,
        .load_index_not_iv,
        .prefix_sum,
        .live_out_body_local,
    };
    for (cases) |case| {
        errdefer std.debug.print("negative case failed: {s}\n", .{@tagName(case)});

        // 1) The legal sibling is accepted, and the hand-forged plan for it is
        //    exactly what the certifier re-derives.
        {
            var built = try buildLoop(allocator, negativeSpec(case, true));
            defer built.deinit();
            var plan = try LoopVectorize.analyzeProc(allocator, &built.store, &built.layouts, built.proc_id);
            defer plan.deinit(allocator);
            try testing.expectEqual(@as(usize, 1), plan.candidates.len);
            try testing.expect(plan.candidates[0].can_rewrite_now);
            try LoopVectorize.verifyPlan(allocator, &built.store, &built.layouts, &plan);

            var forged = try forgePlan(allocator, &built, true);
            defer forged.deinit(allocator);
            try LoopVectorize.verifyPlan(allocator, &built.store, &built.layouts, &forged);
        }

        var built = try buildLoop(allocator, negativeSpec(case, false));
        defer built.deinit();

        // 2) The planner rejects the illegal loop.
        var plan = try LoopVectorize.analyzeProc(allocator, &built.store, &built.layouts, built.proc_id);
        defer plan.deinit(allocator);
        try testing.expectEqual(@as(usize, 0), plan.candidates.len);

        // 3) The certifier rejects the plan an over-accepting planner would emit.
        var forged = try forgePlan(allocator, &built, true);
        defer forged.deinit(allocator);
        try testing.expectError(
            negativeCertifierError(case),
            LoopVectorize.verifyPlan(allocator, &built.store, &built.layouts, &forged),
        );

        // 4) Accepting it would miscompile (or trigger SharedMutationUB on aliased store).
        //    (The rewriter has no way to express a reduction result feeding a store,
        //    so the prefix-sum case stops at 3.)
        if (case == .prefix_sum) continue;
        const data = ProgramData{
            .xs_bytes = &xs,
            .ys_bytes = &xs,
            .len = xs.len,
            .inv_bits = 5,
            .start_val = 0,
            .xs_rc = if (case == .aliased_load_after_store) 2 else 1,
        };
        var scalar = try runProgram(allocator, &built, data, .static);
        defer scalar.deinit(allocator);
        try testing.expectEqual(@as(usize, 1), try LoopVectorize.rewritePlan(allocator, &built.store, &forged));
        if (case == .aliased_load_after_store) {
            // Unconditional in-place SIMD store into a shared/aliased list is UB under tracked RC.
            _ = try Arc.insert(&built.store, &built.layouts, .{ .roots = &.{built.proc_id}, .prove_uniqueness = true });
            try testing.expectError(error.SharedMutationUB, runProgram(allocator, &built, data, .tracked));
            continue;
        }
        if (runProgram(allocator, &built, data, .static)) |simd_outcome| {
            var simd = simd_outcome;
            defer simd.deinit(allocator);
            try testing.expect(simd.res.simd_loads_executed > 0);
            try testing.expect(!outcomesAgree(&built, &scalar, &simd));
        } else |err| {
            // Reading the body local the SIMD loop never assigned.
            try testing.expectEqual(error.UninitializedLocal, err);
            try testing.expectEqual(NegativeCase.live_out_body_local, case);
        }
    }
}

fn inPlaceAddSpec() LoopSpec {
    var spec = LoopSpec{ .ek = .u8 };
    const e = spec.push(.{ .load = .{ .list = .primary, .index = .iv } });
    const v = spec.push(.{ .bin = .{ .op = .num_int_add_wrap, .a = .{ .op = e }, .b = .inv } });
    _ = spec.push(.{ .store = .{ .val = .{ .op = v } } });
    return spec;
}

test "rewritten in-place map keeps a uniquely owned destination unique through ARC (no copy-on-write clone)" {
    const allocator = testing.allocator;
    const xs = patternedBytes(40);
    const data = ProgramData{ .xs_bytes = &xs, .ys_bytes = &xs, .len = xs.len, .inv_bits = 9, .start_val = 0 };

    var built = try buildLoop(allocator, inPlaceAddSpec());
    defer built.deinit();
    var plan = try LoopVectorize.analyzeProc(allocator, &built.store, &built.layouts, built.proc_id);
    defer plan.deinit(allocator);
    try testing.expectEqual(@as(usize, 1), plan.candidates.len);
    try LoopVectorize.verifyPlan(allocator, &built.store, &built.layouts, &plan);

    var scalar = try runProgram(allocator, &built, data, .static);
    defer scalar.deinit(allocator);
    try testing.expectEqual(@as(usize, 1), try LoopVectorize.rewritePlan(allocator, &built.store, &plan));

    // If the vector loop read the list through a local it no longer owns (for
    // example the original join parameter after it was moved into the vector
    // join parameter), ARC would have to keep a second reference alive across
    // the loop and the first SIMD store would clone the whole list.
    _ = try Arc.insert(&built.store, &built.layouts, .{ .roots = &.{built.proc_id}, .prove_uniqueness = true });
    var simd_arc = try runProgram(allocator, &built, data, .tracked);
    defer simd_arc.deinit(allocator);
    try testing.expect(simd_arc.res.simd_stores_executed >= 2);
    try testing.expect(outcomesAgree(&built, &scalar, &simd_arc));
    try testing.expectEqual(@as(usize, 0), simd_arc.res.cow_clones);
    try testing.expectEqual(@as(usize, 0), simd_arc.res.rc_ops_executed);
    try expectRefcountsBalanced(&built, &simd_arc, 1);
}

test "rewritten in-place map enforces unique ownership on simd_store_16_in_place_unchecked (Stage 2B.1)" {
    const allocator = testing.allocator;
    const xs = patternedBytes(40);
    var data = ProgramData{ .xs_bytes = &xs, .ys_bytes = &xs, .len = xs.len, .inv_bits = 9, .start_val = 0 };

    var built = try buildLoop(allocator, inPlaceAddSpec());
    defer built.deinit();
    var plan = try LoopVectorize.analyzeProc(allocator, &built.store, &built.layouts, built.proc_id);
    defer plan.deinit(allocator);
    try testing.expectEqual(@as(usize, 1), plan.candidates.len);
    try testing.expectEqual(@as(usize, 1), try LoopVectorize.rewritePlan(allocator, &built.store, &plan));
    _ = try Arc.insert(&built.store, &built.layouts, .{ .roots = &.{built.proc_id}, .prove_uniqueness = true });

    // `simd_store_16_in_place_unchecked` shares `list_set_in_place_unsafe`'s unconditional
    // unique-list contract: tracked RC flags shared mutation as UB with zero COW clones.
    data.xs_rc = 2;
    try testing.expectError(error.SharedMutationUB, runProgram(allocator, &built, data, .tracked));
}

test "Stage 2B.1: guarded unsigned checked_add reduction (non-overflow, vector overflow, horizontal overflow, epilogue overflow)" {
    const allocator = testing.allocator;

    const buildCheckedU64Sum = struct {
        fn build(alloc: Allocator, init_acc_val: u64) Allocator.Error!struct {
            store: LirStore,
            layouts: layout_mod.Store,
            proc_id: LirProcSpecId,
        } {
            var store = LirStore.init(alloc);
            errdefer store.deinit();
            var layouts = try layout_mod.Store.init(alloc, base.target.TargetUsize.native);
            errdefer layouts.deinit();

            const list_u64 = try layouts.insertList(.u64);
            const xs = try store.addLocal(.{ .layout_idx = list_u64 });
            const limit = try store.addLocal(.{ .layout_idx = .u64 });
            const zero_iv = try store.addLocal(.{ .layout_idx = .u64 });
            const init_acc = try store.addLocal(.{ .layout_idx = .u64 });
            const iv = try store.addLocal(.{ .layout_idx = .u64 });
            const acc = try store.addLocal(.{ .layout_idx = .u64 });
            const cond = try store.addLocal(.{ .layout_idx = .bool });
            const elem = try store.addLocal(.{ .layout_idx = .u64 });
            const acc_next = try store.addLocal(.{ .layout_idx = .u64 });
            const one = try store.addLocal(.{ .layout_idx = .u64 });
            const iv_next = try store.addLocal(.{ .layout_idx = .u64 });

            const join_id: JoinPointId = @fromBackingInt(1);
            const origin: StmtOrigin = .test_fixture;

            const backedge = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
            const set_acc_b = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = acc_next, .mode = .initialize_join_param, .next = backedge } }, origin);
            const set_iv_b = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = iv_next, .mode = .initialize_join_param, .next = set_acc_b } }, origin);
            const step_stmt = try store.addLowLevelStmt(iv_next, .num_int_add_proven_cannot_overflow, &.{ iv, one }, set_iv_b, origin);
            const lit_one = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = step_stmt } }, origin);
            const add_stmt = try store.addLowLevelStmt(acc_next, .num_int_add_crash_on_overflow, &.{ acc, elem }, lit_one, origin);
            const load_stmt = try store.addLowLevelStmt(elem, .list_get_unsafe, &.{ xs, iv }, add_stmt, origin);

            const exit_ret = try store.addCFStmt(.{ .ret = .{ .value = acc } }, origin);
            const hdr_sw = try store.addCFStmt(.{ .switch_stmt = .{
                .cond = cond,
                .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = load_stmt }}),
                .default_branch = exit_ret,
            } }, origin);
            const cond_stmt = try store.addLowLevelStmt(cond, .num_is_lt, &.{ iv, limit }, hdr_sw, origin);

            const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
            const set_acc_0 = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = init_acc, .mode = .initialize_join_param, .next = entry_jump } }, origin);
            const set_iv_0 = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = zero_iv, .mode = .initialize_join_param, .next = set_acc_0 } }, origin);
            const join_stmt = try store.addCFStmt(.{ .join = .{
                .id = join_id,
                .params = try store.addLocalSpan(&.{ iv, acc }),
                .body = cond_stmt,
                .remainder = set_iv_0,
            } }, origin);
            const init_acc_stmt = try store.addCFStmt(.{ .assign_literal = .{ .target = init_acc, .value = .{ .i64_literal = .{ .value = @bitCast(init_acc_val), .layout_idx = .u64 } }, .next = join_stmt } }, origin);
            const init_iv_stmt = try store.addCFStmt(.{ .assign_literal = .{ .target = zero_iv, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = init_acc_stmt } }, origin);
            const len_stmt = try store.addLowLevelStmt(limit, .list_len, &.{xs}, init_iv_stmt, origin);

            const proc_id = try store.addProcSpec(.{
                .name = store.freshSyntheticSymbol(),
                .identity = .{ .bytes = @splat(0) },
                .args = try store.addLocalSpan(&.{xs}),
                .frame_locals = try store.addLocalSpan(&.{ xs, limit, zero_iv, init_acc, iv, acc, cond, elem, acc_next, one, iv_next }),
                .body = .some(len_stmt),
                .ret_layout = .u64,
                .abi = .roc,
            }, base.SourceLoc.none);
            return .{ .store = store, .layouts = layouts, .proc_id = proc_id };
        }
    }.build;

    const Case = struct {
        init_acc: u64,
        vals: []const u64,
        expect_overflow: bool,
        min_simd_loads: usize = 0,
    };
    const cases = [_]Case{
        // Short input (< 8 elems) cleanly runs scalar epilogue only.
        .{ .init_acc = 10, .vals = &.{ 1, 2, 3, 4, 5, 6, 7 }, .expect_overflow = false, .min_simd_loads = 0 },
        // Normal sum (11 elems exercises 4x-unrolled SIMD loop + scalar epilogue).
        .{ .init_acc = 10, .vals = &.{ 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11 }, .expect_overflow = false, .min_simd_loads = 4 },
        // In-loop vector lane overflow on trip 2 -> triggers `ovf_replay_jump` into scalar crash.
        .{ .init_acc = 0, .vals = &.{ std.math.maxInt(u64) - 2, 1, 0, 0, 0, 0, 0, 0, 5, 1, 0, 0, 0, 0, 0, 0 }, .expect_overflow = true },
        // No in-loop lane overflow, but post-loop tree combine (`acc0 + acc1`) overflows!
        .{ .init_acc = 0, .vals = &.{ std.math.maxInt(u64) - 2, 0, 5, 0, 0, 0, 0, 0 }, .expect_overflow = true },
        // No in-loop or first-level combine overflow, but top-level tree combine (`s01 + s23`) overflows!
        .{ .init_acc = 0, .vals = &.{ 0, 0, std.math.maxInt(u64) - 3, 0, 0, 0, 10, 0 }, .expect_overflow = true },
        // No vector-loop or tree-combine overflow, but horizontal fold (`lane0 + lane1`) overflows!
        .{ .init_acc = 0, .vals = &.{ std.math.maxInt(u64) - 5, 10, 0, 0, 0, 0, 0, 0 }, .expect_overflow = true },
        // No vector-loop/combine/lane0+lane1 overflow, but `init_acc + lane0` overflows!
        .{ .init_acc = std.math.maxInt(u64) - 1, .vals = &.{ 3, 0, 0, 0, 0, 0, 0, 0 }, .expect_overflow = true },
        // Vector loop + combine + horizontal fold succeed, epilogue element overflows!
        .{ .init_acc = 0, .vals = &.{ 1, 2, 3, 4, 5, 6, 7, 8, std.math.maxInt(u64) - 10 }, .expect_overflow = true },
    };

    for (cases) |tc| {
        var env = try buildCheckedU64Sum(allocator, tc.init_acc);
        defer env.store.deinit();
        defer env.layouts.deinit();

        const raw_bytes = try allocator.alloc(u8, tc.vals.len * 8);
        defer allocator.free(raw_bytes);
        for (tc.vals, 0..) |v, i| {
            std.mem.writeInt(u64, raw_bytes[i * 8 ..][0..8], v, .little);
        }

        var lists_before: std.ArrayList(InterpList) = .empty;
        defer {
            for (lists_before.items) |l| allocator.free(l.bytes);
            lists_before.deinit(allocator);
        }
        try lists_before.append(allocator, .{ .elem_kind = .u64, .bytes = try allocator.dupe(u8, raw_bytes), .len = tc.vals.len, .rc = 1 });
        const scalar_res = evalProc(allocator, &env.store, &env.layouts, env.proc_id, &.{.{ .list_idx = 0 }}, &lists_before, .static);

        var plan = try LoopVectorize.analyzeProc(allocator, &env.store, &env.layouts, env.proc_id);
        defer plan.deinit(allocator);
        try testing.expectEqual(@as(usize, 1), plan.candidates.len);
        try testing.expectEqual(LoopVectorize.LoopKind.int_checked_guarded, plan.candidates[0].loop_kind);
        try testing.expect(plan.candidates[0].can_rewrite_now);
        try LoopVectorize.verifyPlan(allocator, &env.store, &env.layouts, &plan);
        try testing.expectEqual(@as(usize, 1), try LoopVectorize.rewritePlan(allocator, &env.store, &plan));
        _ = try Arc.insert(&env.store, &env.layouts, .{ .roots = &.{env.proc_id}, .prove_uniqueness = true });

        var lists_after: std.ArrayList(InterpList) = .empty;
        defer {
            for (lists_after.items) |l| allocator.free(l.bytes);
            lists_after.deinit(allocator);
        }
        try lists_after.append(allocator, .{ .elem_kind = .u64, .bytes = try allocator.dupe(u8, raw_bytes), .len = tc.vals.len, .rc = 1 });
        const simd_res = evalProc(allocator, &env.store, &env.layouts, env.proc_id, &.{.{ .list_idx = 0 }}, &lists_after, .tracked);

        if (tc.expect_overflow) {
            try testing.expectError(error.IntegerOverflow, scalar_res);
            try testing.expectError(error.IntegerOverflow, simd_res);
        } else {
            const sr = try scalar_res;
            const vr = try simd_res;
            try testing.expectEqual(sr.ret_bits, vr.ret_bits);
            try testing.expect(vr.simd_loads_executed >= tc.min_simd_loads);
        }
    }
}

test "outer-loop re-entry read of an inner body local is not vectorized into a stale read" {
    const allocator = testing.allocator;
    const xs = patternedBytes(16);
    const data = ProgramData{ .xs_bytes = &xs, .ys_bytes = &xs, .len = xs.len, .inv_bits = 0, .start_val = 0 };

    var spec = LoopSpec{ .ek = .u8, .init_acc = .{ 7, 0 } };
    const e = spec.push(.{ .load = .{ .list = .primary, .index = .iv } });
    _ = spec.push(.{ .red = .{ .slot = 0, .op = .add_wrap, .rhs = .{ .op = e }, .acc_on_right = false } });
    spec.outer_trips = 2;
    spec.live_out = .reentry_reads_body_local;
    spec.live_out_op = e;

    var built = try buildLoop(allocator, spec);
    defer built.deinit();
    var plan = try LoopVectorize.analyzeProc(allocator, &built.store, &built.layouts, built.proc_id);
    defer plan.deinit(allocator);

    // A planner whose exit-region scan covers the loop's own `remainder` rejects this loop.
    if (plan.candidates.len == 0) return;

    var scalar = try runProgram(allocator, &built, data, .static);
    defer scalar.deinit(allocator);
    try testing.expectEqual(@as(usize, 1), try LoopVectorize.rewritePlan(allocator, &built.store, &plan));
    var simd = try runProgram(allocator, &built, data, .static);
    defer simd.deinit(allocator);
    const agree = outcomesAgree(&built, &scalar, &simd);

    if (tolerate_known_reentry_live_out_miscompile) {
        // Documents the miscompile at 3e63e7763f: the second outer iteration seeds
        // the accumulator from the last element in scalar code, but from the
        // stale pre-loop value after the rewrite.
        try testing.expect(!agree);
    } else {
        try testing.expect(agree);
    }
}

test "Stage 2B.1a: multi-reduction checked_add horizontal fold replays scalar loop without emitting fold traps" {
    const allocator = testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
    defer layouts.deinit();

    const list_u32 = try layouts.insertList(.u32);
    const xs = try store.addLocal(.{ .layout_idx = list_u32 });
    const ys = try store.addLocal(.{ .layout_idx = list_u32 });
    const limit = try store.addLocal(.{ .layout_idx = .u64 });
    const zero_iv = try store.addLocal(.{ .layout_idx = .u64 });
    const init_a0 = try store.addLocal(.{ .layout_idx = .u32 });
    const init_a1 = try store.addLocal(.{ .layout_idx = .u32 });
    const iv = try store.addLocal(.{ .layout_idx = .u64 });
    const a0 = try store.addLocal(.{ .layout_idx = .u32 });
    const a1 = try store.addLocal(.{ .layout_idx = .u32 });
    const cond = try store.addLocal(.{ .layout_idx = .bool });
    const e0 = try store.addLocal(.{ .layout_idx = .u32 });
    const e1 = try store.addLocal(.{ .layout_idx = .u32 });
    const a0_next = try store.addLocal(.{ .layout_idx = .u32 });
    const a1_next = try store.addLocal(.{ .layout_idx = .u32 });
    const one = try store.addLocal(.{ .layout_idx = .u64 });
    const iv_next = try store.addLocal(.{ .layout_idx = .u64 });
    const res = try store.addLocal(.{ .layout_idx = .u32 });

    const join_id: JoinPointId = @fromBackingInt(1);
    const origin: StmtOrigin = .test_fixture;

    const back = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
    const set_a1_b = try store.addCFStmt(.{ .set_local = .{ .target = a1, .value = a1_next, .mode = .initialize_join_param, .next = back } }, origin);
    const set_a0_b = try store.addCFStmt(.{ .set_local = .{ .target = a0, .value = a0_next, .mode = .initialize_join_param, .next = set_a1_b } }, origin);
    const set_iv_b = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = iv_next, .mode = .initialize_join_param, .next = set_a0_b } }, origin);
    const step_stmt = try store.addLowLevelStmt(iv_next, .num_int_add_proven_cannot_overflow, &.{ iv, one }, set_iv_b, origin);
    const add1 = try store.addLowLevelStmt(a1_next, .num_int_add_crash_on_overflow, &.{ a1, e1 }, step_stmt, origin);
    const add0 = try store.addLowLevelStmt(a0_next, .num_int_add_crash_on_overflow, &.{ a0, e0 }, add1, origin);
    const ld1 = try store.addLowLevelStmt(e1, .list_get_unsafe, &.{ ys, iv }, add0, origin);
    const ld0 = try store.addLowLevelStmt(e0, .list_get_unsafe, &.{ xs, iv }, ld1, origin);

    const exit_ret = try store.addCFStmt(.{ .ret = .{ .value = res } }, origin);
    const exit_xor = try store.addLowLevelStmt(res, .num_bitwise_xor, &.{ a0, a1 }, exit_ret, origin);
    const hdr_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ld0 }}),
        .default_branch = exit_xor,
    } }, origin);
    const cond_stmt = try store.addLowLevelStmt(cond, .num_is_lt, &.{ iv, limit }, hdr_sw, origin);

    const entry_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
    const set_a1_0 = try store.addCFStmt(.{ .set_local = .{ .target = a1, .value = init_a1, .mode = .initialize_join_param, .next = entry_jump } }, origin);
    const set_a0_0 = try store.addCFStmt(.{ .set_local = .{ .target = a0, .value = init_a0, .mode = .initialize_join_param, .next = set_a1_0 } }, origin);
    const set_iv_0 = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = zero_iv, .mode = .initialize_join_param, .next = set_a0_0 } }, origin);
    const join_stmt = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(&.{ iv, a0, a1 }),
        .body = cond_stmt,
        .remainder = set_iv_0,
    } }, origin);

    var entry = try store.addCFStmt(.{ .assign_literal = .{ .target = init_a1, .value = .{ .i64_literal = .{ .value = 0x80000000, .layout_idx = .u32 } }, .next = join_stmt } }, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = init_a0, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u32 } }, .next = entry } }, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = entry } }, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero_iv, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = entry } }, origin);
    entry = try store.addLowLevelStmt(limit, .list_len, &.{xs}, entry, origin);
    entry = try store.addCFStmt(.{ .assign_ref = .{ .target = ys, .op = .{ .kind = .local, .source = xs }, .next = entry } }, origin);

    const n_locals = store.getLocals().len;
    const frame = try allocator.alloc(LocalId, n_locals);
    defer allocator.free(frame);
    for (0..n_locals) |i| frame[i] = @fromBackingInt(@intCast(i));
    const proc_id = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = .{ .bytes = @splat(0) },
        .args = try store.addLocalSpan(&.{xs}),
        .frame_locals = try store.addLocalSpan(frame),
        .ret_layout = .u32,
        .body = .some(entry),
    }, .none);

    var plan = try LoopVectorize.analyzeProc(allocator, &store, &layouts, proc_id);
    defer plan.deinit(allocator);
    try testing.expectEqual(@as(usize, 1), plan.candidates.len);
    try testing.expect(plan.candidates[0].can_rewrite_now);
    try LoopVectorize.verifyPlan(allocator, &store, &layouts, &plan);
    try testing.expectEqual(@as(usize, 1), try LoopVectorize.rewritePlan(allocator, &store, &plan));

    // Only the 2 original scalar `num_int_add_crash_on_overflow` statements may exist:
    // horizontal folds detect carry via `num_int_add_wrap` + `num_is_lt` and replay scalar.
    var checked_add_count: usize = 0;
    for (0..store.cfStmtCount()) |idx| {
        const cf = store.getCFStmt(@fromBackingInt(@as(u32, @intCast(idx))));
        if (cf == .assign_low_level and cf.assign_low_level.op == .num_int_add_crash_on_overflow) {
            checked_add_count += 1;
        }
    }
    try testing.expectEqual(@as(usize, 2), checked_add_count);

    // Execute non-overflow and horizontal-fold/combine overflow cases (9 elems exercises 2x-unrolled u32x4 + epilogue).
    const ok_vals = [_]u32{ 1, 2, 3, 4, 5, 6, 7, 8, 9 };
    var lists_ok: std.ArrayList(InterpList) = .empty;
    defer {
        for (lists_ok.items) |l| allocator.free(l.bytes);
        lists_ok.deinit(allocator);
    }
    try lists_ok.append(allocator, .{ .elem_kind = .u32, .bytes = try allocator.dupe(u8, std.mem.sliceAsBytes(&ok_vals)), .len = ok_vals.len, .rc = 1 });
    const r_ok = try evalProc(allocator, &store, &layouts, proc_id, &.{.{ .list_idx = 0 }}, &lists_ok, .static);
    const expected_a0: u32 = 45;
    const expected_a1: u32 = 0x80000000 +% 45;
    try testing.expectEqual(@as(u64, expected_a0 ^ expected_a1), r_ok.ret_bits);
    try testing.expect(r_ok.simd_loads_executed >= 2);

    const ovf_vals = [_]u32{ 0x80000000, 0, 0x80000000, 0, 0, 0, 0, 0 };
    var lists_ovf: std.ArrayList(InterpList) = .empty;
    defer {
        for (lists_ovf.items) |l| allocator.free(l.bytes);
        lists_ovf.deinit(allocator);
    }
    try lists_ovf.append(allocator, .{ .elem_kind = .u32, .bytes = try allocator.dupe(u8, std.mem.sliceAsBytes(&ovf_vals)), .len = ovf_vals.len, .rc = 1 });
    try testing.expectError(error.IntegerOverflow, evalProc(allocator, &store, &layouts, proc_id, &.{.{ .list_idx = 0 }}, &lists_ovf, .static));

    // Real ARC insertion + ArcCertify accept the rewritten multi-reduction procedure.
    _ = try Arc.insert(&store, &layouts, .{ .roots = &.{proc_id}, .prove_uniqueness = true });
}
