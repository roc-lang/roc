//! Compositional typed LIR differential fuzzer, real-backend-contract 128-bit
//! SIMD reference interpreter, ARC certification oracle, and adversarial P0
//! regression suite for `loop_vectorize.zig` (Stage 2A.2).
//!
//! Per AGENTS.md:
//! - Generates small typed LIR loop constructs and composes them randomly
//!   (no catalog-style handwritten scenario emitters in the fuzzer).
//! - Enforces the exact cross-backend SIMD support matrix (LLVM, Dev, Wasm)
//!   and list refcount/COW semantics inside the reference interpreter.
//! - Runs real `Arc.insert` (including debug `ArcCertify`) on every rewritten
//!   SIMD procedure to prove ARC and uniqueness soundness end-to-end.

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
    InvalidLayout,
    InvalidSwitch,
} || Allocator.Error;

const InterpList = struct {
    elem_kind: ElemKind,
    bytes: []u8,
    len: usize,
    rc: u32 = 1,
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
    if (op == .num_int_sub_wrap or op == .num_int_sub_proven_cannot_overflow) {
        return (a -% b) & mask;
    }
    if (op == .num_int_mul_wrap or op == .num_int_mul_proven_cannot_overflow) {
        return (a *% b) & mask;
    }
    if (op == .num_bitwise_and) return (a & b) & mask;
    if (op == .num_bitwise_or) return (a | b) & mask;
    if (op == .num_bitwise_xor) return (a ^ b) & mask;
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
    };
}

/// Evaluates binary 128-bit SIMD ops while strictly enforcing the exact cross-backend
/// support matrix (LLVM + Dev x86_64/AArch64 + Wasm).
fn evalSimdBin(op: LowLevel, kind: ElemKind, va: [16]u8, vb: [16]u8) InterpError![16]u8 {
    if (op == .simd_mul_wrap) {
        switch (kind) {
            .u16, .i16, .u32, .i32 => {},
            .u8, .i8, .u64, .i64, .f32, .f64 => return error.UnsupportedBackendSimdOp,
        }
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
        } else return error.UnsupportedOp;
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
                    env[@backingInt(ll.target)] = .{ .scalar = lists.items[lv.list_idx].len };
                } else if (ll.op == .list_get_unsafe) {
                    const lv = env[@backingInt(GuardedList.at(args, 0))];
                    const iv = env[@backingInt(GuardedList.at(args, 1))];
                    if (lv != .list_idx or iv != .scalar) return error.InvalidLayout;
                    const lst = &lists.items[lv.list_idx];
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
                    if (iv.scalar >= lst.len) return error.OutOfBounds;
                    const off: usize = @intCast(iv.scalar * lst.elem_kind.elemBytes());
                    writeLaneBits(lst.bytes, off, lst.elem_kind, vv.scalar);
                    env[@backingInt(ll.target)] = lv;
                } else if (ll.op == .simd_load_16_unchecked) {
                    const lv = env[@backingInt(GuardedList.at(args, 0))];
                    const iv = env[@backingInt(GuardedList.at(args, 1))];
                    if (lv != .list_idx or iv != .scalar) return error.InvalidLayout;
                    const lst = &lists.items[lv.list_idx];
                    // Enforce Dev backend assertion (`elem_size` in {1, 2, 4}).
                    if (!lst.elem_kind.canEmitSimdLoadNow()) return error.UnsupportedBackendSimdOp;
                    const eb: usize = lst.elem_kind.elemBytes();
                    const byte_off: usize = @intCast(iv.scalar * eb);
                    if (byte_off + 16 > lst.bytes.len) return error.OutOfBounds;
                    var v: [16]u8 = @splat(0);
                    @memcpy(&v, lst.bytes[byte_off..][0..16]);
                    env[@backingInt(ll.target)] = .{ .vec128 = v };
                    simd_ops += 1;
                } else if (ll.op == .simd_store_16_unchecked) {
                    const vv = env[@backingInt(GuardedList.at(args, 0))];
                    const lv = env[@backingInt(GuardedList.at(args, 1))];
                    const boff = env[@backingInt(GuardedList.at(args, 2))];
                    if (vv != .vec128 or lv != .list_idx or boff != .scalar) return error.InvalidLayout;
                    const extra_unique: u64 = if (ll.extra == .none) 0 else store.stmtRow(ll.extra).unique_args;
                    const src_lst = &lists.items[lv.list_idx];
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
                        @memcpy(cloned_bytes[byte_off..][0..16], &vv.vec128);
                        const new_idx = lists.items.len;
                        try lists.append(allocator, .{
                            .elem_kind = src_lst.elem_kind,
                            .bytes = cloned_bytes,
                            .len = src_lst.len,
                            .rc = 1,
                        });
                        env[@backingInt(ll.target)] = .{ .list_idx = new_idx };
                    } else {
                        @memcpy(src_lst.bytes[byte_off..][0..16], &vv.vec128);
                        env[@backingInt(ll.target)] = lv;
                    }
                    simd_ops += 1;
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
                } else if (ll.op == .simd_add_wrap or ll.op == .simd_sub_wrap or ll.op == .simd_mul_wrap or
                    ll.op == .simd_and or ll.op == .simd_or or ll.op == .simd_xor)
                {
                    const va = env[@backingInt(GuardedList.at(args, 0))];
                    const vb = env[@backingInt(GuardedList.at(args, 1))];
                    if (va != .vec128 or vb != .vec128) return error.InvalidLayout;
                    const ek = vectorElemKind(layouts, store.getLocal(ll.target).layout_idx) orelse return error.InvalidLayout;
                    env[@backingInt(ll.target)] = .{ .vec128 = try evalSimdBin(ll.op, ek, va.vec128, vb.vec128) };
                    simd_ops += 1;
                } else if (ll.op == .simd_not or ll.op == .simd_neg_wrap or ll.op == .simd_abs_wrap) {
                    const va = env[@backingInt(GuardedList.at(args, 0))];
                    if (va != .vec128) return error.InvalidLayout;
                    const ek = vectorElemKind(layouts, store.getLocal(ll.target).layout_idx) orelse return error.InvalidLayout;
                    env[@backingInt(ll.target)] = .{ .vec128 = try evalSimdUn(ll.op, ek, va.vec128) };
                    simd_ops += 1;
                } else if (args.len == 2) {
                    const va = env[@backingInt(GuardedList.at(args, 0))];
                    const vb = env[@backingInt(GuardedList.at(args, 1))];
                    if (va != .scalar or vb != .scalar) return error.InvalidLayout;
                    const arg_ek = ElemKind.fromScalarLayout(layouts, store.getLocal(GuardedList.at(args, 0)).layout_idx) orelse
                        return error.InvalidLayout;
                    const res = try evalScalarBin(ll.op, arg_ek, va.scalar, vb.scalar);
                    env[@backingInt(ll.target)] = .{ .scalar = res };
                } else if (args.len == 1) {
                    const va = env[@backingInt(GuardedList.at(args, 0))];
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
                return .{
                    .ret_bits = ret_bits,
                    .simd_ops_executed = simd_ops,
                    .scalar_loads_executed = scalar_loads,
                };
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
            .incref,
            .decref,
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

const FuzzMode = enum {
    single_reduction,
    dual_reduction,
    inplace_map,
    inplace_map_and_reduction,
};

const BuiltFuzzProc = struct {
    store: LirStore,
    layouts: layout_mod.Store,
    proc_id: LirProcSpecId,
    elem_kind: ElemKind,
    mode: FuzzMode,
    has_store: bool,
    inv_const_bits: u64,
    start_val: u64,
    init_acc0: u64,
    init_acc1: u64,
    uses_copy_local: bool,
};

fn pickRedOp(rng: std.Random) ReductionOp {
    const ops = [_]ReductionOp{ .add_wrap, .bit_xor, .bit_or, .bit_and };
    return ops[rng.intRangeLessThan(usize, 0, ops.len)];
}

fn pickPureBinOp(rng: std.Random) LowLevel {
    const ops = [_]LowLevel{
        .num_int_add_wrap,
        .num_int_sub_wrap,
        .num_int_mul_wrap,
        .num_bitwise_and,
        .num_bitwise_or,
        .num_bitwise_xor,
    };
    return ops[rng.intRangeLessThan(usize, 0, ops.len)];
}

fn pickPureUnOp(rng: std.Random) LowLevel {
    const ops = [_]LowLevel{ .num_bitwise_not, .num_negate, .num_abs };
    return ops[rng.intRangeLessThan(usize, 0, ops.len)];
}

/// Composes a random typed counted-loop LIR procedure from small primitives
/// across all 8 integer element widths, random expression DAGs (including
/// `assign_ref` copies, literals, binary/unary ops), reductions, and in-place maps.
fn generateRandomLoopProc(allocator: Allocator, rng: std.Random) Allocator.Error!BuiltFuzzProc {
    var store = LirStore.init(allocator);
    errdefer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, .u64);
    errdefer layouts.deinit();

    const int_kinds = [_]ElemKind{ .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64 };
    const ek = int_kinds[rng.intRangeLessThan(usize, 0, int_kinds.len)];
    const scalar_lay = ek.toScalarLayoutIdx();
    const list_lay = try layouts.insertLayout(layout_mod.Layout.list(scalar_lay));

    const modes = [_]FuzzMode{
        .single_reduction,
        .dual_reduction,
        .inplace_map,
        .inplace_map_and_reduction,
    };
    const mode = modes[rng.intRangeLessThan(usize, 0, modes.len)];
    const has_store = (mode == .inplace_map or mode == .inplace_map_and_reduction);
    const has_red0 = (mode != .inplace_map);
    const has_red1 = (mode == .dual_reduction);

    const origin: StmtOrigin = .test_fixture;
    const join_id: JoinPointId = @fromBackingInt(1);

    const xs_arg = try store.addLocal(.{ .layout_idx = list_lay });
    const inv_arg = try store.addLocal(.{ .layout_idx = scalar_lay });
    const start_arg = try store.addLocal(.{ .layout_idx = .u64 });

    const limit = try store.addLocal(.{ .layout_idx = .u64 });
    const iv = try store.addLocal(.{ .layout_idx = .u64 });
    const cond = try store.addLocal(.{ .layout_idx = .bool });
    const one = try store.addLocal(.{ .layout_idx = .u64 });
    const iv_next = try store.addLocal(.{ .layout_idx = .u64 });

    var join_params: std.ArrayList(LocalId) = .empty;
    defer join_params.deinit(allocator);
    try join_params.append(allocator, iv);

    var acc0: ?LocalId = null;
    var acc0_init: ?LocalId = null;
    var acc0_next: ?LocalId = null;
    var red0_op: ReductionOp = .add_wrap;
    const init_acc0_bits: u64 = rng.int(u64) & elemBitMask(ek);
    if (has_red0) {
        acc0 = try store.addLocal(.{ .layout_idx = scalar_lay });
        acc0_init = try store.addLocal(.{ .layout_idx = scalar_lay });
        acc0_next = try store.addLocal(.{ .layout_idx = scalar_lay });
        red0_op = pickRedOp(rng);
        try join_params.append(allocator, acc0.?);
    }

    var acc1: ?LocalId = null;
    var acc1_init: ?LocalId = null;
    var acc1_next: ?LocalId = null;
    var red1_op: ReductionOp = .bit_xor;
    const init_acc1_bits: u64 = rng.int(u64) & elemBitMask(ek);
    if (has_red1) {
        acc1 = try store.addLocal(.{ .layout_idx = scalar_lay });
        acc1_init = try store.addLocal(.{ .layout_idx = scalar_lay });
        acc1_next = try store.addLocal(.{ .layout_idx = scalar_lay });
        red1_op = pickRedOp(rng);
        try join_params.append(allocator, acc1.?);
    }

    var dst: ?LocalId = null;
    var dst_next: ?LocalId = null;
    if (has_store) {
        dst = try store.addLocal(.{ .layout_idx = list_lay });
        dst_next = try store.addLocal(.{ .layout_idx = list_lay });
        try join_params.append(allocator, dst.?);
    }

    const StepSpec = union(enum) {
        load: struct { target: LocalId, list: LocalId },
        lit: struct { target: LocalId, bits: i64 },
        copy: struct { target: LocalId, src: LocalId },
        un: struct { target: LocalId, op: LowLevel, a0: LocalId },
        bin: struct { target: LocalId, op: LowLevel, a0: LocalId, a1: LocalId },
    };
    var dag: std.ArrayList(StepSpec) = .empty;
    defer dag.deinit(allocator);
    var pool: std.ArrayList(LocalId) = .empty;
    defer pool.deinit(allocator);
    try pool.append(allocator, inv_arg);

    const elem0 = try store.addLocal(.{ .layout_idx = scalar_lay });
    const load_list = if (has_store) dst.? else xs_arg;
    try dag.append(allocator, .{ .load = .{ .target = elem0, .list = load_list } });
    try pool.append(allocator, elem0);

    var uses_copy_local = false;
    const dag_depth = rng.intRangeAtMost(usize, 1, 4);
    for (0..dag_depth) |_| {
        const choice = rng.intRangeLessThan(u8, 0, 10);
        const t = try store.addLocal(.{ .layout_idx = scalar_lay });
        if (choice < 2) {
            const c_bits = rng.int(u64) & elemBitMask(ek);
            try dag.append(allocator, .{ .lit = .{ .target = t, .bits = @as(i64, @bitCast(c_bits)) } });
        } else if (choice == 2) {
            const src = pool.items[rng.intRangeLessThan(usize, 0, pool.items.len)];
            try dag.append(allocator, .{ .copy = .{ .target = t, .src = src } });
            uses_copy_local = true;
        } else if (choice < 5) {
            const a0 = pool.items[rng.intRangeLessThan(usize, 0, pool.items.len)];
            try dag.append(allocator, .{ .un = .{ .target = t, .op = pickPureUnOp(rng), .a0 = a0 } });
        } else {
            const a0 = pool.items[rng.intRangeLessThan(usize, 0, pool.items.len)];
            const a1 = pool.items[rng.intRangeLessThan(usize, 0, pool.items.len)];
            try dag.append(allocator, .{ .bin = .{ .target = t, .op = pickPureBinOp(rng), .a0 = a0, .a1 = a1 } });
        }
        try pool.append(allocator, t);
    }

    const final_val = pool.items[pool.items.len - 1];
    const alt_val = pool.items[rng.intRangeLessThan(usize, 1, pool.items.len)];

    var body: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
    if (has_store) {
        body = try store.addCFStmt(.{ .set_local = .{ .target = dst.?, .value = dst_next.?, .mode = .initialize_join_param, .next = body } }, origin);
    }
    if (has_red1) {
        body = try store.addCFStmt(.{ .set_local = .{ .target = acc1.?, .value = acc1_next.?, .mode = .initialize_join_param, .next = body } }, origin);
    }
    if (has_red0) {
        body = try store.addCFStmt(.{ .set_local = .{ .target = acc0.?, .value = acc0_next.?, .mode = .initialize_join_param, .next = body } }, origin);
    }
    body = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = iv_next, .mode = .initialize_join_param, .next = body } }, origin);

    const step_op: LowLevel = if (rng.boolean()) .num_int_add_proven_cannot_overflow else .num_int_add_wrap;
    body = try store.addLowLevelStmt(iv_next, step_op, &.{ iv, one }, body, origin);
    body = try store.addCFStmt(.{ .assign_literal = .{
        .target = one,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = body,
    } }, origin);

    if (has_store) {
        body = try store.addLowLevelStmt(dst_next.?, .list_set_in_place_unsafe, &.{ dst.?, iv, final_val }, body, origin);
    }
    if (has_red1) {
        body = try store.addLowLevelStmt(acc1_next.?, red1_op.toScalarOp(), &.{ acc1.?, alt_val }, body, origin);
    }
    if (has_red0) {
        body = try store.addLowLevelStmt(acc0_next.?, red0_op.toScalarOp(), &.{ acc0.?, final_val }, body, origin);
    }

    var di: usize = dag.items.len;
    while (di > 0) {
        di -= 1;
        switch (dag.items[di]) {
            .load => |ld| {
                body = try store.addLowLevelStmt(ld.target, .list_get_unsafe, &.{ ld.list, iv }, body, origin);
            },
            .lit => |lt| {
                body = try store.addCFStmt(.{ .assign_literal = .{
                    .target = lt.target,
                    .value = .{ .i64_literal = .{ .value = lt.bits, .layout_idx = scalar_lay } },
                    .next = body,
                } }, origin);
            },
            .copy => |cp| {
                body = try store.addCFStmt(.{ .assign_ref = .{
                    .target = cp.target,
                    .op = .{ .kind = .local, .source = cp.src },
                    .next = body,
                } }, origin);
            },
            .un => |u| {
                body = try store.addLowLevelStmt(u.target, u.op, &.{u.a0}, body, origin);
            },
            .bin => |b| {
                body = try store.addLowLevelStmt(b.target, b.op, &.{ b.a0, b.a1 }, body, origin);
            },
        }
    }

    var ret_layout: layout_mod.Idx = scalar_lay;
    var exit_head: CFStmtId = undefined;
    if (has_red0 and has_red1) {
        const comb = try store.addLocal(.{ .layout_idx = scalar_lay });
        const rstmt = try store.addCFStmt(.{ .ret = .{ .value = comb } }, origin);
        exit_head = try store.addLowLevelStmt(comb, .num_bitwise_xor, &.{ acc0.?, acc1.? }, rstmt, origin);
    } else if (has_red0) {
        exit_head = try store.addCFStmt(.{ .ret = .{ .value = acc0.? } }, origin);
    } else {
        ret_layout = list_lay;
        exit_head = try store.addCFStmt(.{ .ret = .{ .value = dst.? } }, origin);
    }

    const true_is_branch = rng.boolean();
    const hdr_sw = if (true_is_branch)
        try store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = body }}),
            .default_branch = exit_head,
        } }, origin)
    else
        try store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = exit_head }}),
            .default_branch = body,
        } }, origin);
    const cond_stmt = try store.addLowLevelStmt(cond, .num_is_lt, &.{ iv, limit }, hdr_sw, origin);

    var rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
    if (has_store) {
        rem = try store.addCFStmt(.{ .set_local = .{ .target = dst.?, .value = xs_arg, .mode = .initialize_join_param, .next = rem } }, origin);
    }
    if (has_red1) {
        rem = try store.addCFStmt(.{ .set_local = .{ .target = acc1.?, .value = acc1_init.?, .mode = .initialize_join_param, .next = rem } }, origin);
    }
    if (has_red0) {
        rem = try store.addCFStmt(.{ .set_local = .{ .target = acc0.?, .value = acc0_init.?, .mode = .initialize_join_param, .next = rem } }, origin);
    }
    rem = try store.addCFStmt(.{ .set_local = .{ .target = iv, .value = start_arg, .mode = .initialize_join_param, .next = rem } }, origin);

    var entry: CFStmtId = try store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try store.addLocalSpan(join_params.items),
        .body = cond_stmt,
        .remainder = rem,
    } }, origin);

    if (has_red1) {
        entry = try store.addCFStmt(.{ .assign_literal = .{
            .target = acc1_init.?,
            .value = .{ .i64_literal = .{ .value = @as(i64, @bitCast(init_acc1_bits)), .layout_idx = scalar_lay } },
            .next = entry,
        } }, origin);
    }
    if (has_red0) {
        entry = try store.addCFStmt(.{ .assign_literal = .{
            .target = acc0_init.?,
            .value = .{ .i64_literal = .{ .value = @as(i64, @bitCast(init_acc0_bits)), .layout_idx = scalar_lay } },
            .next = entry,
        } }, origin);
    }
    entry = try store.addLowLevelStmt(limit, .list_len, &.{xs_arg}, entry, origin);

    const n_locals = store.getLocals().len;
    var all_locals: std.ArrayList(LocalId) = .empty;
    defer all_locals.deinit(allocator);
    try all_locals.ensureTotalCapacity(allocator, n_locals);
    for (0..n_locals) |i| {
        all_locals.appendAssumeCapacity(@fromBackingInt(@intCast(i)));
    }

    const proc_id = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = .{ .bytes = @splat(0) },
        .args = try store.addLocalSpan(&.{ xs_arg, inv_arg, start_arg }),
        .frame_locals = try store.addLocalSpan(all_locals.items),
        .ret_layout = ret_layout,
        .body = .some(entry),
    }, .none);

    return .{
        .store = store,
        .layouts = layouts,
        .proc_id = proc_id,
        .elem_kind = ek,
        .mode = mode,
        .has_store = has_store,
        .inv_const_bits = rng.int(u64) & elemBitMask(ek),
        .start_val = 0,
        .init_acc0 = init_acc0_bits,
        .init_acc1 = init_acc1_bits,
        .uses_copy_local = uses_copy_local,
    };
}

test "compositional differential fuzzer: 500 random loops scalar vs 128-bit SIMD + ARC certifier" {
    const allocator = testing.allocator;
    var prng = std.Random.DefaultPrng.init(0x2026_1203_b3a7_c2a2);
    const rng = prng.random();

    const edge_lens = [_]usize{ 0, 1, 2, 3, 4, 7, 8, 9, 15, 16, 17, 31, 32, 33, 63, 64, 65 };
    var total_rewritten: usize = 0;
    var total_planned_2b: usize = 0;
    var total_simd_runs: usize = 0;
    var total_arc_certified: usize = 0;

    for (0..500) |seed_idx| {
        var built = try generateRandomLoopProc(allocator, rng);
        defer built.store.deinit();
        defer built.layouts.deinit();

        var plan = try LoopVectorize.analyzeProc(allocator, &built.store, &built.layouts, built.proc_id);
        defer plan.deinit(allocator);

        // Every generated loop MUST be recognized and independently certified.
        try testing.expectEqual(@as(usize, 1), plan.candidates.len);
        try LoopVectorize.verifyPlan(allocator, &built.store, &built.layouts, &plan);

        if (!plan.candidates[0].can_rewrite_now) {
            try testing.expectEqual(@as(usize, 0), try LoopVectorize.rewritePlan(allocator, &built.store, &plan));
            total_planned_2b += 1;
            continue;
        }

        const list_len = if (seed_idx < edge_lens.len * 4)
            edge_lens[seed_idx % edge_lens.len]
        else
            rng.intRangeAtMost(usize, 0, 65);

        const eb: usize = built.elem_kind.elemBytes();
        const raw_bytes = try allocator.alloc(u8, list_len * eb);
        defer allocator.free(raw_bytes);
        rng.bytes(raw_bytes);

        const start_val: u64 = switch (rng.intRangeLessThan(u8, 0, 7)) {
            0, 1, 2 => 0,
            3 => if (list_len > 0) rng.intRangeLessThan(u64, 0, list_len) else 0,
            4 => list_len,
            5 => list_len + rng.intRangeAtMost(u64, 1, 5),
            6 => std.math.maxInt(u64) - 3,
            else => unreachable, // intRangeLessThan(0, 7) only yields 0..6
        };

        // 1) Scalar oracle BEFORE rewrite.
        const sc_bytes = try allocator.dupe(u8, raw_bytes);
        var sc_lists: std.ArrayList(InterpList) = .empty;
        defer {
            for (sc_lists.items) |l| allocator.free(l.bytes);
            sc_lists.deinit(allocator);
        }
        try sc_lists.append(allocator, .{ .elem_kind = built.elem_kind, .bytes = sc_bytes, .len = list_len, .rc = 1 });

        const sc_args = [_]InterpVal{
            .{ .list_idx = 0 },
            .{ .scalar = built.inv_const_bits },
            .{ .scalar = start_val },
        };
        const sc_res = try evalProc(allocator, &built.store, &built.layouts, built.proc_id, &sc_args, &sc_lists);

        // 2) Rewrite to 128-bit SIMD main loop + scalar epilogue.
        const rewritten = try LoopVectorize.rewritePlan(allocator, &built.store, &plan);
        try testing.expectEqual(@as(usize, 1), rewritten);
        total_rewritten += 1;

        // 3) 128-bit SIMD oracle AFTER rewrite (enforcing real backend contracts + RC/COW).
        const vec_bytes = try allocator.dupe(u8, raw_bytes);
        var vec_lists: std.ArrayList(InterpList) = .empty;
        defer {
            for (vec_lists.items) |l| allocator.free(l.bytes);
            vec_lists.deinit(allocator);
        }
        try vec_lists.append(allocator, .{ .elem_kind = built.elem_kind, .bytes = vec_bytes, .len = list_len, .rc = 1 });

        const vec_args = [_]InterpVal{
            .{ .list_idx = 0 },
            .{ .scalar = built.inv_const_bits },
            .{ .scalar = start_val },
        };
        const vec_res = try evalProc(allocator, &built.store, &built.layouts, built.proc_id, &vec_args, &vec_lists);

        // 4) Bit-exact differential assertions on return value AND destination buffer.
        if (built.has_store and built.mode == .inplace_map) {
            const sc_out_list = sc_lists.items[@intCast(sc_res.ret_bits)];
            const vec_out_list = vec_lists.items[@intCast(vec_res.ret_bits)];
            try testing.expectEqualSlices(u8, sc_out_list.bytes, vec_out_list.bytes);
        } else {
            try testing.expectEqual(sc_res.ret_bits, vec_res.ret_bits);
            try testing.expectEqualSlices(u8, sc_lists.items[0].bytes, vec_lists.items[0].bytes);
        }

        if (start_val < list_len and (list_len - start_val) >= built.elem_kind.lanes()) {
            try testing.expect(vec_res.simd_ops_executed > 0);
            total_simd_runs += 1;
        }

        // 5) Real ARC insertion + ArcCertify on the rewritten SIMD LIR!
        _ = try Arc.insert(&built.store, &built.layouts, .{
            .roots = &.{built.proc_id},
            .prove_uniqueness = true,
        });
        total_arc_certified += 1;
    }

    try testing.expect(total_rewritten > 50);
    try testing.expect(total_planned_2b > 50);
    try testing.expect(total_simd_runs > 30);
    try testing.expectEqual(total_rewritten, total_arc_certified);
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
