//! Compositional typed LIR 2D/3D differential fuzzer, IEEE-754 + 128-bit SIMD
//! reference interpreter, real `Arc.insert` + `ArcCertify` oracle,
//! `LoopInterchange -> LoopVectorize` synergy test, and adversarial regression
//! suite for `loop_interchange.zig` (Stage 3.1).

const std = @import("std");
const Allocator = std.mem.Allocator;
const testing = std.testing;
const base = @import("base");
const collections = @import("collections");
const layout_mod = @import("layout");
const core = @import("lir_core");
const LoopInterchange = @import("loop_interchange.zig");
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
    InvalidLayout,
    InvalidSwitch,
    SignedOverflowUB,
    UnsignedOverflowUB,
} || Allocator.Error;

const InterpList = struct {
    elem_kind: ElemKind,
    bytes: []u8,
    len: usize,
};

const InterpVal = union(enum) {
    uninit,
    scalar: u64,
    vec128: [16]u8,
    list_idx: usize,
};

fn elemMask(kind: ElemKind) u64 {
    return switch (kind) {
        .u8, .i8 => 0xff,
        .u16, .i16 => 0xffff,
        .u32, .i32, .f32 => 0xffff_ffff,
        .u64, .i64, .f64 => 0xffff_ffff_ffff_ffff,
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

fn readElemBits(buf: []const u8, byte_off: usize, kind: ElemKind) u64 {
    return switch (kind) {
        .u8, .i8 => buf[byte_off],
        .u16, .i16 => std.mem.readInt(u16, buf[byte_off..][0..2], .little),
        .u32, .i32, .f32 => std.mem.readInt(u32, buf[byte_off..][0..4], .little),
        .u64, .i64, .f64 => std.mem.readInt(u64, buf[byte_off..][0..8], .little),
    };
}

fn writeElemBits(buf: []u8, byte_off: usize, kind: ElemKind, bits: u64) void {
    switch (kind) {
        .u8, .i8 => buf[byte_off] = @truncate(bits),
        .u16, .i16 => std.mem.writeInt(u16, buf[byte_off..][0..2], @truncate(bits), .little),
        .u32, .i32, .f32 => std.mem.writeInt(u32, buf[byte_off..][0..4], @truncate(bits), .little),
        .u64, .i64, .f64 => std.mem.writeInt(u64, buf[byte_off..][0..8], bits, .little),
    }
}

fn signedMinMax(kind: ElemKind) struct { min: i128, max: i128 } {
    return switch (kind) {
        .i8 => .{ .min = std.math.minInt(i8), .max = std.math.maxInt(i8) },
        .i16 => .{ .min = std.math.minInt(i16), .max = std.math.maxInt(i16) },
        .i32 => .{ .min = std.math.minInt(i32), .max = std.math.maxInt(i32) },
        .i64 => .{ .min = std.math.minInt(i64), .max = std.math.maxInt(i64) },
        .u8, .u16, .u32, .u64, .f32, .f64 => unreachable, // caller guards `kind.isSignedInt()`
    };
}

fn evalScalarBin(op: LowLevel, kind: ElemKind, a_raw: u64, b_raw: u64) InterpError!u64 {
    if (kind == .f32) {
        const fa: f32 = @bitCast(@as(u32, @truncate(a_raw)));
        const fb: f32 = @bitCast(@as(u32, @truncate(b_raw)));
        if (op == .num_float_add) return @as(u32, @bitCast(fa + fb));
        if (op == .num_float_sub) return @as(u32, @bitCast(fa - fb));
        if (op == .num_float_mul) return @as(u32, @bitCast(fa * fb));
        if (op == .num_div_by) return @as(u32, @bitCast(fa / fb));
        return error.UnsupportedOp;
    }
    if (kind == .f64) {
        const fa: f64 = @bitCast(a_raw);
        const fb: f64 = @bitCast(b_raw);
        if (op == .num_float_add) return @bitCast(fa + fb);
        if (op == .num_float_sub) return @bitCast(fa - fb);
        if (op == .num_float_mul) return @bitCast(fa * fb);
        if (op == .num_div_by) return @bitCast(fa / fb);
        return error.UnsupportedOp;
    }
    const mask = elemMask(kind);
    const a = a_raw & mask;
    const b = b_raw & mask;
    if (op == .num_int_add_proven_cannot_overflow and kind.isSignedInt()) {
        const bnd = signedMinMax(kind);
        const res: i128 = @as(i128, signExtend(a, kind)) + @as(i128, signExtend(b, kind));
        if (res < bnd.min or res > bnd.max) return error.SignedOverflowUB;
        return (a +% b) & mask;
    }
    if (op == .num_int_sub_proven_cannot_overflow and kind.isSignedInt()) {
        const bnd = signedMinMax(kind);
        const res: i128 = @as(i128, signExtend(a, kind)) - @as(i128, signExtend(b, kind));
        if (res < bnd.min or res > bnd.max) return error.SignedOverflowUB;
        return (a -% b) & mask;
    }
    if (op == .num_int_mul_proven_cannot_overflow and kind.isSignedInt()) {
        const bnd = signedMinMax(kind);
        const res: i128 = @as(i128, signExtend(a, kind)) * @as(i128, signExtend(b, kind));
        if (res < bnd.min or res > bnd.max) return error.SignedOverflowUB;
        return (a *% b) & mask;
    }
    if (op == .num_int_add_proven_cannot_overflow and !kind.isSignedInt()) {
        const res: u128 = @as(u128, a) + @as(u128, b);
        if (res > mask) return error.UnsignedOverflowUB;
        return @truncate(res);
    }
    if (op == .num_int_sub_proven_cannot_overflow and !kind.isSignedInt()) {
        if (a < b) return error.UnsignedOverflowUB;
        return (a - b) & mask;
    }
    if (op == .num_int_mul_proven_cannot_overflow and !kind.isSignedInt()) {
        const res: u128 = @as(u128, a) * @as(u128, b);
        if (res > mask) return error.UnsignedOverflowUB;
        return @truncate(res);
    }
    if (op == .num_int_add_wrap or op == .num_int_add_proven_cannot_overflow) return (a +% b) & mask;
    if (op == .num_int_sub_wrap or op == .num_int_sub_proven_cannot_overflow) return (a -% b) & mask;
    if (op == .num_int_mul_wrap or op == .num_int_mul_proven_cannot_overflow) return (a *% b) & mask;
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
    if (kind == .f32) {
        const fa: f32 = @bitCast(@as(u32, @truncate(a_raw)));
        if (op == .num_negate) return @as(u32, @bitCast(-fa));
        if (op == .num_abs) return @as(u32, @bitCast(@abs(fa)));
        if (op == .num_sqrt) return @as(u32, @bitCast(@sqrt(fa)));
        return error.UnsupportedOp;
    }
    if (kind == .f64) {
        const fa: f64 = @bitCast(a_raw);
        if (op == .num_negate) return @bitCast(-fa);
        if (op == .num_abs) return @bitCast(@abs(fa));
        if (op == .num_sqrt) return @bitCast(@sqrt(fa));
        return error.UnsupportedOp;
    }
    const mask = elemMask(kind);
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

fn vecElemKind(layouts: *const layout_mod.Store, idx: layout_mod.Idx) ?ElemKind {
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

fn evalProc(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    proc_id: LirProcSpecId,
    arg_vals: []const InterpVal,
    lists: *std.ArrayList(InterpList),
) InterpError!u64 {
    const spec = store.getProcSpec(proc_id);
    const root = spec.body.get() orelse return error.UnsupportedStmt;
    const env = try allocator.alloc(InterpVal, store.getLocals().len);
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
    var steps: usize = 0;
    while (steps < 500_000) : (steps += 1) {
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
                    env[@backingInt(ll.target)] = .{ .scalar = readElemBits(lst.bytes, off, lst.elem_kind) };
                } else if (ll.op == .list_set_in_place_unsafe) {
                    const lv = env[@backingInt(GuardedList.at(args, 0))];
                    const iv = env[@backingInt(GuardedList.at(args, 1))];
                    const vv = env[@backingInt(GuardedList.at(args, 2))];
                    if (lv != .list_idx or iv != .scalar or vv != .scalar) return error.InvalidLayout;
                    const lst = &lists.items[lv.list_idx];
                    if (iv.scalar >= lst.len) return error.OutOfBounds;
                    const off: usize = @intCast(iv.scalar * lst.elem_kind.elemBytes());
                    writeElemBits(lst.bytes, off, lst.elem_kind, vv.scalar);
                    env[@backingInt(ll.target)] = lv;
                } else if (ll.op == .simd_load_16_unchecked) {
                    const lv = env[@backingInt(GuardedList.at(args, 0))];
                    const iv = env[@backingInt(GuardedList.at(args, 1))];
                    if (lv != .list_idx or iv != .scalar) return error.InvalidLayout;
                    const lst = &lists.items[lv.list_idx];
                    const off: usize = @intCast(iv.scalar * lst.elem_kind.elemBytes());
                    if (off + 16 > lst.bytes.len) return error.OutOfBounds;
                    var v: [16]u8 = @splat(0);
                    @memcpy(&v, lst.bytes[off..][0..16]);
                    env[@backingInt(ll.target)] = .{ .vec128 = v };
                } else if (ll.op == .simd_store_16_in_place_unchecked) {
                    const vv = env[@backingInt(GuardedList.at(args, 0))];
                    const lv = env[@backingInt(GuardedList.at(args, 1))];
                    const iv = env[@backingInt(GuardedList.at(args, 2))];
                    if (vv != .vec128 or lv != .list_idx or iv != .scalar) return error.InvalidLayout;
                    const lst = &lists.items[lv.list_idx];
                    const off: usize = @intCast(iv.scalar * lst.elem_kind.elemBytes());
                    if (off + 16 > lst.bytes.len) return error.OutOfBounds;
                    @memcpy(lst.bytes[off..][0..16], &vv.vec128);
                    env[@backingInt(ll.target)] = lv;
                } else if (ll.op == .simd_store_16_unchecked) {
                    const vv = env[@backingInt(GuardedList.at(args, 0))];
                    const lv = env[@backingInt(GuardedList.at(args, 1))];
                    const boff = env[@backingInt(GuardedList.at(args, 2))];
                    if (vv != .vec128 or lv != .list_idx or boff != .scalar) return error.InvalidLayout;
                    const lst = &lists.items[lv.list_idx];
                    const off: usize = @intCast(boff.scalar);
                    if (off + 16 > lst.bytes.len) return error.OutOfBounds;
                    @memcpy(lst.bytes[off..][0..16], &vv.vec128);
                    env[@backingInt(ll.target)] = lv;
                } else if (ll.op == .simd_splat) {
                    const sv = env[@backingInt(GuardedList.at(args, 0))];
                    if (sv != .scalar) return error.InvalidLayout;
                    const ek = vecElemKind(layouts, store.getLocal(ll.target).layout_idx) orelse return error.InvalidLayout;
                    var out: [16]u8 = @splat(0);
                    for (0..ek.lanes()) |li| writeElemBits(&out, li * ek.elemBytes(), ek, sv.scalar);
                    env[@backingInt(ll.target)] = .{ .vec128 = out };
                } else if (ll.op == .simd_add_wrap or ll.op == .simd_xor or ll.op == .simd_and or ll.op == .simd_or or ll.op == .simd_sub_wrap) {
                    const va = env[@backingInt(GuardedList.at(args, 0))];
                    const vb = env[@backingInt(GuardedList.at(args, 1))];
                    if (va != .vec128 or vb != .vec128) return error.InvalidLayout;
                    const ek = vecElemKind(layouts, store.getLocal(ll.target).layout_idx) orelse return error.InvalidLayout;
                    var out: [16]u8 = @splat(0);
                    for (0..ek.lanes()) |li| {
                        const off = li * ek.elemBytes();
                        const la = readElemBits(&va.vec128, off, ek);
                        const lb = readElemBits(&vb.vec128, off, ek);
                        const r: u64 = if (ll.op == .simd_add_wrap)
                            (la +% lb) & elemMask(ek)
                        else if (ll.op == .simd_sub_wrap)
                            (la -% lb) & elemMask(ek)
                        else if (ll.op == .simd_xor)
                            (la ^ lb) & elemMask(ek)
                        else if (ll.op == .simd_and)
                            (la & lb) & elemMask(ek)
                        else
                            (la | lb) & elemMask(ek);
                        writeElemBits(&out, off, ek, r);
                    }
                    env[@backingInt(ll.target)] = .{ .vec128 = out };
                } else if (args.len == 2) {
                    const va = env[@backingInt(GuardedList.at(args, 0))];
                    const vb = env[@backingInt(GuardedList.at(args, 1))];
                    if (va != .scalar or vb != .scalar) return error.InvalidLayout;
                    const ek = ElemKind.fromScalarLayout(layouts, store.getLocal(GuardedList.at(args, 0)).layout_idx) orelse return error.InvalidLayout;
                    env[@backingInt(ll.target)] = .{ .scalar = try evalScalarBin(ll.op, ek, va.scalar, vb.scalar) };
                } else if (args.len == 1) {
                    const va = env[@backingInt(GuardedList.at(args, 0))];
                    if (va != .scalar) return error.InvalidLayout;
                    const ek = ElemKind.fromScalarLayout(layouts, store.getLocal(GuardedList.at(args, 0)).layout_idx) orelse return error.InvalidLayout;
                    env[@backingInt(ll.target)] = .{ .scalar = try evalScalarUn(ll.op, ek, va.scalar) };
                } else {
                    return error.UnsupportedOp;
                }
                cur = ll.next;
            },
            .switch_stmt => |sw| {
                const cv = env[@backingInt(sw.cond)];
                if (cv != .scalar) return error.InvalidSwitch;
                const brs = store.getCFSwitchBranches(sw.branches);
                var next_s = sw.default_branch;
                for (0..brs.len) |bi| {
                    const br = GuardedList.at(brs, bi);
                    if (br.value == cv.scalar) {
                        next_s = br.body;
                        break;
                    }
                }
                cur = next_s;
            },
            .ret => |r| {
                return switch (env[@backingInt(r.value)]) {
                    .scalar => |s| s,
                    .list_idx => |i| @intCast(i),
                    .uninit, .vec128 => error.InvalidLayout,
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

fn fillRandomElems(rng: std.Random, kind: ElemKind, buf: []u8, count: usize) void {
    if (kind == .f32) {
        for (0..count) |i| {
            // Finite, non-trivial floats with rounding-sensitive mantissas.
            const v: f32 = @as(f32, @floatFromInt(rng.intRangeAtMost(i32, -500, 500))) * 0.00731 + 0.1234567;
            writeElemBits(buf, i * 4, .f32, @as(u32, @bitCast(v)));
        }
    } else if (kind == .f64) {
        for (0..count) |i| {
            const v: f64 = @as(f64, @floatFromInt(rng.intRangeAtMost(i32, -5000, 5000))) * 0.00013791 + 0.314159265358979;
            writeElemBits(buf, i * 8, .f64, @bitCast(v));
        }
    } else {
        rng.bytes(buf);
    }
}

fn addProcFrame(store: *LirStore, args: []const LocalId, ret_lay: layout_mod.Idx, body: CFStmtId) Allocator.Error!LirProcSpecId {
    const n = store.getLocals().len;
    var all: std.ArrayList(LocalId) = .empty;
    defer all.deinit(store.allocator);
    try all.ensureTotalCapacity(store.allocator, n);
    for (0..n) |i| all.appendAssumeCapacity(@fromBackingInt(@intCast(i)));
    return store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = .{ .bytes = @splat(0) },
        .args = try store.addLocalSpan(args),
        .frame_locals = try store.addLocalSpan(all.items),
        .ret_layout = ret_lay,
        .body = .some(body),
    }, .none);
}

const DagStep = union(enum) {
    lit: struct { target: LocalId, val: i64 },
    ref_copy: struct { target: LocalId, src: LocalId },
    un: struct { target: LocalId, op: LowLevel, a: LocalId },
    bin: struct { target: LocalId, op: LowLevel, a: LocalId, b: LocalId },
};

/// Build a random pure non-trapping typed expression DAG of depth 1..3 over `seed_locals`,
/// writing the final DAG value into `out_target`, prepending the generated LIR statements
/// before `tail`, and returning the new head `CFStmtId`.
fn prependRandomPureDag(
    rng: std.Random,
    store: *LirStore,
    ek: ElemKind,
    seed_locals: []const LocalId,
    out_target: LocalId,
    tail: CFStmtId,
    origin: StmtOrigin,
) Allocator.Error!CFStmtId {
    const scalar_lay = ek.toScalarLayoutIdx();
    var pool: [8]LocalId = undefined;
    var pool_len: usize = 0;
    for (seed_locals) |sl| {
        if (pool_len < pool.len) {
            pool[pool_len] = sl;
            pool_len += 1;
        }
    }
    const depth = rng.intRangeAtMost(usize, 1, 3);
    var steps: [4]DagStep = undefined;
    var step_len: usize = 0;

    for (0..depth) |d| {
        const dst = if (d + 1 == depth) out_target else try store.addLocal(.{ .layout_idx = scalar_lay });
        const kind_choice = rng.intRangeLessThan(u8, 0, 10);
        if (kind_choice == 0 and !ek.isFloat() and d + 1 < depth) {
            const lit_v: i64 = rng.intRangeAtMost(i64, 1, 17);
            steps[step_len] = .{ .lit = .{ .target = dst, .val = lit_v } };
        } else if (kind_choice == 1) {
            const src = pool[rng.intRangeLessThan(usize, 0, pool_len)];
            steps[step_len] = .{ .ref_copy = .{ .target = dst, .src = src } };
        } else if (kind_choice <= 3) {
            const a = pool[rng.intRangeLessThan(usize, 0, pool_len)];
            const uop: LowLevel = if (ek.isFloat())
                (if (rng.boolean()) .num_negate else .num_abs)
            else
                (if (rng.boolean()) .num_bitwise_not else .num_negate);
            steps[step_len] = .{ .un = .{ .target = dst, .op = uop, .a = a } };
        } else {
            const a = pool[rng.intRangeLessThan(usize, 0, pool_len)];
            const b = pool[rng.intRangeLessThan(usize, 0, pool_len)];
            const bop: LowLevel = if (ek.isFloat()) blk: {
                const fops = [_]LowLevel{ .num_float_add, .num_float_sub, .num_float_mul };
                break :blk fops[rng.intRangeLessThan(usize, 0, fops.len)];
            } else blk: {
                const iops = [_]LowLevel{
                    .num_int_add_wrap,
                    .num_int_sub_wrap,
                    .num_int_mul_wrap,
                    .num_bitwise_xor,
                    .num_bitwise_and,
                    .num_bitwise_or,
                };
                break :blk iops[rng.intRangeLessThan(usize, 0, iops.len)];
            };
            steps[step_len] = .{ .bin = .{ .target = dst, .op = bop, .a = a, .b = b } };
        }
        step_len += 1;
        if (pool_len < pool.len) {
            pool[pool_len] = dst;
            pool_len += 1;
        }
    }

    // Prepend in reverse execution order so statement 0 runs first.
    var head = tail;
    var i: usize = step_len;
    while (i > 0) {
        i -= 1;
        switch (steps[i]) {
            .lit => |st| {
                head = try store.addCFStmt(.{ .assign_literal = .{
                    .target = st.target,
                    .value = .{ .i64_literal = .{ .value = st.val, .layout_idx = scalar_lay } },
                    .next = head,
                } }, origin);
            },
            .ref_copy => |st| {
                head = try store.addCFStmt(.{ .assign_ref = .{
                    .target = st.target,
                    .op = .{ .kind = .local, .source = st.src },
                    .next = head,
                } }, origin);
            },
            .un => |st| {
                head = try store.addLowLevelStmt(st.target, st.op, &.{st.a}, head, origin);
            },
            .bin => |st| {
                head = try store.addLowLevelStmt(st.target, st.op, &.{ st.a, st.b }, head, origin);
            },
        }
    }
    return head;
}

test "compositional differential fuzzer: 300 random 2D nests (DAGs + multi-carry + strict IEEE-754 f32/f64) + ARC certifier" {
    const allocator = testing.allocator;
    var prng = std.Random.DefaultPrng.init(0x2026_1203_b3a7_c310);
    const rng = prng.random();

    const all_kinds = [_]ElemKind{ .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .f32, .f64 };
    const int_kinds = [_]ElemKind{ .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64 };
    const red_ops = [_]ReductionOp{ .add_wrap, .bit_xor, .bit_or, .bit_and };

    var total_transpose: usize = 0;
    var total_matmul: usize = 0;
    var total_red: usize = 0;
    var total_multi_carry: usize = 0;
    var total_arc: usize = 0;

    for (0..300) |seed| {
        const mode: u8 = @intCast(seed % 3); // 0 = transpose map, 1 = matmul slice accum, 2 = 2D int reduction
        const ek = if (mode == 2)
            int_kinds[rng.intRangeLessThan(usize, 0, int_kinds.len)]
        else
            all_kinds[rng.intRangeLessThan(usize, 0, all_kinds.len)];

        const scalar_lay = ek.toScalarLayoutIdx();
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();
        const list_lay = try layouts.insertLayout(layout_mod.Layout.list(scalar_lay));

        const origin: StmtOrigin = .test_fixture;
        const j_outer: JoinPointId = @fromBackingInt(1);
        const j_inner: JoinPointId = @fromBackingInt(2);

        const dim_choices = [_]usize{ 0, 1, 2, 3, 4, 5, 7 };
        const M = dim_choices[rng.intRangeLessThan(usize, 0, dim_choices.len)];
        const N = dim_choices[rng.intRangeLessThan(usize, 0, dim_choices.len)];
        const start_o: u64 = if (M > 0 and rng.intRangeLessThan(u8, 0, 4) == 0)
            rng.intRangeAtMost(u64, 0, M + 1)
        else
            0;
        const start_i: u64 = if (N > 0 and rng.intRangeLessThan(u8, 0, 4) == 0)
            rng.intRangeAtMost(u64, 0, N + 1)
        else
            0;
        const o_pol = rng.boolean();
        const i_pol = rng.boolean();
        // Randomly compose a combined store + integer reduction multi-carry nest (proven in I4_combined)!
        const with_extra_red = (mode != 2) and !ek.isFloat() and rng.boolean();

        const eb: usize = ek.elemBytes();
        var proc_id: LirProcSpecId = undefined;
        var orig_lists: std.ArrayList(InterpList) = .empty;
        defer {
            for (orig_lists.items) |l| allocator.free(l.bytes);
            orig_lists.deinit(allocator);
        }
        var swap_lists: std.ArrayList(InterpList) = .empty;
        defer {
            for (swap_lists.items) |l| allocator.free(l.bytes);
            swap_lists.deinit(allocator);
        }
        var args_buf: [8]InterpVal = undefined;
        var args_len: usize = 0;

        if (mode == 0) {
            // Transpose map (+ optional simultaneous wrapping integer reduction):
            // for r in start_o..M: for c in start_i..N: dst[c*M + r] = dag(src[r*N + c], k)
            const src_l = try store.addLocal(.{ .layout_idx = list_lay });
            const dst_init = try store.addLocal(.{ .layout_idx = list_lay });
            const k_val = try store.addLocal(.{ .layout_idx = scalar_lay });
            const m_lim = try store.addLocal(.{ .layout_idx = .u64 });
            const n_lim = try store.addLocal(.{ .layout_idx = .u64 });
            const so_l = try store.addLocal(.{ .layout_idx = .u64 });
            const si_l = try store.addLocal(.{ .layout_idx = .u64 });
            const acc_init = try store.addLocal(.{ .layout_idx = scalar_lay });
            const one = try store.addLocal(.{ .layout_idx = .u64 });

            const iv_o = try store.addLocal(.{ .layout_idx = .u64 });
            const dst_o = try store.addLocal(.{ .layout_idx = list_lay });
            const acc_o = try store.addLocal(.{ .layout_idx = scalar_lay });
            const cond_o = try store.addLocal(.{ .layout_idx = .bool });
            const iv_o_next = try store.addLocal(.{ .layout_idx = .u64 });

            const iv_i = try store.addLocal(.{ .layout_idx = .u64 });
            const dst_i = try store.addLocal(.{ .layout_idx = list_lay });
            const acc_i = try store.addLocal(.{ .layout_idx = scalar_lay });
            const cond_i = try store.addLocal(.{ .layout_idx = .bool });
            const iv_i_next = try store.addLocal(.{ .layout_idx = .u64 });

            const row_r = try store.addLocal(.{ .layout_idx = .u64 });
            const r_idx = try store.addLocal(.{ .layout_idx = .u64 });
            const c_m = try store.addLocal(.{ .layout_idx = .u64 });
            const w_idx = try store.addLocal(.{ .layout_idx = .u64 });
            const val = try store.addLocal(.{ .layout_idx = scalar_lay });
            const store_val = try store.addLocal(.{ .layout_idx = scalar_lay });
            const dst_next = try store.addLocal(.{ .layout_idx = list_lay });
            const acc_next = try store.addLocal(.{ .layout_idx = scalar_lay });

            var ib: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
            if (with_extra_red) {
                ib = try store.addCFStmt(.{ .set_local = .{ .target = acc_i, .value = acc_next, .mode = .initialize_join_param, .next = ib } }, origin);
            }
            ib = try store.addCFStmt(.{ .set_local = .{ .target = dst_i, .value = dst_next, .mode = .initialize_join_param, .next = ib } }, origin);
            ib = try store.addCFStmt(.{ .set_local = .{ .target = iv_i, .value = iv_i_next, .mode = .initialize_join_param, .next = ib } }, origin);
            ib = try store.addLowLevelStmt(iv_i_next, .num_int_add_wrap, &.{ iv_i, one }, ib, origin);
            if (with_extra_red) {
                const rop = red_ops[rng.intRangeLessThan(usize, 0, red_ops.len)];
                ib = try store.addLowLevelStmt(acc_next, rop.toScalarOp(), &.{ acc_i, store_val }, ib, origin);
            }
            ib = try store.addLowLevelStmt(dst_next, .list_set_in_place_unsafe, &.{ dst_i, w_idx, store_val }, ib, origin);
            // Distinct-cell 2D store requires `proven_no_wrap` index arithmetic (I1, P1-1).
            ib = try store.addLowLevelStmt(w_idx, .num_int_add_proven_cannot_overflow, &.{ c_m, iv_o }, ib, origin);
            ib = try store.addLowLevelStmt(c_m, .num_int_mul_proven_cannot_overflow, &.{ iv_i, m_lim }, ib, origin);
            ib = try prependRandomPureDag(rng, &store, ek, &.{ val, k_val }, store_val, ib, origin);
            ib = try store.addLowLevelStmt(val, .list_get_unsafe, &.{ src_l, r_idx }, ib, origin);
            ib = try store.addLowLevelStmt(r_idx, .num_int_add_wrap, &.{ row_r, iv_i }, ib, origin);

            var iexit: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
            if (with_extra_red) {
                iexit = try store.addCFStmt(.{ .set_local = .{ .target = acc_o, .value = acc_i, .mode = .initialize_join_param, .next = iexit } }, origin);
            }
            iexit = try store.addCFStmt(.{ .set_local = .{ .target = dst_o, .value = dst_i, .mode = .initialize_join_param, .next = iexit } }, origin);
            iexit = try store.addCFStmt(.{ .set_local = .{ .target = iv_o, .value = iv_o_next, .mode = .initialize_join_param, .next = iexit } }, origin);
            iexit = try store.addLowLevelStmt(iv_o_next, .num_int_add_wrap, &.{ iv_o, one }, iexit, origin);

            const i_sw = if (i_pol)
                try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_i, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ib }}), .default_branch = iexit } }, origin)
            else
                try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_i, .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = iexit }}), .default_branch = ib } }, origin);
            const i_cond = try store.addLowLevelStmt(cond_i, .num_is_lt, &.{ iv_i, n_lim }, i_sw, origin);
            var i_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
            if (with_extra_red) {
                i_rem = try store.addCFStmt(.{ .set_local = .{ .target = acc_i, .value = acc_o, .mode = .initialize_join_param, .next = i_rem } }, origin);
            }
            i_rem = try store.addCFStmt(.{ .set_local = .{ .target = dst_i, .value = dst_o, .mode = .initialize_join_param, .next = i_rem } }, origin);
            i_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_i, .value = si_l, .mode = .initialize_join_param, .next = i_rem } }, origin);
            const i_ps = if (with_extra_red)
                try store.addLocalSpan(&.{ iv_i, dst_i, acc_i })
            else
                try store.addLocalSpan(&.{ iv_i, dst_i });
            const inner_j = try store.addCFStmt(.{ .join = .{ .id = j_inner, .params = i_ps, .body = i_cond, .remainder = i_rem } }, origin);
            const pref = try store.addLowLevelStmt(row_r, .num_int_mul_wrap, &.{ iv_o, n_lim }, inner_j, origin);

            const o_ret = if (with_extra_red)
                try store.addCFStmt(.{ .ret = .{ .value = acc_o } }, origin)
            else
                try store.addCFStmt(.{ .ret = .{ .value = dst_o } }, origin);
            const o_sw = if (o_pol)
                try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_o, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = pref }}), .default_branch = o_ret } }, origin)
            else
                try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_o, .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = o_ret }}), .default_branch = pref } }, origin);
            const o_cond = try store.addLowLevelStmt(cond_o, .num_is_lt, &.{ iv_o, m_lim }, o_sw, origin);
            var o_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
            if (with_extra_red) {
                o_rem = try store.addCFStmt(.{ .set_local = .{ .target = acc_o, .value = acc_init, .mode = .initialize_join_param, .next = o_rem } }, origin);
            }
            o_rem = try store.addCFStmt(.{ .set_local = .{ .target = dst_o, .value = dst_init, .mode = .initialize_join_param, .next = o_rem } }, origin);
            o_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_o, .value = so_l, .mode = .initialize_join_param, .next = o_rem } }, origin);
            const o_ps = if (with_extra_red)
                try store.addLocalSpan(&.{ iv_o, dst_o, acc_o })
            else
                try store.addLocalSpan(&.{ iv_o, dst_o });
            var entry = try store.addCFStmt(.{ .join = .{ .id = j_outer, .params = o_ps, .body = o_cond, .remainder = o_rem } }, origin);
            entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = entry } }, origin);

            if (with_extra_red) {
                proc_id = try addProcFrame(&store, &.{ src_l, dst_init, k_val, m_lim, n_lim, so_l, si_l, acc_init }, scalar_lay, entry);
                total_multi_carry += 1;
            } else {
                proc_id = try addProcFrame(&store, &.{ src_l, dst_init, k_val, m_lim, n_lim, so_l, si_l }, list_lay, entry);
            }

            const mn = M * N;
            const sbuf = try allocator.alloc(u8, mn * eb);
            fillRandomElems(rng, ek, sbuf, mn);
            const dbuf = try allocator.alloc(u8, mn * eb);
            fillRandomElems(rng, ek, dbuf, mn);
            try orig_lists.append(allocator, .{ .elem_kind = ek, .bytes = sbuf, .len = mn });
            try orig_lists.append(allocator, .{ .elem_kind = ek, .bytes = dbuf, .len = mn });
            try swap_lists.append(allocator, .{ .elem_kind = ek, .bytes = try allocator.dupe(u8, sbuf), .len = mn });
            try swap_lists.append(allocator, .{ .elem_kind = ek, .bytes = try allocator.dupe(u8, dbuf), .len = mn });

            var k_bytes: [8]u8 = @splat(0);
            fillRandomElems(rng, ek, k_bytes[0..eb], 1);
            args_buf[0] = .{ .list_idx = 0 };
            args_buf[1] = .{ .list_idx = 1 };
            args_buf[2] = .{ .scalar = readElemBits(&k_bytes, 0, ek) };
            args_buf[3] = .{ .scalar = M };
            args_buf[4] = .{ .scalar = N };
            args_buf[5] = .{ .scalar = start_o };
            args_buf[6] = .{ .scalar = start_i };
            if (with_extra_red) {
                args_buf[7] = .{ .scalar = rng.int(u64) & elemMask(ek) };
                args_len = 8;
            } else {
                args_len = 7;
            }
            total_transpose += 1;
        } else if (mode == 1) {
            // Matmul slice accumulation (+ random pure DAG + optional simultaneous wrapping integer reduction):
            // for j in start_o..M: for k in start_i..N: C[j] = C[j] + dag(A[k], B[k*M + j])
            const a_l = try store.addLocal(.{ .layout_idx = list_lay });
            const b_l = try store.addLocal(.{ .layout_idx = list_lay });
            const c_init = try store.addLocal(.{ .layout_idx = list_lay });
            const m_lim = try store.addLocal(.{ .layout_idx = .u64 });
            const n_lim = try store.addLocal(.{ .layout_idx = .u64 });
            const so_l = try store.addLocal(.{ .layout_idx = .u64 });
            const si_l = try store.addLocal(.{ .layout_idx = .u64 });
            const acc_init = try store.addLocal(.{ .layout_idx = scalar_lay });
            const one = try store.addLocal(.{ .layout_idx = .u64 });

            const iv_o = try store.addLocal(.{ .layout_idx = .u64 });
            const c_o = try store.addLocal(.{ .layout_idx = list_lay });
            const acc_o = try store.addLocal(.{ .layout_idx = scalar_lay });
            const cond_o = try store.addLocal(.{ .layout_idx = .bool });
            const iv_o_next = try store.addLocal(.{ .layout_idx = .u64 });

            const iv_i = try store.addLocal(.{ .layout_idx = .u64 });
            const c_i = try store.addLocal(.{ .layout_idx = list_lay });
            const acc_i = try store.addLocal(.{ .layout_idx = scalar_lay });
            const cond_i = try store.addLocal(.{ .layout_idx = .bool });
            const iv_i_next = try store.addLocal(.{ .layout_idx = .u64 });

            const km = try store.addLocal(.{ .layout_idx = .u64 });
            const b_idx = try store.addLocal(.{ .layout_idx = .u64 });
            const va = try store.addLocal(.{ .layout_idx = scalar_lay });
            const vb = try store.addLocal(.{ .layout_idx = scalar_lay });
            const vc = try store.addLocal(.{ .layout_idx = scalar_lay });
            const term = try store.addLocal(.{ .layout_idx = scalar_lay });
            const sm = try store.addLocal(.{ .layout_idx = scalar_lay });
            const c_next = try store.addLocal(.{ .layout_idx = list_lay });
            const acc_next = try store.addLocal(.{ .layout_idx = scalar_lay });

            const add_op: LowLevel = if (ek.isFloat()) .num_float_add else .num_int_add_wrap;

            var ib: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
            if (with_extra_red) {
                ib = try store.addCFStmt(.{ .set_local = .{ .target = acc_i, .value = acc_next, .mode = .initialize_join_param, .next = ib } }, origin);
            }
            ib = try store.addCFStmt(.{ .set_local = .{ .target = c_i, .value = c_next, .mode = .initialize_join_param, .next = ib } }, origin);
            ib = try store.addCFStmt(.{ .set_local = .{ .target = iv_i, .value = iv_i_next, .mode = .initialize_join_param, .next = ib } }, origin);
            ib = try store.addLowLevelStmt(iv_i_next, .num_int_add_wrap, &.{ iv_i, one }, ib, origin);
            if (with_extra_red) {
                const rop = red_ops[rng.intRangeLessThan(usize, 0, red_ops.len)];
                ib = try store.addLowLevelStmt(acc_next, rop.toScalarOp(), &.{ acc_i, term }, ib, origin);
            }
            ib = try store.addLowLevelStmt(c_next, .list_set_in_place_unsafe, &.{ c_i, iv_o, sm }, ib, origin);
            ib = try store.addLowLevelStmt(sm, add_op, &.{ vc, term }, ib, origin);
            ib = try prependRandomPureDag(rng, &store, ek, &.{ va, vb }, term, ib, origin);
            ib = try store.addLowLevelStmt(vb, .list_get_unsafe, &.{ b_l, b_idx }, ib, origin);
            ib = try store.addLowLevelStmt(b_idx, .num_int_add_wrap, &.{ km, iv_o }, ib, origin);
            ib = try store.addLowLevelStmt(km, .num_int_mul_wrap, &.{ iv_i, m_lim }, ib, origin);
            ib = try store.addLowLevelStmt(va, .list_get_unsafe, &.{ a_l, iv_i }, ib, origin);
            ib = try store.addLowLevelStmt(vc, .list_get_unsafe, &.{ c_i, iv_o }, ib, origin);

            var iexit: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
            if (with_extra_red) {
                iexit = try store.addCFStmt(.{ .set_local = .{ .target = acc_o, .value = acc_i, .mode = .initialize_join_param, .next = iexit } }, origin);
            }
            iexit = try store.addCFStmt(.{ .set_local = .{ .target = c_o, .value = c_i, .mode = .initialize_join_param, .next = iexit } }, origin);
            iexit = try store.addCFStmt(.{ .set_local = .{ .target = iv_o, .value = iv_o_next, .mode = .initialize_join_param, .next = iexit } }, origin);
            iexit = try store.addLowLevelStmt(iv_o_next, .num_int_add_wrap, &.{ iv_o, one }, iexit, origin);

            const i_sw = if (i_pol)
                try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_i, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ib }}), .default_branch = iexit } }, origin)
            else
                try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_i, .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = iexit }}), .default_branch = ib } }, origin);
            const i_cond = try store.addLowLevelStmt(cond_i, .num_is_lt, &.{ iv_i, n_lim }, i_sw, origin);
            var i_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
            if (with_extra_red) {
                i_rem = try store.addCFStmt(.{ .set_local = .{ .target = acc_i, .value = acc_o, .mode = .initialize_join_param, .next = i_rem } }, origin);
            }
            i_rem = try store.addCFStmt(.{ .set_local = .{ .target = c_i, .value = c_o, .mode = .initialize_join_param, .next = i_rem } }, origin);
            i_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_i, .value = si_l, .mode = .initialize_join_param, .next = i_rem } }, origin);
            const i_ps = if (with_extra_red)
                try store.addLocalSpan(&.{ iv_i, c_i, acc_i })
            else
                try store.addLocalSpan(&.{ iv_i, c_i });
            const inner_j = try store.addCFStmt(.{ .join = .{ .id = j_inner, .params = i_ps, .body = i_cond, .remainder = i_rem } }, origin);

            const o_ret = if (with_extra_red)
                try store.addCFStmt(.{ .ret = .{ .value = acc_o } }, origin)
            else
                try store.addCFStmt(.{ .ret = .{ .value = c_o } }, origin);
            const o_sw = if (o_pol)
                try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_o, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = inner_j }}), .default_branch = o_ret } }, origin)
            else
                try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_o, .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = o_ret }}), .default_branch = inner_j } }, origin);
            const o_cond = try store.addLowLevelStmt(cond_o, .num_is_lt, &.{ iv_o, m_lim }, o_sw, origin);
            var o_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
            if (with_extra_red) {
                o_rem = try store.addCFStmt(.{ .set_local = .{ .target = acc_o, .value = acc_init, .mode = .initialize_join_param, .next = o_rem } }, origin);
            }
            o_rem = try store.addCFStmt(.{ .set_local = .{ .target = c_o, .value = c_init, .mode = .initialize_join_param, .next = o_rem } }, origin);
            o_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_o, .value = so_l, .mode = .initialize_join_param, .next = o_rem } }, origin);
            const o_ps = if (with_extra_red)
                try store.addLocalSpan(&.{ iv_o, c_o, acc_o })
            else
                try store.addLocalSpan(&.{ iv_o, c_o });
            var entry = try store.addCFStmt(.{ .join = .{ .id = j_outer, .params = o_ps, .body = o_cond, .remainder = o_rem } }, origin);
            entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = entry } }, origin);

            if (with_extra_red) {
                proc_id = try addProcFrame(&store, &.{ a_l, b_l, c_init, m_lim, n_lim, so_l, si_l, acc_init }, scalar_lay, entry);
                total_multi_carry += 1;
            } else {
                proc_id = try addProcFrame(&store, &.{ a_l, b_l, c_init, m_lim, n_lim, so_l, si_l }, list_lay, entry);
            }

            const abuf = try allocator.alloc(u8, N * eb);
            fillRandomElems(rng, ek, abuf, N);
            const bbuf = try allocator.alloc(u8, M * N * eb);
            fillRandomElems(rng, ek, bbuf, M * N);
            const cbuf = try allocator.alloc(u8, M * eb);
            fillRandomElems(rng, ek, cbuf, M);
            try orig_lists.append(allocator, .{ .elem_kind = ek, .bytes = abuf, .len = N });
            try orig_lists.append(allocator, .{ .elem_kind = ek, .bytes = bbuf, .len = M * N });
            try orig_lists.append(allocator, .{ .elem_kind = ek, .bytes = cbuf, .len = M });
            try swap_lists.append(allocator, .{ .elem_kind = ek, .bytes = try allocator.dupe(u8, abuf), .len = N });
            try swap_lists.append(allocator, .{ .elem_kind = ek, .bytes = try allocator.dupe(u8, bbuf), .len = M * N });
            try swap_lists.append(allocator, .{ .elem_kind = ek, .bytes = try allocator.dupe(u8, cbuf), .len = M });

            args_buf[0] = .{ .list_idx = 0 };
            args_buf[1] = .{ .list_idx = 1 };
            args_buf[2] = .{ .list_idx = 2 };
            args_buf[3] = .{ .scalar = M };
            args_buf[4] = .{ .scalar = N };
            args_buf[5] = .{ .scalar = start_o };
            args_buf[6] = .{ .scalar = start_i };
            if (with_extra_red) {
                args_buf[7] = .{ .scalar = rng.int(u64) & elemMask(ek) };
                args_len = 8;
            } else {
                args_len = 7;
            }
            total_matmul += 1;
        } else {
            // Column-major 2D integer reduction with random pure DAG:
            // for j in start_o..M: for i in start_i..N: acc op= dag(xs[i*M + j])
            const xs = try store.addLocal(.{ .layout_idx = list_lay });
            const acc_init = try store.addLocal(.{ .layout_idx = scalar_lay });
            const m_lim = try store.addLocal(.{ .layout_idx = .u64 });
            const n_lim = try store.addLocal(.{ .layout_idx = .u64 });
            const so_l = try store.addLocal(.{ .layout_idx = .u64 });
            const si_l = try store.addLocal(.{ .layout_idx = .u64 });
            const one = try store.addLocal(.{ .layout_idx = .u64 });

            const iv_o = try store.addLocal(.{ .layout_idx = .u64 });
            const acc_o = try store.addLocal(.{ .layout_idx = scalar_lay });
            const cond_o = try store.addLocal(.{ .layout_idx = .bool });
            const iv_o_next = try store.addLocal(.{ .layout_idx = .u64 });

            const iv_i = try store.addLocal(.{ .layout_idx = .u64 });
            const acc_i = try store.addLocal(.{ .layout_idx = scalar_lay });
            const cond_i = try store.addLocal(.{ .layout_idx = .bool });
            const iv_i_next = try store.addLocal(.{ .layout_idx = .u64 });

            const im = try store.addLocal(.{ .layout_idx = .u64 });
            const idx = try store.addLocal(.{ .layout_idx = .u64 });
            const val = try store.addLocal(.{ .layout_idx = scalar_lay });
            const dag_val = try store.addLocal(.{ .layout_idx = scalar_lay });
            const acc_next = try store.addLocal(.{ .layout_idx = scalar_lay });

            const rop = red_ops[rng.intRangeLessThan(usize, 0, red_ops.len)];

            var ib: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
            ib = try store.addCFStmt(.{ .set_local = .{ .target = acc_i, .value = acc_next, .mode = .initialize_join_param, .next = ib } }, origin);
            ib = try store.addCFStmt(.{ .set_local = .{ .target = iv_i, .value = iv_i_next, .mode = .initialize_join_param, .next = ib } }, origin);
            ib = try store.addLowLevelStmt(iv_i_next, .num_int_add_wrap, &.{ iv_i, one }, ib, origin);
            ib = try store.addLowLevelStmt(acc_next, rop.toScalarOp(), &.{ acc_i, dag_val }, ib, origin);
            ib = try prependRandomPureDag(rng, &store, ek, &.{val}, dag_val, ib, origin);
            ib = try store.addLowLevelStmt(val, .list_get_unsafe, &.{ xs, idx }, ib, origin);
            ib = try store.addLowLevelStmt(idx, .num_int_add_wrap, &.{ im, iv_o }, ib, origin);
            ib = try store.addLowLevelStmt(im, .num_int_mul_wrap, &.{ iv_i, m_lim }, ib, origin);

            var iexit: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
            iexit = try store.addCFStmt(.{ .set_local = .{ .target = acc_o, .value = acc_i, .mode = .initialize_join_param, .next = iexit } }, origin);
            iexit = try store.addCFStmt(.{ .set_local = .{ .target = iv_o, .value = iv_o_next, .mode = .initialize_join_param, .next = iexit } }, origin);
            iexit = try store.addLowLevelStmt(iv_o_next, .num_int_add_wrap, &.{ iv_o, one }, iexit, origin);

            const i_sw = if (i_pol)
                try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_i, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ib }}), .default_branch = iexit } }, origin)
            else
                try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_i, .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = iexit }}), .default_branch = ib } }, origin);
            const i_cond = try store.addLowLevelStmt(cond_i, .num_is_lt, &.{ iv_i, n_lim }, i_sw, origin);
            var i_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
            i_rem = try store.addCFStmt(.{ .set_local = .{ .target = acc_i, .value = acc_o, .mode = .initialize_join_param, .next = i_rem } }, origin);
            i_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_i, .value = si_l, .mode = .initialize_join_param, .next = i_rem } }, origin);
            const inner_j = try store.addCFStmt(.{ .join = .{ .id = j_inner, .params = try store.addLocalSpan(&.{ iv_i, acc_i }), .body = i_cond, .remainder = i_rem } }, origin);

            const o_ret = try store.addCFStmt(.{ .ret = .{ .value = acc_o } }, origin);
            const o_sw = if (o_pol)
                try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_o, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = inner_j }}), .default_branch = o_ret } }, origin)
            else
                try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_o, .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = o_ret }}), .default_branch = inner_j } }, origin);
            const o_cond = try store.addLowLevelStmt(cond_o, .num_is_lt, &.{ iv_o, m_lim }, o_sw, origin);
            var o_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
            o_rem = try store.addCFStmt(.{ .set_local = .{ .target = acc_o, .value = acc_init, .mode = .initialize_join_param, .next = o_rem } }, origin);
            o_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_o, .value = so_l, .mode = .initialize_join_param, .next = o_rem } }, origin);
            var entry = try store.addCFStmt(.{ .join = .{ .id = j_outer, .params = try store.addLocalSpan(&.{ iv_o, acc_o }), .body = o_cond, .remainder = o_rem } }, origin);
            entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = entry } }, origin);

            proc_id = try addProcFrame(&store, &.{ xs, acc_init, m_lim, n_lim, so_l, si_l }, scalar_lay, entry);

            const xbuf = try allocator.alloc(u8, M * N * eb);
            fillRandomElems(rng, ek, xbuf, M * N);
            try orig_lists.append(allocator, .{ .elem_kind = ek, .bytes = xbuf, .len = M * N });
            try swap_lists.append(allocator, .{ .elem_kind = ek, .bytes = try allocator.dupe(u8, xbuf), .len = M * N });

            args_buf[0] = .{ .list_idx = 0 };
            args_buf[1] = .{ .scalar = rng.int(u64) & elemMask(ek) };
            args_buf[2] = .{ .scalar = M };
            args_buf[3] = .{ .scalar = N };
            args_buf[4] = .{ .scalar = start_o };
            args_buf[5] = .{ .scalar = start_i };
            args_len = 6;
            total_red += 1;
        }

        // 1) Analyze & independently certify.
        var plan = try LoopInterchange.analyzeProc(allocator, &store, &layouts, proc_id);
        defer plan.deinit(allocator);
        try testing.expectEqual(@as(usize, 1), plan.candidates.len);
        try LoopInterchange.verifyPlan(allocator, &store, &layouts, &plan);

        // 2) Run original oracle BEFORE rewrite.
        const orig_ret = try evalProc(allocator, &store, &layouts, proc_id, args_buf[0..args_len], &orig_lists);

        // 3) Rewrite to interchanged nest.
        try testing.expectEqual(@as(usize, 1), try LoopInterchange.rewritePlan(allocator, &store, &plan));

        // 4) Run interchanged oracle AFTER rewrite.
        const swap_ret = try evalProc(allocator, &store, &layouts, proc_id, args_buf[0..args_len], &swap_lists);

        // 5) Bit-exact differential assertion (including exact IEEE-754 f32/f64 bit patterns!).
        try testing.expectEqual(orig_ret, swap_ret);
        for (orig_lists.items, swap_lists.items) |ol, sl| {
            try testing.expectEqualSlices(u8, ol.bytes, sl.bytes);
        }

        // 6) Real ARC insertion + debug ArcCertify on the interchanged LIR!
        _ = try Arc.insert(&store, &layouts, .{ .roots = &.{proc_id}, .prove_uniqueness = true });
        total_arc += 1;
    }

    try testing.expectEqual(@as(usize, 100), total_transpose);
    try testing.expectEqual(@as(usize, 100), total_matmul);
    try testing.expectEqual(@as(usize, 100), total_red);
    try testing.expect(total_multi_carry > 20);
    try testing.expectEqual(@as(usize, 300), total_arc);
}

test "end-to-end 3-level f64 matmul (i, j, k) -> (i, k, j) bit-exact IEEE-754 + ARC certification" {
    const allocator = testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();

    const origin: StmtOrigin = .test_fixture;
    const list_f64 = try layouts.insertLayout(layout_mod.Layout.list(.f64));
    const j_i: JoinPointId = @fromBackingInt(1);
    const j_j: JoinPointId = @fromBackingInt(2);
    const j_k: JoinPointId = @fromBackingInt(3);

    const a_l = try store.addLocal(.{ .layout_idx = list_f64 });
    const b_l = try store.addLocal(.{ .layout_idx = list_f64 });
    const c_init = try store.addLocal(.{ .layout_idx = list_f64 });
    const m_lim = try store.addLocal(.{ .layout_idx = .u64 });
    const n_lim = try store.addLocal(.{ .layout_idx = .u64 });
    const k_lim = try store.addLocal(.{ .layout_idx = .u64 });
    const zero = try store.addLocal(.{ .layout_idx = .u64 });
    const one = try store.addLocal(.{ .layout_idx = .u64 });

    const iv_i = try store.addLocal(.{ .layout_idx = .u64 });
    const c_i = try store.addLocal(.{ .layout_idx = list_f64 });
    const cond_i = try store.addLocal(.{ .layout_idx = .bool });
    const iv_i_next = try store.addLocal(.{ .layout_idx = .u64 });
    const row_a = try store.addLocal(.{ .layout_idx = .u64 });
    const row_c = try store.addLocal(.{ .layout_idx = .u64 });

    const iv_j = try store.addLocal(.{ .layout_idx = .u64 });
    const c_j = try store.addLocal(.{ .layout_idx = list_f64 });
    const cond_j = try store.addLocal(.{ .layout_idx = .bool });
    const iv_j_next = try store.addLocal(.{ .layout_idx = .u64 });
    const idx_c = try store.addLocal(.{ .layout_idx = .u64 });

    const iv_k = try store.addLocal(.{ .layout_idx = .u64 });
    const c_k = try store.addLocal(.{ .layout_idx = list_f64 });
    const cond_k = try store.addLocal(.{ .layout_idx = .bool });
    const iv_k_next = try store.addLocal(.{ .layout_idx = .u64 });
    const idx_a = try store.addLocal(.{ .layout_idx = .u64 });
    const k_n = try store.addLocal(.{ .layout_idx = .u64 });
    const idx_b = try store.addLocal(.{ .layout_idx = .u64 });
    const vc = try store.addLocal(.{ .layout_idx = .f64 });
    const va = try store.addLocal(.{ .layout_idx = .f64 });
    const vb = try store.addLocal(.{ .layout_idx = .f64 });
    const prod = try store.addLocal(.{ .layout_idx = .f64 });
    const sum = try store.addLocal(.{ .layout_idx = .f64 });
    const c_next = try store.addLocal(.{ .layout_idx = list_f64 });

    var kb: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_k } }, origin);
    kb = try store.addCFStmt(.{ .set_local = .{ .target = c_k, .value = c_next, .mode = .initialize_join_param, .next = kb } }, origin);
    kb = try store.addCFStmt(.{ .set_local = .{ .target = iv_k, .value = iv_k_next, .mode = .initialize_join_param, .next = kb } }, origin);
    kb = try store.addLowLevelStmt(iv_k_next, .num_int_add_wrap, &.{ iv_k, one }, kb, origin);
    kb = try store.addLowLevelStmt(c_next, .list_set_in_place_unsafe, &.{ c_k, idx_c, sum }, kb, origin);
    kb = try store.addLowLevelStmt(sum, .num_float_add, &.{ vc, prod }, kb, origin);
    kb = try store.addLowLevelStmt(prod, .num_float_mul, &.{ va, vb }, kb, origin);
    kb = try store.addLowLevelStmt(vb, .list_get_unsafe, &.{ b_l, idx_b }, kb, origin);
    kb = try store.addLowLevelStmt(idx_b, .num_int_add_wrap, &.{ k_n, iv_j }, kb, origin);
    kb = try store.addLowLevelStmt(k_n, .num_int_mul_wrap, &.{ iv_k, n_lim }, kb, origin);
    kb = try store.addLowLevelStmt(va, .list_get_unsafe, &.{ a_l, idx_a }, kb, origin);
    kb = try store.addLowLevelStmt(idx_a, .num_int_add_wrap, &.{ row_a, iv_k }, kb, origin);
    kb = try store.addLowLevelStmt(vc, .list_get_unsafe, &.{ c_k, idx_c }, kb, origin);

    var kexit: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_j } }, origin);
    kexit = try store.addCFStmt(.{ .set_local = .{ .target = c_j, .value = c_k, .mode = .initialize_join_param, .next = kexit } }, origin);
    kexit = try store.addCFStmt(.{ .set_local = .{ .target = iv_j, .value = iv_j_next, .mode = .initialize_join_param, .next = kexit } }, origin);
    kexit = try store.addLowLevelStmt(iv_j_next, .num_int_add_wrap, &.{ iv_j, one }, kexit, origin);

    const k_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_k, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = kb }}), .default_branch = kexit } }, origin);
    const k_cond = try store.addLowLevelStmt(cond_k, .num_is_lt, &.{ iv_k, k_lim }, k_sw, origin);
    var k_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_k } }, origin);
    k_rem = try store.addCFStmt(.{ .set_local = .{ .target = c_k, .value = c_j, .mode = .initialize_join_param, .next = k_rem } }, origin);
    k_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_k, .value = zero, .mode = .initialize_join_param, .next = k_rem } }, origin);
    const k_join = try store.addCFStmt(.{ .join = .{ .id = j_k, .params = try store.addLocalSpan(&.{ iv_k, c_k }), .body = k_cond, .remainder = k_rem } }, origin);
    const j_pref = try store.addLowLevelStmt(idx_c, .num_int_add_wrap, &.{ row_c, iv_j }, k_join, origin);

    var jexit: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_i } }, origin);
    jexit = try store.addCFStmt(.{ .set_local = .{ .target = c_i, .value = c_j, .mode = .initialize_join_param, .next = jexit } }, origin);
    jexit = try store.addCFStmt(.{ .set_local = .{ .target = iv_i, .value = iv_i_next, .mode = .initialize_join_param, .next = jexit } }, origin);
    jexit = try store.addLowLevelStmt(iv_i_next, .num_int_add_wrap, &.{ iv_i, one }, jexit, origin);

    const j_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_j, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = j_pref }}), .default_branch = jexit } }, origin);
    const j_cond = try store.addLowLevelStmt(cond_j, .num_is_lt, &.{ iv_j, n_lim }, j_sw, origin);
    var j_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_j } }, origin);
    j_rem = try store.addCFStmt(.{ .set_local = .{ .target = c_j, .value = c_i, .mode = .initialize_join_param, .next = j_rem } }, origin);
    j_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_j, .value = zero, .mode = .initialize_join_param, .next = j_rem } }, origin);
    const j_join = try store.addCFStmt(.{ .join = .{ .id = j_j, .params = try store.addLocalSpan(&.{ iv_j, c_j }), .body = j_cond, .remainder = j_rem } }, origin);
    var i_pref = try store.addLowLevelStmt(row_c, .num_int_mul_wrap, &.{ iv_i, n_lim }, j_join, origin);
    i_pref = try store.addLowLevelStmt(row_a, .num_int_mul_wrap, &.{ iv_i, k_lim }, i_pref, origin);

    const i_ret = try store.addCFStmt(.{ .ret = .{ .value = c_i } }, origin);
    const i_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_i, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = i_pref }}), .default_branch = i_ret } }, origin);
    const i_cond = try store.addLowLevelStmt(cond_i, .num_is_lt, &.{ iv_i, m_lim }, i_sw, origin);
    var i_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_i } }, origin);
    i_rem = try store.addCFStmt(.{ .set_local = .{ .target = c_i, .value = c_init, .mode = .initialize_join_param, .next = i_rem } }, origin);
    i_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_i, .value = zero, .mode = .initialize_join_param, .next = i_rem } }, origin);
    var entry = try store.addCFStmt(.{ .join = .{ .id = j_i, .params = try store.addLocalSpan(&.{ iv_i, c_i }), .body = i_cond, .remainder = i_rem } }, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = entry } }, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = entry } }, origin);

    const proc_id = try addProcFrame(&store, &.{ a_l, b_l, c_init, m_lim, n_lim, k_lim }, list_f64, entry);

    var prng = std.Random.DefaultPrng.init(0x3333_4444_5555_6666);
    const rng = prng.random();
    const M: usize = 4;
    const N: usize = 5;
    const K: usize = 3;
    const abuf = try allocator.alloc(u8, M * K * 8);
    fillRandomElems(rng, .f64, abuf, M * K);
    const bbuf = try allocator.alloc(u8, K * N * 8);
    fillRandomElems(rng, .f64, bbuf, K * N);
    const cbuf = try allocator.alloc(u8, M * N * 8);
    fillRandomElems(rng, .f64, cbuf, M * N);

    var orig_lists: std.ArrayList(InterpList) = .empty;
    defer {
        for (orig_lists.items) |l| allocator.free(l.bytes);
        orig_lists.deinit(allocator);
    }
    try orig_lists.append(allocator, .{ .elem_kind = .f64, .bytes = abuf, .len = M * K });
    try orig_lists.append(allocator, .{ .elem_kind = .f64, .bytes = bbuf, .len = K * N });
    try orig_lists.append(allocator, .{ .elem_kind = .f64, .bytes = cbuf, .len = M * N });

    var swap_lists: std.ArrayList(InterpList) = .empty;
    defer {
        for (swap_lists.items) |l| allocator.free(l.bytes);
        swap_lists.deinit(allocator);
    }
    try swap_lists.append(allocator, .{ .elem_kind = .f64, .bytes = try allocator.dupe(u8, abuf), .len = M * K });
    try swap_lists.append(allocator, .{ .elem_kind = .f64, .bytes = try allocator.dupe(u8, bbuf), .len = K * N });
    try swap_lists.append(allocator, .{ .elem_kind = .f64, .bytes = try allocator.dupe(u8, cbuf), .len = M * N });

    const call_args = [_]InterpVal{
        .{ .list_idx = 0 },
        .{ .list_idx = 1 },
        .{ .list_idx = 2 },
        .{ .scalar = M },
        .{ .scalar = N },
        .{ .scalar = K },
    };
    const orig_ret = try evalProc(allocator, &store, &layouts, proc_id, &call_args, &orig_lists);

    var plan = try LoopInterchange.analyzeProc(allocator, &store, &layouts, proc_id);
    defer plan.deinit(allocator);
    try testing.expectEqual(@as(usize, 1), plan.candidates.len);
    try testing.expectEqual(LoopInterchange.InterchangeKind.outer_slice_accumulate, plan.candidates[0].kind);
    try testing.expectEqual(@backingInt(j_j), @backingInt(plan.candidates[0].outer_join_id));
    try testing.expectEqual(@backingInt(j_k), @backingInt(plan.candidates[0].inner_join_id));
    try LoopInterchange.verifyPlan(allocator, &store, &layouts, &plan);

    // Certifier negative mutations: every corrupted plan field must be rejected.
    plan.candidates[0].kind = .distinct_cell_map;
    try testing.expectError(error.PlanMetadataMismatch, LoopInterchange.verifyPlan(allocator, &store, &layouts, &plan));
    plan.candidates[0].kind = .outer_slice_accumulate;

    plan.candidates[0].orig_locality_score += 1;
    try testing.expectError(error.PlanMetadataMismatch, LoopInterchange.verifyPlan(allocator, &store, &layouts, &plan));
    plan.candidates[0].orig_locality_score -= 1;

    const saved_loads = plan.candidates[0].loads;
    plan.candidates[0].loads = &.{};
    try testing.expectError(error.PlanMetadataMismatch, LoopInterchange.verifyPlan(allocator, &store, &layouts, &plan));
    plan.candidates[0].loads = saved_loads;

    const saved_stores = plan.candidates[0].stores;
    plan.candidates[0].stores = &.{};
    try testing.expectError(error.PlanMetadataMismatch, LoopInterchange.verifyPlan(allocator, &store, &layouts, &plan));
    plan.candidates[0].stores = saved_stores;

    const saved_prefix = plan.candidates[0].outer_prefix_stmts;
    plan.candidates[0].outer_prefix_stmts = &.{};
    try testing.expectError(error.PlanMetadataMismatch, LoopInterchange.verifyPlan(allocator, &store, &layouts, &plan));
    plan.candidates[0].outer_prefix_stmts = saved_prefix;

    var dup_arr = [_]LoopInterchange.InterchangeCandidate{ plan.candidates[0], plan.candidates[0] };
    const dup_plan = LoopInterchange.Plan{ .candidates = &dup_arr };
    try testing.expectError(error.DuplicateOrOverlappingCandidate, LoopInterchange.verifyPlan(allocator, &store, &layouts, &dup_plan));

    try testing.expectEqual(@as(usize, 1), try LoopInterchange.rewritePlan(allocator, &store, &plan));

    const swap_ret = try evalProc(allocator, &store, &layouts, proc_id, &call_args, &swap_lists);
    try testing.expectEqual(orig_ret, swap_ret);
    try testing.expectEqualSlices(u8, orig_lists.items[2].bytes, swap_lists.items[2].bytes);

    _ = try Arc.insert(&store, &layouts, .{ .roots = &.{proc_id}, .prove_uniqueness = true });
}

test "synergy: LoopInterchange unlocks LoopVectorize 128-bit SIMD on u8 slice-accumulate + ARC certification" {
    const allocator = testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();

    const origin: StmtOrigin = .test_fixture;
    const list_u8 = try layouts.insertLayout(layout_mod.Layout.list(.u8));
    const j_outer: JoinPointId = @fromBackingInt(1);
    const j_inner: JoinPointId = @fromBackingInt(2);

    // Original: for j in 0..len(C): for k in 0..K: C[j] = C[j] ^ A[k]
    // After interchange: for k in 0..K: for j in 0..len(C): C[j] = C[j] ^ A[k]
    // Note: in the interchanged inner loop over j, `C[j]` is stride-1 contiguous with `limit = list_len(C)`
    // and `A[k]` is loaded once per j (wait: `A[k]` depends on `k`, so to make inner j 100% Stage-2A
    // vectorizable, let `c_val` be loop-invariant or broadcast `k` via `dst[j] = dst[j] + c_const`!).
    // Here: for j in 0..len(C): for k in 0..K: C[j] = C[j] + step_c  (exact outer-slice accum with stride-1 j!)
    const c_init = try store.addLocal(.{ .layout_idx = list_u8 });
    const step_c = try store.addLocal(.{ .layout_idx = .u8 });
    const k_lim = try store.addLocal(.{ .layout_idx = .u64 });
    const n_lim = try store.addLocal(.{ .layout_idx = .u64 });
    const zero = try store.addLocal(.{ .layout_idx = .u64 });
    const one = try store.addLocal(.{ .layout_idx = .u64 });

    const iv_j = try store.addLocal(.{ .layout_idx = .u64 });
    const c_o = try store.addLocal(.{ .layout_idx = list_u8 });
    const cond_j = try store.addLocal(.{ .layout_idx = .bool });
    const iv_j_next = try store.addLocal(.{ .layout_idx = .u64 });

    const iv_k = try store.addLocal(.{ .layout_idx = .u64 });
    const c_i = try store.addLocal(.{ .layout_idx = list_u8 });
    const cond_k = try store.addLocal(.{ .layout_idx = .bool });
    const iv_k_next = try store.addLocal(.{ .layout_idx = .u64 });

    const vc = try store.addLocal(.{ .layout_idx = .u8 });
    const sm = try store.addLocal(.{ .layout_idx = .u8 });
    const c_next = try store.addLocal(.{ .layout_idx = list_u8 });

    var ib: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
    ib = try store.addCFStmt(.{ .set_local = .{ .target = c_i, .value = c_next, .mode = .initialize_join_param, .next = ib } }, origin);
    ib = try store.addCFStmt(.{ .set_local = .{ .target = iv_k, .value = iv_k_next, .mode = .initialize_join_param, .next = ib } }, origin);
    ib = try store.addLowLevelStmt(iv_k_next, .num_int_add_wrap, &.{ iv_k, one }, ib, origin);
    ib = try store.addLowLevelStmt(c_next, .list_set_in_place_unsafe, &.{ c_i, iv_j, sm }, ib, origin);
    ib = try store.addLowLevelStmt(sm, .num_int_add_wrap, &.{ vc, step_c }, ib, origin);
    ib = try store.addLowLevelStmt(vc, .list_get_unsafe, &.{ c_i, iv_j }, ib, origin);

    var iexit: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
    iexit = try store.addCFStmt(.{ .set_local = .{ .target = c_o, .value = c_i, .mode = .initialize_join_param, .next = iexit } }, origin);
    iexit = try store.addCFStmt(.{ .set_local = .{ .target = iv_j, .value = iv_j_next, .mode = .initialize_join_param, .next = iexit } }, origin);
    iexit = try store.addLowLevelStmt(iv_j_next, .num_int_add_wrap, &.{ iv_j, one }, iexit, origin);

    const i_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_k, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ib }}), .default_branch = iexit } }, origin);
    const i_cond = try store.addLowLevelStmt(cond_k, .num_is_lt, &.{ iv_k, k_lim }, i_sw, origin);
    var i_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
    i_rem = try store.addCFStmt(.{ .set_local = .{ .target = c_i, .value = c_o, .mode = .initialize_join_param, .next = i_rem } }, origin);
    i_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_k, .value = zero, .mode = .initialize_join_param, .next = i_rem } }, origin);
    const inner_j = try store.addCFStmt(.{ .join = .{ .id = j_inner, .params = try store.addLocalSpan(&.{ iv_k, c_i }), .body = i_cond, .remainder = i_rem } }, origin);

    const o_ret = try store.addCFStmt(.{ .ret = .{ .value = c_o } }, origin);
    const o_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_j, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = inner_j }}), .default_branch = o_ret } }, origin);
    const o_cond = try store.addLowLevelStmt(cond_j, .num_is_lt, &.{ iv_j, n_lim }, o_sw, origin);
    var o_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
    o_rem = try store.addCFStmt(.{ .set_local = .{ .target = c_o, .value = c_init, .mode = .initialize_join_param, .next = o_rem } }, origin);
    o_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_j, .value = zero, .mode = .initialize_join_param, .next = o_rem } }, origin);
    var entry = try store.addCFStmt(.{ .join = .{ .id = j_outer, .params = try store.addLocalSpan(&.{ iv_j, c_o }), .body = o_cond, .remainder = o_rem } }, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = entry } }, origin);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = entry } }, origin);
    entry = try store.addLowLevelStmt(n_lim, .list_len, &.{c_init}, entry, origin);

    const proc_id = try addProcFrame(&store, &.{ c_init, step_c, k_lim }, list_u8, entry);

    // Before interchange: `LoopVectorize` CANNOT vectorize inner `k` (constant index `iv_j`, not `iv_k`)!
    {
        var vplan_before = try LoopVectorize.analyzeProc(allocator, &store, &layouts, proc_id);
        defer vplan_before.deinit(allocator);
        try testing.expectEqual(@as(usize, 0), vplan_before.candidates.len);
    }

    var prng = std.Random.DefaultPrng.init(0x7777_8888);
    const N: usize = 37; // 2 SIMD batches of 16 + 5 epilogue
    const cbuf = try allocator.alloc(u8, N);
    prng.random().bytes(cbuf);

    var l_orig: std.ArrayList(InterpList) = .empty;
    defer {
        for (l_orig.items) |l| allocator.free(l.bytes);
        l_orig.deinit(allocator);
    }
    try l_orig.append(allocator, .{ .elem_kind = .u8, .bytes = cbuf, .len = N });

    var l_both: std.ArrayList(InterpList) = .empty;
    defer {
        for (l_both.items) |l| allocator.free(l.bytes);
        l_both.deinit(allocator);
    }
    try l_both.append(allocator, .{ .elem_kind = .u8, .bytes = try allocator.dupe(u8, cbuf), .len = N });

    const call_args = [_]InterpVal{ .{ .list_idx = 0 }, .{ .scalar = 13 }, .{ .scalar = 4 } };
    _ = try evalProc(allocator, &store, &layouts, proc_id, &call_args, &l_orig);

    // Step 1: Stage 3.1 LoopInterchange `(j, k) -> (k, j)`.
    var iplan = try LoopInterchange.analyzeProc(allocator, &store, &layouts, proc_id);
    defer iplan.deinit(allocator);
    try testing.expectEqual(@as(usize, 1), iplan.candidates.len);
    try LoopInterchange.verifyPlan(allocator, &store, &layouts, &iplan);
    try testing.expectEqual(@as(usize, 1), try LoopInterchange.rewritePlan(allocator, &store, &iplan));

    // Step 1b: Re-bind inner bound to `list_len(c_o)` at the top of the interchanged outer loop
    // (modeling RangeProve's length-preservation proof across `list_set_in_place_unsafe` before
    // Stage 2B wires `RangeProve` directly between `LoopInterchange` and `LoopVectorize`).
    {
        const new_outer_j = store.getCFStmt(iplan.candidates[0].outer_join_stmt).join;
        const new_outer_cond = store.getCFStmt(new_outer_j.body).assign_low_level;
        const new_outer_sw_id = new_outer_cond.next;
        const new_outer_sw = store.getCFStmt(new_outer_sw_id).switch_stmt;
        const new_outer_brs = store.getCFSwitchBranches(new_outer_sw.branches);
        const new_inner_join_id_stmt = GuardedList.at(new_outer_brs, 0).body;
        const new_inner_j = store.getCFStmt(new_inner_join_id_stmt).join;
        const new_inner_cond_id = new_inner_j.body;
        const new_inner_cond = store.getCFStmt(new_inner_cond_id).assign_low_level;
        const new_iv_o = GuardedList.at(store.getLocalSpan(new_inner_cond.args), 0);

        const cur_lim = try store.addLocal(.{ .layout_idx = .u64 });
        const len_stmt = try store.addLowLevelStmt(cur_lim, .list_len, &.{c_o}, new_inner_join_id_stmt, origin);
        try store.replaceCFStmt(new_inner_cond_id, .{ .assign_low_level = .{
            .target = new_inner_cond.target,
            .op = .num_is_lt,
            .rc_effect = new_inner_cond.rc_effect,
            .args = try store.addLocalSpan(&.{ new_iv_o, cur_lim }),
            .next = new_inner_cond.next,
        } }, origin);
        try store.replaceCFStmt(new_outer_sw_id, .{ .switch_stmt = .{
            .cond = new_outer_sw.cond,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = len_stmt }}),
            .default_branch = new_outer_sw.default_branch,
        } }, origin);

        const existing = store.getLocalSpan(store.getProcSpec(proc_id).frame_locals);
        var fl: std.ArrayList(LocalId) = .empty;
        defer fl.deinit(allocator);
        for (0..existing.len) |i| try fl.append(allocator, GuardedList.at(existing, i));
        try fl.append(allocator, cur_lim);
        store.getProcSpecPtr(proc_id).frame_locals = try store.addLocalSpan(fl.items);
    }

    // Step 2: Stage 2A LoopVectorize now recognizes AND vectorizes the newly contiguous inner `j` loop!
    var vplan_after = try LoopVectorize.analyzeProc(allocator, &store, &layouts, proc_id);
    defer vplan_after.deinit(allocator);
    try testing.expectEqual(@as(usize, 1), vplan_after.candidates.len);
    try testing.expect(vplan_after.candidates[0].can_rewrite_now);
    try LoopVectorize.verifyPlan(allocator, &store, &layouts, &vplan_after);
    try testing.expectEqual(@as(usize, 1), try LoopVectorize.rewritePlan(allocator, &store, &vplan_after));

    // Step 3: Bit-exact execution after BOTH transforms + real ARC certification!
    _ = try evalProc(allocator, &store, &layouts, proc_id, &call_args, &l_both);
    try testing.expectEqualSlices(u8, l_orig.items[0].bytes, l_both.items[0].bytes);
    _ = try Arc.insert(&store, &layouts, .{ .roots = &.{proc_id}, .prove_uniqueness = true });
}

test "adversarial rejections: triangular bounds, non-injective stride, live-out iv_o, trapping op, already-optimal, and P0-1..P0-7 / P1-1..P1-3 regressions" {
    const allocator = testing.allocator;
    const origin: StmtOrigin = .test_fixture;
    const j_outer: JoinPointId = @fromBackingInt(1);
    const j_inner: JoinPointId = @fromBackingInt(2);

    const BadCase = enum {
        triangular_start,
        non_injective_stride,
        live_out_iv_o,
        trapping_add,
        already_row_major,
        wrapping_store_index_p1_1,
        exit_literal_clobber_p0_2,
        exit_set_before_step_p0_3,
        inner_body_redefines_outer_one_p0_4,
        live_out_cond_o_p0_6,
        rem_ref_source_clobbered_p0_7,
        alias_chain_40_hops_p1_2,
        dead_join_one_p1_3,
    };
    inline for ([_]BadCase{
        .triangular_start,
        .non_injective_stride,
        .live_out_iv_o,
        .trapping_add,
        .already_row_major,
        .wrapping_store_index_p1_1,
        .exit_literal_clobber_p0_2,
        .exit_set_before_step_p0_3,
        .inner_body_redefines_outer_one_p0_4,
        .live_out_cond_o_p0_6,
        .rem_ref_source_clobbered_p0_7,
        .alias_chain_40_hops_p1_2,
        .dead_join_one_p1_3,
    }) |bc| {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();

        const list_u32 = try layouts.insertLayout(layout_mod.Layout.list(.u32));
        const src = try store.addLocal(.{ .layout_idx = list_u32 });
        const dst_init = try store.addLocal(.{ .layout_idx = list_u32 });
        const m_lim = try store.addLocal(.{ .layout_idx = .u64 });
        const n_lim = try store.addLocal(.{ .layout_idx = .u64 });
        const bad_stride = try store.addLocal(.{ .layout_idx = .u64 });
        const zero = try store.addLocal(.{ .layout_idx = .u64 });
        const one = try store.addLocal(.{ .layout_idx = .u64 });
        const k_ext = try store.addLocal(.{ .layout_idx = .u32 });
        const rem_src = try store.addLocal(.{ .layout_idx = .u64 });
        const rem_copy = try store.addLocal(.{ .layout_idx = .u64 });

        const iv_o = try store.addLocal(.{ .layout_idx = .u64 });
        const dst_o = try store.addLocal(.{ .layout_idx = list_u32 });
        const cond_o = try store.addLocal(.{ .layout_idx = .bool });
        const iv_o_next = try store.addLocal(.{ .layout_idx = .u64 });

        const iv_i = try store.addLocal(.{ .layout_idx = .u64 });
        const dst_i = try store.addLocal(.{ .layout_idx = list_u32 });
        const cond_i = try store.addLocal(.{ .layout_idx = .bool });
        const iv_i_next = try store.addLocal(.{ .layout_idx = .u64 });

        const mul_r = try store.addLocal(.{ .layout_idx = .u64 });
        const r_idx = try store.addLocal(.{ .layout_idx = .u64 });
        const mul_w = try store.addLocal(.{ .layout_idx = .u64 });
        const w_idx = try store.addLocal(.{ .layout_idx = .u64 });
        const val = try store.addLocal(.{ .layout_idx = .u32 });
        const res_v = try store.addLocal(.{ .layout_idx = .u32 });
        const c1 = try store.addLocal(.{ .layout_idx = .u32 });
        const dst_next = try store.addLocal(.{ .layout_idx = list_u32 });

        // For P1-2: build a 40-hop alias chain from `dst_init` to `aliased_src` so `src` aliases `dst`.
        var aliased_src = src;
        var alias_hops: [40]LocalId = undefined;
        if (bc == .alias_chain_40_hops_p1_2) {
            for (0..40) |hi| {
                alias_hops[hi] = try store.addLocal(.{ .layout_idx = list_u32 });
            }
            aliased_src = alias_hops[39];
        }

        const one_i = if (bc == .inner_body_redefines_outer_one_p0_4 or bc == .dead_join_one_p1_3)
            try store.addLocal(.{ .layout_idx = .u64 })
        else
            one;

        var ib: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
        ib = try store.addCFStmt(.{ .set_local = .{ .target = dst_i, .value = dst_next, .mode = .initialize_join_param, .next = ib } }, origin);
        ib = try store.addCFStmt(.{ .set_local = .{ .target = iv_i, .value = iv_i_next, .mode = .initialize_join_param, .next = ib } }, origin);
        ib = try store.addLowLevelStmt(iv_i_next, .num_int_add_wrap, &.{ iv_i, one_i }, ib, origin);
        if (bc == .inner_body_redefines_outer_one_p0_4 or bc == .dead_join_one_p1_3) {
            ib = try store.addCFStmt(.{ .assign_literal = .{ .target = one_i, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = ib } }, origin);
        }
        if (bc == .inner_body_redefines_outer_one_p0_4) {
            // Redefine `one` (used by `outer_step_stmt`) to `2` inside `inner_body`!
            ib = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 2, .layout_idx = .u64 } }, .next = ib } }, origin);
        }
        if (bc == .rem_ref_source_clobbered_p0_7) {
            // Clobber `rem_src` which is read by `assign_ref rem_copy = rem_src` in `oj.remainder`!
            ib = try store.addCFStmt(.{ .assign_literal = .{ .target = rem_src, .value = .{ .i64_literal = .{ .value = 9, .layout_idx = .u64 } }, .next = ib } }, origin);
        }
        ib = try store.addLowLevelStmt(dst_next, .list_set_in_place_unsafe, &.{ dst_i, w_idx, res_v }, ib, origin);
        if (bc == .already_row_major) {
            ib = try store.addLowLevelStmt(w_idx, .num_int_add_proven_cannot_overflow, &.{ mul_w, iv_i }, ib, origin);
            ib = try store.addLowLevelStmt(mul_w, .num_int_mul_proven_cannot_overflow, &.{ iv_o, n_lim }, ib, origin);
        } else {
            const w_stride = if (bc == .non_injective_stride) bad_stride else m_lim;
            const add_idx_op: LowLevel = if (bc == .wrapping_store_index_p1_1) .num_int_add_wrap else .num_int_add_proven_cannot_overflow;
            const mul_idx_op: LowLevel = if (bc == .wrapping_store_index_p1_1) .num_int_mul_wrap else .num_int_mul_proven_cannot_overflow;
            ib = try store.addLowLevelStmt(w_idx, add_idx_op, &.{ mul_w, iv_o }, ib, origin);
            ib = try store.addLowLevelStmt(mul_w, mul_idx_op, &.{ iv_i, w_stride }, ib, origin);
        }
        const add_op: LowLevel = if (bc == .trapping_add) .num_int_add_crash_on_overflow else .num_int_add_wrap;
        const rhs_v = if (bc == .exit_literal_clobber_p0_2) k_ext else c1;
        ib = try store.addLowLevelStmt(res_v, add_op, &.{ val, rhs_v }, ib, origin);
        ib = try store.addCFStmt(.{ .assign_literal = .{ .target = c1, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u32 } }, .next = ib } }, origin);
        ib = try store.addLowLevelStmt(val, .list_get_unsafe, &.{ aliased_src, r_idx }, ib, origin);
        ib = try store.addLowLevelStmt(r_idx, .num_int_add_wrap, &.{ mul_r, iv_i }, ib, origin);
        ib = try store.addLowLevelStmt(mul_r, .num_int_mul_wrap, &.{ iv_o, n_lim }, ib, origin);

        var iexit: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
        if (bc == .exit_set_before_step_p0_3) {
            // Reversed order: `set_local iv_o = iv_o_next` BEFORE `iv_o_next = iv_o + 1`!
            iexit = try store.addLowLevelStmt(iv_o_next, .num_int_add_wrap, &.{ iv_o, one }, iexit, origin);
            iexit = try store.addCFStmt(.{ .set_local = .{ .target = dst_o, .value = dst_i, .mode = .initialize_join_param, .next = iexit } }, origin);
            iexit = try store.addCFStmt(.{ .set_local = .{ .target = iv_o, .value = iv_o_next, .mode = .initialize_join_param, .next = iexit } }, origin);
        } else {
            iexit = try store.addCFStmt(.{ .set_local = .{ .target = dst_o, .value = dst_i, .mode = .initialize_join_param, .next = iexit } }, origin);
            iexit = try store.addCFStmt(.{ .set_local = .{ .target = iv_o, .value = iv_o_next, .mode = .initialize_join_param, .next = iexit } }, origin);
            iexit = try store.addLowLevelStmt(iv_o_next, .num_int_add_wrap, &.{ iv_o, one }, iexit, origin);
            if (bc == .exit_literal_clobber_p0_2) {
                // Clobber `k_ext` (read inside inner body) via an `assign_literal` in `inner_exit`!
                iexit = try store.addCFStmt(.{ .assign_literal = .{ .target = k_ext, .value = .{ .i64_literal = .{ .value = 99, .layout_idx = .u32 } }, .next = iexit } }, origin);
            }
        }

        const i_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_i, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ib }}), .default_branch = iexit } }, origin);
        const i_cond = try store.addLowLevelStmt(cond_i, .num_is_lt, &.{ iv_i, n_lim }, i_sw, origin);
        var i_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
        i_rem = try store.addCFStmt(.{ .set_local = .{ .target = dst_i, .value = dst_o, .mode = .initialize_join_param, .next = i_rem } }, origin);
        const inner_start = if (bc == .triangular_start) iv_o else zero;
        i_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_i, .value = inner_start, .mode = .initialize_join_param, .next = i_rem } }, origin);
        const inner_j = try store.addCFStmt(.{ .join = .{ .id = j_inner, .params = try store.addLocalSpan(&.{ iv_i, dst_i }), .body = i_cond, .remainder = i_rem } }, origin);

        const o_ret = if (bc == .live_out_iv_o)
            try store.addCFStmt(.{ .ret = .{ .value = iv_o } }, origin)
        else if (bc == .live_out_cond_o_p0_6)
            try store.addCFStmt(.{ .ret = .{ .value = cond_o } }, origin)
        else
            try store.addCFStmt(.{ .ret = .{ .value = dst_o } }, origin);
        const o_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_o, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = inner_j }}), .default_branch = o_ret } }, origin);
        const o_cond = try store.addLowLevelStmt(cond_o, .num_is_lt, &.{ iv_o, m_lim }, o_sw, origin);
        var o_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
        o_rem = try store.addCFStmt(.{ .set_local = .{ .target = dst_o, .value = dst_init, .mode = .initialize_join_param, .next = o_rem } }, origin);
        o_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_o, .value = if (bc == .rem_ref_source_clobbered_p0_7) rem_copy else zero, .mode = .initialize_join_param, .next = o_rem } }, origin);
        if (bc == .rem_ref_source_clobbered_p0_7) {
            o_rem = try store.addCFStmt(.{ .assign_ref = .{ .target = rem_copy, .op = .{ .kind = .local, .source = rem_src }, .next = o_rem } }, origin);
        }
        var entry = try store.addCFStmt(.{ .join = .{ .id = j_outer, .params = try store.addLocalSpan(&.{ iv_o, dst_o }), .body = o_cond, .remainder = o_rem } }, origin);
        if (bc == .alias_chain_40_hops_p1_2) {
            var hi: usize = 40;
            while (hi > 0) {
                hi -= 1;
                const prev = if (hi == 0) dst_init else alias_hops[hi - 1];
                entry = try store.addCFStmt(.{ .assign_ref = .{ .target = alias_hops[hi], .op = .{ .kind = .local, .source = prev }, .next = entry } }, origin);
            }
        }
        if (bc == .dead_join_one_p1_3) {
            // Unreachable dead join whose body defines `one = 1`; must NOT make `one` a dominating literal!
            const dead_ret = try store.addCFStmt(.{ .ret = .{ .value = dst_init } }, origin);
            const dead_body = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = dead_ret } }, origin);
            entry = try store.addCFStmt(.{ .join = .{ .id = @fromBackingInt(99), .params = .empty(), .body = dead_body, .remainder = entry } }, origin);
        } else {
            entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = entry } }, origin);
        }
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = entry } }, origin);

        const ret_lay: layout_mod.Idx = if (bc == .live_out_iv_o) .u64 else if (bc == .live_out_cond_o_p0_6) .bool else list_u32;
        const proc_id = try addProcFrame(&store, &.{ src, dst_init, m_lim, n_lim, bad_stride, k_ext, rem_src }, ret_lay, entry);

        var plan = try LoopInterchange.analyzeProc(allocator, &store, &layouts, proc_id);
        defer plan.deinit(allocator);
        try testing.expectEqual(@as(usize, 0), plan.candidates.len);
    }
}

test "adversarial regressions P0-1 & P0-5: signed add-nsw reduction rejected, unsigned add-nuw accepted, ohdr.limit == inner_param rejected" {
    const allocator = testing.allocator;
    const origin: StmtOrigin = .test_fixture;
    const j_outer: JoinPointId = @fromBackingInt(1);
    const j_inner: JoinPointId = @fromBackingInt(2);

    // 1) P0-1: Signed `i8` `.num_int_add_proven_cannot_overflow` (LLVM `add nsw`) 2D reduction MUST be rejected!
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();
        const list_i8 = try layouts.insertLayout(layout_mod.Layout.list(.i8));

        const xs = try store.addLocal(.{ .layout_idx = list_i8 });
        const acc_init = try store.addLocal(.{ .layout_idx = .i8 });
        const m_lim = try store.addLocal(.{ .layout_idx = .u64 });
        const n_lim = try store.addLocal(.{ .layout_idx = .u64 });
        const zero = try store.addLocal(.{ .layout_idx = .u64 });
        const one = try store.addLocal(.{ .layout_idx = .u64 });
        const iv_o = try store.addLocal(.{ .layout_idx = .u64 });
        const acc_o = try store.addLocal(.{ .layout_idx = .i8 });
        const cond_o = try store.addLocal(.{ .layout_idx = .bool });
        const iv_o_next = try store.addLocal(.{ .layout_idx = .u64 });
        const iv_i = try store.addLocal(.{ .layout_idx = .u64 });
        const acc_i = try store.addLocal(.{ .layout_idx = .i8 });
        const cond_i = try store.addLocal(.{ .layout_idx = .bool });
        const iv_i_next = try store.addLocal(.{ .layout_idx = .u64 });
        const im = try store.addLocal(.{ .layout_idx = .u64 });
        const idx = try store.addLocal(.{ .layout_idx = .u64 });
        const val = try store.addLocal(.{ .layout_idx = .i8 });
        const acc_next = try store.addLocal(.{ .layout_idx = .i8 });

        var ib: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
        ib = try store.addCFStmt(.{ .set_local = .{ .target = acc_i, .value = acc_next, .mode = .initialize_join_param, .next = ib } }, origin);
        ib = try store.addCFStmt(.{ .set_local = .{ .target = iv_i, .value = iv_i_next, .mode = .initialize_join_param, .next = ib } }, origin);
        ib = try store.addLowLevelStmt(iv_i_next, .num_int_add_wrap, &.{ iv_i, one }, ib, origin);
        ib = try store.addLowLevelStmt(acc_next, .num_int_add_proven_cannot_overflow, &.{ acc_i, val }, ib, origin);
        ib = try store.addLowLevelStmt(val, .list_get_unsafe, &.{ xs, idx }, ib, origin);
        ib = try store.addLowLevelStmt(idx, .num_int_add_wrap, &.{ im, iv_o }, ib, origin);
        ib = try store.addLowLevelStmt(im, .num_int_mul_wrap, &.{ iv_i, m_lim }, ib, origin);

        var iexit: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
        iexit = try store.addCFStmt(.{ .set_local = .{ .target = acc_o, .value = acc_i, .mode = .initialize_join_param, .next = iexit } }, origin);
        iexit = try store.addCFStmt(.{ .set_local = .{ .target = iv_o, .value = iv_o_next, .mode = .initialize_join_param, .next = iexit } }, origin);
        iexit = try store.addLowLevelStmt(iv_o_next, .num_int_add_wrap, &.{ iv_o, one }, iexit, origin);

        const i_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_i, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ib }}), .default_branch = iexit } }, origin);
        const i_cond = try store.addLowLevelStmt(cond_i, .num_is_lt, &.{ iv_i, n_lim }, i_sw, origin);
        var i_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
        i_rem = try store.addCFStmt(.{ .set_local = .{ .target = acc_i, .value = acc_o, .mode = .initialize_join_param, .next = i_rem } }, origin);
        i_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_i, .value = zero, .mode = .initialize_join_param, .next = i_rem } }, origin);
        const inner_j = try store.addCFStmt(.{ .join = .{ .id = j_inner, .params = try store.addLocalSpan(&.{ iv_i, acc_i }), .body = i_cond, .remainder = i_rem } }, origin);

        const o_ret = try store.addCFStmt(.{ .ret = .{ .value = acc_o } }, origin);
        const o_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_o, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = inner_j }}), .default_branch = o_ret } }, origin);
        const o_cond = try store.addLowLevelStmt(cond_o, .num_is_lt, &.{ iv_o, m_lim }, o_sw, origin);
        var o_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
        o_rem = try store.addCFStmt(.{ .set_local = .{ .target = acc_o, .value = acc_init, .mode = .initialize_join_param, .next = o_rem } }, origin);
        o_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_o, .value = zero, .mode = .initialize_join_param, .next = o_rem } }, origin);
        var entry = try store.addCFStmt(.{ .join = .{ .id = j_outer, .params = try store.addLocalSpan(&.{ iv_o, acc_o }), .body = o_cond, .remainder = o_rem } }, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = entry } }, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = entry } }, origin);

        const proc_id = try addProcFrame(&store, &.{ xs, acc_init, m_lim, n_lim }, .i8, entry);
        var plan = try LoopInterchange.analyzeProc(allocator, &store, &layouts, proc_id);
        defer plan.deinit(allocator);
        try testing.expectEqual(@as(usize, 0), plan.candidates.len);

        // Also confirm our interpreter catches the exact M9 counterexample `[[64, -64], [64, -64]]`!
        const bad_a: u64 = 64;
        const bad_b: u64 = 64;
        try testing.expectError(error.SignedOverflowUB, evalScalarBin(.num_int_add_proven_cannot_overflow, .i8, bad_a, bad_b));
    }

    // 2) P0-1 positive side: Unsigned `u32` `.num_int_add_proven_cannot_overflow` (monotone `add nuw`) IS accepted!
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();
        const list_u32 = try layouts.insertLayout(layout_mod.Layout.list(.u32));

        const xs = try store.addLocal(.{ .layout_idx = list_u32 });
        const acc_init = try store.addLocal(.{ .layout_idx = .u32 });
        const m_lim = try store.addLocal(.{ .layout_idx = .u64 });
        const n_lim = try store.addLocal(.{ .layout_idx = .u64 });
        const zero = try store.addLocal(.{ .layout_idx = .u64 });
        const one = try store.addLocal(.{ .layout_idx = .u64 });
        const iv_o = try store.addLocal(.{ .layout_idx = .u64 });
        const acc_o = try store.addLocal(.{ .layout_idx = .u32 });
        const cond_o = try store.addLocal(.{ .layout_idx = .bool });
        const iv_o_next = try store.addLocal(.{ .layout_idx = .u64 });
        const iv_i = try store.addLocal(.{ .layout_idx = .u64 });
        const acc_i = try store.addLocal(.{ .layout_idx = .u32 });
        const cond_i = try store.addLocal(.{ .layout_idx = .bool });
        const iv_i_next = try store.addLocal(.{ .layout_idx = .u64 });
        const im = try store.addLocal(.{ .layout_idx = .u64 });
        const idx = try store.addLocal(.{ .layout_idx = .u64 });
        const val = try store.addLocal(.{ .layout_idx = .u32 });
        const acc_next = try store.addLocal(.{ .layout_idx = .u32 });

        var ib: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
        ib = try store.addCFStmt(.{ .set_local = .{ .target = acc_i, .value = acc_next, .mode = .initialize_join_param, .next = ib } }, origin);
        ib = try store.addCFStmt(.{ .set_local = .{ .target = iv_i, .value = iv_i_next, .mode = .initialize_join_param, .next = ib } }, origin);
        ib = try store.addLowLevelStmt(iv_i_next, .num_int_add_wrap, &.{ iv_i, one }, ib, origin);
        ib = try store.addLowLevelStmt(acc_next, .num_int_add_proven_cannot_overflow, &.{ acc_i, val }, ib, origin);
        ib = try store.addLowLevelStmt(val, .list_get_unsafe, &.{ xs, idx }, ib, origin);
        ib = try store.addLowLevelStmt(idx, .num_int_add_wrap, &.{ im, iv_o }, ib, origin);
        ib = try store.addLowLevelStmt(im, .num_int_mul_wrap, &.{ iv_i, m_lim }, ib, origin);

        var iexit: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
        iexit = try store.addCFStmt(.{ .set_local = .{ .target = acc_o, .value = acc_i, .mode = .initialize_join_param, .next = iexit } }, origin);
        iexit = try store.addCFStmt(.{ .set_local = .{ .target = iv_o, .value = iv_o_next, .mode = .initialize_join_param, .next = iexit } }, origin);
        iexit = try store.addLowLevelStmt(iv_o_next, .num_int_add_wrap, &.{ iv_o, one }, iexit, origin);

        const i_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_i, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ib }}), .default_branch = iexit } }, origin);
        const i_cond = try store.addLowLevelStmt(cond_i, .num_is_lt, &.{ iv_i, n_lim }, i_sw, origin);
        var i_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
        i_rem = try store.addCFStmt(.{ .set_local = .{ .target = acc_i, .value = acc_o, .mode = .initialize_join_param, .next = i_rem } }, origin);
        i_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_i, .value = zero, .mode = .initialize_join_param, .next = i_rem } }, origin);
        const inner_j = try store.addCFStmt(.{ .join = .{ .id = j_inner, .params = try store.addLocalSpan(&.{ iv_i, acc_i }), .body = i_cond, .remainder = i_rem } }, origin);

        const o_ret = try store.addCFStmt(.{ .ret = .{ .value = acc_o } }, origin);
        const o_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_o, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = inner_j }}), .default_branch = o_ret } }, origin);
        const o_cond = try store.addLowLevelStmt(cond_o, .num_is_lt, &.{ iv_o, m_lim }, o_sw, origin);
        var o_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
        o_rem = try store.addCFStmt(.{ .set_local = .{ .target = acc_o, .value = acc_init, .mode = .initialize_join_param, .next = o_rem } }, origin);
        o_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_o, .value = zero, .mode = .initialize_join_param, .next = o_rem } }, origin);
        var entry = try store.addCFStmt(.{ .join = .{ .id = j_outer, .params = try store.addLocalSpan(&.{ iv_o, acc_o }), .body = o_cond, .remainder = o_rem } }, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = entry } }, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = entry } }, origin);

        const proc_id = try addProcFrame(&store, &.{ xs, acc_init, m_lim, n_lim }, .u32, entry);
        var plan = try LoopInterchange.analyzeProc(allocator, &store, &layouts, proc_id);
        defer plan.deinit(allocator);
        try testing.expectEqual(@as(usize, 1), plan.candidates.len);
        try LoopInterchange.verifyPlan(allocator, &store, &layouts, &plan);
    }

    // 3) P0-5: `ohdr.limit_local == acc_i` (inner join parameter collides with outer loop bound!) MUST be rejected!
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();
        const list_u64 = try layouts.insertLayout(layout_mod.Layout.list(.u64));

        const xs = try store.addLocal(.{ .layout_idx = list_u64 });
        const acc_init = try store.addLocal(.{ .layout_idx = .u64 });
        const n_lim = try store.addLocal(.{ .layout_idx = .u64 });
        const zero = try store.addLocal(.{ .layout_idx = .u64 });
        const one = try store.addLocal(.{ .layout_idx = .u64 });
        const iv_o = try store.addLocal(.{ .layout_idx = .u64 });
        const acc_o = try store.addLocal(.{ .layout_idx = .u64 });
        const cond_o = try store.addLocal(.{ .layout_idx = .bool });
        const iv_o_next = try store.addLocal(.{ .layout_idx = .u64 });
        const iv_i = try store.addLocal(.{ .layout_idx = .u64 });
        const acc_i_is_m_lim = try store.addLocal(.{ .layout_idx = .u64 }); // Collides with outer limit!
        const cond_i = try store.addLocal(.{ .layout_idx = .bool });
        const iv_i_next = try store.addLocal(.{ .layout_idx = .u64 });
        const im = try store.addLocal(.{ .layout_idx = .u64 });
        const idx = try store.addLocal(.{ .layout_idx = .u64 });
        const val = try store.addLocal(.{ .layout_idx = .u64 });
        const acc_next = try store.addLocal(.{ .layout_idx = .u64 });

        var ib: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
        ib = try store.addCFStmt(.{ .set_local = .{ .target = acc_i_is_m_lim, .value = acc_next, .mode = .initialize_join_param, .next = ib } }, origin);
        ib = try store.addCFStmt(.{ .set_local = .{ .target = iv_i, .value = iv_i_next, .mode = .initialize_join_param, .next = ib } }, origin);
        ib = try store.addLowLevelStmt(iv_i_next, .num_int_add_wrap, &.{ iv_i, one }, ib, origin);
        ib = try store.addLowLevelStmt(acc_next, .num_int_add_wrap, &.{ acc_i_is_m_lim, val }, ib, origin);
        ib = try store.addLowLevelStmt(val, .list_get_unsafe, &.{ xs, idx }, ib, origin);
        ib = try store.addLowLevelStmt(idx, .num_int_add_wrap, &.{ im, iv_o }, ib, origin);
        ib = try store.addLowLevelStmt(im, .num_int_mul_wrap, &.{ iv_i, n_lim }, ib, origin);

        var iexit: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
        iexit = try store.addCFStmt(.{ .set_local = .{ .target = acc_o, .value = acc_i_is_m_lim, .mode = .initialize_join_param, .next = iexit } }, origin);
        iexit = try store.addCFStmt(.{ .set_local = .{ .target = iv_o, .value = iv_o_next, .mode = .initialize_join_param, .next = iexit } }, origin);
        iexit = try store.addLowLevelStmt(iv_o_next, .num_int_add_wrap, &.{ iv_o, one }, iexit, origin);

        const i_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_i, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ib }}), .default_branch = iexit } }, origin);
        const i_cond = try store.addLowLevelStmt(cond_i, .num_is_lt, &.{ iv_i, n_lim }, i_sw, origin);
        var i_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
        i_rem = try store.addCFStmt(.{ .set_local = .{ .target = acc_i_is_m_lim, .value = acc_o, .mode = .initialize_join_param, .next = i_rem } }, origin);
        i_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_i, .value = zero, .mode = .initialize_join_param, .next = i_rem } }, origin);
        const inner_j = try store.addCFStmt(.{ .join = .{ .id = j_inner, .params = try store.addLocalSpan(&.{ iv_i, acc_i_is_m_lim }), .body = i_cond, .remainder = i_rem } }, origin);

        const o_ret = try store.addCFStmt(.{ .ret = .{ .value = acc_o } }, origin);
        const o_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_o, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = inner_j }}), .default_branch = o_ret } }, origin);
        const o_cond = try store.addLowLevelStmt(cond_o, .num_is_lt, &.{ iv_o, acc_i_is_m_lim }, o_sw, origin);
        var o_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
        o_rem = try store.addCFStmt(.{ .set_local = .{ .target = acc_o, .value = acc_init, .mode = .initialize_join_param, .next = o_rem } }, origin);
        o_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_o, .value = zero, .mode = .initialize_join_param, .next = o_rem } }, origin);
        var entry = try store.addCFStmt(.{ .join = .{ .id = j_outer, .params = try store.addLocalSpan(&.{ iv_o, acc_o }), .body = o_cond, .remainder = o_rem } }, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = entry } }, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = entry } }, origin);

        const proc_id = try addProcFrame(&store, &.{ xs, acc_init, n_lim, acc_i_is_m_lim }, .u64, entry);
        var plan = try LoopInterchange.analyzeProc(allocator, &store, &layouts, proc_id);
        defer plan.deinit(allocator);
        try testing.expectEqual(@as(usize, 0), plan.candidates.len);
    }

    // 4) Certifier P0-NEW regression: `outer_prefix` targeting an `inner_param` (`iv_i`) MUST be
    //    rejected by BOTH `analyzeProc` AND a directly-crafted `Plan` passed to `verifyPlan`!
    {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();
        const list_u32 = try layouts.insertLayout(layout_mod.Layout.list(.u32));

        const src = try store.addLocal(.{ .layout_idx = list_u32 });
        const dst_init = try store.addLocal(.{ .layout_idx = list_u32 });
        const m_lim = try store.addLocal(.{ .layout_idx = .u64 });
        const n_lim = try store.addLocal(.{ .layout_idx = .u64 });
        const zero = try store.addLocal(.{ .layout_idx = .u64 });
        const one = try store.addLocal(.{ .layout_idx = .u64 });
        const iv_o = try store.addLocal(.{ .layout_idx = .u64 });
        const dst_o = try store.addLocal(.{ .layout_idx = list_u32 });
        const cond_o = try store.addLocal(.{ .layout_idx = .bool });
        const iv_o_next = try store.addLocal(.{ .layout_idx = .u64 });
        const iv_i = try store.addLocal(.{ .layout_idx = .u64 });
        const dst_i = try store.addLocal(.{ .layout_idx = list_u32 });
        const cond_i = try store.addLocal(.{ .layout_idx = .bool });
        const iv_i_next = try store.addLocal(.{ .layout_idx = .u64 });
        const mul_r = try store.addLocal(.{ .layout_idx = .u64 });
        const r_idx = try store.addLocal(.{ .layout_idx = .u64 });
        const mul_w = try store.addLocal(.{ .layout_idx = .u64 });
        const w_idx = try store.addLocal(.{ .layout_idx = .u64 });
        const val = try store.addLocal(.{ .layout_idx = .u32 });
        const dst_next = try store.addLocal(.{ .layout_idx = list_u32 });

        var ib: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
        ib = try store.addCFStmt(.{ .set_local = .{ .target = dst_i, .value = dst_next, .mode = .initialize_join_param, .next = ib } }, origin);
        ib = try store.addCFStmt(.{ .set_local = .{ .target = iv_i, .value = iv_i_next, .mode = .initialize_join_param, .next = ib } }, origin);
        ib = try store.addLowLevelStmt(iv_i_next, .num_int_add_wrap, &.{ iv_i, one }, ib, origin);
        ib = try store.addLowLevelStmt(dst_next, .list_set_in_place_unsafe, &.{ dst_i, w_idx, val }, ib, origin);
        ib = try store.addLowLevelStmt(w_idx, .num_int_add_proven_cannot_overflow, &.{ mul_w, iv_o }, ib, origin);
        ib = try store.addLowLevelStmt(mul_w, .num_int_mul_proven_cannot_overflow, &.{ iv_i, m_lim }, ib, origin);
        ib = try store.addLowLevelStmt(val, .list_get_unsafe, &.{ src, r_idx }, ib, origin);
        ib = try store.addLowLevelStmt(r_idx, .num_int_add_wrap, &.{ mul_r, iv_i }, ib, origin);
        ib = try store.addLowLevelStmt(mul_r, .num_int_mul_wrap, &.{ iv_o, n_lim }, ib, origin);

        var iexit: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
        iexit = try store.addCFStmt(.{ .set_local = .{ .target = dst_o, .value = dst_i, .mode = .initialize_join_param, .next = iexit } }, origin);
        iexit = try store.addCFStmt(.{ .set_local = .{ .target = iv_o, .value = iv_o_next, .mode = .initialize_join_param, .next = iexit } }, origin);
        iexit = try store.addLowLevelStmt(iv_o_next, .num_int_add_wrap, &.{ iv_o, one }, iexit, origin);

        const i_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_i, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ib }}), .default_branch = iexit } }, origin);
        const i_cond = try store.addLowLevelStmt(cond_i, .num_is_lt, &.{ iv_i, n_lim }, i_sw, origin);
        var i_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_inner } }, origin);
        i_rem = try store.addCFStmt(.{ .set_local = .{ .target = dst_i, .value = dst_o, .mode = .initialize_join_param, .next = i_rem } }, origin);
        i_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_i, .value = zero, .mode = .initialize_join_param, .next = i_rem } }, origin);
        const inner_j = try store.addCFStmt(.{ .join = .{ .id = j_inner, .params = try store.addLocalSpan(&.{ iv_i, dst_i }), .body = i_cond, .remainder = i_rem } }, origin);

        const o_ret = try store.addCFStmt(.{ .ret = .{ .value = dst_o } }, origin);
        const o_sw = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond_o, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = inner_j }}), .default_branch = o_ret } }, origin);
        const o_cond = try store.addLowLevelStmt(cond_o, .num_is_lt, &.{ iv_o, m_lim }, o_sw, origin);
        var o_rem: CFStmtId = try store.addCFStmt(.{ .jump = .{ .target = j_outer } }, origin);
        o_rem = try store.addCFStmt(.{ .set_local = .{ .target = dst_o, .value = dst_init, .mode = .initialize_join_param, .next = o_rem } }, origin);
        o_rem = try store.addCFStmt(.{ .set_local = .{ .target = iv_o, .value = zero, .mode = .initialize_join_param, .next = o_rem } }, origin);
        var entry = try store.addCFStmt(.{ .join = .{ .id = j_outer, .params = try store.addLocalSpan(&.{ iv_o, dst_o }), .body = o_cond, .remainder = o_rem } }, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = entry } }, origin);
        entry = try store.addCFStmt(.{ .assign_literal = .{ .target = zero, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = entry } }, origin);

        const proc_id = try addProcFrame(&store, &.{ src, dst_init, m_lim, n_lim }, list_u32, entry);

        // First obtain a clean certified plan on the valid nest, then inject `assign_literal iv_i = 0`
        // into `outer_prefix` and pass the mutated plan directly to `verifyPlan`!
        var valid_plan = try LoopInterchange.analyzeProc(allocator, &store, &layouts, proc_id);
        defer valid_plan.deinit(allocator);
        try testing.expectEqual(@as(usize, 1), valid_plan.candidates.len);

        const bad_pref = try store.addCFStmt(.{ .assign_literal = .{
            .target = iv_i,
            .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
            .next = inner_j,
        } }, origin);
        try store.replaceCFStmt(o_sw, .{ .switch_stmt = .{
            .cond = cond_o,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = bad_pref }}),
            .default_branch = o_ret,
        } }, origin);

        // Both `analyzeProc` AND direct `verifyPlan` must reject the poisoned prefix!
        var bad_analyze = try LoopInterchange.analyzeProc(allocator, &store, &layouts, proc_id);
        defer bad_analyze.deinit(allocator);
        try testing.expectEqual(@as(usize, 0), bad_analyze.candidates.len);

        const orig_pref = valid_plan.candidates[0].outer_prefix_stmts;
        var bad_pref_slice = [_]CFStmtId{bad_pref};
        valid_plan.candidates[0].outer_prefix_stmts = &bad_pref_slice;
        defer valid_plan.candidates[0].outer_prefix_stmts = orig_pref;
        try testing.expectError(error.InvalidBodyStatement, LoopInterchange.verifyPlan(allocator, &store, &layouts, &valid_plan));

        // Also confirm unsigned `nuw` overflow check in our reference oracle works!
        try testing.expectError(error.UnsignedOverflowUB, evalScalarBin(.num_int_add_proven_cannot_overflow, .u8, 200, 100));
    }
}
