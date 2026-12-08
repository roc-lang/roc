//! Pure-Alias Global Value Numbering (GVN) and algebraic simplification over
//! Roc statement-only LIR (`CFStmt`).
//!
//! Exploits Roc's 3-region uniqueness memory model (`design.md`):
//! - Logical values are immutable; `incref`/`decref` mutate only RC metadata,
//!   never payload bytes.
//! - Pure low-level operations (wrapping/proven arithmetic, comparisons,
//!   bitwise ops, `list_len` of unmodified lists), literals, and immutable field
//!   reads (`assign_ref`) can be deduplicated across `incref`/`decref` and across
//!   disjoint `store_struct`/`store_tag` mutations.
//! - Only a `store_struct`/`store_tag` targeting a local invalidates cached
//!   field reads rooted at that local (and conservative invalidation on opaque
//!   calls/memory writes).
//!
//! Soundness rests on dominance by construction: the GVN table is scoped to
//! single-predecessor regions and branched via explicit undo stacks on
//! `switch_stmt` / `switch_initialized_payload` / `join`, dropping all
//! non-entry-invariant facts at multi-predecessor joins.

const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");
const body_clone = @import("body_clone.zig");

const LIR = core.LIR;
const LirStore = core.LirStore;
const LowLevel = base.LowLevel;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;
const TaskExecutor = base.post_check_task_executor;

/// Deterministic rewrite telemetry returned by `PureGvnLicm.runProc`.
pub const Stats = struct {
    gvn_hits: u32 = 0,
    alias_propagations: u32 = 0,
    algebraic_folds: u32 = 0,
    reads_reused_across_rc: u32 = 0,
    sroa_folds: u32 = 0,
    switches_folded: u32 = 0,
    dead_stmts_eliminated: u32 = 0,
    licm_hoisted: u32 = 0,
};

const ExprKey = union(enum) {
    int_lit: struct {
        layout_idx: layout_mod.Idx,
        value: i64,
    },
    wide_int_lit: struct {
        layout_idx: layout_mod.Idx,
        value: i128,
    },
    static_data_lit: struct {
        layout_idx: layout_mod.Idx,
        id: LIR.StaticDataId,
    },
    ref_read: struct {
        kind: LIR.RefOp.Kind,
        source: LIR.LocalId,
        variant_index: u32,
        index: u32,
        layout_idx: layout_mod.Idx,
    },
    pure_ll2: struct {
        op: LowLevel,
        layout_idx: layout_mod.Idx,
        lhs: LIR.LocalId,
        rhs: LIR.LocalId,
    },
    pure_ll1: struct {
        op: LowLevel,
        layout_idx: layout_mod.Idx,
        arg: LIR.LocalId,
    },
};

const ExprEntry = struct {
    key: ExprKey,
    local: LIR.LocalId,
    /// Generation counter for field reads invalidated by `store_struct`/`store_tag`
    /// or opaque calls; pure arithmetic/literals use generation 0 (never invalidated).
    mem_epoch: u32,
    /// Number of RC statements seen when recorded (for telemetry).
    rc_epoch: u32,
};

/// Whether a `LowLevel` op is pure, deterministic, non-trapping, and
/// independent of mutable heap writes (safe to GVN across RC and stores).
pub fn isPureNonTrappingBinOp(op: LowLevel) bool {
    return op == .num_int_add_wrap or
        op == .num_int_add_proven_cannot_overflow or
        op == .num_int_add_overflows or
        op == .num_int_sub_wrap or
        op == .num_int_sub_proven_cannot_overflow or
        op == .num_int_sub_overflows or
        op == .num_int_mul_wrap or
        op == .num_int_mul_proven_cannot_overflow or
        op == .num_int_mul_overflows or
        op == .num_bitwise_and or
        op == .num_bitwise_or or
        op == .num_bitwise_xor or
        op == .num_is_lt or
        op == .num_is_lte or
        op == .num_is_gt or
        op == .num_is_gte or
        op == .num_is_eq;
}

/// Whether a pure binary `LowLevel` op is commutative on its two operands.
pub fn isCommutativeBinOp(op: LowLevel) bool {
    return op == .num_int_add_wrap or
        op == .num_int_add_proven_cannot_overflow or
        op == .num_int_add_overflows or
        op == .num_int_mul_wrap or
        op == .num_int_mul_proven_cannot_overflow or
        op == .num_int_mul_overflows or
        op == .num_bitwise_and or
        op == .num_bitwise_or or
        op == .num_bitwise_xor or
        op == .num_is_eq;
}

/// Whether a unary `LowLevel` op is pure and non-trapping on unmodified inputs.
pub fn isPureNonTrappingUnaryOp(op: LowLevel) bool {
    return op == .list_len;
}

/// Evaluate a pure constant integer conversion (narrow/wrap or widen) for `u8..u64`/`i8..i64`
/// layouts, returning the canonical `i64_literal` value (zero-extended for unsigned layouts
/// narrower than 64 bits, sign-extended for signed layouts, bit-cast for `u64`).
/// Z3-proven bit-exact in `verify_lir.py` #42 and `verify_peepholes.py` #108.
fn evalConstIntCast(op: LowLevel, dst_layout: layout_mod.Idx, v: i64) ?i64 {
    const is_int_cast =
        op == .u8_to_i8_wrap or op == .u8_to_i16 or op == .u8_to_i32 or op == .u8_to_i64 or
        op == .u8_to_u16 or op == .u8_to_u32 or op == .u8_to_u64 or
        op == .i8_to_i16 or op == .i8_to_i32 or op == .i8_to_i64 or
        op == .i8_to_u8_wrap or op == .i8_to_u16_wrap or op == .i8_to_u32_wrap or op == .i8_to_u64_wrap or
        op == .u16_to_i8_wrap or op == .u16_to_i16_wrap or op == .u16_to_i32 or op == .u16_to_i64 or
        op == .u16_to_u8_wrap or op == .u16_to_u32 or op == .u16_to_u64 or
        op == .i16_to_i8_wrap or op == .i16_to_i32 or op == .i16_to_i64 or
        op == .i16_to_u8_wrap or op == .i16_to_u16_wrap or op == .i16_to_u32_wrap or op == .i16_to_u64_wrap or
        op == .u32_to_i8_wrap or op == .u32_to_i16_wrap or op == .u32_to_i32_wrap or op == .u32_to_i64 or
        op == .u32_to_u8_wrap or op == .u32_to_u16_wrap or op == .u32_to_u64 or
        op == .i32_to_i8_wrap or op == .i32_to_i16_wrap or op == .i32_to_i64 or
        op == .i32_to_u8_wrap or op == .i32_to_u16_wrap or op == .i32_to_u32_wrap or op == .i32_to_u64_wrap or
        op == .u64_to_i8_wrap or op == .u64_to_i16_wrap or op == .u64_to_i32_wrap or op == .u64_to_i64_wrap or
        op == .u64_to_u8_wrap or op == .u64_to_u16_wrap or op == .u64_to_u32_wrap or
        op == .i64_to_i8_wrap or op == .i64_to_i16_wrap or op == .i64_to_i32_wrap or
        op == .i64_to_u8_wrap or op == .i64_to_u16_wrap or op == .i64_to_u32_wrap or op == .i64_to_u64_wrap;
    if (!is_int_cast) return null;
    const u: u64 = @bitCast(v);
    if (dst_layout == .u8) return @intCast(u & 0xff);
    if (dst_layout == .u16) return @intCast(u & 0xffff);
    if (dst_layout == .u32) return @intCast(u & 0xffff_ffff);
    if (dst_layout == .u64) return @bitCast(u);
    if (dst_layout == .i8) return @as(i64, @as(i8, @truncate(@as(i64, @bitCast(u)))));
    if (dst_layout == .i16) return @as(i64, @as(i16, @truncate(@as(i64, @bitCast(u)))));
    if (dst_layout == .i32) return @as(i64, @as(i32, @truncate(@as(i64, @bitCast(u)))));
    if (dst_layout == .i64) return @bitCast(u);
    return null;
}

/// Evaluate a constant integer binary op on `u8..u64` / `i8..i64` layouts.
/// For checked-overflow ops, returns `null` if the operation overflows so traps are preserved.
fn evalConstIntBinOp(op: LowLevel, target_layout: layout_mod.Idx, lv: i64, rv: i64) ?i64 {
    const lu: u64 = @bitCast(lv);
    const ru: u64 = @bitCast(rv);
    const is_wrap = op == .num_int_add_wrap or op == .num_int_add_proven_cannot_overflow or
        op == .num_int_sub_wrap or op == .num_int_sub_proven_cannot_overflow or
        op == .num_int_mul_wrap or op == .num_int_mul_proven_cannot_overflow or
        op == .num_bitwise_and or op == .num_bitwise_or or op == .num_bitwise_xor or
        op == .num_shift_left_by or op == .num_shift_right_zf_by or op == .num_shift_right_by;
    const is_checked = op == .num_int_add_crash_on_overflow or op == .num_plus or
        op == .num_int_sub_crash_on_overflow or op == .num_minus or
        op == .num_int_mul_crash_on_overflow or op == .num_times;
    if (!is_wrap and !is_checked) return null;

    const is_add = op == .num_int_add_wrap or op == .num_int_add_proven_cannot_overflow or op == .num_int_add_crash_on_overflow or op == .num_plus;
    const is_sub = op == .num_int_sub_wrap or op == .num_int_sub_proven_cannot_overflow or op == .num_int_sub_crash_on_overflow or op == .num_minus;
    const is_mul = op == .num_int_mul_wrap or op == .num_int_mul_proven_cannot_overflow or op == .num_int_mul_crash_on_overflow or op == .num_times;

    if (is_checked) {
        if (target_layout == .u8) {
            const a: u8 = @truncate(lu);
            const b: u8 = @truncate(ru);
            const r = if (is_add) @addWithOverflow(a, b) else if (is_sub) @subWithOverflow(a, b) else @mulWithOverflow(a, b);
            return if (r[1] != 0) null else @as(i64, r[0]);
        }
        if (target_layout == .u16) {
            const a: u16 = @truncate(lu);
            const b: u16 = @truncate(ru);
            const r = if (is_add) @addWithOverflow(a, b) else if (is_sub) @subWithOverflow(a, b) else @mulWithOverflow(a, b);
            return if (r[1] != 0) null else @as(i64, r[0]);
        }
        if (target_layout == .u32) {
            const a: u32 = @truncate(lu);
            const b: u32 = @truncate(ru);
            const r = if (is_add) @addWithOverflow(a, b) else if (is_sub) @subWithOverflow(a, b) else @mulWithOverflow(a, b);
            return if (r[1] != 0) null else @as(i64, r[0]);
        }
        if (target_layout == .u64) {
            const r = if (is_add) @addWithOverflow(lu, ru) else if (is_sub) @subWithOverflow(lu, ru) else @mulWithOverflow(lu, ru);
            return if (r[1] != 0) null else @bitCast(r[0]);
        }
        if (target_layout == .i8) {
            const a: i8 = @truncate(lv);
            const b: i8 = @truncate(rv);
            const r = if (is_add) @addWithOverflow(a, b) else if (is_sub) @subWithOverflow(a, b) else @mulWithOverflow(a, b);
            return if (r[1] != 0) null else @as(i64, r[0]);
        }
        if (target_layout == .i16) {
            const a: i16 = @truncate(lv);
            const b: i16 = @truncate(rv);
            const r = if (is_add) @addWithOverflow(a, b) else if (is_sub) @subWithOverflow(a, b) else @mulWithOverflow(a, b);
            return if (r[1] != 0) null else @as(i64, r[0]);
        }
        if (target_layout == .i32) {
            const a: i32 = @truncate(lv);
            const b: i32 = @truncate(rv);
            const r = if (is_add) @addWithOverflow(a, b) else if (is_sub) @subWithOverflow(a, b) else @mulWithOverflow(a, b);
            return if (r[1] != 0) null else @as(i64, r[0]);
        }
        if (target_layout == .i64) {
            const r = if (is_add) @addWithOverflow(lv, rv) else if (is_sub) @subWithOverflow(lv, rv) else @mulWithOverflow(lv, rv);
            return if (r[1] != 0) null else r[0];
        }
        return null;
    }

    if (target_layout == .u8) {
        const a: u8 = @truncate(lu);
        const b: u8 = @truncate(ru);
        const sh: u3 = @truncate(ru);
        const res: u8 = if (is_add) a +% b else if (is_sub) a -% b else if (is_mul) a *% b else if (op == .num_bitwise_and) a & b else if (op == .num_bitwise_or) a | b else if (op == .num_bitwise_xor) a ^ b else if (op == .num_shift_left_by) a << sh else if (op == .num_shift_right_zf_by or op == .num_shift_right_by) a >> sh else return null;
        return @as(i64, res);
    }
    if (target_layout == .u16) {
        const a: u16 = @truncate(lu);
        const b: u16 = @truncate(ru);
        const sh: u4 = @truncate(ru);
        const res: u16 = if (is_add) a +% b else if (is_sub) a -% b else if (is_mul) a *% b else if (op == .num_bitwise_and) a & b else if (op == .num_bitwise_or) a | b else if (op == .num_bitwise_xor) a ^ b else if (op == .num_shift_left_by) a << sh else if (op == .num_shift_right_zf_by or op == .num_shift_right_by) a >> sh else return null;
        return @as(i64, res);
    }
    if (target_layout == .u32) {
        const a: u32 = @truncate(lu);
        const b: u32 = @truncate(ru);
        const sh: u5 = @truncate(ru);
        const res: u32 = if (is_add) a +% b else if (is_sub) a -% b else if (is_mul) a *% b else if (op == .num_bitwise_and) a & b else if (op == .num_bitwise_or) a | b else if (op == .num_bitwise_xor) a ^ b else if (op == .num_shift_left_by) a << sh else if (op == .num_shift_right_zf_by or op == .num_shift_right_by) a >> sh else return null;
        return @as(i64, res);
    }
    if (target_layout == .u64) {
        const sh: u6 = @truncate(ru);
        const res: u64 = if (is_add) lu +% ru else if (is_sub) lu -% ru else if (is_mul) lu *% ru else if (op == .num_bitwise_and) lu & ru else if (op == .num_bitwise_or) lu | ru else if (op == .num_bitwise_xor) lu ^ ru else if (op == .num_shift_left_by) lu << sh else if (op == .num_shift_right_zf_by or op == .num_shift_right_by) lu >> sh else return null;
        return @bitCast(res);
    }
    if (target_layout == .i8) {
        const a: i8 = @truncate(lv);
        const b: i8 = @truncate(rv);
        const sh: u3 = @truncate(ru);
        const res: i8 = if (is_add) a +% b else if (is_sub) a -% b else if (is_mul) a *% b else if (op == .num_bitwise_and) a & b else if (op == .num_bitwise_or) a | b else if (op == .num_bitwise_xor) a ^ b else if (op == .num_shift_left_by) a << sh else if (op == .num_shift_right_by) a >> sh else if (op == .num_shift_right_zf_by) @bitCast(@as(u8, @bitCast(a)) >> sh) else return null;
        return @as(i64, res);
    }
    if (target_layout == .i16) {
        const a: i16 = @truncate(lv);
        const b: i16 = @truncate(rv);
        const sh: u4 = @truncate(ru);
        const res: i16 = if (is_add) a +% b else if (is_sub) a -% b else if (is_mul) a *% b else if (op == .num_bitwise_and) a & b else if (op == .num_bitwise_or) a | b else if (op == .num_bitwise_xor) a ^ b else if (op == .num_shift_left_by) a << sh else if (op == .num_shift_right_by) a >> sh else if (op == .num_shift_right_zf_by) @bitCast(@as(u16, @bitCast(a)) >> sh) else return null;
        return @as(i64, res);
    }
    if (target_layout == .i32) {
        const a: i32 = @truncate(lv);
        const b: i32 = @truncate(rv);
        const sh: u5 = @truncate(ru);
        const res: i32 = if (is_add) a +% b else if (is_sub) a -% b else if (is_mul) a *% b else if (op == .num_bitwise_and) a & b else if (op == .num_bitwise_or) a | b else if (op == .num_bitwise_xor) a ^ b else if (op == .num_shift_left_by) a << sh else if (op == .num_shift_right_by) a >> sh else if (op == .num_shift_right_zf_by) @bitCast(@as(u32, @bitCast(a)) >> sh) else return null;
        return @as(i64, res);
    }
    if (target_layout == .i64) {
        const sh: u6 = @truncate(ru);
        const res: i64 = if (is_add) lv +% rv else if (is_sub) lv -% rv else if (is_mul) lv *% rv else if (op == .num_bitwise_and) lv & rv else if (op == .num_bitwise_or) lv | rv else if (op == .num_bitwise_xor) lv ^ rv else if (op == .num_shift_left_by) lv << sh else if (op == .num_shift_right_by) lv >> sh else if (op == .num_shift_right_zf_by) @bitCast(lu >> sh) else return null;
        return res;
    }
    return null;
}

/// O(1) scoped dense-column map keyed by `LIR.LocalId` with undo trail for branch
/// restoration and monotonic `scope_epoch` for O(1) merge-point scope dropping.
fn ScopedLocalMap(comptime V: type) type {
    return struct {
        const Self = @This();
        const Slot = struct {
            val: V,
            scope_epoch: u32,
        };
        const Undo = struct {
            key: LIR.LocalId,
            prev: ?Slot,
        };

        map: collections.DenseMapUnmanaged(LIR.LocalId, Slot) = .{},
        undo: std.ArrayList(Undo) = .empty,

        fn deinit(self: *Self, alloc: Allocator) void {
            self.map.deinit(alloc);
            self.undo.deinit(alloc);
        }

        fn clearRetainingCapacity(self: *Self) void {
            self.map.clearRetainingCapacity();
            self.undo.clearRetainingCapacity();
        }

        fn put(self: *Self, alloc: Allocator, key: LIR.LocalId, val: V, scope_epoch: u32) Allocator.Error!void {
            const gop = try self.map.getOrPut(alloc, key);
            const prev: ?Slot = if (gop.found_existing) gop.value_ptr.* else null;
            gop.value_ptr.* = .{ .val = val, .scope_epoch = scope_epoch };
            try self.undo.append(alloc, .{ .key = key, .prev = prev });
        }

        fn get(self: *const Self, key: LIR.LocalId, scope_epoch: u32) ?V {
            const slot = self.map.get(key) orelse return null;
            if (slot.scope_epoch != scope_epoch) return null;
            return slot.val;
        }

        fn getAnyScope(self: *const Self, key: LIR.LocalId) ?V {
            const slot = self.map.get(key) orelse return null;
            return slot.val;
        }

        fn restore(self: *Self, undo_len: usize) void {
            while (self.undo.items.len > undo_len) {
                const u = self.undo.pop().?;
                if (u.prev) |p| {
                    self.map.getPtr(u.key).?.* = p;
                } else {
                    _ = self.map.remove(u.key);
                }
            }
        }
    };
}

/// O(1) scoped hash map keyed by composite `ExprKey` with undo trail and
/// monotonic `scope_epoch` for O(1) merge-point scope dropping.
const ScopedExprMap = struct {
    const Slot = struct {
        entry: ExprEntry,
        scope_epoch: u32,
    };
    const Undo = struct {
        key: ExprKey,
        prev: ?Slot,
    };

    map: std.AutoHashMapUnmanaged(ExprKey, Slot) = .{},
    undo: std.ArrayList(Undo) = .empty,

    fn deinit(self: *ScopedExprMap, alloc: Allocator) void {
        self.map.deinit(alloc);
        self.undo.deinit(alloc);
    }

    fn clearRetainingCapacity(self: *ScopedExprMap) void {
        self.map.clearRetainingCapacity();
        self.undo.clearRetainingCapacity();
    }

    fn put(self: *ScopedExprMap, alloc: Allocator, entry: ExprEntry, scope_epoch: u32) Allocator.Error!void {
        const gop = try self.map.getOrPut(alloc, entry.key);
        const prev: ?Slot = if (gop.found_existing) gop.value_ptr.* else null;
        gop.value_ptr.* = .{ .entry = entry, .scope_epoch = scope_epoch };
        try self.undo.append(alloc, .{ .key = entry.key, .prev = prev });
    }

    fn get(self: *const ScopedExprMap, key: ExprKey, scope_epoch: u32) ?ExprEntry {
        const slot = self.map.get(key) orelse return null;
        if (slot.scope_epoch != scope_epoch) return null;
        return slot.entry;
    }

    fn restore(self: *ScopedExprMap, undo_len: usize) void {
        while (self.undo.items.len > undo_len) {
            const u = self.undo.pop().?;
            if (u.prev) |p| {
                self.map.putAssumeCapacity(u.key, p);
            } else {
                _ = self.map.remove(u.key);
            }
        }
    }
};

const GvnContext = struct {
    allocator: Allocator,
    store: *LirStore,
    layouts: *const layout_mod.Store,
    entries: ScopedExprMap = .{},
    /// Canonical immutable local alias table (target -> root source).
    aliases: ScopedLocalMap(LIR.LocalId) = .{},
    /// Known integer constants for algebraic identities (e.g. x + 0 -> x).
    const_ints: ScopedLocalMap(i64) = .{},
    /// Single-def local `assign_tag` definitions for SROA projection folding.
    tag_defs: ScopedLocalMap(TagDefEntry) = .{},
    /// Single-def local `assign_struct` definitions for SROA field projection folding.
    struct_defs: ScopedLocalMap(StructDefEntry) = .{},
    /// Known `.compare(lhs, rhs)` three-way ordering definitions (`0=After/GT`, `1=Before/LT`, `2=Same/EQ`).
    compare_defs: ScopedLocalMap(CompareDefEntry) = .{},
    /// Known boolean relational comparisons (`num_is_lt/lte/gt/gte`) for `bool_not` inversion.
    cmp_bool_defs: ScopedLocalMap(CmpBoolDefEntry) = .{},
    /// Known `bool_not(arg)` definitions for double-negation involution `!!x -> x`.
    bool_not_defs: ScopedLocalMap(BoolNotDefEntry) = .{},
    /// Most-recent in-place list write `(list, idx, val)` for immediate store-to-load forwarding.
    list_writes: std.ArrayList(ListWriteEntry) = .empty,
    /// Block-local immutable snapshots of mutable locals (`t = ref.local $x`).
    /// Active only while `$x` has not been invalidated since `inv_epoch`.
    var_snapshots: ScopedLocalMap(SnapshotEntry) = .{},
    /// Snapshot-guarded dominated checked-overflow binary ops whose operands may be mutable locals.
    var_checked_ops: std.ArrayList(CheckedOpEntry) = .empty,
    /// Snapshot-guarded dominated `list_len` reads on mutable list locals (Z3 #29).
    var_list_lens: ScopedLocalMap(VarListLenEntry) = .{},
    /// O(1) mutable-local invalidation tracker (`last_inv_epoch[id] > entry.inv_epoch`).
    last_inv_epoch: collections.DenseMapUnmanaged(LIR.LocalId, u32) = .{},
    inv_undo: std.ArrayList(InvUndo) = .empty,
    inv_counter: u32 = 0,
    /// Monotonic scope epoch for O(1) scope clearing at multi-predecessor merge points
    /// without clearing dense/hash tables underneath enclosing branch `Mark`s.
    scope_epoch: u32 = 1,
    next_scope_epoch: u32 = 2,
    list_writes_floor: usize = 0,
    var_checked_ops_floor: usize = 0,
    /// Constant `switch_stmt` statements folded to their statically selected branch.
    folded_switches: collections.DenseMapUnmanaged(LIR.CFStmtId, LIR.CFStmtId) = .{},
    /// Total reachable `jump` sites per `JoinPointId` across the procedure (from `prescan`).
    join_jump_counts: collections.DenseMapUnmanaged(LIR.JoinPointId, u32) = .{},
    /// Locals that have been mutated in place via `store_struct`/`store_tag`.
    mutated_ptrs: ScopedLocalMap(void) = .{},
    /// Locals that are rebound (`set_local`, `join.params`, `init_uninitialized`,
    /// or `store_struct`/`store_tag` destinations) anywhere in the procedure.
    /// Neither cached as targets nor substituted as immutable sources.
    mutable_locals: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{},
    /// Exact predecessor count of every reachable `CFStmtId`. Any statement with
    /// `in_degree > 1` is a merge point where branch-local facts are dropped.
    stmt_in_degree: collections.DenseMapUnmanaged(LIR.CFStmtId, u32) = .{},
    /// Monotonic first-visit sequence number per visited `CFStmtId` (Z3 #164).
    visited: collections.DenseMapUnmanaged(LIR.CFStmtId, u32) = .{},
    visit_counter: u32 = 0,
    /// Append-only logs across `walk` for O(1)-amortized acyclic-join dominating-fact
    /// preservation (Z3 #164): never rewound by `restore`.
    write_log: std.ArrayList(LIR.LocalId) = .empty,
    jump_log: std.ArrayList(LIR.JoinPointId) = .empty,
    revisit_seqs: std.ArrayList(u32) = .empty,
    heap_write_count: u32 = 0,
    /// Newly created locals (e.g. strength-reduction shift/mask constants) that
    /// must be merged into `proc.frame_locals` before ARC runs.
    new_locals: std.ArrayList(LIR.LocalId) = .empty,
    mem_epoch: u32 = 1,
    rc_epoch: u32 = 0,
    stats: Stats = .{},

    const InvUndo = struct {
        id: LIR.LocalId,
        prev: u32,
    };

    const TagDefEntry = struct {
        local: LIR.LocalId,
        variant_index: u32,
        discriminant: u32,
        payload: ?LIR.LocalId,
    };

    const StructDefEntry = struct {
        local: LIR.LocalId,
        fields: LIR.LocalSpan,
        inv_epoch: u32,
    };

    const CompareDefEntry = struct {
        local: LIR.LocalId,
        lhs: LIR.LocalId,
        rhs: LIR.LocalId,
        inv_epoch: u32,
    };

    const CmpBoolDefEntry = struct {
        local: LIR.LocalId,
        op: LowLevel,
        lhs: LIR.LocalId,
        rhs: LIR.LocalId,
        inv_epoch: u32,
    };

    const BoolNotDefEntry = struct {
        local: LIR.LocalId,
        arg: LIR.LocalId,
        inv_epoch: u32,
    };

    const ListWriteEntry = struct {
        list: LIR.LocalId,
        idx: LIR.LocalId,
        val: LIR.LocalId,
        inv_epoch: u32,
        mem_epoch: u32,
    };

    const SnapshotEntry = struct {
        from: LIR.LocalId,
        to: LIR.LocalId,
        inv_epoch: u32,
    };

    const CheckedOpEntry = struct {
        op: LowLevel,
        layout_idx: layout_mod.Idx,
        lhs: LIR.LocalId,
        rhs: LIR.LocalId,
        local: LIR.LocalId,
        inv_epoch: u32,
    };

    const VarListLenEntry = struct {
        list: LIR.LocalId,
        layout_idx: layout_mod.Idx,
        local: LIR.LocalId,
        inv_epoch: u32,
    };

    const Mark = struct {
        entries_undo: usize,
        aliases_undo: usize,
        const_ints_undo: usize,
        tag_defs_undo: usize,
        struct_defs_undo: usize,
        compare_defs_undo: usize,
        cmp_bool_defs_undo: usize,
        bool_not_defs_undo: usize,
        list_writes_len: usize,
        var_snapshots_undo: usize,
        var_checked_ops_len: usize,
        var_list_lens_undo: usize,
        inv_undo_len: usize,
        mutated_undo: usize,
        scope_epoch: u32,
        list_writes_floor: usize,
        var_checked_ops_floor: usize,
        mem_epoch: u32,
        rc_epoch: u32,
    };

    fn deinit(self: *GvnContext) void {
        self.entries.deinit(self.allocator);
        self.aliases.deinit(self.allocator);
        self.const_ints.deinit(self.allocator);
        self.tag_defs.deinit(self.allocator);
        self.struct_defs.deinit(self.allocator);
        self.compare_defs.deinit(self.allocator);
        self.cmp_bool_defs.deinit(self.allocator);
        self.bool_not_defs.deinit(self.allocator);
        self.list_writes.deinit(self.allocator);
        self.var_snapshots.deinit(self.allocator);
        self.var_checked_ops.deinit(self.allocator);
        self.var_list_lens.deinit(self.allocator);
        self.last_inv_epoch.deinit(self.allocator);
        self.inv_undo.deinit(self.allocator);
        self.folded_switches.deinit(self.allocator);
        self.join_jump_counts.deinit(self.allocator);
        self.mutated_ptrs.deinit(self.allocator);
        self.mutable_locals.deinit(self.allocator);
        self.stmt_in_degree.deinit(self.allocator);
        self.visited.deinit(self.allocator);
        self.write_log.deinit(self.allocator);
        self.jump_log.deinit(self.allocator);
        self.revisit_seqs.deinit(self.allocator);
        self.new_locals.deinit(self.allocator);
    }

    fn resetForProc(self: *GvnContext, keep_new_locals: bool) void {
        self.entries.clearRetainingCapacity();
        self.aliases.clearRetainingCapacity();
        self.const_ints.clearRetainingCapacity();
        self.tag_defs.clearRetainingCapacity();
        self.struct_defs.clearRetainingCapacity();
        self.compare_defs.clearRetainingCapacity();
        self.cmp_bool_defs.clearRetainingCapacity();
        self.bool_not_defs.clearRetainingCapacity();
        self.list_writes.clearRetainingCapacity();
        self.var_snapshots.clearRetainingCapacity();
        self.var_checked_ops.clearRetainingCapacity();
        self.var_list_lens.clearRetainingCapacity();
        self.last_inv_epoch.clearRetainingCapacity();
        self.inv_undo.clearRetainingCapacity();
        self.inv_counter = 0;
        self.scope_epoch = 1;
        self.next_scope_epoch = 2;
        self.list_writes_floor = 0;
        self.var_checked_ops_floor = 0;
        self.folded_switches.clearRetainingCapacity();
        self.join_jump_counts.clearRetainingCapacity();
        self.mutated_ptrs.clearRetainingCapacity();
        self.mutable_locals.clearRetainingCapacity();
        self.stmt_in_degree.clearRetainingCapacity();
        self.visited.clearRetainingCapacity();
        self.visit_counter = 0;
        self.write_log.clearRetainingCapacity();
        self.jump_log.clearRetainingCapacity();
        self.revisit_seqs.clearRetainingCapacity();
        self.heap_write_count = 0;
        if (!keep_new_locals) {
            self.new_locals.clearRetainingCapacity();
            self.stats = .{};
        }
        self.mem_epoch = 1;
        self.rc_epoch = 0;
    }

    fn recordInvalidate(self: *GvnContext, id: LIR.LocalId) Allocator.Error!void {
        try self.write_log.append(self.allocator, id);
        try self.recordInvalidateNoLog(id);
    }

    fn recordInvalidateNoLog(self: *GvnContext, id: LIR.LocalId) Allocator.Error!void {
        self.inv_counter += 1;
        const gop = try self.last_inv_epoch.getOrPut(self.allocator, id);
        const prev: u32 = if (gop.found_existing) gop.value_ptr.* else 0;
        gop.value_ptr.* = self.inv_counter;
        try self.inv_undo.append(self.allocator, .{ .id = id, .prev = prev });
    }

    fn isMutableLocal(self: *const GvnContext, id: LIR.LocalId) bool {
        return self.mutable_locals.contains(id);
    }

    fn prescan(self: *GvnContext, start: LIR.CFStmtId) Allocator.Error!void {
        var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
        defer seen.deinit(self.allocator);
        var def_seen: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
        defer def_seen.deinit(self.allocator);
        var stack: std.ArrayList(LIR.CFStmtId) = .empty;
        defer stack.deinit(self.allocator);

        const bumpIn = struct {
            fn add(map: *collections.DenseMapUnmanaged(LIR.CFStmtId, u32), alloc: Allocator, id: LIR.CFStmtId) Allocator.Error!void {
                const e = try map.getOrPut(alloc, id);
                if (e.found_existing) {
                    e.value_ptr.* +|= 1;
                } else {
                    e.value_ptr.* = 1;
                }
            }
            fn recordDef(
                defs: *collections.DenseMapUnmanaged(LIR.LocalId, void),
                muts: *collections.DenseMapUnmanaged(LIR.LocalId, void),
                alloc: Allocator,
                local: LIR.LocalId,
            ) Allocator.Error!void {
                const gop = try defs.getOrPut(alloc, local);
                if (gop.found_existing) {
                    try muts.put(alloc, local, {});
                }
            }
        };

        try bumpIn.add(&self.stmt_in_degree, self.allocator, start);
        try stack.append(self.allocator, start);

        while (stack.pop()) |id| {
            const gop = try seen.getOrPut(self.allocator, id);
            if (gop.found_existing) continue;

            const stmt = self.store.getCFStmtImmediate(id);
            switch (stmt.*) {
                .init_uninitialized => |s| {
                    try self.mutable_locals.put(self.allocator, s.target, {});
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.next);
                    try stack.append(self.allocator, s.next);
                },
                .set_local => |s| {
                    try self.mutable_locals.put(self.allocator, s.target, {});
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.next);
                    try stack.append(self.allocator, s.next);
                },
                .store_struct => |s| {
                    try self.mutable_locals.put(self.allocator, s.dest, {});
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.next);
                    try stack.append(self.allocator, s.next);
                },
                .store_tag => |s| {
                    try self.mutable_locals.put(self.allocator, s.dest, {});
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.next);
                    try stack.append(self.allocator, s.next);
                },
                .join => |s| {
                    const params = self.store.getLocalSpan(s.params);
                    for (0..params.len) |i| {
                        try self.mutable_locals.put(self.allocator, GuardedList.at(params, i), {});
                    }
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.remainder);
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.body);
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.body); // join body is always a merge
                    try stack.append(self.allocator, s.body);
                    try stack.append(self.allocator, s.remainder);
                },
                .switch_stmt => |s| {
                    const branches = self.store.getCFSwitchBranches(s.branches);
                    for (0..branches.len) |i| {
                        const b = GuardedList.at(branches, i).body;
                        try bumpIn.add(&self.stmt_in_degree, self.allocator, b);
                        try stack.append(self.allocator, b);
                    }
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.default_branch);
                    try stack.append(self.allocator, s.default_branch);
                },
                .switch_initialized_payload => |s| {
                    try self.mutable_locals.put(self.allocator, s.payload, {});
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.initialized_branch);
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.uninitialized_branch);
                    try stack.append(self.allocator, s.uninitialized_branch);
                    try stack.append(self.allocator, s.initialized_branch);
                },
                .str_match => |s| {
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.on_match);
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.on_miss);
                    try stack.append(self.allocator, s.on_miss);
                    try stack.append(self.allocator, s.on_match);
                },
                .str_match_set => |s| {
                    const arms = self.store.getStrMatchArms(s.arms);
                    for (0..arms.len) |i| {
                        const arm_b = GuardedList.at(arms, i).on_match;
                        try bumpIn.add(&self.stmt_in_degree, self.allocator, arm_b);
                        try stack.append(self.allocator, arm_b);
                    }
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.on_miss);
                    try stack.append(self.allocator, s.on_miss);
                },
                .assign_literal => |s| {
                    try bumpIn.recordDef(&def_seen, &self.mutable_locals, self.allocator, s.target);
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.next);
                    try stack.append(self.allocator, s.next);
                },
                .assign_ref => |s| {
                    try bumpIn.recordDef(&def_seen, &self.mutable_locals, self.allocator, s.target);
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.next);
                    try stack.append(self.allocator, s.next);
                },
                .assign_low_level => |s| {
                    try bumpIn.recordDef(&def_seen, &self.mutable_locals, self.allocator, s.target);
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.next);
                    try stack.append(self.allocator, s.next);
                },
                .assign_call => |s| {
                    try bumpIn.recordDef(&def_seen, &self.mutable_locals, self.allocator, s.target);
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.next);
                    try stack.append(self.allocator, s.next);
                },
                .assign_call_erased => |s| {
                    try bumpIn.recordDef(&def_seen, &self.mutable_locals, self.allocator, s.target);
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.next);
                    try stack.append(self.allocator, s.next);
                },
                .assign_packed_erased_fn => |s| {
                    try bumpIn.recordDef(&def_seen, &self.mutable_locals, self.allocator, s.target);
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.next);
                    try stack.append(self.allocator, s.next);
                },
                .assign_list => |s| {
                    try bumpIn.recordDef(&def_seen, &self.mutable_locals, self.allocator, s.target);
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.next);
                    try stack.append(self.allocator, s.next);
                },
                .assign_struct => |s| {
                    try bumpIn.recordDef(&def_seen, &self.mutable_locals, self.allocator, s.target);
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.next);
                    try stack.append(self.allocator, s.next);
                },
                .assign_tag => |s| {
                    try bumpIn.recordDef(&def_seen, &self.mutable_locals, self.allocator, s.target);
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.next);
                    try stack.append(self.allocator, s.next);
                },
                .incref => |s| {
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.next);
                    try stack.append(self.allocator, s.next);
                },
                .decref => |s| {
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.next);
                    try stack.append(self.allocator, s.next);
                },
                .decref_if_initialized => |s| {
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.next);
                    try stack.append(self.allocator, s.next);
                },
                .free => |s| {
                    try self.mutable_locals.put(self.allocator, s.value, {});
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.next);
                    try stack.append(self.allocator, s.next);
                },
                inline .arena_enter, .arena_exit => |s| {
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.next);
                    try stack.append(self.allocator, s.next);
                },
                .debug => |s| {
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.next);
                    try stack.append(self.allocator, s.next);
                },
                .expect => |s| {
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.next);
                    try stack.append(self.allocator, s.next);
                },
                .dyn => |s| {
                    try bumpIn.add(&self.stmt_in_degree, self.allocator, s.next);
                    try stack.append(self.allocator, s.next);
                },
                .jump => |s| {
                    const jgop = try self.join_jump_counts.getOrPut(self.allocator, s.target);
                    if (jgop.found_existing) {
                        jgop.value_ptr.* +|= 1;
                    } else {
                        jgop.value_ptr.* = 1;
                    }
                },
                .ret, .crash, .runtime_error, .comptime_exhaustiveness_failed, .expect_err => {},
            }
        }
    }

    fn mark(self: *const GvnContext) Mark {
        return .{
            .entries_undo = self.entries.undo.items.len,
            .aliases_undo = self.aliases.undo.items.len,
            .const_ints_undo = self.const_ints.undo.items.len,
            .tag_defs_undo = self.tag_defs.undo.items.len,
            .struct_defs_undo = self.struct_defs.undo.items.len,
            .compare_defs_undo = self.compare_defs.undo.items.len,
            .cmp_bool_defs_undo = self.cmp_bool_defs.undo.items.len,
            .bool_not_defs_undo = self.bool_not_defs.undo.items.len,
            .list_writes_len = self.list_writes.items.len,
            .var_snapshots_undo = self.var_snapshots.undo.items.len,
            .var_checked_ops_len = self.var_checked_ops.items.len,
            .var_list_lens_undo = self.var_list_lens.undo.items.len,
            .inv_undo_len = self.inv_undo.items.len,
            .mutated_undo = self.mutated_ptrs.undo.items.len,
            .scope_epoch = self.scope_epoch,
            .list_writes_floor = self.list_writes_floor,
            .var_checked_ops_floor = self.var_checked_ops_floor,
            .mem_epoch = self.mem_epoch,
            .rc_epoch = self.rc_epoch,
        };
    }

    fn restore(self: *GvnContext, m: Mark) void {
        self.entries.restore(m.entries_undo);
        self.aliases.restore(m.aliases_undo);
        self.const_ints.restore(m.const_ints_undo);
        self.tag_defs.restore(m.tag_defs_undo);
        self.struct_defs.restore(m.struct_defs_undo);
        self.compare_defs.restore(m.compare_defs_undo);
        self.cmp_bool_defs.restore(m.cmp_bool_defs_undo);
        self.bool_not_defs.restore(m.bool_not_defs_undo);
        self.list_writes.shrinkRetainingCapacity(m.list_writes_len);
        self.var_snapshots.restore(m.var_snapshots_undo);
        self.var_checked_ops.shrinkRetainingCapacity(m.var_checked_ops_len);
        self.var_list_lens.restore(m.var_list_lens_undo);
        while (self.inv_undo.items.len > m.inv_undo_len) {
            const u = self.inv_undo.pop().?;
            if (u.prev == 0) {
                _ = self.last_inv_epoch.remove(u.id);
            } else {
                self.last_inv_epoch.getPtr(u.id).?.* = u.prev;
            }
        }
        self.mutated_ptrs.restore(m.mutated_undo);
        self.scope_epoch = m.scope_epoch;
        self.list_writes_floor = m.list_writes_floor;
        self.var_checked_ops_floor = m.var_checked_ops_floor;
        self.mem_epoch = m.mem_epoch;
        self.rc_epoch = m.rc_epoch;
    }

    fn dropLocalScope(self: *GvnContext) void {
        self.scope_epoch = self.next_scope_epoch;
        self.next_scope_epoch += 1;
        self.list_writes_floor = self.list_writes.items.len;
        self.var_checked_ops_floor = self.var_checked_ops.items.len;
        self.mem_epoch += 1;
    }

    fn isTotalOrderIntLayout(idx: layout_mod.Idx) bool {
        return idx == .u8 or idx == .i8 or
            idx == .u16 or idx == .i16 or
            idx == .u32 or idx == .i32 or
            idx == .u64 or idx == .i64;
    }

    fn isInvalidatedSince(self: *const GvnContext, id: LIR.LocalId, inv_epoch: u32) bool {
        return (self.last_inv_epoch.get(id) orelse 0) > inv_epoch;
    }

    fn lookupCompareDef(self: *const GvnContext, id: LIR.LocalId) ?CompareDefEntry {
        if (self.compare_defs.get(id, self.scope_epoch)) |entry| {
            if (!self.isInvalidatedSince(entry.local, entry.inv_epoch) and
                !self.isInvalidatedSince(entry.lhs, entry.inv_epoch) and
                !self.isInvalidatedSince(entry.rhs, entry.inv_epoch))
            {
                return entry;
            }
        }
        const canon = self.resolveAlias(id);
        if (canon != id) {
            if (self.compare_defs.get(canon, self.scope_epoch)) |entry| {
                if (!self.isInvalidatedSince(entry.local, entry.inv_epoch) and
                    !self.isInvalidatedSince(entry.lhs, entry.inv_epoch) and
                    !self.isInvalidatedSince(entry.rhs, entry.inv_epoch))
                {
                    return entry;
                }
            }
        }
        return null;
    }

    fn lookupCmpBoolDef(self: *const GvnContext, id: LIR.LocalId) ?CmpBoolDefEntry {
        if (self.cmp_bool_defs.get(id, self.scope_epoch)) |entry| {
            if (!self.isInvalidatedSince(entry.local, entry.inv_epoch) and
                !self.isInvalidatedSince(entry.lhs, entry.inv_epoch) and
                !self.isInvalidatedSince(entry.rhs, entry.inv_epoch))
            {
                return entry;
            }
        }
        const canon = self.resolveAlias(id);
        if (canon != id) {
            if (self.cmp_bool_defs.get(canon, self.scope_epoch)) |entry| {
                if (!self.isInvalidatedSince(entry.local, entry.inv_epoch) and
                    !self.isInvalidatedSince(entry.lhs, entry.inv_epoch) and
                    !self.isInvalidatedSince(entry.rhs, entry.inv_epoch))
                {
                    return entry;
                }
            }
        }
        return null;
    }

    fn lookupBoolNotDef(self: *const GvnContext, id: LIR.LocalId) ?LIR.LocalId {
        const canon = self.resolveAlias(id);
        if (self.bool_not_defs.get(id, self.scope_epoch)) |entry| {
            if (!self.isInvalidatedSince(entry.local, entry.inv_epoch) and
                !self.isInvalidatedSince(entry.arg, entry.inv_epoch))
            {
                return entry.arg;
            }
        }
        if (canon != id) {
            if (self.bool_not_defs.get(canon, self.scope_epoch)) |entry| {
                if (!self.isInvalidatedSince(entry.local, entry.inv_epoch) and
                    !self.isInvalidatedSince(entry.arg, entry.inv_epoch))
                {
                    return entry.arg;
                }
            }
        }
        // Immutable SSA `bool_not` definitions (`!mutable(local) and !mutable(arg)`)
        // remain valid across intermediate multi-predecessor `join` scope drops
        // (sibling branch entries were already unwound by `restore`).
        if (self.bool_not_defs.getAnyScope(id)) |entry| {
            if (!self.isMutableLocal(entry.local) and !self.isMutableLocal(entry.arg)) {
                return entry.arg;
            }
        }
        if (canon != id) {
            if (self.bool_not_defs.getAnyScope(canon)) |entry| {
                if (!self.isMutableLocal(entry.local) and !self.isMutableLocal(entry.arg)) {
                    return entry.arg;
                }
            }
        }
        return null;
    }

    fn lookupListWrite(self: *const GvnContext, list: LIR.LocalId, idx: LIR.LocalId) ?LIR.LocalId {
        var i: usize = self.list_writes.items.len;
        while (i > self.list_writes_floor) {
            i -= 1;
            const entry = self.list_writes.items[i];
            if (entry.mem_epoch != self.mem_epoch) continue;
            if (entry.list != list or entry.idx != idx) continue;
            if (!self.isInvalidatedSince(entry.list, entry.inv_epoch) and
                !self.isInvalidatedSince(entry.idx, entry.inv_epoch) and
                !self.isInvalidatedSince(entry.val, entry.inv_epoch))
            {
                return entry.val;
            }
        }
        return null;
    }

    /// Resolve an operand through immutable `aliases` and currently-valid
    /// mutable-var snapshots (`t = ref.local $x` before any write to `$x`).
    fn resolveOperand(self: *const GvnContext, id: LIR.LocalId) LIR.LocalId {
        var cur = self.resolveAlias(id);
        const orig_layout = self.store.getLocal(id).layout_idx;
        var steps: usize = 0;
        while (steps < 8) : (steps += 1) {
            const entry = self.var_snapshots.get(cur, self.scope_epoch) orelse break;
            if (!self.isInvalidatedSince(entry.to, entry.inv_epoch) and
                self.store.getLocal(entry.to).layout_idx == orig_layout and
                self.store.getLocal(entry.to).dyn == null)
            {
                cur = self.resolveAlias(entry.to);
            } else {
                break;
            }
        }
        return cur;
    }

    /// Rewrite a `LocalSpan` in place by allocating a fresh span whenever at least
    /// one operand resolves to an active alias or un-invalidated mutable-var snapshot.
    fn rewriteOperandSpan(self: *GvnContext, span: LIR.LocalSpan) Allocator.Error!LIR.LocalSpan {
        const items = self.store.getLocalSpan(span);
        if (items.len == 0) return span;
        var any_changed = false;
        for (0..items.len) |i| {
            const orig = GuardedList.at(items, i);
            if (self.resolveOperand(orig) != orig) {
                any_changed = true;
                break;
            }
        }
        if (!any_changed) return span;
        var buf: std.ArrayList(LIR.LocalId) = .empty;
        defer buf.deinit(self.allocator);
        try buf.ensureTotalCapacity(self.allocator, items.len);
        for (0..items.len) |i| {
            const orig = GuardedList.at(items, i);
            const resolved = self.resolveOperand(orig);
            if (resolved != orig) self.stats.alias_propagations += 1;
            buf.appendAssumeCapacity(resolved);
        }
        return self.store.addLocalSpan(buf.items);
    }

    fn lookupTagDef(self: *const GvnContext, id: LIR.LocalId) ?TagDefEntry {
        const canon = self.resolveAlias(id);
        return self.tag_defs.get(canon, self.scope_epoch);
    }

    fn lookupStructDef(self: *const GvnContext, id: LIR.LocalId) ?StructDefEntry {
        const is_mut = self.isMutableLocal(id);
        const canon = if (is_mut) id else self.resolveAlias(id);
        const entry = self.struct_defs.get(canon, self.scope_epoch) orelse return null;
        if (is_mut and self.isInvalidatedSince(canon, entry.inv_epoch)) return null;
        return entry;
    }

    fn resolveAlias(self: *const GvnContext, id: LIR.LocalId) LIR.LocalId {
        var cur = id;
        var steps: usize = 0;
        while (steps < 16) : (steps += 1) {
            if (self.aliases.get(cur, self.scope_epoch)) |next| {
                cur = next;
            } else {
                break;
            }
        }
        return cur;
    }

    fn lookupConstInt(self: *const GvnContext, id: LIR.LocalId) ?i64 {
        const canon = self.resolveAlias(id);
        return self.const_ints.get(canon, self.scope_epoch);
    }

    /// True when `a` and `b` denote the same local or two immutable integer
    /// literals with identical layout and constant value.
    fn sameCheckedOperand(self: *const GvnContext, a: LIR.LocalId, b: LIR.LocalId) bool {
        if (a == b) return true;
        if (!self.isMutableLocal(a) and !self.isMutableLocal(b) and
            self.store.getLocal(a).layout_idx == self.store.getLocal(b).layout_idx)
        {
            if (self.lookupConstInt(a)) |ca| {
                if (self.lookupConstInt(b)) |cb| {
                    return ca == cb;
                }
            }
        }
        return false;
    }

    fn isMutated(self: *const GvnContext, id: LIR.LocalId) bool {
        const canon = self.resolveAlias(id);
        return self.mutated_ptrs.getAnyScope(canon) != null;
    }

    fn lookupExpr(self: *const GvnContext, key: ExprKey, require_mem_epoch: bool) ?ExprEntry {
        const entry = self.entries.get(key, self.scope_epoch) orelse return null;
        if (require_mem_epoch and entry.mem_epoch != self.mem_epoch) return null;
        return entry;
    }

    fn tryAlgebraicIdentity(self: *const GvnContext, op: LowLevel, lhs: LIR.LocalId, rhs: LIR.LocalId) ?LIR.LocalId {
        const rhs_c = self.lookupConstInt(rhs);
        const lhs_c = self.lookupConstInt(lhs);
        if (op == .num_int_add_wrap or op == .num_int_add_proven_cannot_overflow) {
            if (rhs_c != null and rhs_c.? == 0) return lhs;
            if (lhs_c != null and lhs_c.? == 0) return rhs;
            return null;
        }
        if (op == .num_int_sub_wrap or op == .num_int_sub_proven_cannot_overflow) {
            if (rhs_c != null and rhs_c.? == 0) return lhs;
            return null;
        }
        if (op == .num_int_mul_wrap or op == .num_int_mul_proven_cannot_overflow) {
            if (rhs_c != null and rhs_c.? == 1) return lhs;
            if (lhs_c != null and lhs_c.? == 1) return rhs;
            return null;
        }
        if (op == .num_bitwise_or or op == .num_bitwise_xor) {
            if (rhs_c != null and rhs_c.? == 0) return lhs;
            if (lhs_c != null and lhs_c.? == 0) return rhs;
            if (op == .num_bitwise_or and lhs == rhs) return lhs;
            return null;
        }
        if (op == .num_bitwise_and) {
            if (lhs == rhs) return lhs;
            return null;
        }
        return null;
    }

    fn walk(self: *GvnContext, start: LIR.CFStmtId, immutable_params: []const LIR.LocalId) Allocator.Error!void {
        return self.walkImpl(start, immutable_params, false);
    }

    fn walkImpl(self: *GvnContext, start: LIR.CFStmtId, immutable_params: []const LIR.LocalId, skip_entry_drop: bool) Allocator.Error!void {
        var current = start;
        var first_stmt = true;
        while (true) {
            const seen = try self.visited.getOrPut(self.allocator, current);
            if (seen.found_existing) {
                try self.revisit_seqs.append(self.allocator, seen.value_ptr.*);
                return;
            }
            self.visit_counter += 1;
            seen.value_ptr.* = self.visit_counter;

            // Dominance by construction: any multi-predecessor merge statement
            // drops branch-local cached facts so values never leak across DAG arms,
            // except the entry of an acyclic join whose remainder writes have already
            // been explicitly invalidated (Z3 #164).
            if (!(first_stmt and skip_entry_drop) and (self.stmt_in_degree.get(current) orelse 0) > 1) {
                self.dropLocalScope();
            }
            first_stmt = false;

            const stmt_ptr = self.store.getCFStmtPtr(current);
            switch (stmt_ptr.*) {
                .assign_literal => |*s| {
                    if (self.isMutableLocal(s.target)) {
                        try self.recordInvalidate(s.target);
                        current = s.next;
                        continue;
                    }
                    const target_layout = self.store.getLocal(s.target).layout_idx;
                    const is_small_int = target_layout == .u8 or target_layout == .i8 or
                        target_layout == .u16 or target_layout == .i16 or
                        target_layout == .u32 or target_layout == .i32 or
                        target_layout == .u64 or target_layout == .i64 or
                        target_layout == .bool;
                    const int_val: ?i64 = switch (s.value) {
                        .i64_literal => |lit| if (is_small_int) lit.value else null,
                        .i128_literal => |lit_id| blk_lit: {
                            if (!is_small_int) break :blk_lit null;
                            const lit = self.store.stmtRow(lit_id);
                            if (lit.value >= std.math.minInt(i64) and lit.value <= std.math.maxInt(i64)) {
                                break :blk_lit @intCast(lit.value);
                            }
                            break :blk_lit null;
                        },
                        .f64_literal,
                        .f32_literal,
                        .dec_literal,
                        .str_literal,
                        .static_data,
                        .bytes_literal,
                        .proc_ref,
                        => null,
                    };
                    if (int_val) |val| {
                        const key: ExprKey = .{ .int_lit = .{ .layout_idx = target_layout, .value = val } };
                        if (self.lookupExpr(key, false)) |hit| {
                            const next = s.next;
                            const target = s.target;
                            stmt_ptr.* = .{ .assign_ref = .{
                                .target = target,
                                .op = .{ .kind = .local, .source = hit.local },
                                .next = next,
                            } };
                            try self.aliases.put(self.allocator, target, hit.local, self.scope_epoch);
                            self.stats.gvn_hits += 1;
                            current = next;
                            continue;
                        }
                        try self.entries.put(self.allocator, .{
                            .key = key,
                            .local = s.target,
                            .mem_epoch = 0,
                            .rc_epoch = self.rc_epoch,
                        }, self.scope_epoch);
                        try self.const_ints.put(self.allocator, s.target, val, self.scope_epoch);
                    } else if ((s.value == .dec_literal or s.value == .i128_literal) and
                        (target_layout == .dec or target_layout == .i128 or target_layout == .u128) and
                        self.store.getLocal(s.target).dyn == null)
                    {
                        // Z3 #168: Deduplicate identical 128-bit `Dec`/`i128`/`u128` literals within a dominated region.
                        const wide_val: i128 = switch (s.value) {
                            .dec_literal => |v| v,
                            .i128_literal => |lit_id| self.store.stmtRow(lit_id).value,
                            .i64_literal, .f64_literal, .f32_literal, .str_literal, .static_data, .bytes_literal, .proc_ref => unreachable, // guarded by `s.value == .dec_literal or s.value == .i128_literal` above
                        };
                        const key: ExprKey = .{ .wide_int_lit = .{
                            .layout_idx = target_layout,
                            .value = wide_val,
                        } };
                        if (self.lookupExpr(key, false)) |hit| {
                            const next = s.next;
                            const target = s.target;
                            stmt_ptr.* = .{ .assign_ref = .{
                                .target = target,
                                .op = .{ .kind = .local, .source = hit.local },
                                .next = next,
                            } };
                            try self.aliases.put(self.allocator, target, hit.local, self.scope_epoch);
                            self.stats.gvn_hits += 1;
                            current = next;
                            continue;
                        }
                        try self.entries.put(self.allocator, .{
                            .key = key,
                            .local = s.target,
                            .mem_epoch = 0,
                            .rc_epoch = self.rc_epoch,
                        }, self.scope_epoch);
                    } else if (s.value == .static_data and self.store.getLocal(s.target).dyn == null) {
                        // Z3 #47: Read-only static data literals (e.g. constant lookup tables) are pure
                        // and immortal, so GVN deduplicates repeated loads within a dominated region.
                        const key: ExprKey = .{ .static_data_lit = .{
                            .layout_idx = target_layout,
                            .id = s.value.static_data.id,
                        } };
                        if (self.lookupExpr(key, false)) |hit| {
                            const next = s.next;
                            const target = s.target;
                            stmt_ptr.* = .{ .assign_ref = .{
                                .target = target,
                                .op = .{ .kind = .local, .source = hit.local },
                                .next = next,
                            } };
                            try self.aliases.put(self.allocator, target, hit.local, self.scope_epoch);
                            self.stats.gvn_hits += 1;
                            current = next;
                            continue;
                        }
                        try self.entries.put(self.allocator, .{
                            .key = key,
                            .local = s.target,
                            .mem_epoch = 0,
                            .rc_epoch = self.rc_epoch,
                        }, self.scope_epoch);
                    }
                    current = s.next;
                },
                .assign_ref => |*s| {
                    if (s.extra != .none or
                        self.store.getLocal(s.target).dyn != null or
                        self.store.getLocal(s.op.source).dyn != null)
                    {
                        if (self.isMutableLocal(s.target)) try self.recordInvalidate(s.target);
                        if (s.extra != .none) self.heap_write_count += 1;
                        current = s.next;
                        continue;
                    }
                    const target_layout = self.store.getLocal(s.target).layout_idx;
                    const resolved_src = self.resolveOperand(s.op.source);
                    if (resolved_src != s.op.source and
                        self.store.getLocal(resolved_src).layout_idx == self.store.getLocal(s.op.source).layout_idx)
                    {
                        s.op.source = resolved_src;
                        self.stats.alias_propagations += 1;
                    }
                    if (s.op.kind == .local or s.op.kind == .discriminant or s.op.kind == .nominal) {
                        if (self.lookupCompareDef(s.op.source)) |cd| {
                            try self.compare_defs.put(self.allocator, s.target, .{
                                .local = s.target,
                                .lhs = cd.lhs,
                                .rhs = cd.rhs,
                                .inv_epoch = cd.inv_epoch,
                            }, self.scope_epoch);
                        }
                    }
                    if (self.isMutableLocal(s.target)) {
                        try self.recordInvalidate(s.target);
                        current = s.next;
                        continue;
                    }
                    if (s.op.kind == .local) {
                        if (self.store.getLocal(s.op.source).layout_idx == target_layout) {
                            if (self.isMutableLocal(s.op.source)) {
                                // Record an undoable block-local snapshot of mutable `s.op.source`;
                                // valid until any write to `s.op.source` or scope drop.
                                try self.var_snapshots.put(self.allocator, s.target, .{
                                    .from = s.target,
                                    .to = s.op.source,
                                    .inv_epoch = self.inv_counter,
                                }, self.scope_epoch);
                            } else {
                                try self.aliases.put(self.allocator, s.target, s.op.source, self.scope_epoch);
                            }
                        }
                        current = s.next;
                        continue;
                    }
                    // Z3 #40: mutable struct locals (`while True { ... break ... }` join packing)
                    // may still SROA-fold `.field` when `lookupStructDef` verifies no intervening
                    // write to the struct or field operand.
                    if (self.isMutableLocal(s.op.source) and s.op.kind != .field) {
                        current = s.next;
                        continue;
                    }

                    // Z3-proven SROA aggregate projection folding:
                    //   discriminant(assign_tag(v, d, p)) -> assign_literal(d)
                    //   tag_payload(assign_tag(v, d, p), v) -> assign_ref(.local, p)
                    //   field(assign_struct(fields), i) -> assign_ref(.local, fields[i])
                    if (s.op.kind == .discriminant) {
                        if (self.lookupTagDef(s.op.source)) |td| {
                            const is_small_int = target_layout == .u8 or target_layout == .i8 or
                                target_layout == .u16 or target_layout == .i16 or
                                target_layout == .u32 or target_layout == .i32 or
                                target_layout == .u64 or target_layout == .i64 or
                                target_layout == .bool;
                            if (is_small_int) {
                                const next = s.next;
                                const target = s.target;
                                const disc_val: i64 = @intCast(td.discriminant);
                                stmt_ptr.* = .{ .assign_literal = .{
                                    .target = target,
                                    .value = .{ .i64_literal = .{ .value = disc_val, .layout_idx = target_layout } },
                                    .next = next,
                                } };
                                try self.const_ints.put(self.allocator, target, disc_val, self.scope_epoch);
                                self.stats.sroa_folds += 1;
                                current = next;
                                continue;
                            }
                        }
                    } else if (s.op.kind == .tag_payload) {
                        if (self.lookupTagDef(s.op.source)) |td| {
                            if (td.variant_index == s.op.variant_index) {
                                if (td.payload) |payload| {
                                    if (!self.isMutableLocal(payload) and
                                        self.store.getLocal(payload).dyn == null and
                                        self.store.getLocal(payload).layout_idx == target_layout)
                                    {
                                        const canon_p = self.resolveAlias(payload);
                                        if (self.store.getLocal(canon_p).layout_idx == target_layout) {
                                            const next = s.next;
                                            const target = s.target;
                                            stmt_ptr.* = .{ .assign_ref = .{
                                                .target = target,
                                                .op = .{ .kind = .local, .source = canon_p },
                                                .next = next,
                                            } };
                                            try self.aliases.put(self.allocator, target, canon_p, self.scope_epoch);
                                            self.stats.sroa_folds += 1;
                                            current = next;
                                            continue;
                                        }
                                    }
                                }
                            }
                        }
                    } else if (s.op.kind == .field) {
                        if (self.lookupStructDef(s.op.source)) |sd| {
                            const fields = self.store.getLocalSpan(sd.fields);
                            if (s.op.index < fields.len) {
                                const fld = GuardedList.at(fields, s.op.index);
                                const fld_valid = (!self.isMutableLocal(fld) or !self.isInvalidatedSince(fld, sd.inv_epoch)) and
                                    self.store.getLocal(fld).dyn == null and
                                    self.store.getLocal(fld).layout_idx == target_layout;
                                if (fld_valid) {
                                    const canon_f = if (self.isMutableLocal(fld)) fld else self.resolveAlias(fld);
                                    if (self.store.getLocal(canon_f).layout_idx == target_layout) {
                                        const next = s.next;
                                        const target = s.target;
                                        stmt_ptr.* = .{ .assign_ref = .{
                                            .target = target,
                                            .op = .{ .kind = .local, .source = canon_f },
                                            .next = next,
                                        } };
                                        if (self.isMutableLocal(canon_f)) {
                                            try self.var_snapshots.put(self.allocator, target, .{
                                                .from = target,
                                                .to = canon_f,
                                                .inv_epoch = sd.inv_epoch,
                                            }, self.scope_epoch);
                                        } else {
                                            try self.aliases.put(self.allocator, target, canon_f, self.scope_epoch);
                                        }
                                        self.stats.sroa_folds += 1;
                                        current = next;
                                        continue;
                                    }
                                }
                            }
                        }
                    }
                    if (self.isMutableLocal(s.op.source)) {
                        current = s.next;
                        continue;
                    }

                    // Immutable field / discriminant / payload reads:
                    // Safe to GVN across `incref`/`decref` AND across `store_struct`/`store_tag`
                    // targeting any *other* unique pointer!
                    const is_immutable_read = switch (s.op.kind) {
                        .field, .discriminant, .tag_payload, .tag_payload_struct, .nominal => true,
                        .local, .list_reinterpret => false,
                    };
                    if (is_immutable_read and !self.isMutated(s.op.source)) {
                        const key: ExprKey = .{ .ref_read = .{
                            .kind = s.op.kind,
                            .source = s.op.source,
                            .variant_index = s.op.variant_index,
                            .index = s.op.index,
                            .layout_idx = target_layout,
                        } };
                        // If source is a known immutable/shared param, reads survive even mem_epoch bumps
                        // from unique mutations on distinct pointers!
                        var is_known_immutable_param = false;
                        for (immutable_params) |p| {
                            if (p == s.op.source) {
                                is_known_immutable_param = true;
                                break;
                            }
                        }
                        if (self.lookupExpr(key, !is_known_immutable_param)) |hit| {
                            const next = s.next;
                            const target = s.target;
                            stmt_ptr.* = .{ .assign_ref = .{
                                .target = target,
                                .op = .{ .kind = .local, .source = hit.local },
                                .next = next,
                            } };
                            try self.aliases.put(self.allocator, target, hit.local, self.scope_epoch);
                            self.stats.gvn_hits += 1;
                            if (self.rc_epoch > hit.rc_epoch) self.stats.reads_reused_across_rc += 1;
                            current = next;
                            continue;
                        }
                        try self.entries.put(self.allocator, .{
                            .key = key,
                            .local = s.target,
                            .mem_epoch = self.mem_epoch,
                            .rc_epoch = self.rc_epoch,
                        }, self.scope_epoch);
                    }
                    current = s.next;
                },
                .assign_low_level => |*s| {
                    s.args = try self.rewriteOperandSpan(s.args);
                    if (s.op == .compare) {
                        const cmp_args = self.store.getLocalSpan(s.args);
                        if (cmp_args.len == 2) {
                            const raw_lhs = GuardedList.at(cmp_args, 0);
                            const raw_rhs = GuardedList.at(cmp_args, 1);
                            const lhs = self.resolveOperand(raw_lhs);
                            const rhs = self.resolveOperand(raw_rhs);
                            const lhs_layout = self.store.getLocal(lhs).layout_idx;
                            if (isTotalOrderIntLayout(lhs_layout) and
                                lhs_layout == self.store.getLocal(rhs).layout_idx)
                            {
                                try self.compare_defs.put(self.allocator, s.target, .{
                                    .local = s.target,
                                    .lhs = lhs,
                                    .rhs = rhs,
                                    .inv_epoch = self.inv_counter,
                                }, self.scope_epoch);
                            }
                        }
                    } else if (s.op == .num_is_lt or s.op == .num_is_lte or s.op == .num_is_gt or s.op == .num_is_gte) {
                        const cmp_args = self.store.getLocalSpan(s.args);
                        if (cmp_args.len == 2) {
                            const lhs = self.resolveOperand(GuardedList.at(cmp_args, 0));
                            const rhs = self.resolveOperand(GuardedList.at(cmp_args, 1));
                            const lhs_layout = self.store.getLocal(lhs).layout_idx;
                            if (isTotalOrderIntLayout(lhs_layout) and
                                lhs_layout == self.store.getLocal(rhs).layout_idx)
                            {
                                try self.cmp_bool_defs.put(self.allocator, s.target, .{
                                    .local = s.target,
                                    .op = s.op,
                                    .lhs = lhs,
                                    .rhs = rhs,
                                    .inv_epoch = self.inv_counter,
                                }, self.scope_epoch);
                            }
                        }
                    } else if (s.op == .bool_not) {
                        const not_args = self.store.getLocalSpan(s.args);
                        if (not_args.len == 1) {
                            const not_arg0 = GuardedList.at(not_args, 0);
                            if (self.lookupCmpBoolDef(not_arg0)) |cbd| {
                                const inv_op: ?LowLevel = if (cbd.op == .num_is_lt)
                                    .num_is_gte
                                else if (cbd.op == .num_is_lte)
                                    .num_is_gt
                                else if (cbd.op == .num_is_gt)
                                    .num_is_lte
                                else if (cbd.op == .num_is_gte)
                                    .num_is_lt
                                else
                                    null;
                                if (inv_op) |op| {
                                    const inv_args = try self.store.addLocalSpan(&.{ cbd.lhs, cbd.rhs });
                                    const ll_ptr = &self.store.getCFStmtPtr(current).assign_low_level;
                                    ll_ptr.op = op;
                                    ll_ptr.args = inv_args;
                                    self.stats.algebraic_folds += 1;
                                    try self.cmp_bool_defs.put(self.allocator, ll_ptr.target, .{
                                        .local = ll_ptr.target,
                                        .op = op,
                                        .lhs = cbd.lhs,
                                        .rhs = cbd.rhs,
                                        .inv_epoch = self.inv_counter,
                                    }, self.scope_epoch);
                                    current = ll_ptr.next;
                                    continue;
                                }
                            } else if (self.lookupBoolNotDef(not_arg0)) |orig_bool| {
                                // Z3 rule #29: `bool_not(bool_not(x)) == x`.
                                if (self.store.getLocal(orig_bool).layout_idx == self.store.getLocal(s.target).layout_idx) {
                                    const next = s.next;
                                    const target = s.target;
                                    stmt_ptr.* = .{ .assign_ref = .{
                                        .target = target,
                                        .op = .{ .kind = .local, .source = orig_bool },
                                        .next = next,
                                    } };
                                    if (!self.isMutableLocal(target)) {
                                        if (self.isMutableLocal(orig_bool)) {
                                            try self.var_snapshots.put(self.allocator, target, .{
                                                .from = target,
                                                .to = orig_bool,
                                                .inv_epoch = self.inv_counter,
                                            }, self.scope_epoch);
                                        } else {
                                            try self.aliases.put(self.allocator, target, self.resolveAlias(orig_bool), self.scope_epoch);
                                        }
                                    }
                                    self.stats.algebraic_folds += 1;
                                    current = next;
                                    continue;
                                }
                            } else {
                                try self.bool_not_defs.put(self.allocator, s.target, .{
                                    .local = s.target,
                                    .arg = not_arg0,
                                    .inv_epoch = self.inv_counter,
                                }, self.scope_epoch);
                            }
                        }
                    } else if (s.op == .list_map_write_unsafe or s.op == .list_set_in_place_unsafe) {
                        // Track the single most-recent in-place list write for immediate
                        // store-to-load forwarding (Z3 rule #29). Clearing previous entries
                        // keeps soundness exact even if two list headers alias backing memory.
                        self.list_writes_floor = self.list_writes.items.len;
                        self.heap_write_count += 1;
                        const w_args = self.store.getLocalSpan(s.args);
                        if (w_args.len >= 3 and s.extra == .none) {
                            const w_idx = GuardedList.at(w_args, 1);
                            const w_val = GuardedList.at(w_args, 2);
                            if (isTotalOrderIntLayout(self.store.getLocal(w_val).layout_idx)) {
                                try self.list_writes.append(self.allocator, .{
                                    .list = s.target,
                                    .idx = w_idx,
                                    .val = w_val,
                                    .inv_epoch = self.inv_counter,
                                    .mem_epoch = self.mem_epoch,
                                });
                            }
                        }
                    } else if (s.op == .list_move_out_unsafe or s.op == .list_get_unsafe) {
                        const r_args = self.store.getLocalSpan(s.args);
                        if (r_args.len >= 2 and s.extra == .none) {
                            const r_list = GuardedList.at(r_args, 0);
                            const r_idx = GuardedList.at(r_args, 1);
                            const r_layout = self.store.getLocal(s.target).layout_idx;
                            if (isTotalOrderIntLayout(r_layout)) {
                                if (self.lookupListWrite(r_list, r_idx)) |fwd_val| {
                                    if (self.store.getLocal(fwd_val).layout_idx == r_layout) {
                                        const next = s.next;
                                        const target = s.target;
                                        stmt_ptr.* = .{ .assign_ref = .{
                                            .target = target,
                                            .op = .{ .kind = .local, .source = fwd_val },
                                            .next = next,
                                        } };
                                        if (!self.isMutableLocal(target)) {
                                            if (self.isMutableLocal(fwd_val)) {
                                                try self.var_snapshots.put(self.allocator, target, .{
                                                    .from = target,
                                                    .to = fwd_val,
                                                    .inv_epoch = self.inv_counter,
                                                }, self.scope_epoch);
                                            } else {
                                                try self.aliases.put(self.allocator, target, self.resolveAlias(fwd_val), self.scope_epoch);
                                            }
                                        }
                                        self.stats.gvn_hits += 1;
                                        current = next;
                                        continue;
                                    }
                                }
                                // Z3 rule #129: record dominated read-only `list_get_unsafe(list, idx)` so
                                // repeated loads before any heap mutation or local write reuse `s.target`.
                                if (s.op == .list_get_unsafe and !self.isMutableLocal(s.target)) {
                                    try self.list_writes.append(self.allocator, .{
                                        .list = r_list,
                                        .idx = r_idx,
                                        .val = s.target,
                                        .inv_epoch = self.inv_counter,
                                        .mem_epoch = self.mem_epoch,
                                    });
                                }
                            }
                        }
                    } else if (s.op != .list_len and s.op != .list_capacity and
                        !isPureNonTrappingBinOp(s.op) and !isPureNonTrappingUnaryOp(s.op) and
                        s.op != .num_int_add_crash_on_overflow and
                        s.op != .num_int_sub_crash_on_overflow and
                        s.op != .num_int_mul_crash_on_overflow and
                        s.op != .num_plus and
                        s.op != .num_minus and
                        s.op != .num_times)
                    {
                        // Any other potentially mutating low-level clears pending list-write forwarding.
                        self.list_writes_floor = self.list_writes.items.len;
                        self.heap_write_count += 1;
                    }
                    const target_is_mut = self.isMutableLocal(s.target);
                    const target_layout = self.store.getLocal(s.target).layout_idx;
                    const args = self.store.getLocalSpan(s.args);
                    if (args.len == 2 and
                        (s.op == .num_int_add_crash_on_overflow or
                            s.op == .num_int_sub_crash_on_overflow or
                            s.op == .num_int_mul_crash_on_overflow or
                            ((s.op == .num_plus or s.op == .num_minus or s.op == .num_times) and isTotalOrderIntLayout(target_layout))))
                    {
                        // Z3-verified dominated checked-overflow binary op CSE (`verify_lir.py` #20, #23, #24):
                        // if an identical checked op already executed on a dominating path without
                        // trapping and neither operand was mutated since, reuse its result—even
                        // when `s.target` is a mutable join parameter (e.g. `dict_next_bucket_index`
                        // diamond arm `j_next = idx + 1`).
                        const raw_lhs = GuardedList.at(args, 0);
                        const raw_rhs = GuardedList.at(args, 1);
                        var lhs = self.resolveOperand(raw_lhs);
                        var rhs = self.resolveOperand(raw_rhs);
                        const lhs_mut = self.isMutableLocal(lhs);
                        const rhs_mut = self.isMutableLocal(rhs);
                        if (!target_is_mut and !lhs_mut and !rhs_mut) {
                            if (self.lookupConstInt(lhs)) |lv| {
                                if (self.lookupConstInt(rhs)) |rv| {
                                    if (evalConstIntBinOp(s.op, target_layout, lv, rv)) |cval| {
                                        const next = s.next;
                                        const target = s.target;
                                        stmt_ptr.* = .{ .assign_literal = .{
                                            .target = target,
                                            .value = .{ .i64_literal = .{ .value = cval, .layout_idx = target_layout } },
                                            .next = next,
                                        } };
                                        try self.const_ints.put(self.allocator, target, cval, self.scope_epoch);
                                        self.stats.algebraic_folds += 1;
                                        current = next;
                                        continue;
                                    }
                                }
                            }
                        }
                        const is_comm = s.op == .num_int_add_crash_on_overflow or s.op == .num_int_mul_crash_on_overflow or
                            s.op == .num_plus or s.op == .num_times;
                        if (is_comm and @backingInt(rhs) < @backingInt(lhs)) {
                            const tmp = lhs;
                            lhs = rhs;
                            rhs = tmp;
                        }
                        var found_local: ?LIR.LocalId = null;
                        if (!lhs_mut and !rhs_mut) {
                            const key: ExprKey = .{ .pure_ll2 = .{
                                .op = s.op,
                                .layout_idx = target_layout,
                                .lhs = lhs,
                                .rhs = rhs,
                            } };
                            if (self.lookupExpr(key, false)) |hit| {
                                found_local = hit.local;
                            }
                        }
                        if (found_local == null) {
                            var ci: usize = self.var_checked_ops.items.len;
                            while (ci > self.var_checked_ops_floor) {
                                ci -= 1;
                                const e = self.var_checked_ops.items[ci];
                                if (e.op == s.op and e.layout_idx == target_layout) {
                                    const matched = (self.sameCheckedOperand(e.lhs, lhs) and self.sameCheckedOperand(e.rhs, rhs)) or
                                        (is_comm and self.sameCheckedOperand(e.lhs, rhs) and self.sameCheckedOperand(e.rhs, lhs));
                                    if (matched and
                                        !self.isInvalidatedSince(e.lhs, e.inv_epoch) and
                                        !self.isInvalidatedSince(e.rhs, e.inv_epoch))
                                    {
                                        found_local = e.local;
                                        break;
                                    }
                                }
                            }
                        }
                        if (found_local) |hit_local| {
                            const next = s.next;
                            const target = s.target;
                            stmt_ptr.* = .{ .assign_ref = .{
                                .target = target,
                                .op = .{ .kind = .local, .source = hit_local },
                                .next = next,
                            } };
                            if (target_is_mut) {
                                try self.mutated_ptrs.put(self.allocator, target, {}, self.scope_epoch);
                                try self.recordInvalidate(target);
                            } else {
                                try self.aliases.put(self.allocator, target, hit_local, self.scope_epoch);
                            }
                            self.stats.gvn_hits += 1;
                            current = next;
                            continue;
                        }
                        if (target_is_mut) {
                            try self.mutated_ptrs.put(self.allocator, s.target, {}, self.scope_epoch);
                            try self.recordInvalidate(s.target);
                        } else {
                            if (!lhs_mut and !rhs_mut) {
                                try self.entries.put(self.allocator, .{
                                    .key = .{ .pure_ll2 = .{
                                        .op = s.op,
                                        .layout_idx = target_layout,
                                        .lhs = lhs,
                                        .rhs = rhs,
                                    } },
                                    .local = s.target,
                                    .mem_epoch = 0,
                                    .rc_epoch = self.rc_epoch,
                                }, self.scope_epoch);
                            }
                            try self.var_checked_ops.append(self.allocator, .{
                                .op = s.op,
                                .layout_idx = target_layout,
                                .lhs = lhs,
                                .rhs = rhs,
                                .local = s.target,
                                .inv_epoch = self.inv_counter,
                            });
                        }
                        current = s.next;
                        continue;
                    }
                    if (target_is_mut) {
                        try self.mutated_ptrs.put(self.allocator, s.target, {}, self.scope_epoch);
                        try self.recordInvalidate(s.target);
                        current = s.next;
                        continue;
                    }
                    if (args.len == 2 and isPureNonTrappingBinOp(s.op)) {
                        const raw_lhs = GuardedList.at(args, 0);
                        const raw_rhs = GuardedList.at(args, 1);
                        if (self.isMutableLocal(raw_lhs) or self.isMutableLocal(raw_rhs)) {
                            current = s.next;
                            continue;
                        }
                        var lhs = self.resolveAlias(raw_lhs);
                        var rhs = self.resolveAlias(raw_rhs);

                        // Constant folding for pure integer arithmetic and bitwise ops (`u8..u64`, `i8..i64`).
                        if (self.lookupConstInt(lhs)) |lv| {
                            if (self.lookupConstInt(rhs)) |rv| {
                                if (evalConstIntBinOp(s.op, target_layout, lv, rv)) |cval| {
                                    const next = s.next;
                                    const target = s.target;
                                    stmt_ptr.* = .{ .assign_literal = .{
                                        .target = target,
                                        .value = .{ .i64_literal = .{ .value = cval, .layout_idx = target_layout } },
                                        .next = next,
                                    } };
                                    try self.const_ints.put(self.allocator, target, cval, self.scope_epoch);
                                    self.stats.algebraic_folds += 1;
                                    current = next;
                                    continue;
                                }
                            }
                        }

                        // Algebraic identity check (e.g., x + 0 -> x, x * 1 -> x, x & x -> x)
                        if (self.tryAlgebraicIdentity(s.op, lhs, rhs)) |folded| {
                            if (self.store.getLocal(folded).layout_idx == target_layout) {
                                const next = s.next;
                                const target = s.target;
                                stmt_ptr.* = .{ .assign_ref = .{
                                    .target = target,
                                    .op = .{ .kind = .local, .source = folded },
                                    .next = next,
                                } };
                                try self.aliases.put(self.allocator, target, folded, self.scope_epoch);
                                self.stats.algebraic_folds += 1;
                                current = next;
                                continue;
                            }
                        }

                        if (isCommutativeBinOp(s.op) and @backingInt(rhs) < @backingInt(lhs)) {
                            const tmp = lhs;
                            lhs = rhs;
                            rhs = tmp;
                        }
                        const key: ExprKey = .{ .pure_ll2 = .{
                            .op = s.op,
                            .layout_idx = target_layout,
                            .lhs = lhs,
                            .rhs = rhs,
                        } };
                        if (self.lookupExpr(key, false)) |hit| {
                            const next = s.next;
                            const target = s.target;
                            stmt_ptr.* = .{ .assign_ref = .{
                                .target = target,
                                .op = .{ .kind = .local, .source = hit.local },
                                .next = next,
                            } };
                            try self.aliases.put(self.allocator, target, hit.local, self.scope_epoch);
                            self.stats.gvn_hits += 1;
                            if (self.rc_epoch > hit.rc_epoch) self.stats.reads_reused_across_rc += 1;
                            current = next;
                            continue;
                        }
                        try self.entries.put(self.allocator, .{
                            .key = key,
                            .local = s.target,
                            .mem_epoch = 0,
                            .rc_epoch = self.rc_epoch,
                        }, self.scope_epoch);
                    } else if (args.len == 2 and
                        (s.op == .num_div_by or s.op == .num_div_trunc_by or s.op == .num_div_by_checked or s.op == .num_div_trunc_by_checked or
                            s.op == .num_rem_by or s.op == .num_rem_by_checked or s.op == .num_mod_by or s.op == .num_mod_by_checked))
                    {
                        // Z3-verified unsigned power-of-2 strength reduction:
                        //   udiv(x, 2^k) -> lshr(x, k)
                        //   urem(x, 2^k) -> x & (2^k - 1)
                        const width_bits: u7 = if (target_layout == .u8)
                            8
                        else if (target_layout == .u16)
                            16
                        else if (target_layout == .u32)
                            32
                        else if (target_layout == .u64)
                            64
                        else
                            0;
                        if (width_bits > 0) {
                            const raw_lhs = GuardedList.at(args, 0);
                            const raw_rhs = GuardedList.at(args, 1);
                            if (!self.isMutableLocal(raw_rhs)) {
                                if (self.lookupConstInt(raw_rhs)) |rhs_c| {
                                    if (rhs_c > 1) {
                                        const u: u64 = @intCast(rhs_c);
                                        if ((u & (u - 1)) == 0) {
                                            const shift: u7 = @intCast(@ctz(u));
                                            if (shift < width_bits) {
                                                const is_div = s.op == .num_div_by or s.op == .num_div_trunc_by or
                                                    s.op == .num_div_by_checked or s.op == .num_div_trunc_by_checked;
                                                const orig_target = s.target;
                                                const orig_next = s.next;
                                                const orig_rc = s.rc_effect;
                                                const origin = self.store.stmtOrigin(current);
                                                const lhs = if (self.isMutableLocal(raw_lhs)) raw_lhs else self.resolveAlias(raw_lhs);

                                                const const_layout: layout_mod.Idx = if (is_div) .u8 else target_layout;
                                                const const_val: i64 = if (is_div) @as(i64, shift) else @as(i64, @intCast(u - 1));
                                                const new_op: LowLevel = if (is_div) .num_shift_right_zf_by else .num_bitwise_and;

                                                const const_local = try self.store.addLocal(.{ .layout_idx = const_layout });
                                                try self.new_locals.append(self.allocator, const_local);
                                                const new_args = try self.store.addLocalSpan(&.{ lhs, const_local });
                                                const s_op = try self.store.addCFStmt(.{ .assign_low_level = .{
                                                    .target = orig_target,
                                                    .op = new_op,
                                                    .rc_effect = orig_rc,
                                                    .args = new_args,
                                                    .next = orig_next,
                                                } }, origin);
                                                const cur_ptr = self.store.getCFStmtPtr(current);
                                                cur_ptr.* = .{ .assign_literal = .{
                                                    .target = const_local,
                                                    .value = .{ .i64_literal = .{ .value = const_val, .layout_idx = const_layout } },
                                                    .next = s_op,
                                                } };
                                                self.stats.algebraic_folds += 1;
                                                current = orig_next;
                                                continue;
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    } else if (args.len == 2 and (s.op == .num_shift_left_by or s.op == .num_shift_right_zf_by or s.op == .num_shift_right_by)) {
                        const raw_lhs = GuardedList.at(args, 0);
                        const raw_rhs = GuardedList.at(args, 1);
                        if (!self.isMutableLocal(raw_lhs) and !self.isMutableLocal(raw_rhs)) {
                            const lhs = self.resolveAlias(raw_lhs);
                            const rhs = self.resolveAlias(raw_rhs);
                            if (self.lookupConstInt(lhs)) |lv| {
                                if (self.lookupConstInt(rhs)) |rv| {
                                    if (evalConstIntBinOp(s.op, target_layout, lv, rv)) |cval| {
                                        const next = s.next;
                                        const target = s.target;
                                        stmt_ptr.* = .{ .assign_literal = .{
                                            .target = target,
                                            .value = .{ .i64_literal = .{ .value = cval, .layout_idx = target_layout } },
                                            .next = next,
                                        } };
                                        try self.const_ints.put(self.allocator, target, cval, self.scope_epoch);
                                        self.stats.algebraic_folds += 1;
                                        current = next;
                                        continue;
                                    }
                                }
                            }
                        }
                    } else if (args.len == 1 and isPureNonTrappingUnaryOp(s.op)) {
                        const raw_arg0 = GuardedList.at(args, 0);
                        if (self.isMutableLocal(raw_arg0)) {
                            // Z3 rule #29: snapshot-guarded dominated `list_len` GVN on mutable list locals
                            // when no intervening `set_local`/`store_struct`/`store_tag`/`free` has invalidated `raw_arg0`.
                            if (s.op == .list_len and !self.isMutableLocal(s.target)) {
                                var hit_local: ?LIR.LocalId = null;
                                if (self.var_list_lens.get(raw_arg0, self.scope_epoch)) |ve| {
                                    if (ve.layout_idx == target_layout and
                                        !self.isInvalidatedSince(ve.list, ve.inv_epoch) and
                                        !self.isInvalidatedSince(ve.local, ve.inv_epoch))
                                    {
                                        hit_local = ve.local;
                                    }
                                }
                                if (hit_local) |hl| {
                                    const next = s.next;
                                    const target = s.target;
                                    stmt_ptr.* = .{ .assign_ref = .{
                                        .target = target,
                                        .op = .{ .kind = .local, .source = hl },
                                        .next = next,
                                    } };
                                    try self.aliases.put(self.allocator, target, hl, self.scope_epoch);
                                    self.stats.gvn_hits += 1;
                                    current = next;
                                    continue;
                                }
                                try self.var_list_lens.put(self.allocator, raw_arg0, .{
                                    .list = raw_arg0,
                                    .layout_idx = target_layout,
                                    .local = s.target,
                                    .inv_epoch = self.inv_counter,
                                }, self.scope_epoch);
                            }
                            current = s.next;
                            continue;
                        }
                        const arg0 = self.resolveAlias(raw_arg0);
                        if (!self.isMutated(arg0)) {
                            const key: ExprKey = .{ .pure_ll1 = .{
                                .op = s.op,
                                .layout_idx = target_layout,
                                .arg = arg0,
                            } };
                            if (self.lookupExpr(key, true)) |hit| {
                                const next = s.next;
                                const target = s.target;
                                stmt_ptr.* = .{ .assign_ref = .{
                                    .target = target,
                                    .op = .{ .kind = .local, .source = hit.local },
                                    .next = next,
                                } };
                                try self.aliases.put(self.allocator, target, hit.local, self.scope_epoch);
                                self.stats.gvn_hits += 1;
                                current = next;
                                continue;
                            }
                            try self.entries.put(self.allocator, .{
                                .key = key,
                                .local = s.target,
                                .mem_epoch = self.mem_epoch,
                                .rc_epoch = self.rc_epoch,
                            }, self.scope_epoch);
                        }
                    } else if (args.len == 1) {
                        // Phase R8-a (Z3 #42 / #108): constant-fold pure integer narrow/wrap and widen casts
                        // (e.g. `(32 - 15).to_u8_wrap() -> 17.U8` in `Matchfinder.lz_hash`).
                        const raw_arg0 = GuardedList.at(args, 0);
                        if (!self.isMutableLocal(raw_arg0)) {
                            const arg0 = self.resolveAlias(raw_arg0);
                            if (self.lookupConstInt(arg0)) |av| {
                                if (evalConstIntCast(s.op, target_layout, av)) |cval| {
                                    const next = s.next;
                                    const target = s.target;
                                    stmt_ptr.* = .{ .assign_literal = .{
                                        .target = target,
                                        .value = .{ .i64_literal = .{ .value = cval, .layout_idx = target_layout } },
                                        .next = next,
                                    } };
                                    try self.const_ints.put(self.allocator, target, cval, self.scope_epoch);
                                    self.stats.algebraic_folds += 1;
                                    current = next;
                                    continue;
                                }
                            }
                        }
                    }
                    current = s.next;
                },
                // RC statements touch ONLY RC metadata, NEVER payload bytes!
                // Therefore `mem_epoch` stays unchanged, allowing pure & immutable reads
                // to be GVN'd across `incref`/`decref`!
                .incref => |s| {
                    self.rc_epoch += 1;
                    current = s.next;
                },
                .decref => |s| {
                    self.rc_epoch += 1;
                    current = s.next;
                },
                .decref_if_initialized => |s| {
                    self.rc_epoch += 1;
                    current = s.next;
                },
                .free => |s| {
                    self.rc_epoch += 1;
                    self.heap_write_count += 1;
                    try self.mutated_ptrs.put(self.allocator, self.resolveAlias(s.value), {}, self.scope_epoch);
                    try self.recordInvalidate(s.value);
                    current = s.next;
                },
                inline .arena_enter, .arena_exit => |s| {
                    self.rc_epoch += 1;
                    self.mem_epoch += 1;
                    self.heap_write_count += 1;
                    current = s.next;
                },
                // Unique in-place mutations (`store_struct`, `store_tag`):
                // Record the mutated base pointer and advance `mem_epoch` for unknown pointers,
                // while known immutable/shared params stay valid by Roc's region disjointness!
                .store_struct => |*s| {
                    s.fields = try self.rewriteOperandSpan(s.fields);
                    const st = &self.store.getCFStmtPtr(current).store_struct;
                    try self.mutated_ptrs.put(self.allocator, self.resolveAlias(st.dest), {}, self.scope_epoch);
                    try self.recordInvalidate(st.dest);
                    self.mem_epoch += 1;
                    self.heap_write_count += 1;
                    current = st.next;
                },
                .store_tag => |*s| {
                    if (s.payload) |p| {
                        const rp = self.resolveOperand(p);
                        if (rp != p) {
                            s.payload = rp;
                            self.stats.alias_propagations += 1;
                        }
                    }
                    try self.mutated_ptrs.put(self.allocator, self.resolveAlias(s.dest), {}, self.scope_epoch);
                    try self.recordInvalidate(s.dest);
                    self.mem_epoch += 1;
                    self.heap_write_count += 1;
                    current = s.next;
                },
                .assign_call => |*s| {
                    s.args = try self.rewriteOperandSpan(s.args);
                    const ac = &self.store.getCFStmtPtr(current).assign_call;
                    if (self.isMutableLocal(ac.target)) try self.recordInvalidate(ac.target);
                    self.mem_epoch += 1;
                    self.heap_write_count += 1;
                    current = ac.next;
                },
                .assign_call_erased => |s| {
                    if (self.isMutableLocal(s.target)) try self.recordInvalidate(s.target);
                    self.mem_epoch += 1;
                    self.heap_write_count += 1;
                    current = s.next;
                },
                .set_local => |*s| {
                    const rv = self.resolveOperand(s.value);
                    if (rv != s.value) {
                        s.value = rv;
                        self.stats.alias_propagations += 1;
                    }
                    const maybe_cmp = self.lookupCompareDef(s.value);
                    const maybe_cmp_bool = self.lookupCmpBoolDef(s.value);
                    const maybe_bool_not = self.lookupBoolNotDef(s.value);
                    // Rebinding a mutable/join local invalidates cached entries and snapshots referencing it.
                    try self.mutated_ptrs.put(self.allocator, s.target, {}, self.scope_epoch);
                    try self.recordInvalidate(s.target);
                    self.mem_epoch += 1;
                    // Propagate `compare_defs` / `cmp_bool_defs` / `bool_not_defs` through `set_local`
                    // when `s.target` does not clobber operands.
                    if (maybe_cmp) |cd| {
                        if (s.target != cd.lhs and s.target != cd.rhs) {
                            try self.compare_defs.put(self.allocator, s.target, .{
                                .local = s.target,
                                .lhs = cd.lhs,
                                .rhs = cd.rhs,
                                .inv_epoch = self.inv_counter,
                            }, self.scope_epoch);
                        }
                    }
                    if (maybe_cmp_bool) |cbd| {
                        if (s.target != cbd.lhs and s.target != cbd.rhs) {
                            try self.cmp_bool_defs.put(self.allocator, s.target, .{
                                .local = s.target,
                                .op = cbd.op,
                                .lhs = cbd.lhs,
                                .rhs = cbd.rhs,
                                .inv_epoch = self.inv_counter,
                            }, self.scope_epoch);
                        }
                    }
                    if (maybe_bool_not) |bn_arg| {
                        if (s.target != bn_arg) {
                            try self.bool_not_defs.put(self.allocator, s.target, .{
                                .local = s.target,
                                .arg = bn_arg,
                                .inv_epoch = self.inv_counter,
                            }, self.scope_epoch);
                        }
                    }
                    current = s.next;
                },
                .switch_stmt => |*s| {
                    const rc = self.resolveOperand(s.cond);
                    if (rc != s.cond) {
                        s.cond = rc;
                        self.stats.alias_propagations += 1;
                    }
                    if (self.lookupConstInt(s.cond)) |const_val| {
                        const branches = self.store.getCFSwitchBranches(s.branches);
                        var chosen = s.default_branch;
                        for (0..branches.len) |i| {
                            const br = GuardedList.at(branches, i);
                            if (const_val >= 0 and br.value == @as(u64, @intCast(const_val))) {
                                chosen = br.body;
                                break;
                            }
                        }
                        try self.folded_switches.put(self.allocator, current, chosen);
                        self.stats.switches_folded += 1;
                        current = chosen;
                        continue;
                    }
                    // Z3 rule #19: invert `switch (bool_not(x)) { 1 => A, _ => B }` -> `switch (x) { 0 => A, _ => B }`
                    // so the dead `bool_not` is eliminated and nested `CSEL` diamonds are exposed cleanly.
                    if (self.lookupBoolNotDef(s.cond)) |orig_bool| {
                        if (self.store.getLocal(orig_bool).layout_idx == .bool) {
                            const branches = self.store.getCFSwitchBranches(s.branches);
                            if (branches.len == 1) {
                                const b0 = GuardedList.at(branches, 0);
                                if (b0.value == 0 or b0.value == 1) {
                                    const new_branches = try self.store.addCFSwitchBranches(&.{
                                        .{ .value = 1 - b0.value, .body = b0.body },
                                    });
                                    const sw_ptr = &self.store.getCFStmtPtr(current).switch_stmt;
                                    sw_ptr.cond = orig_bool;
                                    sw_ptr.branches = new_branches;
                                    self.stats.algebraic_folds += 1;
                                    _ = self.visited.remove(current);
                                    continue;
                                }
                            } else if (branches.len == 2) {
                                const b0 = GuardedList.at(branches, 0);
                                const b1 = GuardedList.at(branches, 1);
                                if ((b0.value == 0 or b0.value == 1) and (b1.value == 0 or b1.value == 1)) {
                                    const new_branches = try self.store.addCFSwitchBranches(&.{
                                        .{ .value = 1 - b0.value, .body = b0.body },
                                        .{ .value = 1 - b1.value, .body = b1.body },
                                    });
                                    const sw_ptr = &self.store.getCFStmtPtr(current).switch_stmt;
                                    sw_ptr.cond = orig_bool;
                                    sw_ptr.branches = new_branches;
                                    self.stats.algebraic_folds += 1;
                                    _ = self.visited.remove(current);
                                    continue;
                                }
                            }
                        }
                    }
                    // Z3-proven `.compare(lhs, rhs)` + `switch_stmt` fusion:
                    //   compare(a, b) == 0 (After)  <=> a > b (.num_is_gt)
                    //   compare(a, b) == 1 (Before) <=> a < b (.num_is_lt)
                    //   compare(a, b) == 2 (Same)   <=> a == b (.num_is_eq)
                    if (self.lookupCompareDef(s.cond)) |cd| {
                        // Fast path (Z3 rule #16): if both arms simply produce distinct
                        // boolean constants `{0, 1}` into the same target and jump to the
                        // same join, replace the switch with a branchless relational op!
                        if (try self.tryCollapseCompareBoolSwitch(current, s.*, cd)) |collapsed| {
                            if (collapsed.op != .num_is_eq) {
                                try self.cmp_bool_defs.put(self.allocator, collapsed.target, .{
                                    .local = collapsed.target,
                                    .op = collapsed.op,
                                    .lhs = cd.lhs,
                                    .rhs = cd.rhs,
                                    .inv_epoch = self.inv_counter,
                                }, self.scope_epoch);
                            }
                            self.stats.algebraic_folds += 1;
                            return;
                        }
                        const branches = self.store.getCFSwitchBranches(s.branches);
                        const match_info: ?struct { val: u64, then_body: LIR.CFStmtId, else_body: LIR.CFStmtId } = blk_cmp: {
                            if (branches.len == 1) {
                                const b0 = GuardedList.at(branches, 0);
                                break :blk_cmp .{ .val = b0.value, .then_body = b0.body, .else_body = s.default_branch };
                            }
                            if (branches.len == 2) {
                                const b0 = GuardedList.at(branches, 0);
                                const b1 = GuardedList.at(branches, 1);
                                if (b1.body == s.default_branch) {
                                    break :blk_cmp .{ .val = b0.value, .then_body = b0.body, .else_body = s.default_branch };
                                }
                                if (b0.body == s.default_branch) {
                                    break :blk_cmp .{ .val = b1.value, .then_body = b1.body, .else_body = s.default_branch };
                                }
                            }
                            break :blk_cmp null;
                        };
                        if (match_info) |mi| {
                            const cmp_op: ?LowLevel = switch (mi.val) {
                                0 => .num_is_gt,
                                1 => .num_is_lt,
                                2 => .num_is_eq,
                                else => null,
                            };
                            if (cmp_op) |op| {
                                const origin = self.store.stmtOrigin(current);
                                const sw_continuation = s.continuation;
                                const bool_local = try self.store.addLocal(.{ .layout_idx = .bool });
                                try self.new_locals.append(self.allocator, bool_local);
                                const cmp_args = try self.store.addLocalSpan(&.{ cd.lhs, cd.rhs });
                                const new_branches = try self.store.addCFSwitchBranches(&.{
                                    .{ .value = 1, .body = mi.then_body },
                                });
                                const new_switch = try self.store.addCFStmt(.{ .switch_stmt = .{
                                    .cond = bool_local,
                                    .branches = new_branches,
                                    .default_branch = mi.else_body,
                                    .continuation = sw_continuation,
                                } }, origin);
                                const rc_none = try self.store.addRcEffect(.none());
                                self.store.getCFStmtPtr(current).* = .{ .assign_low_level = .{
                                    .target = bool_local,
                                    .op = op,
                                    .rc_effect = rc_none,
                                    .args = cmp_args,
                                    .next = new_switch,
                                } };
                                self.stats.algebraic_folds += 1;
                                const saved = self.mark();
                                try self.walk(mi.then_body, immutable_params);
                                self.restore(saved);
                                try self.walk(mi.else_body, immutable_params);
                                self.restore(saved);
                                return;
                            }
                        }
                    }
                    const saved = self.mark();
                    const sw_branches = s.branches;
                    const sw_default = s.default_branch;
                    const branch_count = self.store.getCFSwitchBranches(sw_branches).len;
                    for (0..branch_count) |i| {
                        const br = GuardedList.at(self.store.getCFSwitchBranches(sw_branches), i);
                        try self.walk(br.body, immutable_params);
                        self.restore(saved);
                    }
                    try self.walk(sw_default, immutable_params);
                    self.restore(saved);
                    return;
                },
                .switch_initialized_payload => |s| {
                    try self.recordInvalidate(s.payload);
                    const saved = self.mark();
                    try self.walk(s.initialized_branch, immutable_params);
                    self.restore(saved);
                    try self.walk(s.uninitialized_branch, immutable_params);
                    self.restore(saved);
                    return;
                },
                .join => |s| {
                    // Collapse an identity 3-way Ordering remap join (e.g. `order_from_raw`)
                    // directly into `res = compare(lhs, rhs)` followed by `s.body`, keeping
                    // `compare_defs` live across the former join boundary!
                    if (try self.tryCollapseCompareIdentityJoin(current, s)) |collapsed| {
                        try self.stmt_in_degree.put(self.allocator, s.body, 1);
                        try self.compare_defs.put(self.allocator, collapsed.target, .{
                            .local = collapsed.target,
                            .lhs = collapsed.lhs,
                            .rhs = collapsed.rhs,
                            .inv_epoch = self.inv_counter,
                        }, self.scope_epoch);
                        self.stats.sroa_folds += 1;
                        current = s.body;
                        continue;
                    }
                    // Collapse a boolean-producing `.compare` switch join (e.g.
                    // `switch compare(a, b) { 0 => false, _ => true }`) directly into
                    // branchless `res = num_is_lte(a, b)` (Z3-proven rule #16)!
                    if (try self.tryCollapseCompareBoolJoin(current, s)) |collapsed| {
                        try self.stmt_in_degree.put(self.allocator, s.body, 1);
                        if (collapsed.op != .num_is_eq) {
                            try self.cmp_bool_defs.put(self.allocator, collapsed.target, .{
                                .local = collapsed.target,
                                .op = collapsed.op,
                                .lhs = collapsed.lhs,
                                .rhs = collapsed.rhs,
                                .inv_epoch = self.inv_counter,
                            }, self.scope_epoch);
                        }
                        self.stats.algebraic_folds += 1;
                        current = s.body;
                        continue;
                    }
                    // Remainder executes first in the current dominating environment.
                    const saved = self.mark();
                    const wlog_start = self.write_log.items.len;
                    const hwrite_start = self.heap_write_count;
                    const jlog_start = self.jump_log.items.len;
                    const rev_start = self.revisit_seqs.items.len;
                    const visit_start = self.visit_counter + 1;
                    try self.walk(s.remainder, immutable_params);
                    // If `s.remainder` simplified to a straight-line chain ending in a
                    // single `jump(s.id)` (e.g. a 1-variant `call_value` wrapper join)
                    // and `s.body` does not loop back to `s.id`, splice the join away
                    // and keep `s.remainder`'s dominating facts live into `s.body`!
                    if (s.extra == .none) {
                        if (self.findStraightLineJumpTail(s.remainder, s.id)) |tail_jump| {
                            if (!try self.stmtReachableHasJump(s.body, s.id)) {
                                try self.folded_switches.put(self.allocator, tail_jump, s.body);
                                try self.folded_switches.put(self.allocator, current, s.remainder);
                                try self.stmt_in_degree.put(self.allocator, s.body, 1);
                                self.stats.switches_folded += 1;
                                // Do NOT call `self.restore(saved)` here: the spliced join is
                                // now pure straight-line code whose facts dominate any outer
                                // spliced join continuation (e.g. nested inlined closures).
                                try self.walk(s.body, immutable_params);
                                return;
                            }
                        } else if (self.store.getLocalSpan(s.params).len == 0 and
                            (self.join_jump_counts.get(s.id) orelse 0) == 1)
                        {
                            // Z3 rule #18: inline a single-predecessor zero-param join
                            // continuation (e.g. `join j0 () { switch cond { 1 => jump j0, ... } }`)
                            // directly into its unique `jump(j0)` site, exposing branchless
                            // `CSET`/`CSEL` diamonds to codegen with zero code duplication.
                            if (try self.findSingleJumpInSubtree(s.remainder, s.id)) |single_jump| {
                                if (!try self.stmtReachableHasJump(s.body, s.id)) {
                                    try self.folded_switches.put(self.allocator, single_jump, s.body);
                                    try self.folded_switches.put(self.allocator, current, s.remainder);
                                    try self.stmt_in_degree.put(self.allocator, s.body, 1);
                                    self.stats.switches_folded += 1;
                                }
                            }
                        }
                    }
                    const wlog_end = self.write_log.items.len;
                    const body_in_deg = self.stmt_in_degree.get(s.body) orelse 0;
                    const total_jumps = self.join_jump_counts.get(s.id) orelse 0;
                    var preserve_dom = s.extra == .none and body_in_deg == 2 and total_jumps > 0;
                    if (preserve_dom) {
                        for (self.revisit_seqs.items[rev_start..]) |rseq| {
                            if (rseq < visit_start) {
                                preserve_dom = false;
                                break;
                            }
                        }
                    }
                    if (preserve_dom) {
                        var rem_jumps: u32 = 0;
                        for (self.jump_log.items[jlog_start..]) |jid| {
                            if (jid == s.id) rem_jumps +|= 1;
                        }
                        if (rem_jumps != total_jumps) preserve_dom = false;
                    }
                    self.restore(saved);
                    if (preserve_dom) {
                        // Z3 rule #164: Acyclic join—every execution reaching `s.body`
                        // passed through the entry of `join s`. Invalidate every local
                        // mutated in `s.remainder` plus `s.params`, and advance `mem_epoch`
                        // / `list_writes_floor` whenever `s.remainder` performed a heap/call write.
                        for (self.write_log.items[wlog_start..wlog_end]) |w| {
                            try self.mutated_ptrs.put(self.allocator, self.resolveAlias(w), {}, self.scope_epoch);
                            try self.recordInvalidateNoLog(w);
                        }
                        const params = self.store.getLocalSpan(s.params);
                        for (0..params.len) |pi| {
                            const p = GuardedList.at(params, pi);
                            try self.mutated_ptrs.put(self.allocator, self.resolveAlias(p), {}, self.scope_epoch);
                            try self.recordInvalidate(p);
                        }
                        if (self.heap_write_count != hwrite_start) {
                            self.mem_epoch += 1;
                            self.list_writes_floor = self.list_writes.items.len;
                        }
                        try self.walkImpl(s.body, immutable_params, true);
                    } else {
                        // Join body can have multiple incoming jumps (or loop back-edges):
                        // drop non-invariant local state before walking the join body.
                        self.dropLocalScope();
                        try self.walk(s.body, immutable_params);
                    }
                    self.restore(saved);
                    return;
                },
                .str_match => |s| {
                    const saved = self.mark();
                    try self.walk(s.on_match, immutable_params);
                    self.restore(saved);
                    try self.walk(s.on_miss, immutable_params);
                    self.restore(saved);
                    return;
                },
                .str_match_set => |s| {
                    const saved = self.mark();
                    const arms_span = s.arms;
                    const on_miss = s.on_miss;
                    const arm_count = self.store.getStrMatchArms(arms_span).len;
                    for (0..arm_count) |i| {
                        try self.walk(GuardedList.at(self.store.getStrMatchArms(arms_span), i).on_match, immutable_params);
                        self.restore(saved);
                    }
                    try self.walk(on_miss, immutable_params);
                    self.restore(saved);
                    return;
                },
                .init_uninitialized => |s| {
                    try self.recordInvalidate(s.target);
                    current = s.next;
                },
                .assign_packed_erased_fn => |s| {
                    if (self.isMutableLocal(s.target)) try self.recordInvalidate(s.target);
                    current = s.next;
                },
                .assign_list => |*s| {
                    s.elems = try self.rewriteOperandSpan(s.elems);
                    const al = &self.store.getCFStmtPtr(current).assign_list;
                    if (self.isMutableLocal(al.target)) try self.recordInvalidate(al.target);
                    current = al.next;
                },
                .assign_struct => |*s| {
                    s.fields = try self.rewriteOperandSpan(s.fields);
                    const st = &self.store.getCFStmtPtr(current).assign_struct;
                    if (self.isMutableLocal(st.target)) {
                        try self.recordInvalidate(st.target);
                    }
                    if (self.store.getLocal(st.target).dyn == null) {
                        try self.struct_defs.put(self.allocator, st.target, .{
                            .local = st.target,
                            .fields = st.fields,
                            .inv_epoch = self.inv_counter,
                        }, self.scope_epoch);
                    }
                    current = st.next;
                },
                .assign_tag => |*s| {
                    if (s.payload) |p| {
                        const rp = self.resolveOperand(p);
                        if (rp != p) {
                            s.payload = rp;
                            self.stats.alias_propagations += 1;
                        }
                    }
                    if (self.isMutableLocal(s.target)) {
                        try self.recordInvalidate(s.target);
                    } else if (self.store.getLocal(s.target).dyn == null) {
                        try self.tag_defs.put(self.allocator, s.target, .{
                            .local = s.target,
                            .variant_index = s.variant_index,
                            .discriminant = s.discriminant,
                            .payload = s.payload,
                        }, self.scope_epoch);
                    }
                    current = s.next;
                },
                .debug => |s| current = s.next,
                .expect => |s| current = s.next,
                .dyn => |s| {
                    if (s.target) |t| {
                        if (self.isMutableLocal(t)) try self.recordInvalidate(t);
                    }
                    self.heap_write_count += 1;
                    current = s.next;
                },
                .ret => |*s| {
                    const rv = self.resolveOperand(s.value);
                    if (rv != s.value) {
                        s.value = rv;
                        self.stats.alias_propagations += 1;
                    }
                    return;
                },
                .jump => |s| {
                    try self.jump_log.append(self.allocator, s.target);
                    return;
                },
                .crash, .runtime_error, .comptime_exhaustiveness_failed, .expect_err => return,
            }
        }
    }
    fn resolveEdge(
        rewrites: *const collections.DenseMapUnmanaged(LIR.CFStmtId, LIR.CFStmtId),
        id: LIR.CFStmtId,
    ) LIR.CFStmtId {
        var cur = id;
        var steps: usize = 0;
        while (steps < 1024) : (steps += 1) {
            if (rewrites.get(cur)) |next| {
                cur = next;
            } else {
                break;
            }
        }
        return cur;
    }

    fn rewriteAllEdges(
        store: *LirStore,
        proc_id: LIR.LirProcSpecId,
        allocator: Allocator,
        rewrites: *const collections.DenseMapUnmanaged(LIR.CFStmtId, LIR.CFStmtId),
    ) Allocator.Error!void {
        if (rewrites.count() == 0) return;
        const orig_body = store.getProcSpec(proc_id).body.get() orelse return;
        const new_body = resolveEdge(rewrites, orig_body);
        if (new_body != orig_body) {
            store.getProcSpecPtr(proc_id).body = .some(new_body);
        }

        var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
        defer seen.deinit(allocator);
        var stack: std.ArrayList(LIR.CFStmtId) = .empty;
        defer stack.deinit(allocator);
        try stack.append(allocator, new_body);

        while (stack.pop()) |id| {
            const gop = try seen.getOrPut(allocator, id);
            if (gop.found_existing) continue;

            const stmt_ptr = store.getCFStmtPtr(id);
            switch (stmt_ptr.*) {
                .assign_literal => |*s| {
                    s.next = resolveEdge(rewrites, s.next);
                    try stack.append(allocator, s.next);
                },
                .assign_ref => |*s| {
                    s.next = resolveEdge(rewrites, s.next);
                    try stack.append(allocator, s.next);
                },
                .assign_low_level => |*s| {
                    s.next = resolveEdge(rewrites, s.next);
                    try stack.append(allocator, s.next);
                },
                .assign_call => |*s| {
                    s.next = resolveEdge(rewrites, s.next);
                    try stack.append(allocator, s.next);
                },
                .assign_call_erased => |*s| {
                    s.next = resolveEdge(rewrites, s.next);
                    try stack.append(allocator, s.next);
                },
                .assign_packed_erased_fn => |*s| {
                    s.next = resolveEdge(rewrites, s.next);
                    try stack.append(allocator, s.next);
                },
                .assign_list => |*s| {
                    s.next = resolveEdge(rewrites, s.next);
                    try stack.append(allocator, s.next);
                },
                .assign_struct => |*s| {
                    s.next = resolveEdge(rewrites, s.next);
                    try stack.append(allocator, s.next);
                },
                .assign_tag => |*s| {
                    s.next = resolveEdge(rewrites, s.next);
                    try stack.append(allocator, s.next);
                },
                .store_struct => |*s| {
                    s.next = resolveEdge(rewrites, s.next);
                    try stack.append(allocator, s.next);
                },
                .store_tag => |*s| {
                    s.next = resolveEdge(rewrites, s.next);
                    try stack.append(allocator, s.next);
                },
                .set_local => |*s| {
                    s.next = resolveEdge(rewrites, s.next);
                    try stack.append(allocator, s.next);
                },
                .init_uninitialized => |*s| {
                    s.next = resolveEdge(rewrites, s.next);
                    try stack.append(allocator, s.next);
                },
                .incref => |*s| {
                    s.next = resolveEdge(rewrites, s.next);
                    try stack.append(allocator, s.next);
                },
                .decref => |*s| {
                    s.next = resolveEdge(rewrites, s.next);
                    try stack.append(allocator, s.next);
                },
                .decref_if_initialized => |*s| {
                    s.next = resolveEdge(rewrites, s.next);
                    try stack.append(allocator, s.next);
                },
                .free => |*s| {
                    s.next = resolveEdge(rewrites, s.next);
                    try stack.append(allocator, s.next);
                },
                inline .arena_enter, .arena_exit => |*s| {
                    s.next = resolveEdge(rewrites, s.next);
                    try stack.append(allocator, s.next);
                },
                .debug => |*s| {
                    s.next = resolveEdge(rewrites, s.next);
                    try stack.append(allocator, s.next);
                },
                .expect => |*s| {
                    s.next = resolveEdge(rewrites, s.next);
                    try stack.append(allocator, s.next);
                },
                .dyn => |*s| {
                    s.next = resolveEdge(rewrites, s.next);
                    try stack.append(allocator, s.next);
                },
                .join => |*s| {
                    s.remainder = resolveEdge(rewrites, s.remainder);
                    s.body = resolveEdge(rewrites, s.body);
                    try stack.append(allocator, s.body);
                    try stack.append(allocator, s.remainder);
                },
                .switch_stmt => |*s| {
                    const branches = store.getCFSwitchBranchesMut(s.branches);
                    for (0..branches.len) |i| {
                        const br = GuardedList.atPtr(branches, i);
                        br.body = resolveEdge(rewrites, br.body);
                        try stack.append(allocator, br.body);
                    }
                    s.default_branch = resolveEdge(rewrites, s.default_branch);
                    try stack.append(allocator, s.default_branch);
                },
                .switch_initialized_payload => |*s| {
                    s.initialized_branch = resolveEdge(rewrites, s.initialized_branch);
                    s.uninitialized_branch = resolveEdge(rewrites, s.uninitialized_branch);
                    try stack.append(allocator, s.uninitialized_branch);
                    try stack.append(allocator, s.initialized_branch);
                },
                .str_match => |*s| {
                    s.on_match = resolveEdge(rewrites, s.on_match);
                    s.on_miss = resolveEdge(rewrites, s.on_miss);
                    try stack.append(allocator, s.on_miss);
                    try stack.append(allocator, s.on_match);
                },
                .str_match_set => |*s| {
                    const arms = store.getStrMatchArmsMut(s.arms);
                    for (0..arms.len) |i| {
                        const arm = GuardedList.atPtr(arms, i);
                        arm.on_match = resolveEdge(rewrites, arm.on_match);
                        try stack.append(allocator, arm.on_match);
                    }
                    s.on_miss = resolveEdge(rewrites, s.on_miss);
                    try stack.append(allocator, s.on_miss);
                },
                .jump, .ret, .crash, .runtime_error, .comptime_exhaustiveness_failed, .expect_err => {},
            }
        }
    }

    fn isPureDceLowLevel(op: LowLevel) bool {
        return isPureNonTrappingBinOp(op) or
            isPureNonTrappingUnaryOp(op) or
            op == .compare or
            op == .bool_not or
            op == .bool_likely or
            op == .list_capacity or
            op == .list_owned_unique or
            op == .list_slack_unique or
            op == .dict_pseudo_seed or
            op == .str_count_utf8_bytes;
    }

    const CollapsedCompareJoin = struct {
        target: LIR.LocalId,
        lhs: LIR.LocalId,
        rhs: LIR.LocalId,
    };

    const BranchTagResult = struct {
        target: LIR.LocalId,
        disc: u32,
        uses_set_local: bool,
    };

    /// Match a pure tag-construction arm ending in `jump(join_id)` that assigns
    /// a payloadless tag of constant discriminant `disc` to `target`.
    fn matchPureEnumArm(
        self: *const GvnContext,
        start: LIR.CFStmtId,
        join_id: LIR.JoinPointId,
    ) ?BranchTagResult {
        var cur = start;
        var steps: usize = 0;
        var known_tag_local: ?LIR.LocalId = null;
        var known_tag_disc: u32 = 0;
        var last_written: ?LIR.LocalId = null;
        var last_disc: u32 = 0;
        var used_set_local = false;

        while (steps < 12) : (steps += 1) {
            const st = self.store.getCFStmtImmediate(cur);
            switch (st.*) {
                .assign_tag => |t| {
                    if (t.payload != null) return null;
                    known_tag_local = t.target;
                    known_tag_disc = t.discriminant;
                    last_written = t.target;
                    last_disc = t.discriminant;
                    used_set_local = false;
                    cur = t.next;
                },
                .assign_ref => |r| {
                    if (r.extra != .none) return null;
                    if (r.op.kind != .local and r.op.kind != .nominal) return null;
                    if (known_tag_local != null and r.op.source == known_tag_local.?) {
                        known_tag_local = r.target;
                        last_written = r.target;
                        last_disc = known_tag_disc;
                        used_set_local = false;
                    }
                    cur = r.next;
                },
                .set_local => |sl| {
                    if (known_tag_local == null or sl.value != known_tag_local.?) return null;
                    last_written = sl.target;
                    last_disc = known_tag_disc;
                    used_set_local = true;
                    cur = sl.next;
                },
                .jump => |jp| {
                    if (jp.target != join_id) return null;
                    const tgt = last_written orelse return null;
                    return .{ .target = tgt, .disc = last_disc, .uses_set_local = used_set_local };
                },
                .assign_literal,
                .assign_low_level,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_list,
                .assign_struct,
                .store_struct,
                .store_tag,
                .init_uninitialized,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .debug,
                .expect,
                .expect_err,
                .dyn,
                .join,
                .switch_stmt,
                .switch_initialized_payload,
                .arena_enter,
                .arena_exit,
                .str_match,
                .str_match_set,
                .ret,
                .crash,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                => return null,
            }
        }
        return null;
    }

    /// If `start` contains exactly one reachable `jump(join_id)` (following any
    /// already-recorded `folded_switches` redirects), return that `jump`'s `CFStmtId`.
    fn findSingleJumpInSubtree(
        self: *const GvnContext,
        start: LIR.CFStmtId,
        join_id: LIR.JoinPointId,
    ) Allocator.Error!?LIR.CFStmtId {
        var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
        defer seen.deinit(self.allocator);
        var stack: std.ArrayList(LIR.CFStmtId) = .empty;
        defer stack.deinit(self.allocator);
        try stack.append(self.allocator, start);

        var found: ?LIR.CFStmtId = null;
        while (stack.pop()) |raw_id| {
            const id = resolveEdge(&self.folded_switches, raw_id);
            const gop = try seen.getOrPut(self.allocator, id);
            if (gop.found_existing) continue;
            const st = self.store.getCFStmtImmediate(id);
            switch (st.*) {
                .jump => |jp| {
                    if (jp.target == join_id) {
                        if (found != null) return null;
                        found = id;
                    }
                },
                .join => |j| {
                    try stack.append(self.allocator, j.body);
                    try stack.append(self.allocator, j.remainder);
                },
                .switch_stmt => |sw| {
                    const branches = self.store.getCFSwitchBranches(sw.branches);
                    for (0..branches.len) |bi| try stack.append(self.allocator, GuardedList.at(branches, bi).body);
                    try stack.append(self.allocator, sw.default_branch);
                },
                .switch_initialized_payload => |sw| {
                    try stack.append(self.allocator, sw.initialized_branch);
                    try stack.append(self.allocator, sw.uninitialized_branch);
                },
                .str_match => |sm| {
                    try stack.append(self.allocator, sm.on_match);
                    try stack.append(self.allocator, sm.on_miss);
                },
                .str_match_set => |sm| {
                    const arms = self.store.getStrMatchArms(sm.arms);
                    for (0..arms.len) |ai| try stack.append(self.allocator, GuardedList.at(arms, ai).on_match);
                    try stack.append(self.allocator, sm.on_miss);
                },
                .assign_literal => |x| try stack.append(self.allocator, x.next),
                .assign_ref => |x| try stack.append(self.allocator, x.next),
                .assign_low_level => |x| try stack.append(self.allocator, x.next),
                .assign_call => |x| try stack.append(self.allocator, x.next),
                .assign_call_erased => |x| try stack.append(self.allocator, x.next),
                .assign_packed_erased_fn => |x| try stack.append(self.allocator, x.next),
                .assign_list => |x| try stack.append(self.allocator, x.next),
                .assign_struct => |x| try stack.append(self.allocator, x.next),
                .assign_tag => |x| try stack.append(self.allocator, x.next),
                .store_struct => |x| try stack.append(self.allocator, x.next),
                .store_tag => |x| try stack.append(self.allocator, x.next),
                .set_local => |x| try stack.append(self.allocator, x.next),
                .init_uninitialized => |x| try stack.append(self.allocator, x.next),
                .incref => |x| try stack.append(self.allocator, x.next),
                .decref => |x| try stack.append(self.allocator, x.next),
                .decref_if_initialized => |x| try stack.append(self.allocator, x.next),
                .free => |x| try stack.append(self.allocator, x.next),
                inline .arena_enter, .arena_exit => |x| try stack.append(self.allocator, x.next),
                .debug => |x| try stack.append(self.allocator, x.next),
                .expect => |x| try stack.append(self.allocator, x.next),
                .dyn => |x| try stack.append(self.allocator, x.next),
                .ret, .crash, .runtime_error, .comptime_exhaustiveness_failed, .expect_err => {},
            }
        }
        return found;
    }

    /// If `start` is a straight-line (branch-free, join-free) chain ending in
    /// `jump(join_id)`, return that terminal `jump`'s `CFStmtId`.
    fn findStraightLineJumpTail(self: *const GvnContext, start: LIR.CFStmtId, join_id: LIR.JoinPointId) ?LIR.CFStmtId {
        var cur = start;
        var steps: usize = 0;
        while (steps < 64) : (steps += 1) {
            if (self.folded_switches.get(cur)) |redirect| {
                cur = redirect;
                continue;
            }
            const st = self.store.getCFStmtImmediate(cur);
            switch (st.*) {
                .jump => |jp| return if (jp.target == join_id) cur else null,
                .assign_literal => |x| cur = x.next,
                .assign_ref => |x| cur = x.next,
                .assign_low_level => |x| cur = x.next,
                .assign_call => |x| cur = x.next,
                .assign_call_erased => |x| cur = x.next,
                .assign_packed_erased_fn => |x| cur = x.next,
                .assign_list => |x| cur = x.next,
                .assign_struct => |x| cur = x.next,
                .assign_tag => |x| cur = x.next,
                .store_struct => |x| cur = x.next,
                .store_tag => |x| cur = x.next,
                .set_local => |x| cur = x.next,
                .init_uninitialized => |x| cur = x.next,
                .incref => |x| cur = x.next,
                .decref => |x| cur = x.next,
                .decref_if_initialized => |x| cur = x.next,
                .free => |x| cur = x.next,
                inline .arena_enter, .arena_exit => |x| cur = x.next,
                .debug => |x| cur = x.next,
                .expect => |x| cur = x.next,
                .dyn => |x| cur = x.next,
                .join,
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .ret,
                .crash,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .expect_err,
                => return null,
            }
        }
        return null;
    }

    fn stmtReachableHasJump(self: *const GvnContext, root: LIR.CFStmtId, join_id: LIR.JoinPointId) Allocator.Error!bool {
        var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
        defer seen.deinit(self.allocator);
        var stack: std.ArrayList(LIR.CFStmtId) = .empty;
        defer stack.deinit(self.allocator);
        try stack.append(self.allocator, root);
        while (stack.pop()) |id| {
            const gop = try seen.getOrPut(self.allocator, id);
            if (gop.found_existing) continue;
            const st = self.store.getCFStmtImmediate(id);
            switch (st.*) {
                .jump => |jp| if (jp.target == join_id) return true,
                .switch_stmt => |sw| {
                    const brs = self.store.getCFSwitchBranches(sw.branches);
                    for (0..brs.len) |i| try stack.append(self.allocator, GuardedList.at(brs, i).body);
                    try stack.append(self.allocator, sw.default_branch);
                },
                .switch_initialized_payload => |sw| {
                    try stack.append(self.allocator, sw.initialized_branch);
                    try stack.append(self.allocator, sw.uninitialized_branch);
                },
                .str_match => |sm| {
                    try stack.append(self.allocator, sm.on_match);
                    try stack.append(self.allocator, sm.on_miss);
                },
                .str_match_set => |sm| {
                    const arms = self.store.getStrMatchArms(sm.arms);
                    for (0..arms.len) |i| try stack.append(self.allocator, GuardedList.at(arms, i).on_match);
                    try stack.append(self.allocator, sm.on_miss);
                },
                .join => |j| {
                    try stack.append(self.allocator, j.remainder);
                    try stack.append(self.allocator, j.body);
                },
                .assign_literal => |x| try stack.append(self.allocator, x.next),
                .assign_ref => |x| try stack.append(self.allocator, x.next),
                .assign_low_level => |x| try stack.append(self.allocator, x.next),
                .assign_call => |x| try stack.append(self.allocator, x.next),
                .assign_call_erased => |x| try stack.append(self.allocator, x.next),
                .assign_packed_erased_fn => |x| try stack.append(self.allocator, x.next),
                .assign_list => |x| try stack.append(self.allocator, x.next),
                .assign_struct => |x| try stack.append(self.allocator, x.next),
                .assign_tag => |x| try stack.append(self.allocator, x.next),
                .store_struct => |x| try stack.append(self.allocator, x.next),
                .store_tag => |x| try stack.append(self.allocator, x.next),
                .set_local => |x| try stack.append(self.allocator, x.next),
                .init_uninitialized => |x| try stack.append(self.allocator, x.next),
                .incref => |x| try stack.append(self.allocator, x.next),
                .decref => |x| try stack.append(self.allocator, x.next),
                .decref_if_initialized => |x| try stack.append(self.allocator, x.next),
                .free => |x| try stack.append(self.allocator, x.next),
                inline .arena_enter, .arena_exit => |x| try stack.append(self.allocator, x.next),
                .debug => |x| try stack.append(self.allocator, x.next),
                .expect => |x| try stack.append(self.allocator, x.next),
                .dyn => |x| try stack.append(self.allocator, x.next),
                .ret, .crash, .runtime_error, .comptime_exhaustiveness_failed, .expect_err => {},
            }
        }
        return false;
    }

    /// Detect and collapse an identity 3-way Ordering remap `join` (such as
    /// inlined `order_from_raw`) whose remainder switches on a `.compare(lhs, rhs)`
    /// discriminant and constructs identical 0/1/2 tags into a single target local.
    fn tryCollapseCompareIdentityJoin(
        self: *GvnContext,
        join_stmt_id: LIR.CFStmtId,
        j: @FieldType(LIR.CFStmt, "join"),
    ) Allocator.Error!?CollapsedCompareJoin {
        const params = self.store.getLocalSpan(j.params);
        if (params.len > 1) return null;

        // Walk 0..6 pure discriminant/local/nominal steps in `j.remainder` to reach `switch_stmt`.
        var cur = j.remainder;
        var steps: usize = 0;
        var local_cmp_src: ?LIR.LocalId = null;
        var local_cmp_def: ?CompareDefEntry = null;
        const sw = while (steps < 8) : (steps += 1) {
            const st = self.store.getCFStmtImmediate(cur);
            switch (st.*) {
                .assign_ref => |r| {
                    if (r.extra != .none) return null;
                    if (r.op.kind != .local and r.op.kind != .discriminant and r.op.kind != .nominal) return null;
                    if (local_cmp_src != null and r.op.source == local_cmp_src.?) {
                        local_cmp_src = r.target;
                    } else if (self.lookupCompareDef(r.op.source)) |cd| {
                        local_cmp_src = r.target;
                        local_cmp_def = cd;
                    }
                    cur = r.next;
                },
                .switch_stmt => |sw_s| break sw_s,
                .assign_literal,
                .assign_low_level,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_list,
                .assign_struct,
                .assign_tag,
                .store_struct,
                .store_tag,
                .set_local,
                .init_uninitialized,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .debug,
                .expect,
                .expect_err,
                .dyn,
                .join,
                .switch_initialized_payload,
                .str_match,
                .arena_enter,
                .arena_exit,
                .str_match_set,
                .jump,
                .ret,
                .crash,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                => return null,
            }
        } else return null;

        const cd = if (local_cmp_src != null and sw.cond == local_cmp_src.?)
            local_cmp_def.?
        else
            self.lookupCompareDef(sw.cond) orelse return null;

        const branches = self.store.getCFSwitchBranches(sw.branches);
        if (branches.len != 2) return null;
        const b0 = GuardedList.at(branches, 0);
        const b1 = GuardedList.at(branches, 1);
        // Must explicitly cover 0 and 1 (in either order), with default handling 2.
        const body0: LIR.CFStmtId = if (b0.value == 0 and b1.value == 1)
            b0.body
        else if (b0.value == 1 and b1.value == 0)
            b1.body
        else
            return null;
        const body1: LIR.CFStmtId = if (b0.value == 0 and b1.value == 1) b1.body else b0.body;

        const arm0 = self.matchPureEnumArm(body0, j.id) orelse return null;
        const arm1 = self.matchPureEnumArm(body1, j.id) orelse return null;
        const arm2 = self.matchPureEnumArm(sw.default_branch, j.id) orelse return null;

        if (arm0.disc != 0 or arm1.disc != 1 or arm2.disc != 2) return null;
        if (arm0.target != arm1.target or arm0.target != arm2.target) return null;
        if (arm0.uses_set_local != arm1.uses_set_local or arm0.uses_set_local != arm2.uses_set_local) return null;
        if (self.store.getLocal(arm0.target).dyn != null) return null;
        // Must not be a loop join (no jump back to `j.id` from `j.body`).
        if (try self.stmtReachableHasJump(j.body, j.id)) return null;

        const origin = self.store.stmtOrigin(join_stmt_id);
        const cmp_args = try self.store.addLocalSpan(&.{ cd.lhs, cd.rhs });
        const rc_none = try self.store.addRcEffect(.none());
        if (arm0.uses_set_local) {
            const tmp = try self.store.addLocal(.{ .layout_idx = self.store.getLocal(arm0.target).layout_idx });
            try self.new_locals.append(self.allocator, tmp);
            const set_st = try self.store.addCFStmt(.{ .set_local = .{
                .target = arm0.target,
                .value = tmp,
                .mode = .replace_existing,
                .next = j.body,
            } }, origin);
            self.store.getCFStmtPtr(join_stmt_id).* = .{ .assign_low_level = .{
                .target = tmp,
                .op = .compare,
                .rc_effect = rc_none,
                .args = cmp_args,
                .next = set_st,
            } };
        } else {
            self.store.getCFStmtPtr(join_stmt_id).* = .{ .assign_low_level = .{
                .target = arm0.target,
                .op = .compare,
                .rc_effect = rc_none,
                .args = cmp_args,
                .next = j.body,
            } };
        }
        return .{ .target = arm0.target, .lhs = cd.lhs, .rhs = cd.rhs };
    }

    const CollapsedCompareBoolJoin = struct {
        target: LIR.LocalId,
        op: LowLevel,
        lhs: LIR.LocalId,
        rhs: LIR.LocalId,
    };

    const BoolArm = struct {
        target: LIR.LocalId,
        val: u8,
        uses_set_local: bool,
        jump_target: LIR.JoinPointId,
    };

    fn matchPureBoolArm(self: *const GvnContext, arm_start: LIR.CFStmtId, expected_join: ?LIR.JoinPointId) ?BoolArm {
        var cur = arm_start;
        var steps: usize = 0;
        var known_lit_local: ?LIR.LocalId = null;
        var known_lit_val: u8 = 0;
        var target: ?LIR.LocalId = null;
        var uses_set_local = false;

        while (steps < 8) : (steps += 1) {
            const st = self.store.getCFStmtImmediate(cur);
            switch (st.*) {
                .assign_literal => |lit| {
                    const v_opt: ?i64 = switch (lit.value) {
                        .i64_literal => |i| i.value,
                        .i128_literal => |lid| blk_i: {
                            const iv = self.store.stmtRow(lid).value;
                            break :blk_i if (iv == 0 or iv == 1) @as(i64, @intCast(iv)) else null;
                        },
                        .f64_literal, .f32_literal, .dec_literal, .str_literal, .static_data, .bytes_literal, .proc_ref => null,
                    };
                    const v = v_opt orelse return null;
                    if (v != 0 and v != 1) return null;
                    known_lit_local = lit.target;
                    known_lit_val = @intCast(v);
                    if (target == null) {
                        target = lit.target;
                        uses_set_local = false;
                    }
                    cur = lit.next;
                },
                .assign_tag => |t| {
                    if (t.payload != null or (t.discriminant != 0 and t.discriminant != 1)) return null;
                    known_lit_local = t.target;
                    known_lit_val = @intCast(t.discriminant);
                    if (target == null) {
                        target = t.target;
                        uses_set_local = false;
                    }
                    cur = t.next;
                },
                .assign_ref => |r| {
                    if (r.extra != .none) return null;
                    if (r.op.kind != .local and r.op.kind != .nominal) return null;
                    if (known_lit_local != null and r.op.source == known_lit_local.?) {
                        known_lit_local = r.target;
                    } else if (self.lookupConstInt(r.op.source)) |cv| {
                        if (cv != 0 and cv != 1) return null;
                        known_lit_local = r.target;
                        known_lit_val = @intCast(cv);
                    } else return null;
                    cur = r.next;
                },
                .set_local => |sl| {
                    if (known_lit_local != null and sl.value == known_lit_local.?) {
                        target = sl.target;
                        uses_set_local = true;
                    } else if (self.lookupConstInt(sl.value)) |cv| {
                        if (cv != 0 and cv != 1) return null;
                        known_lit_val = @intCast(cv);
                        target = sl.target;
                        uses_set_local = true;
                    } else return null;
                    cur = sl.next;
                },
                .jump => |jmp| {
                    if (expected_join) |ej| {
                        if (jmp.target != ej) return null;
                    }
                    const t = target orelse return null;
                    return .{ .target = t, .val = known_lit_val, .uses_set_local = uses_set_local, .jump_target = jmp.target };
                },
                .assign_low_level,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_list,
                .assign_struct,
                .store_struct,
                .store_tag,
                .init_uninitialized,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .debug,
                .expect,
                .expect_err,
                .dyn,
                .join,
                .switch_stmt,
                .switch_initialized_payload,
                .arena_enter,
                .arena_exit,
                .str_match,
                .str_match_set,
                .ret,
                .crash,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                => return null,
            }
        }
        return null;
    }

    /// Collapse a value-producing `.compare` `switch_stmt` directly into a branchless
    /// comparison op followed by `set_local` + `jump` to the shared join target.
    fn tryCollapseCompareBoolSwitch(
        self: *GvnContext,
        switch_stmt_id: LIR.CFStmtId,
        sw: @FieldType(LIR.CFStmt, "switch_stmt"),
        cd: CompareDefEntry,
    ) Allocator.Error!?CollapsedCompareBoolJoin {
        const branches = self.store.getCFSwitchBranches(sw.branches);
        var match_target: LIR.LocalId = undefined;
        var match_uses_set = false;
        var match_join: LIR.JoinPointId = undefined;
        var cmp_op: LowLevel = undefined;

        if (branches.len == 1) {
            const b0 = GuardedList.at(branches, 0);
            const arm_then = self.matchPureBoolArm(b0.body, null) orelse return null;
            const arm_else = self.matchPureBoolArm(sw.default_branch, arm_then.jump_target) orelse return null;
            if (arm_then.target != arm_else.target or arm_then.val == arm_else.val or arm_then.uses_set_local != arm_else.uses_set_local) return null;
            match_target = arm_then.target;
            match_uses_set = arm_then.uses_set_local;
            match_join = arm_then.jump_target;
            cmp_op = if (b0.value == 0)
                (if (arm_then.val == 1) .num_is_gt else .num_is_lte)
            else if (b0.value == 1)
                (if (arm_then.val == 1) .num_is_lt else .num_is_gte)
            else if (b0.value == 2 and arm_then.val == 1)
                .num_is_eq
            else
                return null;
        } else if (branches.len == 2) {
            const b0 = GuardedList.at(branches, 0);
            const b1 = GuardedList.at(branches, 1);
            const body0: LIR.CFStmtId = if (b0.value == 0 and b1.value == 1)
                b0.body
            else if (b0.value == 1 and b1.value == 0)
                b1.body
            else
                return null;
            const body1: LIR.CFStmtId = if (b0.value == 0 and b1.value == 1) b1.body else b0.body;
            const arm0 = self.matchPureBoolArm(body0, null) orelse return null;
            const arm1 = self.matchPureBoolArm(body1, arm0.jump_target) orelse return null;
            const arm2 = self.matchPureBoolArm(sw.default_branch, arm0.jump_target) orelse return null;
            if (arm0.target != arm1.target or arm0.target != arm2.target) return null;
            if (arm0.uses_set_local != arm1.uses_set_local or arm0.uses_set_local != arm2.uses_set_local) return null;
            match_target = arm0.target;
            match_uses_set = arm0.uses_set_local;
            match_join = arm0.jump_target;
            if (arm0.val == 0 and arm1.val == 1 and arm2.val == 1) {
                cmp_op = .num_is_lte;
            } else if (arm0.val == 1 and arm1.val == 0 and arm2.val == 0) {
                cmp_op = .num_is_gt;
            } else if (arm0.val == 0 and arm1.val == 1 and arm2.val == 0) {
                cmp_op = .num_is_lt;
            } else if (arm0.val == 1 and arm1.val == 0 and arm2.val == 1) {
                cmp_op = .num_is_gte;
            } else if (arm0.val == 0 and arm1.val == 0 and arm2.val == 1) {
                cmp_op = .num_is_eq;
            } else {
                return null;
            }
        } else {
            return null;
        }

        if (self.store.getLocal(match_target).dyn != null) return null;
        if (self.store.getLocal(match_target).layout_idx != .bool) return null;

        const origin = self.store.stmtOrigin(switch_stmt_id);
        const cmp_args = try self.store.addLocalSpan(&.{ cd.lhs, cd.rhs });
        const rc_none = try self.store.addRcEffect(.none());
        const jmp_st = try self.store.addCFStmt(.{ .jump = .{ .target = match_join } }, origin);
        if (match_uses_set) {
            const tmp = try self.store.addLocal(.{ .layout_idx = .bool });
            try self.new_locals.append(self.allocator, tmp);
            const set_st = try self.store.addCFStmt(.{ .set_local = .{
                .target = match_target,
                .value = tmp,
                .mode = .replace_existing,
                .next = jmp_st,
            } }, origin);
            self.store.getCFStmtPtr(switch_stmt_id).* = .{ .assign_low_level = .{
                .target = tmp,
                .op = cmp_op,
                .rc_effect = rc_none,
                .args = cmp_args,
                .next = set_st,
            } };
        } else {
            self.store.getCFStmtPtr(switch_stmt_id).* = .{ .assign_low_level = .{
                .target = match_target,
                .op = cmp_op,
                .rc_effect = rc_none,
                .args = cmp_args,
                .next = jmp_st,
            } };
        }
        return .{ .target = match_target, .op = cmp_op, .lhs = cd.lhs, .rhs = cd.rhs };
    }

    /// Collapse a boolean-producing `.compare` switch join (`switch compare(a, b) { 0 => false, _ => true }`)
    /// directly into a single branchless comparison op (`num_is_lte`/`num_is_gt`/`num_is_lt`/`num_is_gte`/`num_is_eq`).
    fn tryCollapseCompareBoolJoin(
        self: *GvnContext,
        join_stmt_id: LIR.CFStmtId,
        j: @FieldType(LIR.CFStmt, "join"),
    ) Allocator.Error!?CollapsedCompareBoolJoin {
        if (j.extra != .none) return null;
        const params = self.store.getLocalSpan(j.params);
        if (params.len > 1) return null;

        var cur = j.remainder;
        var steps: usize = 0;
        var local_cmp_src: ?LIR.LocalId = null;
        var local_cmp_def: ?CompareDefEntry = null;
        const sw = while (steps < 8) : (steps += 1) {
            const st = self.store.getCFStmtImmediate(cur);
            switch (st.*) {
                .assign_ref => |r| {
                    if (r.extra != .none) return null;
                    if (r.op.kind != .local and r.op.kind != .discriminant and r.op.kind != .nominal) return null;
                    if (local_cmp_src != null and r.op.source == local_cmp_src.?) {
                        local_cmp_src = r.target;
                    } else if (self.lookupCompareDef(r.op.source)) |cd| {
                        local_cmp_src = r.target;
                        local_cmp_def = cd;
                    }
                    cur = r.next;
                },
                .switch_stmt => |sw_s| break sw_s,
                .assign_literal,
                .assign_low_level,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_list,
                .assign_struct,
                .assign_tag,
                .store_struct,
                .store_tag,
                .set_local,
                .init_uninitialized,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .debug,
                .expect,
                .expect_err,
                .dyn,
                .join,
                .switch_initialized_payload,
                .str_match,
                .arena_enter,
                .arena_exit,
                .str_match_set,
                .jump,
                .ret,
                .crash,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                => return null,
            }
        } else return null;

        const cd = if (local_cmp_src != null and sw.cond == local_cmp_src.?)
            local_cmp_def.?
        else
            self.lookupCompareDef(sw.cond) orelse return null;

        const branches = self.store.getCFSwitchBranches(sw.branches);
        var match_target: LIR.LocalId = undefined;
        var match_uses_set = false;
        var cmp_op: LowLevel = undefined;

        if (branches.len == 1) {
            const b0 = GuardedList.at(branches, 0);
            const arm_then = self.matchPureBoolArm(b0.body, j.id) orelse return null;
            const arm_else = self.matchPureBoolArm(sw.default_branch, j.id) orelse return null;
            if (arm_then.target != arm_else.target or arm_then.val == arm_else.val or arm_then.uses_set_local != arm_else.uses_set_local) return null;
            match_target = arm_then.target;
            match_uses_set = arm_then.uses_set_local;
            cmp_op = if (b0.value == 0)
                (if (arm_then.val == 1) .num_is_gt else .num_is_lte)
            else if (b0.value == 1)
                (if (arm_then.val == 1) .num_is_lt else .num_is_gte)
            else if (b0.value == 2 and arm_then.val == 1)
                .num_is_eq
            else
                return null;
        } else if (branches.len == 2) {
            const b0 = GuardedList.at(branches, 0);
            const b1 = GuardedList.at(branches, 1);
            const body0: LIR.CFStmtId = if (b0.value == 0 and b1.value == 1)
                b0.body
            else if (b0.value == 1 and b1.value == 0)
                b1.body
            else
                return null;
            const body1: LIR.CFStmtId = if (b0.value == 0 and b1.value == 1) b1.body else b0.body;
            const arm0 = self.matchPureBoolArm(body0, j.id) orelse return null;
            const arm1 = self.matchPureBoolArm(body1, j.id) orelse return null;
            const arm2 = self.matchPureBoolArm(sw.default_branch, j.id) orelse return null;
            if (arm0.target != arm1.target or arm0.target != arm2.target) return null;
            if (arm0.uses_set_local != arm1.uses_set_local or arm0.uses_set_local != arm2.uses_set_local) return null;
            match_target = arm0.target;
            match_uses_set = arm0.uses_set_local;
            if (arm0.val == 0 and arm1.val == 1 and arm2.val == 1) {
                cmp_op = .num_is_lte;
            } else if (arm0.val == 1 and arm1.val == 0 and arm2.val == 0) {
                cmp_op = .num_is_gt;
            } else if (arm0.val == 0 and arm1.val == 1 and arm2.val == 0) {
                cmp_op = .num_is_lt;
            } else if (arm0.val == 1 and arm1.val == 0 and arm2.val == 1) {
                cmp_op = .num_is_gte;
            } else if (arm0.val == 0 and arm1.val == 0 and arm2.val == 1) {
                cmp_op = .num_is_eq;
            } else {
                return null;
            }
        } else {
            return null;
        }

        const target = match_target;
        if (self.store.getLocal(target).dyn != null) return null;
        if (self.store.getLocal(target).layout_idx != .bool) return null;
        if (try self.stmtReachableHasJump(j.body, j.id)) return null;

        const origin = self.store.stmtOrigin(join_stmt_id);
        const cmp_args = try self.store.addLocalSpan(&.{ cd.lhs, cd.rhs });
        const rc_none = try self.store.addRcEffect(.none());
        if (match_uses_set) {
            const tmp = try self.store.addLocal(.{ .layout_idx = .bool });
            try self.new_locals.append(self.allocator, tmp);
            const set_st = try self.store.addCFStmt(.{ .set_local = .{
                .target = target,
                .value = tmp,
                .mode = .replace_existing,
                .next = j.body,
            } }, origin);
            self.store.getCFStmtPtr(join_stmt_id).* = .{ .assign_low_level = .{
                .target = tmp,
                .op = cmp_op,
                .rc_effect = rc_none,
                .args = cmp_args,
                .next = set_st,
            } };
        } else {
            self.store.getCFStmtPtr(join_stmt_id).* = .{ .assign_low_level = .{
                .target = target,
                .op = cmp_op,
                .rc_effect = rc_none,
                .args = cmp_args,
                .next = j.body,
            } };
        }
        return .{ .target = target, .op = cmp_op, .lhs = cd.lhs, .rhs = cd.rhs };
    }

    /// Iteratively delete unreachable/unused strictly-pure non-trapping statements
    /// (dead literals, dead alias/field reads, dead local `assign_tag`/`assign_struct`,
    /// dead pure arithmetic/`list_len`/`bool_likely`).
    fn eliminateDeadPureStmts(
        self: *GvnContext,
        proc_id: LIR.LirProcSpecId,
    ) Allocator.Error!void {
        var used: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
        defer used.deinit(self.allocator);
        var pinned: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
        defer pinned.deinit(self.allocator);
        var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
        defer seen.deinit(self.allocator);
        var dead_edges: collections.DenseMapUnmanaged(LIR.CFStmtId, LIR.CFStmtId) = .{};
        defer dead_edges.deinit(self.allocator);
        var stack: std.ArrayList(LIR.CFStmtId) = .empty;
        defer stack.deinit(self.allocator);
        var reachable: std.ArrayList(LIR.CFStmtId) = .empty;
        defer reachable.deinit(self.allocator);

        const proc = self.store.getProcSpecImmediate(proc_id);
        const proc_args = self.store.getLocalSpan(proc.args);
        for (0..proc_args.len) |i| try pinned.put(self.allocator, GuardedList.at(proc_args, i), {});
        if (proc.erased_reuse_arg.get()) |ra| try pinned.put(self.allocator, ra, {});

        var round: usize = 0;
        while (round < 6) : (round += 1) {
            const body = self.store.getProcSpec(proc_id).body.get() orelse return;
            used.clearRetainingCapacity();
            seen.clearRetainingCapacity();
            dead_edges.clearRetainingCapacity();
            stack.clearRetainingCapacity();
            reachable.clearRetainingCapacity();

            try stack.append(self.allocator, body);
            var has_opaque_ops = false;

            while (stack.pop()) |id| {
                const gop = try seen.getOrPut(self.allocator, id);
                if (gop.found_existing) continue;
                try reachable.append(self.allocator, id);

                const stmt = self.store.getCFStmtImmediate(id);
                switch (stmt.*) {
                    .assign_literal => |s| try stack.append(self.allocator, s.next),
                    .assign_ref => |s| {
                        try used.put(self.allocator, s.op.source, {});
                        try stack.append(self.allocator, s.next);
                    },
                    .assign_low_level => |s| {
                        const args = self.store.getLocalSpan(s.args);
                        for (0..args.len) |i| try used.put(self.allocator, GuardedList.at(args, i), {});
                        try stack.append(self.allocator, s.next);
                    },
                    .assign_call => |s| {
                        const args = self.store.getLocalSpan(s.args);
                        for (0..args.len) |i| try used.put(self.allocator, GuardedList.at(args, i), {});
                        try stack.append(self.allocator, s.next);
                    },
                    .assign_call_erased => |s| {
                        const data = self.store.stmtRow(s.data);
                        try used.put(self.allocator, data.closure, {});
                        if (data.reuse_source.get()) |rs| try used.put(self.allocator, rs, {});
                        const args = self.store.getLocalSpan(data.args);
                        for (0..args.len) |i| try used.put(self.allocator, GuardedList.at(args, i), {});
                        try stack.append(self.allocator, s.next);
                    },
                    .assign_packed_erased_fn => |s| {
                        const data = self.store.stmtRow(s.data);
                        if (data.capture.get()) |cap| try used.put(self.allocator, cap, {});
                        if (data.reuse.get()) |r| try used.put(self.allocator, r, {});
                        try stack.append(self.allocator, s.next);
                    },
                    .assign_list => |s| {
                        const elems = self.store.getLocalSpan(s.elems);
                        for (0..elems.len) |i| try used.put(self.allocator, GuardedList.at(elems, i), {});
                        try stack.append(self.allocator, s.next);
                    },
                    .assign_struct => |s| {
                        const fields = self.store.getLocalSpan(s.fields);
                        for (0..fields.len) |i| try used.put(self.allocator, GuardedList.at(fields, i), {});
                        try stack.append(self.allocator, s.next);
                    },
                    .assign_tag => |s| {
                        if (s.payload) |p| try used.put(self.allocator, p, {});
                        try stack.append(self.allocator, s.next);
                    },
                    .store_struct => |s| {
                        try used.put(self.allocator, s.dest, {});
                        try pinned.put(self.allocator, s.dest, {});
                        const fields = self.store.getLocalSpan(s.fields);
                        for (0..fields.len) |i| try used.put(self.allocator, GuardedList.at(fields, i), {});
                        try stack.append(self.allocator, s.next);
                    },
                    .store_tag => |s| {
                        try used.put(self.allocator, s.dest, {});
                        try pinned.put(self.allocator, s.dest, {});
                        if (s.payload) |p| try used.put(self.allocator, p, {});
                        try stack.append(self.allocator, s.next);
                    },
                    .set_local => |s| {
                        try used.put(self.allocator, s.value, {});
                        try pinned.put(self.allocator, s.target, {});
                        try stack.append(self.allocator, s.next);
                    },
                    .init_uninitialized => |s| {
                        try pinned.put(self.allocator, s.target, {});
                        try stack.append(self.allocator, s.next);
                    },
                    .incref => |s| {
                        try used.put(self.allocator, s.value, {});
                        try stack.append(self.allocator, s.next);
                    },
                    .decref => |s| {
                        try used.put(self.allocator, s.value, {});
                        try stack.append(self.allocator, s.next);
                    },
                    .decref_if_initialized => |s| {
                        try used.put(self.allocator, s.cond, {});
                        try used.put(self.allocator, s.value, {});
                        try stack.append(self.allocator, s.next);
                    },
                    .free => |s| {
                        try used.put(self.allocator, s.value, {});
                        try stack.append(self.allocator, s.next);
                    },
                    inline .arena_enter, .arena_exit => |s| try stack.append(self.allocator, s.next),
                    .debug => |s| {
                        try used.put(self.allocator, s.message, {});
                        try stack.append(self.allocator, s.next);
                    },
                    .expect => |s| {
                        try used.put(self.allocator, s.condition, {});
                        try stack.append(self.allocator, s.next);
                    },
                    .expect_err => |s| try used.put(self.allocator, s.message, {}),
                    .ret => |s| try used.put(self.allocator, s.value, {}),
                    .crash => |s| switch (s.msg) {
                        .local => |l| try used.put(self.allocator, l, {}),
                        .literal => {},
                    },
                    .switch_stmt => |s| {
                        try used.put(self.allocator, s.cond, {});
                        const branches = self.store.getCFSwitchBranches(s.branches);
                        for (0..branches.len) |i| try stack.append(self.allocator, GuardedList.at(branches, i).body);
                        try stack.append(self.allocator, s.default_branch);
                    },
                    .switch_initialized_payload => |s| {
                        try used.put(self.allocator, s.cond, {});
                        try used.put(self.allocator, s.payload, {});
                        try pinned.put(self.allocator, s.payload, {});
                        try stack.append(self.allocator, s.uninitialized_branch);
                        try stack.append(self.allocator, s.initialized_branch);
                    },
                    .join => |s| {
                        const params = self.store.getLocalSpan(s.params);
                        for (0..params.len) |i| try pinned.put(self.allocator, GuardedList.at(params, i), {});
                        try stack.append(self.allocator, s.body);
                        try stack.append(self.allocator, s.remainder);
                    },
                    .str_match => |s| {
                        try used.put(self.allocator, s.source, {});
                        try stack.append(self.allocator, s.on_miss);
                        try stack.append(self.allocator, s.on_match);
                    },
                    .str_match_set => |s| {
                        try used.put(self.allocator, s.source, {});
                        const arms = self.store.getStrMatchArms(s.arms);
                        for (0..arms.len) |i| try stack.append(self.allocator, GuardedList.at(arms, i).on_match);
                        try stack.append(self.allocator, s.on_miss);
                    },
                    .dyn => {
                        has_opaque_ops = true;
                        break;
                    },
                    .jump, .runtime_error, .comptime_exhaustiveness_failed => {},
                }
            }

            if (has_opaque_ops) return;

            for (reachable.items) |id| {
                const stmt = self.store.getCFStmtImmediate(id);
                const candidate: ?struct { target: LIR.LocalId, next: LIR.CFStmtId } = switch (stmt.*) {
                    .assign_literal => |s| .{ .target = s.target, .next = s.next },
                    .assign_ref => |s| if (s.extra == .none and self.store.getLocal(s.op.source).dyn == null)
                        .{ .target = s.target, .next = s.next }
                    else
                        null,
                    .assign_struct => |s| .{ .target = s.target, .next = s.next },
                    .assign_tag => |s| .{ .target = s.target, .next = s.next },
                    .assign_low_level => |s| if (s.extra == .none and isPureDceLowLevel(s.op))
                        .{ .target = s.target, .next = s.next }
                    else
                        null,
                    .assign_call,
                    .assign_call_erased,
                    .assign_packed_erased_fn,
                    .assign_list,
                    .store_struct,
                    .store_tag,
                    .set_local,
                    .init_uninitialized,
                    .incref,
                    .decref,
                    .decref_if_initialized,
                    .free,
                    .arena_enter,
                    .arena_exit,
                    .debug,
                    .expect,
                    .expect_err,
                    .dyn,
                    .join,
                    .switch_stmt,
                    .switch_initialized_payload,
                    .str_match,
                    .str_match_set,
                    .jump,
                    .ret,
                    .crash,
                    .runtime_error,
                    .comptime_exhaustiveness_failed,
                    => null,
                };
                if (candidate) |c| {
                    if (!used.contains(c.target) and
                        !pinned.contains(c.target) and
                        self.store.getLocal(c.target).dyn == null)
                    {
                        try dead_edges.put(self.allocator, id, c.next);
                    }
                }
            }

            if (dead_edges.count() == 0) break;
            self.stats.dead_stmts_eliminated += @intCast(dead_edges.count());
            try rewriteAllEdges(self.store, proc_id, self.allocator, &dead_edges);
        }
    }

    /// 3-region Loop-Preheader LICM: hoist strictly-pure non-trapping loop-invariant
    /// statements (constants, pure arithmetic, `list_len`, `str_count_utf8_bytes`,
    /// and immutable field/discriminant reads of unmodified/`Shared`/`Immortal` locals)
    /// out of `.join` loops immediately before the loop header.
    fn hoistLoopInvariants(
        self: *GvnContext,
        proc_id: LIR.LirProcSpecId,
        immutable_params: []const LIR.LocalId,
    ) Allocator.Error!void {
        const body = self.store.getProcSpec(proc_id).body.get() orelse return;
        var pre_defined: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
        defer pre_defined.deinit(self.allocator);
        var visited_walk: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
        defer visited_walk.deinit(self.allocator);
        var removed_edges: collections.DenseMapUnmanaged(LIR.CFStmtId, LIR.CFStmtId) = .{};
        defer removed_edges.deinit(self.allocator);

        const proc = self.store.getProcSpecImmediate(proc_id);
        const proc_args = self.store.getLocalSpan(proc.args);
        for (0..proc_args.len) |i| try pre_defined.put(self.allocator, GuardedList.at(proc_args, i), {});

        try self.hoistWalk(body, &pre_defined, &visited_walk, &removed_edges, immutable_params);
        if (removed_edges.count() > 0) {
            try rewriteAllEdges(self.store, proc_id, self.allocator, &removed_edges);
        }
    }

    fn hoistWalk(
        self: *GvnContext,
        start: LIR.CFStmtId,
        pre_defined: *collections.DenseMapUnmanaged(LIR.LocalId, void),
        visited_walk: *collections.DenseMapUnmanaged(LIR.CFStmtId, void),
        removed_edges: *collections.DenseMapUnmanaged(LIR.CFStmtId, LIR.CFStmtId),
        immutable_params: []const LIR.LocalId,
    ) Allocator.Error!void {
        var added_here: std.ArrayList(LIR.LocalId) = .empty;
        defer {
            for (added_here.items) |loc| _ = pre_defined.remove(loc);
            added_here.deinit(self.allocator);
        }

        const recordDef = struct {
            fn add(
                alloc: Allocator,
                defs: *collections.DenseMapUnmanaged(LIR.LocalId, void),
                undo: *std.ArrayList(LIR.LocalId),
                loc: LIR.LocalId,
            ) Allocator.Error!void {
                const gop = try defs.getOrPut(alloc, loc);
                if (!gop.found_existing) try undo.append(alloc, loc);
            }
        }.add;

        var current = start;
        while (true) {
            const gop = try visited_walk.getOrPut(self.allocator, current);
            if (gop.found_existing) return;

            const stmt = self.store.getCFStmtImmediate(current).*;
            switch (stmt) {
                .join => |j| {
                    // First recursively process nested loops inside `j.remainder`,
                    // then expose initialized `j.params` as `pre_defined` while walking
                    // `j.body` so inner loops hoist invariants referencing outer join params (Z3 #31),
                    // then hoist invariants out of `j` itself (bottom-up for nested loops).
                    try self.hoistWalk(j.remainder, pre_defined, visited_walk, removed_edges, immutable_params);
                    const saved_added_len = added_here.items.len;
                    const jextra = self.store.stmtRowOrDefault(j.extra);
                    if (jextra.maybe_uninitialized_params.isEmpty()) {
                        const jparams = self.store.getLocalSpan(j.params);
                        for (0..jparams.len) |pi| {
                            try recordDef(self.allocator, pre_defined, &added_here, GuardedList.at(jparams, pi));
                        }
                    }
                    try self.hoistWalk(j.body, pre_defined, visited_walk, removed_edges, immutable_params);
                    while (added_here.items.len > saved_added_len) {
                        _ = pre_defined.remove(added_here.pop().?);
                    }
                    try self.tryHoistFromJoin(current, j, pre_defined, removed_edges, immutable_params);
                    return;
                },
                .switch_stmt => |s| {
                    const branches = self.store.getCFSwitchBranches(s.branches);
                    for (0..branches.len) |i| {
                        try self.hoistWalk(GuardedList.at(branches, i).body, pre_defined, visited_walk, removed_edges, immutable_params);
                    }
                    try self.hoistWalk(s.default_branch, pre_defined, visited_walk, removed_edges, immutable_params);
                    return;
                },
                .switch_initialized_payload => |s| {
                    try self.hoistWalk(s.initialized_branch, pre_defined, visited_walk, removed_edges, immutable_params);
                    try self.hoistWalk(s.uninitialized_branch, pre_defined, visited_walk, removed_edges, immutable_params);
                    return;
                },
                .str_match => |s| {
                    try self.hoistWalk(s.on_match, pre_defined, visited_walk, removed_edges, immutable_params);
                    try self.hoistWalk(s.on_miss, pre_defined, visited_walk, removed_edges, immutable_params);
                    return;
                },
                .str_match_set => |s| {
                    const arms = self.store.getStrMatchArms(s.arms);
                    for (0..arms.len) |i| {
                        try self.hoistWalk(GuardedList.at(arms, i).on_match, pre_defined, visited_walk, removed_edges, immutable_params);
                    }
                    try self.hoistWalk(s.on_miss, pre_defined, visited_walk, removed_edges, immutable_params);
                    return;
                },
                .assign_literal => |s| {
                    try recordDef(self.allocator, pre_defined, &added_here, s.target);
                    current = s.next;
                },
                .assign_ref => |s| {
                    try recordDef(self.allocator, pre_defined, &added_here, s.target);
                    current = s.next;
                },
                .assign_low_level => |s| {
                    try recordDef(self.allocator, pre_defined, &added_here, s.target);
                    current = s.next;
                },
                .assign_call => |s| {
                    try recordDef(self.allocator, pre_defined, &added_here, s.target);
                    current = s.next;
                },
                .assign_call_erased => |s| {
                    try recordDef(self.allocator, pre_defined, &added_here, s.target);
                    current = s.next;
                },
                .assign_packed_erased_fn => |s| {
                    try recordDef(self.allocator, pre_defined, &added_here, s.target);
                    current = s.next;
                },
                .assign_list => |s| {
                    try recordDef(self.allocator, pre_defined, &added_here, s.target);
                    current = s.next;
                },
                .assign_struct => |s| {
                    try recordDef(self.allocator, pre_defined, &added_here, s.target);
                    current = s.next;
                },
                .assign_tag => |s| {
                    try recordDef(self.allocator, pre_defined, &added_here, s.target);
                    current = s.next;
                },
                .set_local => |s| {
                    try recordDef(self.allocator, pre_defined, &added_here, s.target);
                    current = s.next;
                },
                .init_uninitialized => |s| current = s.next,
                .store_struct => |s| current = s.next,
                .store_tag => |s| current = s.next,
                .incref => |s| current = s.next,
                .decref => |s| current = s.next,
                .decref_if_initialized => |s| current = s.next,
                .free => |s| current = s.next,
                inline .arena_enter, .arena_exit => |s| current = s.next,
                .debug => |s| current = s.next,
                .expect => |s| current = s.next,
                .dyn => |s| current = s.next,
                .jump, .ret, .crash, .runtime_error, .comptime_exhaustiveness_failed, .expect_err => return,
            }
        }
    }

    fn tryHoistFromJoin(
        self: *GvnContext,
        join_stmt_id: LIR.CFStmtId,
        join_data: anytype,
        pre_defined: *const collections.DenseMapUnmanaged(LIR.LocalId, void),
        removed_edges: *collections.DenseMapUnmanaged(LIR.CFStmtId, LIR.CFStmtId),
        immutable_params: []const LIR.LocalId,
    ) Allocator.Error!void {
        // 1. Scan `join_data.body` to confirm it has a back-edge (`jump join_data.id`)
        //    and collect all locals written or mutated inside the loop.
        var body_seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
        defer body_seen.deinit(self.allocator);
        var body_stmts: std.ArrayList(LIR.CFStmtId) = .empty;
        defer body_stmts.deinit(self.allocator);
        var loop_written: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
        defer loop_written.deinit(self.allocator);
        var stack: std.ArrayList(LIR.CFStmtId) = .empty;
        defer stack.deinit(self.allocator);

        const jparams = self.store.getLocalSpan(join_data.params);
        // Any join param not already defined before `join` is written on entry;
        // a join param already in `pre_defined` (e.g. tail-recursive proc arg) is
        // invariant if neither `join_data.remainder` nor `join_data.body` writes it
        // with a different value (Z3 rule #48).
        var rem_written: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
        defer rem_written.deinit(self.allocator);
        {
            var rem_seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
            defer rem_seen.deinit(self.allocator);
            var rem_stack: std.ArrayList(LIR.CFStmtId) = .empty;
            defer rem_stack.deinit(self.allocator);
            try rem_stack.append(self.allocator, join_data.remainder);
            while (rem_stack.pop()) |rid| {
                const rgop = try rem_seen.getOrPut(self.allocator, rid);
                if (rgop.found_existing) continue;
                switch (self.store.getCFStmtImmediate(rid).*) {
                    .set_local => |s| {
                        if (s.target != s.value) try rem_written.put(self.allocator, s.target, {});
                        try rem_stack.append(self.allocator, s.next);
                    },
                    .init_uninitialized => |s| {
                        try rem_written.put(self.allocator, s.target, {});
                        try rem_stack.append(self.allocator, s.next);
                    },
                    .store_struct => |s| {
                        try rem_written.put(self.allocator, s.dest, {});
                        try rem_stack.append(self.allocator, s.next);
                    },
                    .store_tag => |s| {
                        try rem_written.put(self.allocator, s.dest, {});
                        try rem_stack.append(self.allocator, s.next);
                    },
                    .free => |s| {
                        try rem_written.put(self.allocator, s.value, {});
                        try rem_stack.append(self.allocator, s.next);
                    },
                    .assign_literal => |s| {
                        try rem_written.put(self.allocator, s.target, {});
                        try rem_stack.append(self.allocator, s.next);
                    },
                    .assign_ref => |s| {
                        try rem_written.put(self.allocator, s.target, {});
                        try rem_stack.append(self.allocator, s.next);
                    },
                    .assign_low_level => |s| {
                        try rem_written.put(self.allocator, s.target, {});
                        try rem_stack.append(self.allocator, s.next);
                    },
                    .assign_call => |s| {
                        try rem_written.put(self.allocator, s.target, {});
                        try rem_stack.append(self.allocator, s.next);
                    },
                    .assign_call_erased => |s| {
                        try rem_written.put(self.allocator, s.target, {});
                        try rem_stack.append(self.allocator, s.next);
                    },
                    .assign_packed_erased_fn => |s| {
                        try rem_written.put(self.allocator, s.target, {});
                        try rem_stack.append(self.allocator, s.next);
                    },
                    .assign_list => |s| {
                        try rem_written.put(self.allocator, s.target, {});
                        try rem_stack.append(self.allocator, s.next);
                    },
                    .assign_struct => |s| {
                        try rem_written.put(self.allocator, s.target, {});
                        try rem_stack.append(self.allocator, s.next);
                    },
                    .assign_tag => |s| {
                        try rem_written.put(self.allocator, s.target, {});
                        try rem_stack.append(self.allocator, s.next);
                    },
                    .join => |nj| {
                        const nparams = self.store.getLocalSpan(nj.params);
                        for (0..nparams.len) |i| try rem_written.put(self.allocator, GuardedList.at(nparams, i), {});
                        try rem_stack.append(self.allocator, nj.body);
                        try rem_stack.append(self.allocator, nj.remainder);
                    },
                    .switch_stmt => |s| {
                        const branches = self.store.getCFSwitchBranches(s.branches);
                        for (0..branches.len) |i| try rem_stack.append(self.allocator, GuardedList.at(branches, i).body);
                        try rem_stack.append(self.allocator, s.default_branch);
                    },
                    .switch_initialized_payload => |s| {
                        try rem_written.put(self.allocator, s.payload, {});
                        try rem_stack.append(self.allocator, s.uninitialized_branch);
                        try rem_stack.append(self.allocator, s.initialized_branch);
                    },
                    .str_match => |s| {
                        try rem_stack.append(self.allocator, s.on_miss);
                        try rem_stack.append(self.allocator, s.on_match);
                    },
                    .str_match_set => |s| {
                        const arms = self.store.getStrMatchArms(s.arms);
                        for (0..arms.len) |i| try rem_stack.append(self.allocator, GuardedList.at(arms, i).on_match);
                        try rem_stack.append(self.allocator, s.on_miss);
                    },
                    .incref => |s| try rem_stack.append(self.allocator, s.next),
                    .decref => |s| try rem_stack.append(self.allocator, s.next),
                    .decref_if_initialized => |s| try rem_stack.append(self.allocator, s.next),
                    inline .arena_enter, .arena_exit => |s| try rem_stack.append(self.allocator, s.next),
                    .debug => |s| try rem_stack.append(self.allocator, s.next),
                    .expect => |s| try rem_stack.append(self.allocator, s.next),
                    .dyn => |s| try rem_stack.append(self.allocator, s.next),
                    .jump, .ret, .crash, .runtime_error, .comptime_exhaustiveness_failed, .expect_err => {},
                }
            }
        }
        for (0..jparams.len) |i| {
            const jp = GuardedList.at(jparams, i);
            if (!pre_defined.contains(jp) or rem_written.contains(jp)) {
                try loop_written.put(self.allocator, jp, {});
            }
        }

        var has_backedge = false;
        var has_opaque_call = false;
        var has_dyn_or_suspend = false;
        try stack.append(self.allocator, join_data.body);

        while (stack.pop()) |id| {
            if (removed_edges.contains(id)) {
                try stack.append(self.allocator, removed_edges.get(id).?);
                continue;
            }
            const gop = try body_seen.getOrPut(self.allocator, id);
            if (gop.found_existing) continue;
            try body_stmts.append(self.allocator, id);

            const st = self.store.getCFStmtImmediate(id).*;
            switch (st) {
                .jump => |jp| {
                    if (jp.target == join_data.id) has_backedge = true;
                },
                .set_local => |s| {
                    if (s.target != s.value) try loop_written.put(self.allocator, s.target, {});
                    try stack.append(self.allocator, s.next);
                },
                .init_uninitialized => |s| {
                    try loop_written.put(self.allocator, s.target, {});
                    try stack.append(self.allocator, s.next);
                },
                .store_struct => |s| {
                    try loop_written.put(self.allocator, s.dest, {});
                    try stack.append(self.allocator, s.next);
                },
                .store_tag => |s| {
                    try loop_written.put(self.allocator, s.dest, {});
                    try stack.append(self.allocator, s.next);
                },
                .free => |s| {
                    try loop_written.put(self.allocator, s.value, {});
                    try stack.append(self.allocator, s.next);
                },
                .assign_call => |s| {
                    has_opaque_call = true;
                    try stack.append(self.allocator, s.next);
                },
                .assign_call_erased => |s| {
                    has_opaque_call = true;
                    try stack.append(self.allocator, s.next);
                },
                .dyn => {
                    has_dyn_or_suspend = true;
                    break;
                },
                .join => |nj| {
                    const nparams = self.store.getLocalSpan(nj.params);
                    for (0..nparams.len) |i| try loop_written.put(self.allocator, GuardedList.at(nparams, i), {});
                    try stack.append(self.allocator, nj.body);
                    try stack.append(self.allocator, nj.remainder);
                },
                .switch_stmt => |s| {
                    const branches = self.store.getCFSwitchBranches(s.branches);
                    for (0..branches.len) |i| try stack.append(self.allocator, GuardedList.at(branches, i).body);
                    try stack.append(self.allocator, s.default_branch);
                },
                .switch_initialized_payload => |s| {
                    try loop_written.put(self.allocator, s.payload, {});
                    try stack.append(self.allocator, s.uninitialized_branch);
                    try stack.append(self.allocator, s.initialized_branch);
                },
                .str_match => |s| {
                    try stack.append(self.allocator, s.on_miss);
                    try stack.append(self.allocator, s.on_match);
                },
                .str_match_set => |s| {
                    const arms = self.store.getStrMatchArms(s.arms);
                    for (0..arms.len) |i| try stack.append(self.allocator, GuardedList.at(arms, i).on_match);
                    try stack.append(self.allocator, s.on_miss);
                },
                .assign_literal => |s| try stack.append(self.allocator, s.next),
                .assign_ref => |s| try stack.append(self.allocator, s.next),
                .assign_low_level => |s| try stack.append(self.allocator, s.next),
                .assign_packed_erased_fn => |s| try stack.append(self.allocator, s.next),
                .assign_list => |s| try stack.append(self.allocator, s.next),
                .assign_struct => |s| try stack.append(self.allocator, s.next),
                .assign_tag => |s| try stack.append(self.allocator, s.next),
                .incref => |s| try stack.append(self.allocator, s.next),
                .decref => |s| try stack.append(self.allocator, s.next),
                .decref_if_initialized => |s| try stack.append(self.allocator, s.next),
                inline .arena_enter, .arena_exit => |s| try stack.append(self.allocator, s.next),
                .debug => |s| try stack.append(self.allocator, s.next),
                .expect => |s| try stack.append(self.allocator, s.next),
                .ret, .crash, .runtime_error, .comptime_exhaustiveness_failed, .expect_err => {},
            }
        }

        if (!has_backedge or has_dyn_or_suspend) return;

        // 2. Iteratively collect strictly-pure non-trapping loop-invariant statements
        //    whose operands are all defined before `join` (or already hoisted) and never written in the loop.
        var hoisted_ids: std.ArrayList(LIR.CFStmtId) = .empty;
        defer hoisted_ids.deinit(self.allocator);
        var hoisted_locals: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
        defer hoisted_locals.deinit(self.allocator);
        var imm_hoisted_locals: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
        defer imm_hoisted_locals.deinit(self.allocator);
        var hoisted_stmt_set: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
        defer hoisted_stmt_set.deinit(self.allocator);

        const isInvariantInput = struct {
            fn ok(
                loc: LIR.LocalId,
                pre: *const collections.DenseMapUnmanaged(LIR.LocalId, void),
                h_locs: *const collections.DenseMapUnmanaged(LIR.LocalId, void),
                written: *const collections.DenseMapUnmanaged(LIR.LocalId, void),
                store: *const LirStore,
            ) bool {
                if (written.contains(loc)) return false;
                if (store.getLocal(loc).dyn != null) return false;
                return pre.contains(loc) or h_locs.contains(loc);
            }
        }.ok;

        var changed = true;
        while (changed) {
            changed = false;
            for (body_stmts.items) |sid| {
                if (hoisted_stmt_set.contains(sid) or removed_edges.contains(sid)) continue;
                const st = self.store.getCFStmtImmediate(sid).*;
                const target_opt: ?LIR.LocalId = switch (st) {
                    .assign_literal => |s| blk_lit: {
                        const is_hoistable = switch (s.value) {
                            .i64_literal, .i128_literal, .dec_literal, .f64_literal, .f32_literal, .static_data => true,
                            .str_literal, .bytes_literal, .proc_ref => false,
                        };
                        break :blk_lit if (is_hoistable) s.target else null;
                    },
                    .assign_low_level => |s| blk_ll: {
                        if (s.extra != .none) break :blk_ll null;
                        const pure_op = isPureNonTrappingBinOp(s.op) or
                            s.op == .list_len or
                            s.op == .list_capacity or
                            s.op == .str_count_utf8_bytes or
                            s.op == .bool_not or
                            s.op == .dict_pseudo_seed or
                            s.op == .num_shift_left_by or
                            s.op == .num_shift_right_by or
                            s.op == .num_shift_right_zf_by or
                            s.op == .u8_to_i8_wrap or s.op == .i8_to_u8_wrap or
                            s.op == .i8_to_u16_wrap or s.op == .i8_to_u32_wrap or s.op == .i8_to_u64_wrap or
                            s.op == .i16_to_u32_wrap or s.op == .i16_to_u64_wrap or
                            s.op == .i32_to_u64_wrap or
                            s.op == .u8_to_u16 or s.op == .u8_to_u32 or s.op == .u8_to_u64 or
                            s.op == .u8_to_i16 or s.op == .u8_to_i32 or s.op == .u8_to_i64 or
                            s.op == .u16_to_u32 or s.op == .u16_to_u64 or
                            s.op == .u32_to_u64 or s.op == .u32_to_i64 or
                            s.op == .i8_to_i16 or s.op == .i8_to_i32 or s.op == .i8_to_i64 or
                            s.op == .i16_to_i32 or s.op == .i16_to_i64 or s.op == .i32_to_i64 or
                            s.op == .u64_to_u32_wrap or s.op == .u64_to_u16_wrap or s.op == .u64_to_u8_wrap;
                        if (!pure_op) break :blk_ll null;
                        const args = self.store.getLocalSpan(s.args);
                        for (0..args.len) |i| {
                            const a = GuardedList.at(args, i);
                            if (!isInvariantInput(a, pre_defined, &hoisted_locals, &loop_written, self.store)) {
                                break :blk_ll null;
                            }
                        }
                        break :blk_ll s.target;
                    },
                    .assign_ref => |s| blk_ref: {
                        if (s.extra != .none) break :blk_ref null;
                        // Only hoist `tag_payload_struct` when the explicit layout proves
                        // the source is a single-variant tag union (always variant 0).
                        // Hoisting variant-0 payload extraction on a multi-variant tag union
                        // out of its guarding `switch_stmt` reads the wrong variant's bytes
                        // as the variant-0 type and causes ARC to emit unconditional RC ops
                        // on non-pointer payloads.
                        const is_single_variant_payload = blk_sv: {
                            if (s.op.kind != .tag_payload_struct or s.op.variant_index != 0) break :blk_sv false;
                            const src_layout = self.layouts.getLayout(self.store.getLocal(s.op.source).layout_idx);
                            if (src_layout.tag != .tag_union) break :blk_sv false;
                            const tu_data = self.layouts.getTagUnionData(src_layout.getTagUnion().idx);
                            break :blk_sv self.layouts.getTagUnionVariants(tu_data).len == 1;
                        };
                        if (s.op.kind != .field and s.op.kind != .discriminant and !is_single_variant_payload) break :blk_ref null;
                        if (!isInvariantInput(s.op.source, pre_defined, &hoisted_locals, &loop_written, self.store)) {
                            break :blk_ref null;
                        }
                        var is_imm_src = imm_hoisted_locals.contains(s.op.source);
                        if (!is_imm_src) {
                            for (immutable_params) |p| {
                                if (p == s.op.source) {
                                    is_imm_src = true;
                                    break;
                                }
                            }
                        }
                        if (has_opaque_call and !is_imm_src) break :blk_ref null;
                        if (is_imm_src) try imm_hoisted_locals.put(self.allocator, s.target, {});
                        break :blk_ref s.target;
                    },
                    .assign_call,
                    .assign_call_erased,
                    .assign_packed_erased_fn,
                    .assign_list,
                    .assign_struct,
                    .assign_tag,
                    .store_struct,
                    .store_tag,
                    .set_local,
                    .init_uninitialized,
                    .incref,
                    .decref,
                    .decref_if_initialized,
                    .free,
                    .arena_enter,
                    .arena_exit,
                    .debug,
                    .expect,
                    .expect_err,
                    .dyn,
                    .join,
                    .switch_stmt,
                    .switch_initialized_payload,
                    .str_match,
                    .str_match_set,
                    .jump,
                    .ret,
                    .crash,
                    .runtime_error,
                    .comptime_exhaustiveness_failed,
                    => null,
                };
                if (target_opt) |target| {
                    if (!self.isMutableLocal(target) and
                        !loop_written.contains(target) and
                        !pre_defined.contains(target) and
                        self.store.getLocal(target).dyn == null)
                    {
                        try hoisted_ids.append(self.allocator, sid);
                        try hoisted_locals.put(self.allocator, target, {});
                        try hoisted_stmt_set.put(self.allocator, sid, {});
                        changed = true;
                    }
                }
            }
        }

        if (hoisted_ids.items.len == 0) return;

        // 3. Splice the hoisted statements in-place right before the `.join` by moving
        //    the `.join` to a fresh CFStmtId and placing the preheader chain at `join_stmt_id`.
        const orig_join = self.store.getCFStmtImmediate(join_stmt_id).*;
        const join_origin = self.store.stmtOrigin(join_stmt_id);
        const moved_join_id = try self.store.addCFStmt(orig_join, join_origin);

        var next_in_preheader: LIR.CFStmtId = moved_join_id;
        var idx: usize = hoisted_ids.items.len;
        while (idx > 0) {
            idx -= 1;
            const sid = hoisted_ids.items[idx];
            var cloned = self.store.getCFStmtImmediate(sid).*;
            const old_next: LIR.CFStmtId = switch (cloned) {
                .assign_literal => |*s| blk_n: {
                    const n = s.next;
                    s.next = next_in_preheader;
                    break :blk_n n;
                },
                .assign_low_level => |*s| blk_n: {
                    const n = s.next;
                    s.next = next_in_preheader;
                    break :blk_n n;
                },
                .assign_ref => |*s| blk_n: {
                    const n = s.next;
                    s.next = next_in_preheader;
                    break :blk_n n;
                },
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_list,
                .assign_struct,
                .assign_tag,
                .store_struct,
                .store_tag,
                .set_local,
                .init_uninitialized,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .debug,
                .expect,
                .expect_err,
                .dyn,
                .join,
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .jump,
                .ret,
                .crash,
                .arena_enter,
                .arena_exit,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                => unreachable, // only assign_literal/assign_low_level/assign_ref are added to hoisted_ids
            };
            try removed_edges.put(self.allocator, sid, old_next);
            if (idx == 0) {
                self.store.getCFStmtPtr(join_stmt_id).* = cloned;
            } else {
                next_in_preheader = try self.store.addCFStmt(cloned, self.store.stmtOrigin(sid));
            }
        }
        self.stats.licm_hoisted += @intCast(hoisted_ids.items.len);
    }
};

/// Run Pure-Alias GVN, SROA projection folding, constant-switch folding,
/// Fast, allocation-free-of-CFStmts in-place integer constant folding over all
/// procedures in `store`. Because no new statements or locals are created, this
/// preserves `store`'s body chunks and can run immediately before the parallel
/// `RangeProve` pass so folded shift counts (e.g. `(32 - 15).to_u8_wrap() -> 17`)
/// unlock bounds-check elimination on the single `RangeProve` pass with zero
/// extra pass overhead.
pub fn foldConstantsInPlace(store: *LirStore, allocator: Allocator) Allocator.Error!u32 {
    var folded_total: u32 = 0;
    var def_count: collections.DenseMapUnmanaged(LIR.LocalId, u32) = .{};
    defer def_count.deinit(allocator);
    var const_vals: collections.DenseMapUnmanaged(LIR.LocalId, i64) = .{};
    defer const_vals.deinit(allocator);
    var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
    defer seen.deinit(allocator);
    var stack: std.ArrayList(LIR.CFStmtId) = .empty;
    defer stack.deinit(allocator);
    var order: std.ArrayList(LIR.CFStmtId) = .empty;
    defer order.deinit(allocator);

    const pushIfNew = struct {
        fn go(
            s: *collections.DenseMapUnmanaged(LIR.CFStmtId, void),
            stk: *std.ArrayList(LIR.CFStmtId),
            alloc: Allocator,
            sid: LIR.CFStmtId,
        ) Allocator.Error!void {
            if (!s.contains(sid)) {
                try s.put(alloc, sid, {});
                try stk.append(alloc, sid);
            }
        }
    }.go;

    const bumpDef = struct {
        fn go(dc: *collections.DenseMapUnmanaged(LIR.LocalId, u32), alloc: Allocator, loc: LIR.LocalId) Allocator.Error!void {
            const gop = try dc.getOrPut(alloc, loc);
            gop.value_ptr.* = if (gop.found_existing) gop.value_ptr.* +| 1 else 1;
        }
    }.go;

    for (0..store.procSpecCount()) |proc_idx| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@as(u32, @intCast(proc_idx)));
        const proc = store.getProcSpec(proc_id);
        const body = proc.body.get() orelse continue;

        def_count.clearRetainingCapacity();
        const_vals.clearRetainingCapacity();
        seen.clearRetainingCapacity();
        stack.clearRetainingCapacity();
        order.clearRetainingCapacity();

        const pargs = store.getLocalSpan(proc.args);
        for (0..pargs.len) |pi| try bumpDef(&def_count, allocator, GuardedList.at(pargs, pi));

        try pushIfNew(&seen, &stack, allocator, body);
        while (stack.pop()) |sid| {
            try order.append(allocator, sid);
            const st = store.getCFStmtImmediate(sid).*;
            switch (st) {
                .assign_literal => |s| {
                    try bumpDef(&def_count, allocator, s.target);
                    try pushIfNew(&seen, &stack, allocator, s.next);
                },
                .assign_ref => |s| {
                    try bumpDef(&def_count, allocator, s.target);
                    try pushIfNew(&seen, &stack, allocator, s.next);
                },
                .assign_low_level => |s| {
                    try bumpDef(&def_count, allocator, s.target);
                    try pushIfNew(&seen, &stack, allocator, s.next);
                },
                .assign_call => |s| {
                    try bumpDef(&def_count, allocator, s.target);
                    try pushIfNew(&seen, &stack, allocator, s.next);
                },
                .assign_call_erased => |s| {
                    try bumpDef(&def_count, allocator, s.target);
                    try pushIfNew(&seen, &stack, allocator, s.next);
                },
                .assign_packed_erased_fn => |s| {
                    try bumpDef(&def_count, allocator, s.target);
                    try pushIfNew(&seen, &stack, allocator, s.next);
                },
                .assign_list => |s| {
                    try bumpDef(&def_count, allocator, s.target);
                    try pushIfNew(&seen, &stack, allocator, s.next);
                },
                .assign_struct => |s| {
                    try bumpDef(&def_count, allocator, s.target);
                    try pushIfNew(&seen, &stack, allocator, s.next);
                },
                .assign_tag => |s| {
                    try bumpDef(&def_count, allocator, s.target);
                    try pushIfNew(&seen, &stack, allocator, s.next);
                },
                .set_local => |s| {
                    try bumpDef(&def_count, allocator, s.target);
                    try bumpDef(&def_count, allocator, s.target);
                    try pushIfNew(&seen, &stack, allocator, s.next);
                },
                .init_uninitialized => |s| {
                    try bumpDef(&def_count, allocator, s.target);
                    try bumpDef(&def_count, allocator, s.target);
                    try pushIfNew(&seen, &stack, allocator, s.next);
                },
                .store_struct => |s| {
                    try bumpDef(&def_count, allocator, s.dest);
                    try bumpDef(&def_count, allocator, s.dest);
                    try pushIfNew(&seen, &stack, allocator, s.next);
                },
                .store_tag => |s| {
                    try bumpDef(&def_count, allocator, s.dest);
                    try bumpDef(&def_count, allocator, s.dest);
                    try pushIfNew(&seen, &stack, allocator, s.next);
                },
                .dyn => |s| {
                    if (s.target) |t| {
                        try bumpDef(&def_count, allocator, t);
                        try bumpDef(&def_count, allocator, t);
                    }
                    try pushIfNew(&seen, &stack, allocator, s.next);
                },
                .switch_stmt => |s| {
                    const brs = store.getCFSwitchBranches(s.branches);
                    try pushIfNew(&seen, &stack, allocator, s.default_branch);
                    var bi: usize = brs.len;
                    while (bi > 0) {
                        bi -= 1;
                        try pushIfNew(&seen, &stack, allocator, GuardedList.at(brs, bi).body);
                    }
                },
                .switch_initialized_payload => |s| {
                    try bumpDef(&def_count, allocator, s.payload);
                    try pushIfNew(&seen, &stack, allocator, s.uninitialized_branch);
                    try pushIfNew(&seen, &stack, allocator, s.initialized_branch);
                },
                .join => |j| {
                    const jparams = store.getLocalSpan(j.params);
                    for (0..jparams.len) |ji| {
                        try bumpDef(&def_count, allocator, GuardedList.at(jparams, ji));
                        try bumpDef(&def_count, allocator, GuardedList.at(jparams, ji));
                    }
                    try pushIfNew(&seen, &stack, allocator, j.body);
                    try pushIfNew(&seen, &stack, allocator, j.remainder);
                },
                .str_match => |s| {
                    try pushIfNew(&seen, &stack, allocator, s.on_miss);
                    try pushIfNew(&seen, &stack, allocator, s.on_match);
                },
                .str_match_set => |s| {
                    const arms = store.getStrMatchArms(s.arms);
                    try pushIfNew(&seen, &stack, allocator, s.on_miss);
                    for (0..arms.len) |ai| try pushIfNew(&seen, &stack, allocator, GuardedList.at(arms, ai).on_match);
                },
                .incref => |s| try pushIfNew(&seen, &stack, allocator, s.next),
                .decref => |s| try pushIfNew(&seen, &stack, allocator, s.next),
                .decref_if_initialized => |s| try pushIfNew(&seen, &stack, allocator, s.next),
                .free => |s| try pushIfNew(&seen, &stack, allocator, s.next),
                inline .arena_enter, .arena_exit => |s| try pushIfNew(&seen, &stack, allocator, s.next),
                .debug => |s| try pushIfNew(&seen, &stack, allocator, s.next),
                .expect => |s| try pushIfNew(&seen, &stack, allocator, s.next),
                .jump, .ret, .crash, .runtime_error, .comptime_exhaustiveness_failed, .expect_err => {},
            }
        }

        // Fixed-point over single-def immutable integer literals, local aliases, and pure/non-overflowing ops.
        var round: usize = 0;
        var changed = true;
        while (changed and round < 6) : (round += 1) {
            changed = false;
            for (order.items) |sid| {
                const st_ptr = store.getCFStmtPtr(sid);
                switch (st_ptr.*) {
                    .assign_literal => |s| {
                        if ((def_count.get(s.target) orelse 0) != 1 or const_vals.contains(s.target)) continue;
                        if (store.getLocal(s.target).dyn != null) continue;
                        const tl = store.getLocal(s.target).layout_idx;
                        const is_small = tl == .u8 or tl == .i8 or tl == .u16 or tl == .i16 or
                            tl == .u32 or tl == .i32 or tl == .u64 or tl == .i64 or tl == .bool;
                        if (!is_small) continue;
                        const v_opt: ?i64 = switch (s.value) {
                            .i64_literal => |lit| lit.value,
                            .i128_literal => |lid| blk_i128: {
                                const iv = store.stmtRow(lid).value;
                                break :blk_i128 if (iv >= std.math.minInt(i64) and iv <= std.math.maxInt(i64)) @intCast(iv) else null;
                            },
                            .f64_literal, .f32_literal, .dec_literal, .str_literal, .static_data, .bytes_literal, .proc_ref => null,
                        };
                        if (v_opt) |v| {
                            try const_vals.put(allocator, s.target, v);
                            changed = true;
                        }
                    },
                    .assign_ref => |s| {
                        if (s.op.kind != .local or s.extra != .none) continue;
                        if ((def_count.get(s.target) orelse 0) != 1 or const_vals.contains(s.target)) continue;
                        if (store.getLocal(s.target).dyn != null) continue;
                        if (const_vals.get(s.op.source)) |v| {
                            try const_vals.put(allocator, s.target, v);
                            changed = true;
                        }
                    },
                    .assign_low_level => |s| {
                        if ((def_count.get(s.target) orelse 0) != 1 or const_vals.contains(s.target)) continue;
                        if (store.getLocal(s.target).dyn != null) continue;
                        if (store.stmtRowOrDefault(s.extra).dyn_elem_desc) continue;
                        const tl = store.getLocal(s.target).layout_idx;
                        const args = store.getLocalSpan(s.args);
                        const folded_opt: ?i64 = if (args.len == 1) blk1: {
                            const a0 = GuardedList.at(args, 0);
                            const v0 = const_vals.get(a0) orelse break :blk1 null;
                            break :blk1 evalConstIntCast(s.op, tl, v0);
                        } else if (args.len == 2) blk2: {
                            const a0 = GuardedList.at(args, 0);
                            const a1 = GuardedList.at(args, 1);
                            const v0 = const_vals.get(a0) orelse break :blk2 null;
                            const v1 = const_vals.get(a1) orelse break :blk2 null;
                            break :blk2 evalConstIntBinOp(s.op, tl, v0, v1);
                        } else null;
                        if (folded_opt) |fv| {
                            const next = s.next;
                            const target = s.target;
                            st_ptr.* = .{ .assign_literal = .{
                                .target = target,
                                .value = .{ .i64_literal = .{ .value = fv, .layout_idx = tl } },
                                .next = next,
                            } };
                            try const_vals.put(allocator, target, fv);
                            folded_total += 1;
                            changed = true;
                        }
                    },
                    .assign_call,
                    .assign_call_erased,
                    .assign_packed_erased_fn,
                    .assign_list,
                    .assign_struct,
                    .assign_tag,
                    .set_local,
                    .init_uninitialized,
                    .store_struct,
                    .store_tag,
                    .incref,
                    .decref,
                    .decref_if_initialized,
                    .free,
                    .debug,
                    .expect,
                    .expect_err,
                    .dyn,
                    .join,
                    .switch_stmt,
                    .switch_initialized_payload,
                    .str_match,
                    .arena_enter,
                    .arena_exit,
                    .str_match_set,
                    .jump,
                    .ret,
                    .crash,
                    .runtime_error,
                    .comptime_exhaustiveness_failed,
                    => {},
                }
            }
        }
    }
    return folded_total;
}

/// Run `PureGvnLicm` over every procedure in `store`, reusing a single `GvnContext`
/// (zero per-procedure heap alloc/free churn across all procedures and post-LICM passes).
pub fn runAllProcs(store: *LirStore, layouts: *const layout_mod.Store, allocator: Allocator) Allocator.Error!void {
    return runAllProcsParallel(store, layouts, allocator, null);
}

/// Run `PureGvnLicm` over every procedure in `store`, sharding chunked procedures
/// across `executor` in LPT order and committing in deterministic procedure-ID
/// order so serial (`executor == null`) and parallel builds produce identical LIR.
pub fn runAllProcsParallel(
    store: *LirStore,
    layouts: *const layout_mod.Store,
    allocator: Allocator,
    executor: ?TaskExecutor.Executor,
) Allocator.Error!void {
    const count = store.procSpecCount();
    if (count == 0) return;

    const TaskCtx = struct {
        source: *const LirStore,
        layouts: *const layout_mod.Store,
        proc: LIR.LirProcSpecId,
        shard: ?LirStore = null,
        changed: bool = false,

        fn runOnLane(self: *@This(), worker: TaskExecutor.Worker) Allocator.Error!void {
            var shard = try self.source.cloneForProcRewrite(worker.allocator, self.proc);
            errdefer shard.deinit();
            var ctx = GvnContext{
                .allocator = worker.scratch,
                .store = &shard,
                .layouts = self.layouts,
            };
            defer ctx.deinit();
            _ = try runProcWithContext(&ctx, self.proc, &.{});
            self.changed = shard.procRewriteChanged();
            self.shard = shard;
        }
    };

    var contexts = std.ArrayList(TaskCtx).empty;
    defer {
        for (contexts.items) |*c| if (c.shard) |*s| s.deinit();
        contexts.deinit(allocator);
    }
    var unchunked = std.ArrayList(LIR.LirProcSpecId).empty;
    defer unchunked.deinit(allocator);

    for (0..count) |proc_idx| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@as(u32, @intCast(proc_idx)));
        if (store.getProcSpecImmediate(proc_id).body.get() == null) continue;
        if (store.procBodyChunks(proc_id).len > 0) {
            try contexts.append(allocator, .{ .source = store, .layouts = layouts, .proc = proc_id });
        } else {
            try unchunked.append(allocator, proc_id);
        }
    }

    if (contexts.items.len > 0) {
        const order = try allocator.alloc(usize, contexts.items.len);
        defer allocator.free(order);
        for (order, 0..) |*slot, i| slot.* = i;
        const SortCtx = struct {
            source: *const LirStore,
            ctxs: []const TaskCtx,
            fn lessThan(sc: @This(), a: usize, b: usize) bool {
                const wa = sc.source.getProcSpecImmediate(sc.ctxs[a].proc).frame_locals.len;
                const wb = sc.source.getProcSpecImmediate(sc.ctxs[b].proc).frame_locals.len;
                if (wa != wb) return wa > wb;
                return a < b;
            }
        };
        std.mem.sortUnstable(usize, order, SortCtx{ .source = store, .ctxs = contexts.items }, SortCtx.lessThan);

        const Batch = struct {
            pub const Error = Allocator.Error;
            source: *const LirStore,
            ctxs: []TaskCtx,
            order: []const usize,

            pub fn weight(self: *const @This(), index: usize) u64 {
                return 1 + @as(u64, self.source.getProcSpecImmediate(self.ctxs[self.order[index]].proc).frame_locals.len);
            }
            pub fn runItem(self: *@This(), index: usize, worker: TaskExecutor.Worker) Error!void {
                try self.ctxs[self.order[index]].runOnLane(worker);
            }
            pub fn commitItem(_: *@This(), _: usize) Error!void {}
        };

        var batch = Batch{ .source = store, .ctxs = contexts.items, .order = order };
        var seq_lane = TaskExecutor.LaneState.init(allocator);
        defer seq_lane.deinit();
        try TaskExecutor.runOrdered(Batch, allocator, &batch, contexts.items.len, executor, &seq_lane, .{
            .min_chunk_weight = 64,
        });

        for (contexts.items) |*c| {
            var shard = &(c.shard orelse continue);
            defer {
                shard.deinit();
                c.shard = null;
            }
            if (c.changed) {
                store.commitProcRewriteWithJoinRelocation(shard, null) catch |err| switch (err) {
                    error.OutOfMemory => return error.OutOfMemory,
                    error.InvalidBodyPrefix => base.invariant("{s}", .{"PureGvnLicm rewrite lost its frozen prefix"}),
                    error.UnsupportedShardMetadata => base.invariant("{s}", .{"PureGvnLicm rewrite emitted unprepared metadata"}),
                };
            }
        }
    }

    if (unchunked.items.len > 0) {
        var ctx = GvnContext{
            .allocator = allocator,
            .store = store,
            .layouts = layouts,
        };
        defer ctx.deinit();
        for (unchunked.items) |proc_id| {
            _ = try runProcWithContext(&ctx, proc_id, &.{});
        }
    }
}

/// dead pure-statement elimination, and 3-region Loop-Preheader LICM over one procedure in `store`.
/// `immutable_params` lists procedure parameters proven `Shared` or `Immortal`
/// (never mutated in place), whose field reads stay valid across unique stores.
pub fn runProc(
    store: *LirStore,
    layouts: *const layout_mod.Store,
    proc_id: LIR.LirProcSpecId,
    allocator: Allocator,
    immutable_params: []const LIR.LocalId,
) Allocator.Error!Stats {
    var ctx = GvnContext{
        .allocator = allocator,
        .store = store,
        .layouts = layouts,
    };
    defer ctx.deinit();
    return runProcWithContext(&ctx, proc_id, immutable_params);
}

fn runProcWithContext(
    ctx: *GvnContext,
    proc_id: LIR.LirProcSpecId,
    immutable_params: []const LIR.LocalId,
) Allocator.Error!Stats {
    const store = ctx.store;
    const allocator = ctx.allocator;
    const body = store.getProcSpec(proc_id).body.get() orelse return .{};
    ctx.resetForProc(false);
    try ctx.prescan(body);
    try ctx.walk(body, immutable_params);
    try GvnContext.rewriteAllEdges(store, proc_id, allocator, &ctx.folded_switches);
    try ctx.eliminateDeadPureStmts(proc_id);
    try ctx.hoistLoopInvariants(proc_id, immutable_params);
    // Z3 rule #163: run a second GVN + dead-pure-stmt pass when LICM hoisted statements
    // out of disjoint loop branches into the straight-line loop preheader (e.g. collapsing
    // 12 duplicate `list_len(code)` reads hoisted from separate switch arms into 1 local),
    // reusing `ctx` in place with zero extra allocations.
    if (ctx.stats.licm_hoisted > 0) {
        if (store.getProcSpec(proc_id).body.get()) |updated_body| {
            ctx.resetForProc(true);
            try ctx.prescan(updated_body);
            try ctx.walk(updated_body, immutable_params);
            try GvnContext.rewriteAllEdges(store, proc_id, allocator, &ctx.folded_switches);
            try ctx.eliminateDeadPureStmts(proc_id);
        }
    }
    try partitionRangeGuardedSwitchChains(store, proc_id, allocator);
    if (ctx.new_locals.items.len > 0) {
        const proc = store.getProcSpecImmediate(proc_id);
        const old = store.getLocalSpan(proc.frame_locals);
        var merged = try std.ArrayList(LIR.LocalId).initCapacity(allocator, old.len + ctx.new_locals.items.len);
        defer merged.deinit(allocator);
        for (0..old.len) |i| merged.appendAssumeCapacity(GuardedList.at(old, i));
        merged.appendSliceAssumeCapacity(ctx.new_locals.items);
        const lessThan = struct {
            fn f(_: void, a: LIR.LocalId, b: LIR.LocalId) bool {
                return @backingInt(a) < @backingInt(b);
            }
        }.f;
        std.mem.sort(LIR.LocalId, merged.items, {}, lessThan);
        var unique_len: usize = 0;
        for (merged.items) |loc| {
            if (unique_len == 0 or merged.items[unique_len - 1] != loc) {
                merged.items[unique_len] = loc;
                unique_len += 1;
            }
        }
        const frame_locals = try store.addLocalSpan(merged.items[0..unique_len]);
        store.getProcSpecPtr(proc_id).frame_locals = frame_locals;
    }
    return ctx.stats;
}

/// Z3-proven (`verify_lir.py` #32) unsigned range-guarded switch-chain partitioning.
///
/// Recognizes a straight-line chain of `>= 2` single-use equality tests
/// `num_is_eq(x, c_i) -> switch (1: B_i, default: next)` on the same unsigned integer
/// local `x` (`u8`/`u16`/`u32`/`u64`) terminated by `num_is_lt(x, B) -> switch (1: B_lt, default: B_def)`,
/// where at least 2 constants satisfy `c_i < B`.
///
/// Hoists the `x < B` test to the top of the chain (`switch cond_lt { 0: ge_chain, default: lt_chain }`),
/// partitioning the equality checks into `c_i >= B` (in original order, with `0`-fallthrough into `B_def`)
/// and `c_i < B` (in original order, ending at `B_lt`). Zero branch cloning; pure pointer relinking.
fn partitionRangeGuardedSwitchChains(
    store: *LirStore,
    proc_id: LIR.LirProcSpecId,
    allocator: Allocator,
) Allocator.Error!void {
    const body = store.getProcSpec(proc_id).body.get() orelse return;

    var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
    defer seen.deinit(allocator);
    var stack: std.ArrayList(LIR.CFStmtId) = .empty;
    defer stack.deinit(allocator);
    var all_stmts: std.ArrayList(LIR.CFStmtId) = .empty;
    defer all_stmts.deinit(allocator);

    var in_degree: collections.DenseMapUnmanaged(LIR.CFStmtId, u32) = .{};
    defer in_degree.deinit(allocator);
    var def_count: collections.DenseMapUnmanaged(LIR.LocalId, u32) = .{};
    defer def_count.deinit(allocator);
    var mutated: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
    defer mutated.deinit(allocator);
    var use_count: collections.DenseMapUnmanaged(LIR.LocalId, u32) = .{};
    defer use_count.deinit(allocator);
    var const_u64: collections.DenseMapUnmanaged(LIR.LocalId, u64) = .{};
    defer const_u64.deinit(allocator);

    const bumpStmt = struct {
        fn go(m: *collections.DenseMapUnmanaged(LIR.CFStmtId, u32), alloc: Allocator, sid: LIR.CFStmtId) Allocator.Error!void {
            const gop = try m.getOrPut(alloc, sid);
            gop.value_ptr.* = if (gop.found_existing) gop.value_ptr.* +| 1 else 1;
        }
    }.go;
    const bumpLocal = struct {
        fn go(m: *collections.DenseMapUnmanaged(LIR.LocalId, u32), alloc: Allocator, lid: LIR.LocalId) Allocator.Error!void {
            const gop = try m.getOrPut(alloc, lid);
            gop.value_ptr.* = if (gop.found_existing) gop.value_ptr.* +| 1 else 1;
        }
    }.go;

    {
        const pargs = store.getLocalSpan(store.getProcSpec(proc_id).args);
        for (0..pargs.len) |i| try mutated.put(allocator, GuardedList.at(pargs, i), {});
    }

    try bumpStmt(&in_degree, allocator, body);
    try stack.append(allocator, body);
    while (stack.pop()) |sid| {
        const gop = try seen.getOrPut(allocator, sid);
        if (gop.found_existing) continue;
        try all_stmts.append(allocator, sid);
        const st = store.getCFStmtImmediate(sid).*;
        switch (st) {
            .assign_literal => |s| {
                try bumpLocal(&def_count, allocator, s.target);
                switch (s.value) {
                    .i64_literal => |lit| {
                        if (lit.value >= 0) try const_u64.put(allocator, s.target, @intCast(lit.value));
                    },
                    .i128_literal => |lit_id| {
                        const lit = store.stmtRow(lit_id);
                        if (lit.value >= 0 and lit.value <= std.math.maxInt(u64)) {
                            try const_u64.put(allocator, s.target, @intCast(lit.value));
                        }
                    },
                    .f64_literal, .f32_literal, .dec_literal, .str_literal, .static_data, .bytes_literal, .proc_ref => {},
                }
                try bumpStmt(&in_degree, allocator, s.next);
            },
            .assign_ref => |s| {
                try bumpLocal(&def_count, allocator, s.target);
                try bumpLocal(&use_count, allocator, s.op.source);
                try bumpStmt(&in_degree, allocator, s.next);
            },
            .assign_low_level => |s| {
                try bumpLocal(&def_count, allocator, s.target);
                const args = store.getLocalSpan(s.args);
                for (0..args.len) |i| try bumpLocal(&use_count, allocator, GuardedList.at(args, i));
                try bumpStmt(&in_degree, allocator, s.next);
            },
            .assign_call => |s| {
                try bumpLocal(&def_count, allocator, s.target);
                const args = store.getLocalSpan(s.args);
                for (0..args.len) |i| try bumpLocal(&use_count, allocator, GuardedList.at(args, i));
                try bumpStmt(&in_degree, allocator, s.next);
            },
            .assign_call_erased => |s| {
                try bumpLocal(&def_count, allocator, s.target);
                const data = store.stmtRow(s.data);
                try bumpLocal(&use_count, allocator, data.closure);
                if (data.reuse_source.get()) |rs| try bumpLocal(&use_count, allocator, rs);
                const args = store.getLocalSpan(data.args);
                for (0..args.len) |i| try bumpLocal(&use_count, allocator, GuardedList.at(args, i));
                try bumpStmt(&in_degree, allocator, s.next);
            },
            .assign_packed_erased_fn => |s| {
                try bumpLocal(&def_count, allocator, s.target);
                const data = store.stmtRow(s.data);
                if (data.capture.get()) |c| try bumpLocal(&use_count, allocator, c);
                if (data.reuse.get()) |r| try bumpLocal(&use_count, allocator, r);
                try bumpStmt(&in_degree, allocator, s.next);
            },
            .assign_list => |s| {
                try bumpLocal(&def_count, allocator, s.target);
                const elems = store.getLocalSpan(s.elems);
                for (0..elems.len) |i| try bumpLocal(&use_count, allocator, GuardedList.at(elems, i));
                try bumpStmt(&in_degree, allocator, s.next);
            },
            .assign_struct => |s| {
                try bumpLocal(&def_count, allocator, s.target);
                const fields = store.getLocalSpan(s.fields);
                for (0..fields.len) |i| try bumpLocal(&use_count, allocator, GuardedList.at(fields, i));
                try bumpStmt(&in_degree, allocator, s.next);
            },
            .assign_tag => |s| {
                try bumpLocal(&def_count, allocator, s.target);
                if (s.payload) |p| try bumpLocal(&use_count, allocator, p);
                try bumpStmt(&in_degree, allocator, s.next);
            },
            .store_struct => |s| {
                try bumpLocal(&def_count, allocator, s.dest);
                try bumpLocal(&use_count, allocator, s.dest);
                const fields = store.getLocalSpan(s.fields);
                for (0..fields.len) |i| try bumpLocal(&use_count, allocator, GuardedList.at(fields, i));
                try bumpStmt(&in_degree, allocator, s.next);
            },
            .store_tag => |s| {
                try bumpLocal(&def_count, allocator, s.dest);
                try bumpLocal(&use_count, allocator, s.dest);
                if (s.payload) |p| try bumpLocal(&use_count, allocator, p);
                try bumpStmt(&in_degree, allocator, s.next);
            },
            .set_local => |s| {
                try mutated.put(allocator, s.target, {});
                try bumpLocal(&use_count, allocator, s.value);
                try bumpStmt(&in_degree, allocator, s.next);
            },
            .init_uninitialized => |s| {
                try mutated.put(allocator, s.target, {});
                try bumpStmt(&in_degree, allocator, s.next);
            },
            .incref => |s| {
                try bumpLocal(&use_count, allocator, s.value);
                try bumpStmt(&in_degree, allocator, s.next);
            },
            .decref => |s| {
                try bumpLocal(&use_count, allocator, s.value);
                try bumpStmt(&in_degree, allocator, s.next);
            },
            .decref_if_initialized => |s| {
                try bumpLocal(&use_count, allocator, s.cond);
                try bumpLocal(&use_count, allocator, s.value);
                try bumpStmt(&in_degree, allocator, s.next);
            },
            .free => |s| {
                try bumpLocal(&use_count, allocator, s.value);
                try bumpStmt(&in_degree, allocator, s.next);
            },
            inline .arena_enter, .arena_exit => |s| try bumpStmt(&in_degree, allocator, s.next),
            .debug => |s| {
                try bumpLocal(&use_count, allocator, s.message);
                try bumpStmt(&in_degree, allocator, s.next);
            },
            .expect => |s| {
                try bumpLocal(&use_count, allocator, s.condition);
                try bumpStmt(&in_degree, allocator, s.next);
            },
            .expect_err => |s| {
                try bumpLocal(&use_count, allocator, s.message);
            },
            .dyn => |s| {
                if (s.target) |t| try mutated.put(allocator, t, {});
                try bumpStmt(&in_degree, allocator, s.next);
            },
            .join => |j| {
                const jparams = store.getLocalSpan(j.params);
                for (0..jparams.len) |i| try mutated.put(allocator, GuardedList.at(jparams, i), {});
                try bumpStmt(&in_degree, allocator, j.remainder);
                try bumpStmt(&in_degree, allocator, j.body);
                try bumpStmt(&in_degree, allocator, j.body);
            },
            .switch_stmt => |sw| {
                try bumpLocal(&use_count, allocator, sw.cond);
                const brs = store.getCFSwitchBranches(sw.branches);
                for (0..brs.len) |i| try bumpStmt(&in_degree, allocator, GuardedList.at(brs, i).body);
                try bumpStmt(&in_degree, allocator, sw.default_branch);
            },
            .switch_initialized_payload => |sw| {
                try bumpLocal(&use_count, allocator, sw.cond);
                try mutated.put(allocator, sw.payload, {});
                try bumpStmt(&in_degree, allocator, sw.initialized_branch);
                try bumpStmt(&in_degree, allocator, sw.uninitialized_branch);
            },
            .str_match => |sm| {
                try bumpLocal(&use_count, allocator, sm.source);
                try bumpStmt(&in_degree, allocator, sm.on_match);
                try bumpStmt(&in_degree, allocator, sm.on_miss);
            },
            .str_match_set => |sm| {
                try bumpLocal(&use_count, allocator, sm.source);
                const arms = store.getStrMatchArms(sm.arms);
                for (0..arms.len) |i| try bumpStmt(&in_degree, allocator, GuardedList.at(arms, i).on_match);
                try bumpStmt(&in_degree, allocator, sm.on_miss);
            },
            .ret => |r| try bumpLocal(&use_count, allocator, r.value),
            .crash => |c| switch (c.msg) {
                .local => |l| try bumpLocal(&use_count, allocator, l),
                .literal => {},
            },
            .jump, .runtime_error, .comptime_exhaustiveness_failed => {},
        }
        try body_clone.appendSuccessors(store, &stack, sid, allocator);
    }

    const EqLink = struct {
        cmp_sid: LIR.CFStmtId,
        sw_sid: LIR.CFStmtId,
        const_val: u64,
        match_body: LIR.CFStmtId,
    };
    var consumed: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
    defer consumed.deinit(allocator);
    var links: std.ArrayList(EqLink) = .empty;
    defer links.deinit(allocator);
    var lt_links: std.ArrayList(EqLink) = .empty;
    defer lt_links.deinit(allocator);
    var ge_links: std.ArrayList(EqLink) = .empty;
    defer ge_links.deinit(allocator);

    const getImmutableConst = struct {
        fn get(
            lid: LIR.LocalId,
            dc: *const collections.DenseMapUnmanaged(LIR.LocalId, u32),
            mut: *const collections.DenseMapUnmanaged(LIR.LocalId, void),
            cu: *const collections.DenseMapUnmanaged(LIR.LocalId, u64),
        ) ?u64 {
            if (mut.contains(lid) or (dc.get(lid) orelse 0) != 1) return null;
            return cu.get(lid);
        }
    }.get;

    for (all_stmts.items) |start_sid| {
        if (consumed.contains(start_sid)) continue;
        const first_st = store.getCFStmtImmediate(start_sid).*;
        if (first_st != .assign_low_level) continue;
        const first_ll = first_st.assign_low_level;
        if (first_ll.op != .num_is_eq or store.stmtRowOrDefault(first_ll.extra).dyn_elem_desc) continue;
        const first_args = store.getLocalSpan(first_ll.args);
        if (first_args.len != 2) continue;

        const a0 = GuardedList.at(first_args, 0);
        const a1 = GuardedList.at(first_args, 1);
        const c0 = getImmutableConst(a0, &def_count, &mutated, &const_u64);
        const c1 = getImmutableConst(a1, &def_count, &mutated, &const_u64);
        const x_local: LIR.LocalId = if (c1 != null and c0 == null) a0 else if (c0 != null and c1 == null) a1 else continue;

        const x_info = store.getLocal(x_local);
        if (x_info.dyn != null) continue;
        if (x_info.layout_idx != .u8 and x_info.layout_idx != .u16 and
            x_info.layout_idx != .u32 and x_info.layout_idx != .u64) continue;

        links.clearRetainingCapacity();
        var cur_sid = start_sid;
        var lt_cmp_sid_opt: ?LIR.CFStmtId = null;
        var lt_sw_sid_opt: ?LIR.CFStmtId = null;
        var bound_val: u64 = 0;
        var lt_body: LIR.CFStmtId = undefined;
        var default_body: LIR.CFStmtId = undefined;

        while (links.items.len < 64) {
            if (links.items.len > 0 and (in_degree.get(cur_sid) orelse 0) != 1) break;
            if (consumed.contains(cur_sid)) break;
            const st = store.getCFStmtImmediate(cur_sid).*;
            if (st != .assign_low_level) break;
            const ll = st.assign_low_level;
            if (store.stmtRowOrDefault(ll.extra).dyn_elem_desc) break;
            if ((use_count.get(ll.target) orelse 0) != 1) break;
            if ((in_degree.get(ll.next) orelse 0) != 1) break;
            const sw_st = store.getCFStmtImmediate(ll.next).*;
            if (sw_st != .switch_stmt) break;
            const sw = sw_st.switch_stmt;
            if (sw.cond != ll.target) break;
            const brs = store.getCFSwitchBranches(sw.branches);
            if (brs.len != 1) break;
            const br = GuardedList.at(brs, 0);
            if (br.value != 1) break;
            const args = store.getLocalSpan(ll.args);
            if (args.len != 2) break;
            const lhs = GuardedList.at(args, 0);
            const rhs = GuardedList.at(args, 1);

            if (ll.op == .num_is_eq) {
                const cv: u64 = if (lhs == x_local)
                    (getImmutableConst(rhs, &def_count, &mutated, &const_u64) orelse break)
                else if (rhs == x_local)
                    (getImmutableConst(lhs, &def_count, &mutated, &const_u64) orelse break)
                else
                    break;
                try links.append(allocator, .{
                    .cmp_sid = cur_sid,
                    .sw_sid = ll.next,
                    .const_val = cv,
                    .match_body = br.body,
                });
                cur_sid = sw.default_branch;
            } else if (ll.op == .num_is_lt and lhs == x_local) {
                const bv = getImmutableConst(rhs, &def_count, &mutated, &const_u64) orelse break;
                lt_cmp_sid_opt = cur_sid;
                lt_sw_sid_opt = ll.next;
                bound_val = bv;
                lt_body = br.body;
                default_body = sw.default_branch;
                break;
            } else {
                break;
            }
        }

        const lt_cmp_sid = lt_cmp_sid_opt orelse continue;
        const lt_sw_sid = lt_sw_sid_opt orelse continue;
        if (links.items.len < 2) continue;

        lt_links.clearRetainingCapacity();
        ge_links.clearRetainingCapacity();
        for (links.items) |lnk| {
            if (lnk.const_val < bound_val) {
                try lt_links.append(allocator, lnk);
            } else {
                try ge_links.append(allocator, lnk);
            }
        }
        if (lt_links.items.len < 2) continue;

        for (links.items) |lnk| {
            try consumed.put(allocator, lnk.cmp_sid, {});
            try consumed.put(allocator, lnk.sw_sid, {});
        }
        try consumed.put(allocator, lt_cmp_sid, {});
        try consumed.put(allocator, lt_sw_sid, {});

        // Relocate `links[0].cmp_sid` (which is `start_sid`) to a fresh `CFStmtId` so
        // overwriting `start_sid` with `lt_cmp` preserves every incoming predecessor edge
        // with zero self-loops and zero whole-procedure edge rewriting.
        const orig_eq0 = store.getCFStmtImmediate(start_sid).*;
        const eq0_copy = try store.addCFStmt(orig_eq0, store.stmtOrigin(start_sid));
        for (lt_links.items) |*lnk| {
            if (lnk.cmp_sid == start_sid) lnk.cmp_sid = eq0_copy;
        }
        for (ge_links.items) |*lnk| {
            if (lnk.cmp_sid == start_sid) lnk.cmp_sid = eq0_copy;
        }

        // Wire `lt_links` (`case 1: match_body, default: next_lt`) ending at `lt_body`.
        var lt_head = lt_body;
        var li: usize = lt_links.items.len;
        while (li > 0) {
            li -= 1;
            const lnk = lt_links.items[li];
            const br_span = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = lnk.match_body }});
            const sw_ptr = store.getCFStmtPtr(lnk.sw_sid);
            sw_ptr.switch_stmt.branches = br_span;
            sw_ptr.switch_stmt.default_branch = lt_head;
            store.getCFStmtPtr(lnk.cmp_sid).assign_low_level.next = lnk.sw_sid;
            lt_head = lnk.cmp_sid;
        }

        // Wire `ge_links` (`case 0: next_ge, default: match_body`, `default_cold = true`)
        // ending at `default_body`, so common non-matching values fall straight through.
        var ge_head = default_body;
        var gi: usize = ge_links.items.len;
        while (gi > 0) {
            gi -= 1;
            const lnk = ge_links.items[gi];
            const br_span = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = ge_head }});
            const sw_ptr = store.getCFStmtPtr(lnk.sw_sid);
            sw_ptr.switch_stmt.branches = br_span;
            sw_ptr.switch_stmt.default_branch = lnk.match_body;
            store.getCFStmtPtr(lnk.cmp_sid).assign_low_level.next = lnk.sw_sid;
            ge_head = lnk.cmp_sid;
        }

        // Place `lt_cmp` at `start_sid` -> `lt_sw_sid` (`case 0: ge_head, default: lt_head`).
        const lt_br_span = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = ge_head }});
        const lt_sw_ptr = store.getCFStmtPtr(lt_sw_sid);
        lt_sw_ptr.switch_stmt.branches = lt_br_span;
        lt_sw_ptr.switch_stmt.default_branch = lt_head;

        var hoisted_lt_cmp = store.getCFStmtImmediate(lt_cmp_sid).*;
        hoisted_lt_cmp.assign_low_level.next = lt_sw_sid;
        store.getCFStmtPtr(start_sid).* = hoisted_lt_cmp;
    }
}

/// Z3-proven (`verify_lir.py` #33) redundant back-to-back unique `list_reserve_for_append` elimination.
///
/// When `l_mid = list_reserve_for_append(l_in, n) unique=0x1` is followed (across only pure
/// `assign_literal` statements) by `l_out = list_reserve_for_append(l_mid, k) unique=0x1`,
/// where `n` has a proven unsigned lower bound `>= k` (either constant `n >= k`, or
/// `n = num_int_add_{crash_on_overflow,proven_cannot_overflow}(y: u64, c)` with constant `c >= k`),
/// `l_mid` already holds at least `n >= k` spare slots in a unique non-slice buffer.
/// Rewriting `l_out` to `assign_ref(.local, l_mid)` eliminates the redundant capacity check
/// and cold reserve call completely.
fn eliminateRedundantListReserves(
    store: *LirStore,
    proc_id: LIR.LirProcSpecId,
    allocator: Allocator,
) Allocator.Error!void {
    const body = store.getProcSpec(proc_id).body.get() orelse return;

    var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
    defer seen.deinit(allocator);
    var stack: std.ArrayList(LIR.CFStmtId) = .empty;
    defer stack.deinit(allocator);
    var all_stmts: std.ArrayList(LIR.CFStmtId) = .empty;
    defer all_stmts.deinit(allocator);

    try seen.put(allocator, body, {});
    try stack.append(allocator, body);

    const pushChild = struct {
        fn go(
            s_map: *collections.DenseMapUnmanaged(LIR.CFStmtId, void),
            stk: *std.ArrayList(LIR.CFStmtId),
            alloc: Allocator,
            sid: LIR.CFStmtId,
        ) Allocator.Error!void {
            if (!s_map.contains(sid)) {
                try s_map.put(alloc, sid, {});
                try stk.append(alloc, sid);
            }
        }
    }.go;

    var def_count: collections.DenseMapUnmanaged(LIR.LocalId, u32) = .{};
    defer def_count.deinit(allocator);
    var lit_u64: collections.DenseMapUnmanaged(LIR.LocalId, u64) = .{};
    defer lit_u64.deinit(allocator);

    const recordDef = struct {
        fn go(dc: *collections.DenseMapUnmanaged(LIR.LocalId, u32), alloc: Allocator, loc: LIR.LocalId) Allocator.Error!void {
            const gop = try dc.getOrPut(alloc, loc);
            gop.value_ptr.* = if (gop.found_existing) gop.value_ptr.* + 1 else 1;
        }
    }.go;

    while (stack.pop()) |sid| {
        try all_stmts.append(allocator, sid);
        const stmt = store.getCFStmtImmediate(sid).*;
        switch (stmt) {
            .assign_literal => |s| {
                try recordDef(&def_count, allocator, s.target);
                if (store.getLocal(s.target).layout_idx == .u64) {
                    if (s.value == .i64_literal) {
                        try lit_u64.put(allocator, s.target, @bitCast(s.value.i64_literal.value));
                    } else if (s.value == .i128_literal) {
                        const lit = store.stmtRow(s.value.i128_literal);
                        if (lit.value >= 0 and lit.value <= std.math.maxInt(u64)) {
                            try lit_u64.put(allocator, s.target, @intCast(lit.value));
                        }
                    }
                }
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_low_level => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_ref => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_call => |s| {
                try recordDef(&def_count, allocator, s.target);
                if (store.stmtRowOrDefault(s.extra).frame_call == .ordinary) {
                    try pushChild(&seen, &stack, allocator, s.next);
                }
            },
            .assign_call_erased => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_packed_erased_fn => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_list => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_struct => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_tag => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .set_local => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .init_uninitialized => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .dyn => |s| {
                if (s.target) |t| try recordDef(&def_count, allocator, t);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .store_struct => |s| try pushChild(&seen, &stack, allocator, s.next),
            .store_tag => |s| try pushChild(&seen, &stack, allocator, s.next),
            .incref => |s| try pushChild(&seen, &stack, allocator, s.next),
            .decref => |s| try pushChild(&seen, &stack, allocator, s.next),
            .decref_if_initialized => |s| try pushChild(&seen, &stack, allocator, s.next),
            .free => |s| try pushChild(&seen, &stack, allocator, s.next),
            inline .arena_enter, .arena_exit => |s| try pushChild(&seen, &stack, allocator, s.next),
            .debug => |s| try pushChild(&seen, &stack, allocator, s.next),
            .expect => |s| try pushChild(&seen, &stack, allocator, s.next),
            .switch_stmt => |s| {
                const brs = store.getCFSwitchBranches(s.branches);
                for (0..brs.len) |i| try pushChild(&seen, &stack, allocator, GuardedList.at(brs, i).body);
                try pushChild(&seen, &stack, allocator, s.default_branch);
            },
            .switch_initialized_payload => |s| {
                try pushChild(&seen, &stack, allocator, s.initialized_branch);
                try pushChild(&seen, &stack, allocator, s.uninitialized_branch);
            },
            .join => |s| {
                const params = store.getLocalSpan(s.params);
                for (0..params.len) |i| try recordDef(&def_count, allocator, GuardedList.at(params, i));
                try pushChild(&seen, &stack, allocator, s.body);
                try pushChild(&seen, &stack, allocator, s.remainder);
            },
            .str_match => |s| {
                try pushChild(&seen, &stack, allocator, s.on_match);
                try pushChild(&seen, &stack, allocator, s.on_miss);
            },
            .str_match_set => |s| {
                const arms = store.getStrMatchArms(s.arms);
                for (0..arms.len) |i| try pushChild(&seen, &stack, allocator, GuardedList.at(arms, i).on_match);
                try pushChild(&seen, &stack, allocator, s.on_miss);
            },
            .jump, .ret, .crash, .expect_err, .runtime_error, .comptime_exhaustiveness_failed => {},
        }
    }

    // Build unsigned lower-bound map for single-def `u64` locals:
    // - constant `c` -> lower bound `c`
    // - `num_int_add_{crash_on_overflow,proven_cannot_overflow}(y: u64, c)` -> lower bound `c`
    var lb_u64: collections.DenseMapUnmanaged(LIR.LocalId, u64) = .{};
    defer lb_u64.deinit(allocator);

    for (all_stmts.items) |sid| {
        const stmt = store.getCFStmtImmediate(sid).*;
        if (stmt == .assign_literal) {
            const s = stmt.assign_literal;
            if ((def_count.get(s.target) orelse 0) == 1) {
                if (lit_u64.get(s.target)) |v| try lb_u64.put(allocator, s.target, v);
            }
        } else if (stmt == .assign_low_level) {
            const s = stmt.assign_low_level;
            if ((def_count.get(s.target) orelse 0) != 1) continue;
            if (store.getLocal(s.target).layout_idx != .u64) continue;
            if (s.op != .num_int_add_crash_on_overflow and s.op != .num_int_add_proven_cannot_overflow) continue;
            const args = store.getLocalSpan(s.args);
            if (args.len != 2) continue;
            const a0 = GuardedList.at(args, 0);
            const a1 = GuardedList.at(args, 1);
            if (store.getLocal(a0).layout_idx != .u64 or store.getLocal(a1).layout_idx != .u64) continue;
            var bound: u64 = 0;
            var found = false;
            if ((def_count.get(a0) orelse 0) == 1) {
                if (lit_u64.get(a0)) |c| {
                    bound = @max(bound, c);
                    found = true;
                }
            }
            if ((def_count.get(a1) orelse 0) == 1) {
                if (lit_u64.get(a1)) |c| {
                    bound = @max(bound, c);
                    found = true;
                }
            }
            if (found) try lb_u64.put(allocator, s.target, bound);
        }
    }

    for (all_stmts.items) |sid| {
        const stmt1 = store.getCFStmtImmediate(sid).*;
        if (stmt1 != .assign_low_level) continue;
        const s1 = stmt1.assign_low_level;
        if (s1.op != .list_reserve_for_append) continue;
        if ((store.stmtRowOrDefault(s1.extra).unique_args & 1) == 0) continue;
        if (store.stmtRowOrDefault(s1.extra).dyn_elem_desc) continue;
        const args1 = store.getLocalSpan(s1.args);
        if (args1.len != 2) continue;
        const n_lb = lb_u64.get(GuardedList.at(args1, 1)) orelse continue;
        const mid = s1.target;
        if ((def_count.get(mid) orelse 0) != 1) continue;

        // Follow straight-line pure `assign_literal` statements to find an immediately
        // subsequent `list_reserve_for_append(mid, k) unique=0x1` with `n_lb >= k`.
        var cur = s1.next;
        var steps: u32 = 0;
        while (steps < 8) : (steps += 1) {
            const st = store.getCFStmtImmediate(cur).*;
            if (st == .assign_literal) {
                cur = st.assign_literal.next;
            } else if (st == .assign_low_level) {
                const s2 = st.assign_low_level;
                if (s2.op == .list_reserve_for_append and
                    (store.stmtRowOrDefault(s2.extra).unique_args & 1) != 0 and
                    !store.stmtRowOrDefault(s2.extra).dyn_elem_desc)
                {
                    const args2 = store.getLocalSpan(s2.args);
                    if (args2.len == 2 and GuardedList.at(args2, 0) == mid) {
                        const k_loc = GuardedList.at(args2, 1);
                        if ((def_count.get(k_loc) orelse 0) == 1) {
                            if (lit_u64.get(k_loc)) |k_val| {
                                if (n_lb >= k_val) {
                                    store.getCFStmtPtr(cur).* = .{ .assign_ref = .{
                                        .target = s2.target,
                                        .op = .{ .kind = .local, .source = mid },
                                        .next = s2.next,
                                    } };
                                }
                            }
                        }
                    }
                }
                break;
            } else {
                break;
            }
        }
    }
}

/// Post-TRMC / pre-ARC leaf-procedure inliner for `--opt=native` (`verify_lir.py` #22).
///
/// After TRMC converts self-tail-recursive helpers (such as `Dict`'s `dict_find_from`
/// and `dict_find_for_insert_from`) into call-free `.join` loops, this pass inlines
/// small, call-free, low-fanout Roc-ABI procedures into their callers BEFORE
/// `TagCaseFusion`, `ScalarizeJoins`, `PruneJoinParams`, `PureGvnLicm`, and `Arc.insert`.
/// That lets downstream passes eliminate returned tag unions, prune dead fields, hoist
/// loop-invariant list headers, and avoid unnecessary caller/callee RC traffic.
pub fn inlineLeafProcs(
    store: *LirStore,
    allocator: Allocator,
    changed_procs_out: *std.ArrayList(LIR.LirProcSpecId),
) Allocator.Error!usize {
    const proc_count = store.procSpecCount();
    if (proc_count == 0) return 0;

    // 1. Identify eligible small, call-free, non-dyn, non-suspend Roc-ABI callees.
    //    Keep small helpers (<= 60 stmts) freely inlined up to 24 sites while bounding
    //    total code-size expansion (`stmts * call_sites <= 640`) for larger helpers so
    //    multi-proc apps avoid monster callers and I-cache bloat.
    const max_callee_stmts: u32 = 220;
    const small_callee_stmts: u32 = 60;
    const max_call_sites: u32 = 24;
    const max_expansion_stmts: u32 = 800;
    const max_caller_stmts: u32 = 3200;
    const max_caller_inlined_stmts: u32 = 1400;

    const eligible = try allocator.alloc(bool, proc_count);
    defer allocator.free(eligible);
    @memset(eligible, false);

    const callee_stmt_counts = try allocator.alloc(u32, proc_count);
    defer allocator.free(callee_stmt_counts);
    @memset(callee_stmt_counts, 0);

    const call_counts = try allocator.alloc(u32, proc_count);
    defer allocator.free(call_counts);
    @memset(call_counts, 0);

    var walk_seen = collections.DenseMapUnmanaged(LIR.CFStmtId, void){};
    defer walk_seen.deinit(allocator);
    var walk_stack = std.ArrayList(LIR.CFStmtId).empty;
    defer walk_stack.deinit(allocator);

    for (0..proc_count) |pi| {
        const pid: LIR.LirProcSpecId = @fromBackingInt(@as(u32, @intCast(pi)));
        const proc = store.getProcSpecImmediate(pid).*;
        const body = proc.body.get() orelse continue;

        walk_seen.clearRetainingCapacity();
        walk_stack.clearRetainingCapacity();
        try walk_stack.append(allocator, body);

        var ok = proc.abi == .roc and
            proc.hosted.get() == null and
            proc.dyn_result.get() == null and
            proc.erased_capture_arg.get() == null and
            proc.erased_reuse_arg.get() == null and
            proc.erased_call_args.get() == null and
            !proc.is_static_initializer and
            !proc.external;
        if (ok) {
            const cargs = store.getLocalSpan(proc.args);
            for (0..cargs.len) |ai| {
                if (store.getLocal(GuardedList.at(cargs, ai)).dyn != null) {
                    ok = false;
                    break;
                }
            }
        }

        var stmt_count: u32 = 0;
        while (walk_stack.pop()) |sid| {
            const gop = try walk_seen.getOrPut(allocator, sid);
            if (gop.found_existing) continue;
            stmt_count += 1;
            if (stmt_count > max_callee_stmts) ok = false;

            const st = store.getCFStmtImmediate(sid).*;
            switch (st) {
                .assign_call => |c| {
                    ok = false;
                    const ci = @backingInt(c.proc);
                    if (ci < proc_count) call_counts[ci] +|= 1;
                },
                .assign_call_erased,
                .assign_packed_erased_fn,
                .dyn,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .arena_enter,
                .arena_exit,
                .debug,
                .expect,
                .expect_err,
                => ok = false,
                .assign_low_level => |ll| {
                    if (store.stmtRowOrDefault(ll.extra).dyn_elem_desc or
                        ll.op == .ptr_alloca or
                        ll.op == .box_alloc_zeroed or
                        ll.op == .erased_capture_load or
                        ll.op == .erased_capture_load_borrowed or
                        ll.op == .erased_capture_take)
                    {
                        ok = false;
                    }
                },
                .crash => |cr| {
                    const ce = store.stmtRowOrDefault(cr.extra);
                    if (ce.literal_rejection != null or ce.failed_value != null) ok = false;
                },
                .init_uninitialized,
                .assign_ref,
                .assign_literal,
                .assign_list,
                .assign_struct,
                .assign_tag,
                .store_struct,
                .store_tag,
                .set_local,
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .join,
                .jump,
                .ret,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                => {},
            }
            try body_clone.appendSuccessors(store, &walk_stack, sid, allocator);
        }
        callee_stmt_counts[pi] = stmt_count;
        if (ok and stmt_count > 0) eligible[pi] = true;
    }

    var any_eligible = false;
    for (0..proc_count) |pi| {
        const within_budget = eligible[pi] and
            call_counts[pi] >= 1 and
            call_counts[pi] <= max_call_sites and
            (callee_stmt_counts[pi] <= small_callee_stmts or
                callee_stmt_counts[pi] *| call_counts[pi] <= max_expansion_stmts);
        if (within_budget) {
            any_eligible = true;
        } else {
            eligible[pi] = false;
        }
    }
    if (!any_eligible) return 0;

    // 2. Inline eligible call sites inside each caller using `body_clone.BodyCloner`.
    const InlineRetRewriter = struct {
        target: LIR.LocalId,
        ret_join: LIR.JoinPointId,
        invariant_params: *const collections.DenseMapUnmanaged(LIR.LocalId, void),
        single_def_aliases: *const collections.DenseMapUnmanaged(LIR.LocalId, LIR.LocalId),
        ret_wrapper_joins: *const collections.DenseMapUnmanaged(LIR.JoinPointId, void),

        pub fn cloneRet(
            self: *const @This(),
            cloner: anytype,
            value: LIR.LocalId,
            origin: LIR.StmtOrigin,
        ) Allocator.Error!LIR.CFStmtId {
            const mapped_val = try cloner.mapLocal(value);
            const jmp = try cloner.store.addCFStmt(.{ .jump = .{ .target = self.ret_join } }, origin);
            return try cloner.store.addCFStmt(.{ .set_local = .{
                .target = self.target,
                .value = mapped_val,
                .mode = .initialize_join_param,
                .next = jmp,
            } }, origin);
        }

        pub fn interceptStmt(
            self: *const @This(),
            cloner: anytype,
            _: LIR.CFStmtId,
            stmt: LIR.CFStmt,
            origin: LIR.StmtOrigin,
        ) Allocator.Error!body_clone.Intercept {
            switch (stmt) {
                .set_local => |sl| {
                    const resolved_val = self.single_def_aliases.get(sl.value) orelse sl.value;
                    if (resolved_val == sl.target and self.invariant_params.contains(sl.target)) {
                        return body_clone.Intercept.one(sl.next);
                    }
                    return .none;
                },
                .join => |j| {
                    if (self.ret_wrapper_joins.contains(j.id)) {
                        return body_clone.Intercept.one(j.remainder);
                    }
                    return .none;
                },
                .jump => |jmp| {
                    if (self.ret_wrapper_joins.contains(jmp.target)) {
                        return .{ .done = try cloner.store.addCFStmt(.{ .jump = .{ .target = self.ret_join } }, origin) };
                    }
                    return .none;
                },
                .assign_tag => |at| {
                    // Fuse `assign_tag(tmp, ...); (assign_ref .local)*; ret(tmp)` directly
                    // into `assign_tag(call.target, ...); jump ret_join` so `TagCaseFusion`
                    // eliminates the returned tag union completely.
                    const fwd = body_clone.forwardLocalAliasChain(cloner.store, at.target, at.next);
                    const end_stmt = cloner.store.getCFStmtImmediate(fwd.next).*;
                    if (end_stmt == .ret and end_stmt.ret.value == fwd.value and
                        cloner.store.getLocal(at.target).layout_idx == cloner.store.getLocal(self.target).layout_idx)
                    {
                        const mapped_payload: ?LIR.LocalId = if (at.payload) |p| try cloner.mapLocal(p) else null;
                        const jmp = try cloner.store.addCFStmt(.{ .jump = .{ .target = self.ret_join } }, origin);
                        const direct_tag = try cloner.store.addCFStmt(.{ .assign_tag = .{
                            .target = self.target,
                            .variant_index = at.variant_index,
                            .discriminant = at.discriminant,
                            .payload = mapped_payload,
                            .next = jmp,
                        } }, origin);
                        return .{ .done = direct_tag };
                    }
                    return .none;
                },
                .init_uninitialized,
                .assign_ref,
                .assign_literal,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_low_level,
                .assign_list,
                .assign_struct,
                .store_struct,
                .store_tag,
                .dyn,
                .debug,
                .expect,
                .expect_err,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .arena_enter,
                .arena_exit,
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .ret,
                .crash,
                => return .none,
            }
        }

        pub fn finishIntercept(
            _: *const @This(),
            _: anytype,
            _: LIR.CFStmtId,
            stmt: LIR.CFStmt,
            _: LIR.StmtOrigin,
            cloned: []const LIR.CFStmtId,
        ) Allocator.Error!LIR.CFStmtId {
            switch (stmt) {
                .set_local, .join => return cloned[0],
                .init_uninitialized,
                .assign_ref,
                .assign_literal,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_low_level,
                .assign_list,
                .assign_struct,
                .assign_tag,
                .store_struct,
                .store_tag,
                .dyn,
                .debug,
                .expect,
                .expect_err,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .switch_stmt,
                .arena_enter,
                .arena_exit,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .jump,
                .ret,
                .crash,
                => unreachable, // interceptStmt returns children only for invariant self-set_local and return-wrapper joins
            }
        }
    };

    var total_inlined: usize = 0;
    var next_join_point = body_clone.firstFreshJoinPoint(store);
    var call_sites = std.ArrayList(LIR.CFStmtId).empty;
    defer call_sites.deinit(allocator);
    var added_locals = std.ArrayList(LIR.LocalId).empty;
    defer added_locals.deinit(allocator);
    var written_in_callee = collections.DenseMapUnmanaged(LIR.LocalId, void).empty;
    defer written_in_callee.deinit(allocator);
    var callee_def_counts = collections.DenseMapUnmanaged(LIR.LocalId, u32).empty;
    defer callee_def_counts.deinit(allocator);
    var callee_local_copies = collections.DenseMapUnmanaged(LIR.LocalId, LIR.LocalId).empty;
    defer callee_local_copies.deinit(allocator);
    var callee_single_def_aliases = collections.DenseMapUnmanaged(LIR.LocalId, LIR.LocalId).empty;
    defer callee_single_def_aliases.deinit(allocator);
    const CalleeSetLocal = struct { target: LIR.LocalId, value: LIR.LocalId };
    var callee_set_locals = std.ArrayList(CalleeSetLocal).empty;
    defer callee_set_locals.deinit(allocator);
    var invariant_params = collections.DenseMapUnmanaged(LIR.LocalId, void).empty;
    defer invariant_params.deinit(allocator);
    var mapped_invariant_args = collections.DenseMapUnmanaged(LIR.LocalId, void).empty;
    defer mapped_invariant_args.deinit(allocator);
    var ret_wrapper_joins = collections.DenseMapUnmanaged(LIR.JoinPointId, void).empty;
    defer ret_wrapper_joins.deinit(allocator);
    var ret_wrapper_locals = std.ArrayList(LIR.LocalId).empty;
    defer ret_wrapper_locals.deinit(allocator);
    var join_param_counts = collections.DenseMapUnmanaged(LIR.LocalId, u32).empty;
    defer join_param_counts.deinit(allocator);
    var kept_params = std.ArrayList(LIR.LocalId).empty;
    defer kept_params.deinit(allocator);

    for (0..proc_count) |pi| {
        const caller_id: LIR.LirProcSpecId = @fromBackingInt(@as(u32, @intCast(pi)));
        const caller_body = store.getProcSpecImmediate(caller_id).body.get() orelse continue;

        call_sites.clearRetainingCapacity();
        walk_seen.clearRetainingCapacity();
        walk_stack.clearRetainingCapacity();
        try walk_stack.append(allocator, caller_body);
        while (walk_stack.pop()) |sid| {
            const gop = try walk_seen.getOrPut(allocator, sid);
            if (gop.found_existing) continue;
            const st = store.getCFStmtImmediate(sid).*;
            if (st == .assign_call) {
                const c = st.assign_call;
                const ci = @backingInt(c.proc);
                if (ci < proc_count and eligible[ci] and c.proc != caller_id) {
                    const extra = store.stmtRowOrDefault(c.extra);
                    if (!extra.is_cold and extra.frame_call == .ordinary and extra.drive == .none) {
                        try call_sites.append(allocator, sid);
                    }
                }
            }
            try body_clone.appendSuccessors(store, &walk_stack, sid, allocator);
        }
        if (call_sites.items.len == 0) continue;

        const caller_stmts: u32 = @intCast(walk_seen.count());
        if (caller_stmts >= max_caller_stmts) continue;

        added_locals.clearRetainingCapacity();
        var caller_changed = false;
        var added_stmts: u32 = 0;
        var merged_shapes: LIR.ProcShapes = .{};
        const chunk_mark = store.bodyMark();

        for (call_sites.items) |call_sid| {
            const call_stmt = store.getCFStmtImmediate(call_sid).*;
            if (call_stmt != .assign_call) continue;
            const call = call_stmt.assign_call;
            const callee_stmts = callee_stmt_counts[@backingInt(call.proc)];
            if (caller_stmts + added_stmts + callee_stmts > max_caller_stmts or
                added_stmts + callee_stmts > max_caller_inlined_stmts)
            {
                continue;
            }
            const callee = store.getProcSpecImmediate(call.proc).*;
            const callee_body = callee.body.get() orelse continue;

            const call_args = store.getLocalSpan(call.args);
            const callee_args = store.getLocalSpan(callee.args);
            if (call_args.len != callee_args.len) continue;
            if (store.getLocal(call.target).dyn != null or
                store.getLocal(call.target).layout_idx != callee.ret_layout) continue;
            var args_ok = true;
            for (0..call_args.len) |ai| {
                const ca = GuardedList.at(call_args, ai);
                const pa = GuardedList.at(callee_args, ai);
                if (store.getLocal(ca).dyn != null or
                    store.getLocal(ca).layout_idx != store.getLocal(pa).layout_idx)
                {
                    args_ok = false;
                    break;
                }
            }
            if (!args_ok) continue;

            // Identify callee formal parameters that are strictly read-only across
            // the entire callee body (ignoring no-op `set_local(pa, pa)` and
            // single-def `.assign_ref(.local)` copies `t = pa; set_local(pa, t)`).
            // Mapping them directly to the caller argument eliminates redundant
            // `assign_ref` copies and loop-carried `incref`/`decref` pairs before ARC.
            written_in_callee.clearRetainingCapacity();
            callee_def_counts.clearRetainingCapacity();
            callee_local_copies.clearRetainingCapacity();
            callee_single_def_aliases.clearRetainingCapacity();
            callee_set_locals.clearRetainingCapacity();
            join_param_counts.clearRetainingCapacity();
            walk_seen.clearRetainingCapacity();
            walk_stack.clearRetainingCapacity();
            const bumpDef = struct {
                fn add(map: *collections.DenseMapUnmanaged(LIR.LocalId, u32), alloc: Allocator, id: LIR.LocalId) Allocator.Error!void {
                    const gop = try map.getOrPut(alloc, id);
                    gop.value_ptr.* = if (gop.found_existing) gop.value_ptr.* +| 1 else 1;
                }
            };
            try walk_stack.append(allocator, callee_body);
            while (walk_stack.pop()) |sid| {
                const gop = try walk_seen.getOrPut(allocator, sid);
                if (gop.found_existing) continue;
                const st = store.getCFStmtImmediate(sid).*;
                switch (st) {
                    .init_uninitialized => |s| {
                        try bumpDef.add(&callee_def_counts, allocator, s.target);
                        try written_in_callee.put(allocator, s.target, {});
                    },
                    .assign_ref => |s| {
                        try bumpDef.add(&callee_def_counts, allocator, s.target);
                        try written_in_callee.put(allocator, s.target, {});
                        if (s.op.kind == .local and s.extra == .none and s.target != s.op.source) {
                            try callee_local_copies.put(allocator, s.target, s.op.source);
                        }
                    },
                    .assign_literal => |s| {
                        try bumpDef.add(&callee_def_counts, allocator, s.target);
                        try written_in_callee.put(allocator, s.target, {});
                    },
                    .assign_call => |s| {
                        try bumpDef.add(&callee_def_counts, allocator, s.target);
                        try written_in_callee.put(allocator, s.target, {});
                    },
                    .assign_call_erased => |s| {
                        try bumpDef.add(&callee_def_counts, allocator, s.target);
                        try written_in_callee.put(allocator, s.target, {});
                    },
                    .assign_packed_erased_fn => |s| {
                        try bumpDef.add(&callee_def_counts, allocator, s.target);
                        try written_in_callee.put(allocator, s.target, {});
                    },
                    .assign_low_level => |s| {
                        try bumpDef.add(&callee_def_counts, allocator, s.target);
                        try written_in_callee.put(allocator, s.target, {});
                    },
                    .assign_list => |s| {
                        try bumpDef.add(&callee_def_counts, allocator, s.target);
                        try written_in_callee.put(allocator, s.target, {});
                    },
                    .assign_struct => |s| {
                        try bumpDef.add(&callee_def_counts, allocator, s.target);
                        try written_in_callee.put(allocator, s.target, {});
                    },
                    .assign_tag => |s| {
                        try bumpDef.add(&callee_def_counts, allocator, s.target);
                        try written_in_callee.put(allocator, s.target, {});
                    },
                    .store_struct => |s| {
                        try bumpDef.add(&callee_def_counts, allocator, s.dest);
                        try written_in_callee.put(allocator, s.dest, {});
                    },
                    .store_tag => |s| {
                        try bumpDef.add(&callee_def_counts, allocator, s.dest);
                        try written_in_callee.put(allocator, s.dest, {});
                    },
                    .free => |s| {
                        try bumpDef.add(&callee_def_counts, allocator, s.value);
                        try written_in_callee.put(allocator, s.value, {});
                    },
                    .dyn => |s| {
                        if (s.target) |t| {
                            try bumpDef.add(&callee_def_counts, allocator, t);
                            try written_in_callee.put(allocator, t, {});
                        }
                    },
                    .switch_initialized_payload => |s| {
                        try bumpDef.add(&callee_def_counts, allocator, s.payload);
                        try written_in_callee.put(allocator, s.payload, {});
                    },
                    .set_local => |s| {
                        try bumpDef.add(&callee_def_counts, allocator, s.target);
                        try callee_set_locals.append(allocator, .{ .target = s.target, .value = s.value });
                    },
                    .join => |j| {
                        const jparams = store.getLocalSpan(j.params);
                        for (0..jparams.len) |ji| {
                            const jp = GuardedList.at(jparams, ji);
                            const e = try join_param_counts.getOrPut(allocator, jp);
                            e.value_ptr.* = if (e.found_existing) e.value_ptr.* + 1 else 1;
                            try bumpDef.add(&callee_def_counts, allocator, jp);
                        }
                        const jextra = store.stmtRowOrDefault(j.extra);
                        const retained = store.getLocalSpan(jextra.retained);
                        if (!jextra.maybe_uninitialized_params.isEmpty() or retained.len != 0) {
                            for (0..jparams.len) |ji| {
                                try written_in_callee.put(allocator, GuardedList.at(jparams, ji), {});
                            }
                            for (0..retained.len) |ri| {
                                try written_in_callee.put(allocator, GuardedList.at(retained, ri), {});
                            }
                        }
                    },
                    .arena_enter,
                    .arena_exit,
                    .debug,
                    .expect,
                    .expect_err,
                    .runtime_error,
                    .comptime_exhaustiveness_failed,
                    .incref,
                    .decref,
                    .decref_if_initialized,
                    .switch_stmt,
                    .str_match,
                    .str_match_set,
                    .jump,
                    .ret,
                    .crash,
                    => {},
                }
                try body_clone.appendSuccessors(store, &walk_stack, sid, allocator);
            }

            // Build exact single-def `.assign_ref(.local)` root map across `callee_body`,
            // then classify `set_local` writes that are not self-assignments through it.
            var copy_it = callee_local_copies.iterator();
            while (copy_it.next()) |entry| {
                const start_local = entry.key_ptr.*;
                if ((callee_def_counts.get(start_local) orelse 0) != 1) continue;
                var cur = entry.value_ptr.*;
                var hops: usize = 0;
                while (hops < 16) : (hops += 1) {
                    if ((callee_def_counts.get(cur) orelse 0) != 1) break;
                    if (callee_local_copies.get(cur)) |next_src| {
                        cur = next_src;
                    } else {
                        break;
                    }
                }
                if (cur != start_local) {
                    try callee_single_def_aliases.put(allocator, start_local, cur);
                }
            }
            for (callee_set_locals.items) |sl| {
                const resolved = callee_single_def_aliases.get(sl.value) orelse sl.value;
                if (resolved != sl.target) {
                    try written_in_callee.put(allocator, sl.target, {});
                }
            }

            // Detect single-param return-wrapper joins inside `callee_body` (e.g. an
            // `if`/`else` merge join `j(r) { body: ret r }`) whose param `r` is read
            // ONLY in `j.body`. Collapsing `j` directly into `ret_join` with `r -> call.target`
            // exposes `assign_tag(call.target) -> jump ret_join` to `TagCaseFusion`.
            ret_wrapper_joins.clearRetainingCapacity();
            ret_wrapper_locals.clearRetainingCapacity();
            var callee_reads = try body_clone.countReachableReadsWithAllocator(store, callee_body, allocator);
            defer callee_reads.deinit();
            walk_seen.clearRetainingCapacity();
            walk_stack.clearRetainingCapacity();
            try walk_stack.append(allocator, callee_body);
            while (walk_stack.pop()) |sid| {
                const gop = try walk_seen.getOrPut(allocator, sid);
                if (gop.found_existing) continue;
                const st = store.getCFStmtImmediate(sid).*;
                if (st == .join) {
                    const j = st.join;
                    const jextra = store.stmtRowOrDefault(j.extra);
                    const jparams = store.getLocalSpan(j.params);
                    if (jparams.len == 1 and
                        jextra.maybe_uninitialized_params.isEmpty() and
                        store.getLocalSpan(jextra.retained).len == 0)
                    {
                        const r = GuardedList.at(jparams, 0);
                        var is_callee_arg = false;
                        for (0..callee_args.len) |ai| {
                            if (GuardedList.at(callee_args, ai) == r) {
                                is_callee_arg = true;
                                break;
                            }
                        }
                        if (!is_callee_arg and
                            (join_param_counts.get(r) orelse 0) == 1 and
                            store.getLocal(r).dyn == null and
                            store.getLocal(r).layout_idx == store.getLocal(call.target).layout_idx)
                        {
                            const fwd = body_clone.forwardLocalAliasChain(store, r, j.body);
                            const end_stmt = store.getCFStmtImmediate(fwd.next).*;
                            if (end_stmt == .ret and end_stmt.ret.value == fwd.value) {
                                var body_reads = try body_clone.countReachableReadsWithAllocator(store, j.body, allocator);
                                defer body_reads.deinit();
                                if (callee_reads.get(r) == body_reads.get(r)) {
                                    try ret_wrapper_joins.put(allocator, j.id, {});
                                    try ret_wrapper_locals.append(allocator, r);
                                }
                            }
                        }
                    }
                }
                try body_clone.appendSuccessors(store, &walk_stack, sid, allocator);
            }

            invariant_params.clearRetainingCapacity();
            mapped_invariant_args.clearRetainingCapacity();

            const call_origin = store.stmtOrigin(call_sid);
            // If `call.next` is already a `jump caller_join`, jump directly to `caller_join`
            // without introducing a trampoline `ret_join` (exposes `assign_tag -> jump caller_join`
            // directly to `TagCaseFusion`!).
            const next_after_call = store.getCFStmtImmediate(call.next).*;
            const direct_caller_join: ?LIR.JoinPointId = if (next_after_call == .jump) next_after_call.jump.target else null;
            const ret_join: LIR.JoinPointId = direct_caller_join orelse blk_rj: {
                const fresh_j: LIR.JoinPointId = @fromBackingInt(next_join_point);
                next_join_point += 1;
                break :blk_rj fresh_j;
            };

            var cloner = try body_clone.BodyCloner(InlineRetRewriter).initWithInlineScopeOuterAndAllocator(
                store,
                .{
                    .target = call.target,
                    .ret_join = ret_join,
                    .invariant_params = &invariant_params,
                    .single_def_aliases = &callee_single_def_aliases,
                    .ret_wrapper_joins = &ret_wrapper_joins,
                },
                call_origin.inline_scope,
                caller_body,
                allocator,
            );
            defer cloner.deinit();
            cloner.next_join_point = @max(cloner.next_join_point, next_join_point);

            for (ret_wrapper_locals.items) |rl| {
                try cloner.local_map.put(rl, call.target);
            }

            // Map invariant formal parameters directly to caller arguments (only when
            // disjoint from `call.target`); allocate fresh locals for mutated parameters.
            var param_locals = try allocator.alloc(?LIR.LocalId, callee_args.len);
            defer allocator.free(param_locals);
            for (0..callee_args.len) |ai| {
                const pa = GuardedList.at(callee_args, ai);
                const ca = GuardedList.at(call_args, ai);
                if (!written_in_callee.contains(pa) and ca != call.target) {
                    try invariant_params.put(allocator, pa, {});
                    try mapped_invariant_args.put(allocator, ca, {});
                    try cloner.local_map.put(pa, ca);
                    param_locals[ai] = null;
                } else {
                    const fresh = try store.addLocal(store.getLocal(pa));
                    try cloner.local_map.put(pa, fresh);
                    try cloner.new_locals.append(cloner.allocator, fresh);
                    param_locals[ai] = fresh;
                }
            }

            const cloned_body = try cloner.cloneStmt(callee_body);
            next_join_point = @max(next_join_point, cloner.next_join_point);

            // Strip directly-mapped invariant arguments from cloned inner join parameter
            // lists so ARC sees them as borrowed loop-invariant locals rather than
            // owned loop-carried parameters.
            if (mapped_invariant_args.count() > 0) {
                walk_seen.clearRetainingCapacity();
                walk_stack.clearRetainingCapacity();
                try walk_stack.append(allocator, cloned_body);
                while (walk_stack.pop()) |sid| {
                    const gop = try walk_seen.getOrPut(allocator, sid);
                    if (gop.found_existing) continue;
                    const st = store.getCFStmtImmediate(sid).*;
                    if (st == .join) {
                        const j = st.join;
                        const jextra = store.stmtRowOrDefault(j.extra);
                        if (jextra.maybe_uninitialized_params.isEmpty() and store.getLocalSpan(jextra.retained).len == 0) {
                            const jparams = store.getLocalSpan(j.params);
                            var has_inv = false;
                            for (0..jparams.len) |ji| {
                                if (mapped_invariant_args.contains(GuardedList.at(jparams, ji))) {
                                    has_inv = true;
                                    break;
                                }
                            }
                            if (has_inv) {
                                kept_params.clearRetainingCapacity();
                                for (0..jparams.len) |ji| {
                                    const lp = GuardedList.at(jparams, ji);
                                    if (!mapped_invariant_args.contains(lp)) {
                                        try kept_params.append(allocator, lp);
                                    }
                                }
                                const new_span = try store.addLocalSpan(kept_params.items);
                                store.getCFStmtPtr(sid).join.params = new_span;
                            }
                        }
                    }
                    try body_clone.appendSuccessors(store, &walk_stack, sid, allocator);
                }
            }

            var entry_stmt = cloned_body;
            var ai: usize = callee_args.len;
            while (ai > 0) {
                ai -= 1;
                if (param_locals[ai]) |fresh_param| {
                    const ca = GuardedList.at(store.getLocalSpan(call.args), ai);
                    entry_stmt = try store.addCFStmt(.{ .assign_ref = .{
                        .target = fresh_param,
                        .op = .{ .kind = .local, .source = ca },
                        .next = entry_stmt,
                    } }, call_origin);
                }
            }

            if (direct_caller_join != null) {
                store.getCFStmtPtr(call_sid).* = store.getCFStmtImmediate(entry_stmt).*;
            } else {
                const join_params = try store.addLocalSpan(&.{call.target});
                store.getCFStmtPtr(call_sid).* = .{ .join = .{
                    .id = ret_join,
                    .params = join_params,
                    .body = call.next,
                    .remainder = entry_stmt,
                } };
            }

            try added_locals.appendSlice(allocator, cloner.new_locals.items);
            merged_shapes = merged_shapes.merged(callee.shapes);
            merged_shapes.join_param = true;
            if (callee.ret_layout == .zst or callee.ret_layout.isInterned()) {
                merged_shapes.join_aggregate_param = true;
            }
            added_stmts +|= callee_stmts;
            caller_changed = true;
            total_inlined += 1;
        }

        if (caller_changed) {
            try store.recordBodyChunk(caller_id, chunk_mark);
            const proc = store.getProcSpecImmediate(caller_id);
            const old = store.getLocalSpan(proc.frame_locals);
            var merged = try std.ArrayList(LIR.LocalId).initCapacity(allocator, old.len + added_locals.items.len);
            defer merged.deinit(allocator);
            for (0..old.len) |i| merged.appendAssumeCapacity(GuardedList.at(old, i));
            merged.appendSliceAssumeCapacity(added_locals.items);
            std.mem.sort(LIR.LocalId, merged.items, {}, body_clone.localIdLessThan);
            const unique_len = body_clone.uniqueSortedLocals(merged.items);
            const frame_locals = try store.addLocalSpan(merged.items[0..unique_len]);
            const caller_spec = store.getProcSpecPtr(caller_id);
            caller_spec.frame_locals = frame_locals;
            caller_spec.shapes = caller_spec.shapes.merged(merged_shapes);
            try changed_procs_out.append(allocator, caller_id);
        }
    }

    return total_inlined;
}

fn isPureScalarLocal(store: *const LirStore, layouts: ?*const layout_mod.Store, local: LIR.LocalId) bool {
    const l = store.getLocal(local);
    if (l.dyn != null) return false;
    if (l.layout_idx == .bool or
        l.layout_idx == .u8 or l.layout_idx == .i8 or
        l.layout_idx == .u16 or l.layout_idx == .i16 or
        l.layout_idx == .u32 or l.layout_idx == .i32 or
        l.layout_idx == .u64 or l.layout_idx == .i64)
    {
        return true;
    }
    // Z3 #189: payload-free non-refcounted tag unions (e.g. Roc `Bool = False | True`)
    // are pure scalar discriminants of width <= 8 bytes.
    if (layouts) |ls| {
        const lay = ls.getLayout(l.layout_idx);
        if (lay.tag == .tag_union and !ls.layoutContainsRefcounted(lay)) {
            const info = ls.getTagUnionInfo(lay);
            const total_sz = info.data.size.get(ls.targetUsize());
            if (total_sz == info.data.discriminant_size and info.data.discriminant_size <= 8) {
                return true;
            }
        }
    }
    return false;
}

fn isPureScalarOr128Local(store: *const LirStore, layouts: ?*const layout_mod.Store, local: LIR.LocalId) bool {
    if (isPureScalarLocal(store, layouts, local)) return true;
    const l = store.getLocal(local);
    if (l.dyn != null) return false;
    return l.layout_idx == .dec or l.layout_idx == .i128 or l.layout_idx == .u128;
}

fn hasReachableJumpTo(
    store: *const LirStore,
    root: LIR.CFStmtId,
    target_join: LIR.JoinPointId,
    allocator: Allocator,
) Allocator.Error!bool {
    var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
    defer seen.deinit(allocator);
    var stack: std.ArrayList(LIR.CFStmtId) = .empty;
    defer stack.deinit(allocator);
    try stack.append(allocator, root);
    while (stack.pop()) |sid| {
        const gop = try seen.getOrPut(allocator, sid);
        if (gop.found_existing) continue;
        const st = store.getCFStmtImmediate(sid).*;
        if (st == .jump and st.jump.target == target_join) return true;
        try body_clone.appendSuccessors(store, &stack, sid, allocator);
    }
    return false;
}

fn isDeadEliminableScalarLowLevel(op: LowLevel) bool {
    return op == .list_len or
        op == .list_capacity or
        op == .list_owned_unique or
        op == .list_slack_unique or
        op == .num_int_add_wrap or
        op == .num_int_sub_wrap or
        op == .num_int_mul_wrap or
        op == .num_bitwise_and or
        op == .num_bitwise_or or
        op == .num_bitwise_xor or
        op == .num_is_eq or
        op == .num_is_lt or
        op == .num_is_lte or
        op == .num_is_gt or
        op == .num_is_gte or
        op == .bool_not;
}

fn stmtReadsAnyInSet(
    store: *const LirStore,
    stmt: LIR.CFStmt,
    set: *const collections.DenseMapUnmanaged(LIR.LocalId, void),
) bool {
    return switch (stmt) {
        .assign_ref => |s| set.contains(s.op.source),
        .set_local => |s| set.contains(s.value),
        .assign_low_level => |s| blk: {
            const args = store.getLocalSpan(s.args);
            for (0..args.len) |i| {
                if (set.contains(GuardedList.at(args, i))) break :blk true;
            }
            break :blk false;
        },
        .assign_call => |s| blk: {
            const args = store.getLocalSpan(s.args);
            for (0..args.len) |i| {
                if (set.contains(GuardedList.at(args, i))) break :blk true;
            }
            break :blk false;
        },
        .assign_call_erased => |s| blk: {
            const data = store.stmtRow(s.data);
            if (set.contains(data.closure)) break :blk true;
            if (data.reuse_source.get()) |rs| if (set.contains(rs)) break :blk true;
            const args = store.getLocalSpan(data.args);
            for (0..args.len) |i| {
                if (set.contains(GuardedList.at(args, i))) break :blk true;
            }
            break :blk false;
        },
        .assign_packed_erased_fn => |s| blk: {
            const data = store.stmtRow(s.data);
            if (data.capture.get()) |cap| if (set.contains(cap)) break :blk true;
            if (data.reuse.get()) |r| if (set.contains(r)) break :blk true;
            break :blk false;
        },
        .assign_list => |s| blk: {
            const elems = store.getLocalSpan(s.elems);
            for (0..elems.len) |i| {
                if (set.contains(GuardedList.at(elems, i))) break :blk true;
            }
            break :blk false;
        },
        .assign_struct => |s| blk: {
            const fields = store.getLocalSpan(s.fields);
            for (0..fields.len) |i| {
                if (set.contains(GuardedList.at(fields, i))) break :blk true;
            }
            break :blk false;
        },
        .assign_tag => |s| if (s.payload) |p| set.contains(p) else false,
        .store_struct => |s| blk: {
            if (set.contains(s.dest)) break :blk true;
            const fields = store.getLocalSpan(s.fields);
            for (0..fields.len) |i| {
                if (set.contains(GuardedList.at(fields, i))) break :blk true;
            }
            break :blk false;
        },
        .store_tag => |s| set.contains(s.dest) or (if (s.payload) |p| set.contains(p) else false),
        .incref => |s| set.contains(s.value),
        .decref => |s| set.contains(s.value),
        .decref_if_initialized => |s| set.contains(s.cond) or set.contains(s.value),
        .free => |s| set.contains(s.value),
        .switch_stmt => |s| set.contains(s.cond),
        .switch_initialized_payload => |s| set.contains(s.cond),
        .str_match => |s| set.contains(s.source),
        .str_match_set => |s| set.contains(s.source),
        .ret => |s| set.contains(s.value),
        .debug => |s| set.contains(s.message),
        .expect => |s| set.contains(s.condition),
        .expect_err => |s| set.contains(s.message),
        .crash => |s| switch (s.msg) {
            .local => |l| set.contains(l),
            .literal => false,
        },
        .dyn => true,
        .join => |s| blk: {
            const extra = store.stmtRowOrDefault(s.extra);
            const retained = store.getLocalSpan(extra.retained);
            for (0..retained.len) |i| {
                if (set.contains(GuardedList.at(retained, i))) break :blk true;
            }
            break :blk false;
        },
        .assign_literal,
        .init_uninitialized,
        .arena_enter,
        .arena_exit,
        .jump,
        .runtime_error,
        .comptime_exhaustiveness_failed,
        => false,
    };
}

/// Post-ARC scalar-only specialization for ARC-proven `list_owned_unique(unique=0x1)`.
///
/// Verified in `tools/verify_lir/verify_lir.py` #28:
/// 1. Replaces `list_owned_unique(x)` where `(unique_args & 1) != 0` with literal `1`.
/// 2. Propagates single-value constants through pure scalar aliases and scalar join
///    parameters (ignoring self-copies `p := p`) and folds constant `switch_stmt`s.
/// 3. Splices non-loop single-jump `join`s exposed by switch folding so in-place list
///    writes (`list_set_in_place_unsafe`) coalesce directly onto one stack header.
/// 4. Eliminates dead scalar self-loop join parameters (e.g. unused `list_slack_unique`
///    capacity counters) and pure scalar dead producers.
///
/// Never modifies any `incref`, `decref`, `free`, or refcounted local.
pub fn foldPostArcProvenUnique(store: *LirStore, layouts: ?*const layout_mod.Store, allocator: Allocator) Allocator.Error!u32 {
    const proc_count = store.procSpecCount();
    var total_rewrites: u32 = 0;
    for (0..proc_count) |pi| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@as(u32, @intCast(pi)));
        total_rewrites += try runPostArcScalarPipelineProc(store, layouts, proc_id, allocator, false);
    }
    return total_rewrites;
}

/// Unified single-sweep post-ARC scalar optimization pipeline over every procedure.
///
/// Combines ARC-proven `list_owned_unique` folding, non-unique scalar `list_set`
/// specialization (Z3 #121), struct join SROA / field forwarding, CFG tail-join
/// normalization, `list_get_unsafe` field-extract hoisting (Z3 #231/#249),
/// flow-sensitive scalar DCE, loop-exit bounds threading, and redundant reserve
/// elision in one canonical 3-stage per-procedure order—eliminating the old
/// second whole-program rescan and duplicate sub-passes.
pub fn runPostArcScalarPipeline(
    store: *LirStore,
    layouts: *const layout_mod.Store,
    allocator: Allocator,
) Allocator.Error!u32 {
    return runPostArcScalarPipelineParallel(store, layouts, allocator, null);
}

/// Parallel version of `runPostArcScalarPipeline`, cloning each procedure's body
/// into an isolated detached worker shard (`cloneForDetachedProcRewrite` + `BodyCloner`),
/// running the full post-ARC scalar pipeline in parallel across `executor` in LPT order,
/// and committing modified shards via `appendBodyShard` in deterministic procedure-ID
/// order so serial (`executor == null`) and parallel builds produce identical LIR.
pub fn runPostArcScalarPipelineParallel(
    store: *LirStore,
    layouts: *const layout_mod.Store,
    allocator: Allocator,
    executor: ?TaskExecutor.Executor,
) Allocator.Error!u32 {
    const proc_count = store.procSpecCount();
    if (proc_count == 0) return 0;

    const IdentityRewriter = struct {
        pub fn preserveLocal(_: *const @This(), _: LIR.LocalId) bool {
            return true;
        }
    };

    const TaskCtx = struct {
        source: *const LirStore,
        layouts: *const layout_mod.Store,
        proc: LIR.LirProcSpecId,
        shard: ?LirStore = null,
        rewrites: u32 = 0,

        fn runOnLane(self: *@This(), worker: TaskExecutor.Worker) Allocator.Error!void {
            const orig_spec = self.source.getProcSpecImmediate(self.proc);
            const orig_body = orig_spec.body.get() orelse return;

            var shard = try self.source.cloneForDetachedProcRewrite(worker.allocator, self.proc);
            errdefer shard.deinit();

            // Clone the procedure's body & join points into `shard`'s own append-only suffix
            // so every in-place mutation inside `runPostArcScalarPipelineProc` stays strictly
            // private to this lane and never touches the frozen coordinator prefix.
            var cloner = try body_clone.BodyCloner(IdentityRewriter).initWithAllocator(&shard, .{}, worker.scratch);
            defer cloner.deinit();
            const cloned_body = try cloner.cloneStmt(orig_body);
            const shard_spec = shard.getProcSpecPtr(self.proc);
            shard_spec.body = .some(cloned_body);

            const orig_joins = self.source.getJoinPointSpan(orig_spec.join_points);
            if (orig_joins.len > 0) {
                const new_joins = try worker.scratch.alloc(LIR.JoinPoint, orig_joins.len);
                defer worker.scratch.free(new_joins);
                for (0..orig_joins.len) |ji| {
                    const jp = GuardedList.at(orig_joins, ji);
                    const mapped_body = cloner.stmt_map.get(jp.body) orelse try cloner.cloneStmt(jp.body);
                    new_joins[ji] = .{
                        .id = jp.id,
                        .params = jp.params,
                        .body = mapped_body,
                    };
                }
                shard_spec.join_points = try shard.addJoinPointSpan(new_joins);
            }

            self.rewrites = try runPostArcScalarPipelineProc(&shard, self.layouts, self.proc, worker.scratch, true);
            if (self.rewrites > 0) {
                self.shard = shard;
            } else {
                shard.deinit();
            }
        }
    };

    var contexts = std.ArrayList(TaskCtx).empty;
    defer {
        for (contexts.items) |*c| if (c.shard) |*s| s.deinit();
        contexts.deinit(allocator);
    }

    for (0..proc_count) |pi| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@as(u32, @intCast(pi)));
        if (store.getProcSpecImmediate(proc_id).body.get() == null) continue;
        try contexts.append(allocator, .{ .source = store, .layouts = layouts, .proc = proc_id });
    }

    var total_rewrites: u32 = 0;

    if (contexts.items.len > 0) {
        const order = try allocator.alloc(usize, contexts.items.len);
        defer allocator.free(order);
        for (order, 0..) |*slot, i| slot.* = i;
        const SortCtx = struct {
            source: *const LirStore,
            ctxs: []const TaskCtx,
            fn lessThan(sc: @This(), a: usize, b: usize) bool {
                const wa = sc.source.getProcSpecImmediate(sc.ctxs[a].proc).frame_locals.len;
                const wb = sc.source.getProcSpecImmediate(sc.ctxs[b].proc).frame_locals.len;
                if (wa != wb) return wa > wb;
                return a < b;
            }
        };
        std.mem.sortUnstable(usize, order, SortCtx{ .source = store, .ctxs = contexts.items }, SortCtx.lessThan);

        const Batch = struct {
            pub const Error = Allocator.Error;
            source: *const LirStore,
            ctxs: []TaskCtx,
            order: []const usize,

            pub fn weight(self: *const @This(), index: usize) u64 {
                return 1 + @as(u64, self.source.getProcSpecImmediate(self.ctxs[self.order[index]].proc).frame_locals.len);
            }
            pub fn runItem(self: *@This(), index: usize, worker: TaskExecutor.Worker) Error!void {
                try self.ctxs[self.order[index]].runOnLane(worker);
            }
            pub fn commitItem(_: *@This(), _: usize) Error!void {}
        };

        var batch = Batch{ .source = store, .ctxs = contexts.items, .order = order };
        var seq_lane = TaskExecutor.LaneState.init(allocator);
        defer seq_lane.deinit();
        try TaskExecutor.runOrdered(Batch, allocator, &batch, contexts.items.len, executor, &seq_lane, .{
            .min_chunk_weight = 64,
        });

        for (contexts.items) |*c| {
            total_rewrites += c.rewrites;
            var shard = &(c.shard orelse continue);
            defer {
                shard.deinit();
                c.shard = null;
            }
            const spec = shard.getProcSpecImmediate(c.proc);
            const new_root = spec.body.get() orelse continue;
            const body_shard = shard.captureBodyShard(shard.body_prefix) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                error.InvalidBodyPrefix => base.invariant("{s}", .{"post-ARC scalar pipeline shard lost its frozen prefix"}),
                error.UnsupportedShardMetadata => base.invariant("{s}", .{"post-ARC scalar pipeline shard emitted unsupported metadata"}),
            };
            const appended = store.appendBodyShard(body_shard, new_root, spec.frame_locals, null) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                error.InvalidBodyPrefix => base.invariant("{s}", .{"post-ARC scalar pipeline commit lost its frozen prefix"}),
                error.UnsupportedShardMetadata => base.invariant("{s}", .{"post-ARC scalar pipeline commit emitted unsupported metadata"}),
            };
            store.setProcSpecBodyAndJoinPoints(c.proc, appended.root, appended.relocation.joinPointSpan(shard.body_prefix, spec.join_points));
            const dst_spec = store.getProcSpecPtr(c.proc);
            dst_spec.frame_locals = appended.frame_locals;
            dst_spec.shapes = dst_spec.shapes.merged(shard.shapes);
        }
    }

    return total_rewrites;
}

fn runPostArcScalarPipelineProc(
    store: *LirStore,
    layouts: ?*const layout_mod.Store,
    proc_id: LIR.LirProcSpecId,
    allocator: Allocator,
    specialize_list_sets: bool,
) Allocator.Error!u32 {
    var total_rewrites: u32 = 0;

    // Stage 1: Normalize & specialize ARC-proven uniqueness and remaining scalar `list_set`s.
    total_rewrites += try rewriteLte1SubWrapToEqSwitchProc(store, proc_id, allocator);
    total_rewrites += try foldPostArcProvenUniqueProc(store, layouts, proc_id, allocator);
    const spec_rw: u32 = if (specialize_list_sets)
        (if (layouts) |ls| try specializeNonUniqueScalarListSetsProc(store, ls, proc_id, allocator) else 0)
    else
        0;
    total_rewrites += spec_rw;
    total_rewrites += try elimDeadPureScalarCyclesProc(store, layouts, proc_id, allocator);
    total_rewrites += try elimRedundantBitmasksProc(store, proc_id, allocator);

    // Stage 2: Aggregate SROA, struct field forwarding, and CFG normalization.
    var sroa_sfwd_rw: u32 = 0;
    if (layouts) |ls| {
        sroa_sfwd_rw += try scalarizePureStructJoinParamsProc(store, ls, proc_id, allocator);
        sroa_sfwd_rw += try forwardPostArcStructFieldsProc(store, ls, proc_id, allocator);
        total_rewrites += sroa_sfwd_rw;
        if (sroa_sfwd_rw > 0) {
            total_rewrites += try foldPostArcProvenUniqueProc(store, layouts, proc_id, allocator);
        }
    }
    const coll_rw = try collapseForwardingJoinsProc(store, proc_id, allocator);
    total_rewrites += coll_rw;
    var tail_iter: usize = 0;
    var tail_rewrites: u32 = 0;
    while (tail_iter < 3) : (tail_iter += 1) {
        const t_rw = try inlineTinyTailJoinsProc(store, layouts, proc_id, allocator);
        tail_rewrites += t_rw;
        total_rewrites += t_rw;
        if (t_rw == 0) break;
    }
    const fwd_rw = try forwardChainedSetLocalsProc(store, layouts, proc_id, allocator);
    total_rewrites += fwd_rw;
    if (spec_rw > 0 or coll_rw > 0 or tail_rewrites > 0 or fwd_rw > 0) {
        // Re-fold constants, aliases, and single-jump joins exposed by list_set
        // specialization, join collapsing, tail-join inlining, and set_local forwarding.
        total_rewrites += try foldPostArcProvenUniqueProc(store, layouts, proc_id, allocator);
    }
    // Z3 #231/#249: run field-extract hoisting ONCE after join collapsing & tail-join
    // inlining have exposed short-circuit `and` branches directly after `list_get_unsafe`.
    const hlg_rw: u32 = if (layouts) |ls|
        try hoistListGetFieldExtractsProc(store, ls, proc_id, allocator)
    else
        0;
    total_rewrites += hlg_rw;

    // Stage 3: Flow-sensitive DCE, loop-exit bounds threading, final cycle sweep & reserve elision.
    const fs_dce_rw = try elimFlowSensitiveDeadPureScalarsProc(store, layouts, proc_id, allocator);
    total_rewrites += fs_dce_rw;
    if (fs_dce_rw > 0) {
        total_rewrites += try foldPostArcProvenUniqueProc(store, layouts, proc_id, allocator);
    }
    const thread_rw = try threadLoopExitBoundsCheckProc(store, layouts, proc_id, allocator);
    total_rewrites += thread_rw;
    if (thread_rw > 0) {
        total_rewrites += try elimFlowSensitiveDeadPureScalarsProc(store, layouts, proc_id, allocator);
    }
    total_rewrites += try sinkPureStrBytePastJoinProc(store, layouts, proc_id, allocator);
    if (spec_rw > 0 or sroa_sfwd_rw > 0 or coll_rw > 0 or tail_rewrites > 0 or fwd_rw > 0 or hlg_rw > 0 or fs_dce_rw > 0 or thread_rw > 0) {
        total_rewrites += try elimDeadPureScalarCyclesProc(store, layouts, proc_id, allocator);
    }
    try eliminateRedundantListReserves(store, proc_id, allocator);
    if (total_rewrites > 0) {
        try rebuildProcJoinPoints(allocator, store, proc_id);
    }
    return total_rewrites;
}

/// Rebuild `LirProcSpec.join_points` from live `.join` statements reachable from
/// `proc_id`'s body so post-ARC rewrites (`sinkPureStrBytePastJoinProc`,
/// `scalarizePureStructJoinParamsProc`, edge rewrites) keep `join_points` in exact
/// lockstep with every `CFStmt.join.body` and `CFStmt.join.params`.
fn rebuildProcJoinPoints(
    allocator: Allocator,
    store: *LirStore,
    proc_id: LIR.LirProcSpecId,
) Allocator.Error!void {
    const root = store.getProcSpecImmediate(proc_id).body.get() orelse {
        store.getProcSpecPtr(proc_id).join_points = LIR.JoinPointSpan.empty();
        return;
    };
    var seen = collections.DenseMap(LIR.CFStmtId, void).init(allocator);
    defer seen.deinit();
    var work = std.ArrayList(LIR.CFStmtId).empty;
    defer work.deinit(allocator);
    var joins = std.ArrayList(LIR.JoinPoint).empty;
    defer joins.deinit(allocator);

    try seen.put(root, {});
    try work.append(allocator, root);
    const PushCtx = struct {
        seen: *collections.DenseMap(LIR.CFStmtId, void),
        work: *std.ArrayList(LIR.CFStmtId),
        allocator: Allocator,
        err: ?Allocator.Error = null,
        fn visit(self: *@This(), succ: LIR.CFStmtId) void {
            if (self.err != null) return;
            const gop = self.seen.getOrPut(succ) catch |e| {
                self.err = e;
                return;
            };
            if (!gop.found_existing) {
                self.work.append(self.allocator, succ) catch |e| {
                    self.err = e;
                };
            }
        }
    };
    while (work.pop()) |sid| {
        const sp = store.getCFStmtImmediate(sid);
        if (sp.* == .join) {
            try joins.append(allocator, .{ .id = sp.join.id, .params = sp.join.params, .body = sp.join.body });
        }
        var pctx: PushCtx = .{ .seen = &seen, .work = &work, .allocator = allocator };
        body_clone.forEachSuccessor(store, sp, .{ .switch_edges = .arms_only, .join_body = true }, &pctx, PushCtx.visit);
        if (pctx.err) |e| return e;
    }
    if (joins.items.len == 0) {
        store.getProcSpecPtr(proc_id).join_points = LIR.JoinPointSpan.empty();
        return;
    }
    std.mem.sort(LIR.JoinPoint, joins.items, {}, struct {
        fn lt(_: void, a: LIR.JoinPoint, b: LIR.JoinPoint) bool {
            return @backingInt(a.id) < @backingInt(b.id);
        }
    }.lt);
    const span = try store.addJoinPointSpan(joins.items);
    store.getProcSpecPtr(proc_id).join_points = span;
}

/// Z3-proven (`verify_peepholes.py` #121) post-ARC specialization of non-unique
/// non-refcounted scalar `list_set(list, idx, elem)` sites into an explicit LIR
/// `list_owned_unique` check guarding `list_set_in_place_unsafe` (hot) vs `list_set` (cold).
///
/// Eliminates millions of C builtin calls (`roc_builtins_list_set` + `memmove`) in
/// non-loop procedures like `BtMatchfinder.get_matches` and `BtMatchfinder.skip_byte`
/// whose list arguments were initialized from immortal static data on iteration 0 and
/// become uniquely owned heap lists on all subsequent iterations.
fn specializeNonUniqueScalarListSetsProc(
    store: *LirStore,
    layouts: *const layout_mod.Store,
    proc_id: LIR.LirProcSpecId,
    allocator: Allocator,
) Allocator.Error!u32 {
    const body = store.getProcSpec(proc_id).body.get() orelse return 0;

    var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
    defer seen.deinit(allocator);
    var stack: std.ArrayList(LIR.CFStmtId) = .empty;
    defer stack.deinit(allocator);
    var switch_defaults: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
    defer switch_defaults.deinit(allocator);
    var candidates: std.ArrayList(LIR.CFStmtId) = .empty;
    defer candidates.deinit(allocator);

    const pushChild = struct {
        fn go(
            s_map: *collections.DenseMapUnmanaged(LIR.CFStmtId, void),
            stk: *std.ArrayList(LIR.CFStmtId),
            alloc: Allocator,
            sid: LIR.CFStmtId,
        ) Allocator.Error!void {
            if (!s_map.contains(sid)) {
                try s_map.put(alloc, sid, {});
                try stk.append(alloc, sid);
            }
        }
    }.go;

    var max_join_id: u32 = 0;
    try seen.put(allocator, body, {});
    try stack.append(allocator, body);
    while (stack.pop()) |sid| {
        const stmt = store.getCFStmtImmediate(sid).*;
        switch (stmt) {
            .assign_low_level => |s| {
                if (s.op == .list_set) {
                    const extra = store.stmtRowOrDefault(s.extra);
                    const args = store.getLocalSpan(s.args);
                    if (!extra.dyn_elem_desc and (extra.unique_args & 1) == 0 and args.len == 3) {
                        const list_arg = GuardedList.at(args, 0);
                        const target_local = store.getLocal(s.target);
                        if (target_local.dyn == null and store.getLocal(list_arg).dyn == null) {
                            const lval = layouts.getLayout(target_local.layout_idx);
                            if (lval.tag == .list) {
                                const abi = layouts.builtinListAbi(target_local.layout_idx);
                                if (abi.elem_size > 0 and !abi.contains_refcounted) {
                                    try candidates.append(allocator, sid);
                                }
                            }
                        }
                    }
                }
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_literal => |s| try pushChild(&seen, &stack, allocator, s.next),
            .assign_ref => |s| try pushChild(&seen, &stack, allocator, s.next),
            .assign_call => |s| {
                if (store.stmtRowOrDefault(s.extra).frame_call == .ordinary) {
                    try pushChild(&seen, &stack, allocator, s.next);
                }
            },
            .assign_call_erased => |s| try pushChild(&seen, &stack, allocator, s.next),
            .assign_packed_erased_fn => |s| try pushChild(&seen, &stack, allocator, s.next),
            .assign_list => |s| try pushChild(&seen, &stack, allocator, s.next),
            .assign_struct => |s| try pushChild(&seen, &stack, allocator, s.next),
            .assign_tag => |s| try pushChild(&seen, &stack, allocator, s.next),
            .set_local => |s| try pushChild(&seen, &stack, allocator, s.next),
            .init_uninitialized => |s| try pushChild(&seen, &stack, allocator, s.next),
            .dyn => |s| try pushChild(&seen, &stack, allocator, s.next),
            .store_struct => |s| try pushChild(&seen, &stack, allocator, s.next),
            .store_tag => |s| try pushChild(&seen, &stack, allocator, s.next),
            .incref => |s| try pushChild(&seen, &stack, allocator, s.next),
            .decref => |s| try pushChild(&seen, &stack, allocator, s.next),
            .decref_if_initialized => |s| try pushChild(&seen, &stack, allocator, s.next),
            .free => |s| try pushChild(&seen, &stack, allocator, s.next),
            inline .arena_enter, .arena_exit => |s| try pushChild(&seen, &stack, allocator, s.next),
            .debug => |s| try pushChild(&seen, &stack, allocator, s.next),
            .expect => |s| try pushChild(&seen, &stack, allocator, s.next),
            .switch_stmt => |s| {
                try switch_defaults.put(allocator, s.default_branch, {});
                const brs = store.getCFSwitchBranches(s.branches);
                for (0..brs.len) |i| try pushChild(&seen, &stack, allocator, GuardedList.at(brs, i).body);
                try pushChild(&seen, &stack, allocator, s.default_branch);
            },
            .switch_initialized_payload => |s| {
                try pushChild(&seen, &stack, allocator, s.initialized_branch);
                try pushChild(&seen, &stack, allocator, s.uninitialized_branch);
            },
            .join => |s| {
                const jid = @backingInt(s.id);
                if (jid >= max_join_id) max_join_id = jid + 1;
                try pushChild(&seen, &stack, allocator, s.body);
                try pushChild(&seen, &stack, allocator, s.remainder);
            },
            .str_match => |s| {
                try pushChild(&seen, &stack, allocator, s.on_match);
                try pushChild(&seen, &stack, allocator, s.on_miss);
            },
            .str_match_set => |s| {
                const arms = store.getStrMatchArms(s.arms);
                for (0..arms.len) |i| {
                    try pushChild(&seen, &stack, allocator, GuardedList.at(arms, i).on_match);
                }
                try pushChild(&seen, &stack, allocator, s.on_miss);
            },
            .jump, .ret, .crash, .expect_err, .runtime_error, .comptime_exhaustiveness_failed => {},
        }
    }

    if (candidates.items.len == 0) return 0;

    var new_locals: std.ArrayList(LIR.LocalId) = .empty;
    defer new_locals.deinit(allocator);
    var changes: u32 = 0;

    for (candidates.items) |sid| {
        // Never re-specialize a `list_set` that is already the cold default arm of a switch
        // (such as `loop_append_promote.rewriteSetSite`'s slow path).
        if (switch_defaults.contains(sid)) continue;
        const s = store.getCFStmtImmediate(sid).assign_low_level;
        const origin = store.stmtOrigin(sid);
        const list_arg = GuardedList.at(store.getLocalSpan(s.args), 0);

        const owned_local = try store.addLocal(.{ .layout_idx = .u64 });
        try new_locals.append(allocator, owned_local);

        const join_id: LIR.JoinPointId = @fromBackingInt(max_join_id);
        max_join_id += 1;

        const hot_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
        const hot_set = try store.addCFStmt(.{ .assign_low_level = .{
            .target = s.target,
            .op = .list_set_in_place_unsafe,
            .rc_effect = try store.addRcEffect(LowLevel.list_set_in_place_unsafe.rcEffect()),
            .args = s.args,
            .next = hot_jump,
        } }, origin);

        const cold_jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, origin);
        const cold_set = try store.addCFStmt(.{ .assign_low_level = .{
            .target = s.target,
            .op = .list_set,
            .rc_effect = s.rc_effect,
            .args = s.args,
            .extra = s.extra,
            .next = cold_jump,
        } }, origin);

        const branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = hot_set }});
        const dispatch = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = owned_local,
            .branches = branches,
            .default_branch = cold_set,
            .default_is_cold = true,
            .continuation = null,
        } }, origin);

        const join_stmt = try store.addCFStmt(.{ .join = .{
            .id = join_id,
            .params = try store.addLocalSpan(&.{}),
            .body = s.next,
            .remainder = dispatch,
        } }, origin);

        try store.replaceCFStmt(sid, .{ .assign_low_level = .{
            .target = owned_local,
            .op = .list_owned_unique,
            .rc_effect = try store.addRcEffect(LowLevel.list_owned_unique.rcEffect()),
            .args = try store.addLocalSpan(&.{list_arg}),
            .next = join_stmt,
        } }, origin);
        changes += 1;
    }

    if (new_locals.items.len > 0) {
        const proc = store.getProcSpecImmediate(proc_id);
        const old = store.getLocalSpan(proc.frame_locals);
        var merged = try std.ArrayList(LIR.LocalId).initCapacity(allocator, old.len + new_locals.items.len);
        defer merged.deinit(allocator);
        for (0..old.len) |i| merged.appendAssumeCapacity(GuardedList.at(old, i));
        merged.appendSliceAssumeCapacity(new_locals.items);
        const lessThan = struct {
            fn f(_: void, a: LIR.LocalId, b: LIR.LocalId) bool {
                return @backingInt(a) < @backingInt(b);
            }
        }.f;
        std.mem.sort(LIR.LocalId, merged.items, {}, lessThan);
        var unique_len: usize = 0;
        for (merged.items) |loc| {
            if (unique_len == 0 or merged.items[unique_len - 1] != loc) {
                merged.items[unique_len] = loc;
                unique_len += 1;
            }
        }
        const merged_span = try store.addLocalSpan(merged.items[0..unique_len]);
        store.getProcSpecPtr(proc_id).frame_locals = merged_span;
    }
    return changes;
}

/// Z3-proven (`verify_peepholes.py` #130) unsigned upper-bound propagation and
/// redundant bitmask elimination (`x & ((1 << k) - 1) -> x` when `ub(x) <= (1 << k) - 1`).
///
/// Propagates exact unsigned upper bounds in O(V + E) through literals, unsigned
/// widening casts, `num_bitwise_and`, logical right shifts (`num_shift_right_zf_by`
/// by constant), `assign_ref(.local)`, and `set_local` (taking `max` across all
/// writes to a local / loop-carried join param). Any other definition (proc arg,
/// load, arithmetic, call, etc.) conservatively sets `ub = layout_max`.
fn elimRedundantBitmasksProc(
    store: *LirStore,
    proc_id: LIR.LirProcSpecId,
    allocator: Allocator,
) Allocator.Error!u32 {
    const proc = store.getProcSpec(proc_id);
    const body = proc.body.get() orelse return 0;

    var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
    defer seen.deinit(allocator);
    var stack: std.ArrayList(LIR.CFStmtId) = .empty;
    defer stack.deinit(allocator);
    var all_stmts: std.ArrayList(LIR.CFStmtId) = .empty;
    defer all_stmts.deinit(allocator);

    try stack.append(allocator, body);
    while (stack.pop()) |sid| {
        if ((try seen.getOrPut(allocator, sid)).found_existing) continue;
        try all_stmts.append(allocator, sid);
        const st = store.getCFStmtImmediate(sid);
        switch (st.*) {
            .assign_literal => |s| try stack.append(allocator, s.next),
            .init_uninitialized => |s| try stack.append(allocator, s.next),
            .set_local => |s| try stack.append(allocator, s.next),
            .assign_ref => |s| try stack.append(allocator, s.next),
            .assign_low_level => |s| try stack.append(allocator, s.next),
            .assign_call => |s| try stack.append(allocator, s.next),
            .assign_call_erased => |s| try stack.append(allocator, s.next),
            .assign_packed_erased_fn => |s| try stack.append(allocator, s.next),
            .assign_list => |s| try stack.append(allocator, s.next),
            .assign_struct => |s| try stack.append(allocator, s.next),
            .assign_tag => |s| try stack.append(allocator, s.next),
            .store_struct => |s| try stack.append(allocator, s.next),
            .store_tag => |s| try stack.append(allocator, s.next),
            .incref => |s| try stack.append(allocator, s.next),
            .decref => |s| try stack.append(allocator, s.next),
            .decref_if_initialized => |s| try stack.append(allocator, s.next),
            .free => |s| try stack.append(allocator, s.next),
            inline .arena_enter, .arena_exit => |s| try stack.append(allocator, s.next),
            .debug => |s| try stack.append(allocator, s.next),
            .expect => |s| try stack.append(allocator, s.next),
            .dyn => |s| try stack.append(allocator, s.next),
            .join => |s| {
                try stack.append(allocator, s.body);
                try stack.append(allocator, s.remainder);
            },
            .switch_stmt => |s| {
                const brs = store.getCFSwitchBranches(s.branches);
                for (0..brs.len) |i| try stack.append(allocator, GuardedList.at(brs, i).body);
                try stack.append(allocator, s.default_branch);
            },
            .switch_initialized_payload => |s| {
                try stack.append(allocator, s.uninitialized_branch);
                try stack.append(allocator, s.initialized_branch);
            },
            .str_match => |s| {
                try stack.append(allocator, s.on_miss);
                try stack.append(allocator, s.on_match);
            },
            .str_match_set => |s| {
                const arms = store.getStrMatchArms(s.arms);
                for (0..arms.len) |i| try stack.append(allocator, GuardedList.at(arms, i).on_match);
                try stack.append(allocator, s.on_miss);
            },
            .jump, .ret, .crash, .runtime_error, .comptime_exhaustiveness_failed, .expect_err => {},
        }
    }

    // Track exact single-def constant unsigned integer literals and conservative upper bounds.
    var const_val: collections.DenseMapUnmanaged(LIR.LocalId, u64) = .{};
    defer const_val.deinit(allocator);
    var multi_def: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
    defer multi_def.deinit(allocator);
    var ub: collections.DenseMapUnmanaged(LIR.LocalId, u64) = .{};
    defer ub.deinit(allocator);

    const unsignedLayoutMax = struct {
        fn get(l: layout_mod.Idx) ?u64 {
            if (l == .u8) return 0xFF;
            if (l == .u16) return 0xFFFF;
            if (l == .u32) return 0xFFFF_FFFF;
            if (l == .u64) return std.math.maxInt(u64);
            return null;
        }
    }.get;

    const raiseUb = struct {
        fn run(map: *collections.DenseMapUnmanaged(LIR.LocalId, u64), alloc: Allocator, lid: LIR.LocalId, v: u64) Allocator.Error!bool {
            const gop = try map.getOrPut(alloc, lid);
            if (!gop.found_existing) {
                gop.value_ptr.* = v;
                return true;
            }
            if (v > gop.value_ptr.*) {
                gop.value_ptr.* = v;
                return true;
            }
            return false;
        }
    }.run;

    // Procedure arguments have unknown values up to their layout maximum.
    const args = store.getLocalSpan(proc.args);
    for (0..args.len) |i| {
        const a = GuardedList.at(args, i);
        try multi_def.put(allocator, a, {});
        if (unsignedLayoutMax(store.getLocal(a).layout_idx)) |mx| {
            _ = try raiseUb(&ub, allocator, a, mx);
        }
    }

    // First pass: collect single-def unsigned literals and mark multi-def / unknown defs.
    for (all_stmts.items) |sid| {
        const st = store.getCFStmtImmediate(sid);
        switch (st.*) {
            .assign_literal => |s| {
                const l = store.getLocal(s.target);
                if (l.dyn != null) continue;
                if (unsignedLayoutMax(l.layout_idx)) |mx| {
                    const v_opt: ?u64 = switch (s.value) {
                        .i64_literal => |lit| @as(u64, @bitCast(lit.value)) & mx,
                        .i128_literal => |lid| blk_v: {
                            const iv = store.stmtRow(lid).value;
                            if (iv >= 0 and iv <= @as(i128, mx)) break :blk_v @intCast(iv);
                            break :blk_v null;
                        },
                        .f64_literal, .f32_literal, .dec_literal, .str_literal, .static_data, .bytes_literal, .proc_ref => null,
                    };
                    if (v_opt) |v| {
                        if (!multi_def.contains(s.target)) {
                            const gop = try const_val.getOrPut(allocator, s.target);
                            if (gop.found_existing and gop.value_ptr.* != v) {
                                _ = const_val.remove(s.target);
                                try multi_def.put(allocator, s.target, {});
                            } else {
                                gop.value_ptr.* = v;
                            }
                        }
                        _ = try raiseUb(&ub, allocator, s.target, v);
                    } else {
                        try multi_def.put(allocator, s.target, {});
                        _ = const_val.remove(s.target);
                        _ = try raiseUb(&ub, allocator, s.target, mx);
                    }
                }
            },
            .set_local => |s| {
                try multi_def.put(allocator, s.target, {});
                _ = const_val.remove(s.target);
            },
            .init_uninitialized => |s| {
                try multi_def.put(allocator, s.target, {});
                _ = const_val.remove(s.target);
            },
            .join => |s| {
                const jps = store.getLocalSpan(s.params);
                for (0..jps.len) |i| {
                    const p = GuardedList.at(jps, i);
                    try multi_def.put(allocator, p, {});
                    _ = const_val.remove(p);
                }
            },
            .assign_ref => |s| {
                try multi_def.put(allocator, s.target, {});
                _ = const_val.remove(s.target);
                if (s.op.kind != .local) {
                    if (unsignedLayoutMax(store.getLocal(s.target).layout_idx)) |mx| {
                        _ = try raiseUb(&ub, allocator, s.target, mx);
                    }
                }
            },
            .assign_low_level => |s| {
                try multi_def.put(allocator, s.target, {});
                _ = const_val.remove(s.target);
                const handled = (s.op == .num_bitwise_and or
                    s.op == .num_shift_right_zf_by or
                    s.op == .u8_to_u16 or s.op == .u8_to_u32 or s.op == .u8_to_u64 or
                    s.op == .u16_to_u32 or s.op == .u16_to_u64 or
                    s.op == .u32_to_u64) and s.extra == .none;
                if (!handled) {
                    if (unsignedLayoutMax(store.getLocal(s.target).layout_idx)) |mx| {
                        _ = try raiseUb(&ub, allocator, s.target, mx);
                    }
                }
            },
            .assign_call => |s| {
                try multi_def.put(allocator, s.target, {});
                _ = const_val.remove(s.target);
                if (unsignedLayoutMax(store.getLocal(s.target).layout_idx)) |mx| _ = try raiseUb(&ub, allocator, s.target, mx);
            },
            .assign_call_erased => |s| {
                try multi_def.put(allocator, s.target, {});
                _ = const_val.remove(s.target);
                if (unsignedLayoutMax(store.getLocal(s.target).layout_idx)) |mx| _ = try raiseUb(&ub, allocator, s.target, mx);
            },
            .assign_packed_erased_fn => |s| {
                try multi_def.put(allocator, s.target, {});
                _ = const_val.remove(s.target);
                if (unsignedLayoutMax(store.getLocal(s.target).layout_idx)) |mx| _ = try raiseUb(&ub, allocator, s.target, mx);
            },
            .assign_list => |s| {
                try multi_def.put(allocator, s.target, {});
                _ = const_val.remove(s.target);
                if (unsignedLayoutMax(store.getLocal(s.target).layout_idx)) |mx| _ = try raiseUb(&ub, allocator, s.target, mx);
            },
            .assign_struct => |s| {
                try multi_def.put(allocator, s.target, {});
                _ = const_val.remove(s.target);
                if (unsignedLayoutMax(store.getLocal(s.target).layout_idx)) |mx| _ = try raiseUb(&ub, allocator, s.target, mx);
            },
            .assign_tag => |s| {
                try multi_def.put(allocator, s.target, {});
                _ = const_val.remove(s.target);
                if (unsignedLayoutMax(store.getLocal(s.target).layout_idx)) |mx| _ = try raiseUb(&ub, allocator, s.target, mx);
            },
            .store_struct => |s| {
                try multi_def.put(allocator, s.dest, {});
                _ = const_val.remove(s.dest);
                if (unsignedLayoutMax(store.getLocal(s.dest).layout_idx)) |mx| _ = try raiseUb(&ub, allocator, s.dest, mx);
            },
            .store_tag => |s| {
                try multi_def.put(allocator, s.dest, {});
                _ = const_val.remove(s.dest);
                if (unsignedLayoutMax(store.getLocal(s.dest).layout_idx)) |mx| _ = try raiseUb(&ub, allocator, s.dest, mx);
            },
            .switch_initialized_payload => |s| {
                try multi_def.put(allocator, s.payload, {});
                _ = const_val.remove(s.payload);
                if (unsignedLayoutMax(store.getLocal(s.payload).layout_idx)) |mx| _ = try raiseUb(&ub, allocator, s.payload, mx);
            },
            .incref, .decref, .decref_if_initialized, .free, .arena_enter, .arena_exit, .debug, .expect, .dyn, .switch_stmt, .str_match, .str_match_set, .jump, .ret, .crash, .runtime_error, .comptime_exhaustiveness_failed, .expect_err => {},
        }
    }

    // Fixed-point upper-bound propagation (monotone non-decreasing, bounded by layout max).
    var round: usize = 0;
    while (round < 8) : (round += 1) {
        var changed = false;
        for (all_stmts.items) |sid| {
            const st = store.getCFStmtImmediate(sid);
            switch (st.*) {
                .set_local => |s| {
                    const tl = store.getLocal(s.target);
                    if (tl.dyn != null) continue;
                    const mx = unsignedLayoutMax(tl.layout_idx) orelse continue;
                    const src_ub = ub.get(s.value) orelse mx;
                    if (try raiseUb(&ub, allocator, s.target, @min(src_ub, mx))) changed = true;
                },
                .assign_ref => |s| {
                    if (s.op.kind != .local) continue;
                    const tl = store.getLocal(s.target);
                    if (tl.dyn != null) continue;
                    const mx = unsignedLayoutMax(tl.layout_idx) orelse continue;
                    const src_ub = ub.get(s.op.source) orelse mx;
                    if (try raiseUb(&ub, allocator, s.target, @min(src_ub, mx))) changed = true;
                },
                .assign_low_level => |s| {
                    if (s.extra != .none) continue;
                    const tl = store.getLocal(s.target);
                    if (tl.dyn != null) continue;
                    const mx = unsignedLayoutMax(tl.layout_idx) orelse continue;
                    const ll_args = store.getLocalSpan(s.args);
                    if (s.op == .u8_to_u16 or s.op == .u8_to_u32 or s.op == .u8_to_u64) {
                        if (ll_args.len == 1) {
                            const src_ub = ub.get(GuardedList.at(ll_args, 0)) orelse 0xFF;
                            if (try raiseUb(&ub, allocator, s.target, @min(src_ub, 0xFF))) changed = true;
                        }
                    } else if (s.op == .u16_to_u32 or s.op == .u16_to_u64) {
                        if (ll_args.len == 1) {
                            const src_ub = ub.get(GuardedList.at(ll_args, 0)) orelse 0xFFFF;
                            if (try raiseUb(&ub, allocator, s.target, @min(src_ub, 0xFFFF))) changed = true;
                        }
                    } else if (s.op == .u32_to_u64) {
                        if (ll_args.len == 1) {
                            const src_ub = ub.get(GuardedList.at(ll_args, 0)) orelse 0xFFFF_FFFF;
                            if (try raiseUb(&ub, allocator, s.target, @min(src_ub, 0xFFFF_FFFF))) changed = true;
                        }
                    } else if (s.op == .num_bitwise_and) {
                        if (ll_args.len == 2) {
                            const a_ub = ub.get(GuardedList.at(ll_args, 0)) orelse mx;
                            const b_ub = ub.get(GuardedList.at(ll_args, 1)) orelse mx;
                            if (try raiseUb(&ub, allocator, s.target, @min(a_ub, b_ub))) changed = true;
                        }
                    } else if (s.op == .num_shift_right_zf_by) {
                        if (ll_args.len == 2) {
                            const x_id = GuardedList.at(ll_args, 0);
                            const sh_id = GuardedList.at(ll_args, 1);
                            const bits: u64 = if (tl.layout_idx == .u8) 8 else if (tl.layout_idx == .u16) 16 else if (tl.layout_idx == .u32) 32 else 64;
                            const res_ub = if (const_val.get(sh_id)) |sh| blk_sh: {
                                if (sh < bits) {
                                    const x_ub = ub.get(x_id) orelse mx;
                                    break :blk_sh x_ub >> @as(u6, @intCast(sh));
                                }
                                break :blk_sh mx;
                            } else mx;
                            if (try raiseUb(&ub, allocator, s.target, res_ub)) changed = true;
                        }
                    }
                },
                .assign_literal, .init_uninitialized, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .incref, .decref, .decref_if_initialized, .free, .arena_enter, .arena_exit, .debug, .expect, .dyn, .join, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .jump, .ret, .crash, .runtime_error, .comptime_exhaustiveness_failed, .expect_err => {},
            }
        }
        if (!changed) break;
    }

    // Rewrite redundant `num_bitwise_and(x, (1<<k)-1) -> assign_ref(.local, x)`.
    var rewrites: u32 = 0;
    for (all_stmts.items) |sid| {
        const st_ptr = store.getCFStmtPtr(sid);
        if (st_ptr.* != .assign_low_level) continue;
        const s = st_ptr.assign_low_level;
        if (s.op != .num_bitwise_and or s.extra != .none) continue;
        const tl = store.getLocal(s.target);
        if (tl.dyn != null or unsignedLayoutMax(tl.layout_idx) == null) continue;
        const ll_args = store.getLocalSpan(s.args);
        if (ll_args.len != 2) continue;
        const lhs = GuardedList.at(ll_args, 0);
        const rhs = GuardedList.at(ll_args, 1);
        if (store.getLocal(lhs).layout_idx != tl.layout_idx or store.getLocal(rhs).layout_idx != tl.layout_idx) continue;

        var keep_arg: ?LIR.LocalId = null;
        if (const_val.get(rhs)) |mask| {
            if (mask < std.math.maxInt(u64) and (mask & (mask +% 1)) == 0) {
                if (ub.get(lhs)) |lub| {
                    if (lub <= mask) keep_arg = lhs;
                }
            }
        }
        if (keep_arg == null) {
            if (const_val.get(lhs)) |mask| {
                if (mask < std.math.maxInt(u64) and (mask & (mask +% 1)) == 0) {
                    if (ub.get(rhs)) |rub| {
                        if (rub <= mask) keep_arg = rhs;
                    }
                }
            }
        }
        if (keep_arg) |src| {
            st_ptr.* = .{ .assign_ref = .{
                .target = s.target,
                .op = .{ .kind = .local, .source = src },
                .next = s.next,
            } };
            rewrites += 1;
        }
    }
    return rewrites;
}

/// Z3-proven (`verify_peepholes.py` #123) backward-liveness elimination of dead
/// pure-scalar copy cycles and unused loop-carried scalar join parameters (e.g.,
/// multi-hop `list_slack_unique` / `list_owned_unique` cycles threading through
/// nested `RangeProve` loop-guard joins in `BtMatchfinder.get_matches`).
///
/// Computes exact backward liveness over pure scalar locals:
/// 1. Every pure scalar local read by any non-copy statement (arithmetic, compare,
///    switch, call, return, store, struct/tag/list build, etc.) is marked LIVE.
/// 2. Liveness propagates backward along pure scalar `set_local(dst, src)` and
///    `assign_ref(.local, dst, src)` edges to fixpoint in O(V + E).
/// 3. Any non-arg pure scalar local not marked LIVE is dead: all pure scalar
///    `set_local` / `assign_ref(.local)` / `assign_literal` / `list_slack_unique` /
///    `list_owned_unique` definitions of it are spliced out, and it is pruned from
///    `join.params` (for joins with empty `maybe_uninitialized_params` and `retained`).
fn elimDeadPureScalarCyclesProc(
    store: *LirStore,
    layouts: ?*const layout_mod.Store,
    proc_id: LIR.LirProcSpecId,
    allocator: Allocator,
) Allocator.Error!u32 {
    const proc = store.getProcSpec(proc_id);
    const body = proc.body.get() orelse return 0;

    var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
    defer seen.deinit(allocator);
    var stack: std.ArrayList(LIR.CFStmtId) = .empty;
    defer stack.deinit(allocator);
    var all_stmts: std.ArrayList(LIR.CFStmtId) = .empty;
    defer all_stmts.deinit(allocator);

    const pushChild = struct {
        fn go(
            s_map: *collections.DenseMapUnmanaged(LIR.CFStmtId, void),
            stk: *std.ArrayList(LIR.CFStmtId),
            alloc: Allocator,
            sid: LIR.CFStmtId,
        ) Allocator.Error!void {
            if (!s_map.contains(sid)) {
                try s_map.put(alloc, sid, {});
                try stk.append(alloc, sid);
            }
        }
    }.go;

    var live: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
    defer live.deinit(allocator);
    var live_work: std.ArrayList(LIR.LocalId) = .empty;
    defer live_work.deinit(allocator);

    // Reverse copy edges: `dst -> list of src` for pure-scalar `set_local` / `assign_ref(.local)`.
    const CopyEdge = struct { dst: LIR.LocalId, src: LIR.LocalId };
    var copy_edges: std.ArrayList(CopyEdge) = .empty;
    defer copy_edges.deinit(allocator);

    const markLive = struct {
        fn go(
            lset: *collections.DenseMapUnmanaged(LIR.LocalId, void),
            lwork: *std.ArrayList(LIR.LocalId),
            alloc: Allocator,
            loc: LIR.LocalId,
        ) Allocator.Error!void {
            if (!lset.contains(loc)) {
                try lset.put(alloc, loc, {});
                try lwork.append(alloc, loc);
            }
        }
    }.go;

    const isPureDeadElimLowLevel = struct {
        fn ok(op: LowLevel) bool {
            return isPureNonTrappingBinOp(op) or
                op == .num_shift_left_by or
                op == .num_shift_right_by or
                op == .num_shift_right_zf_by or
                op == .num_bitwise_not or
                op == .bool_not or
                op == .bool_likely or
                op == .list_len or
                op == .list_capacity or
                op == .list_slack_unique or
                op == .list_owned_unique or
                op == .u8_to_i8_wrap or op == .u8_to_i16 or op == .u8_to_i32 or op == .u8_to_i64 or
                op == .u8_to_u16 or op == .u8_to_u32 or op == .u8_to_u64 or
                op == .i8_to_i16 or op == .i8_to_i32 or op == .i8_to_i64 or
                op == .i8_to_u8_wrap or op == .i8_to_u16_wrap or op == .i8_to_u32_wrap or op == .i8_to_u64_wrap or
                op == .u16_to_i8_wrap or op == .u16_to_i16_wrap or op == .u16_to_i32 or op == .u16_to_i64 or
                op == .u16_to_u8_wrap or op == .u16_to_u32 or op == .u16_to_u64 or
                op == .i16_to_i8_wrap or op == .i16_to_i32 or op == .i16_to_i64 or
                op == .i16_to_u8_wrap or op == .i16_to_u16_wrap or op == .i16_to_u32_wrap or op == .i16_to_u64_wrap or
                op == .u32_to_i8_wrap or op == .u32_to_i16_wrap or op == .u32_to_i32_wrap or op == .u32_to_i64 or
                op == .u32_to_u8_wrap or op == .u32_to_u16_wrap or op == .u32_to_u64 or
                op == .i32_to_i8_wrap or op == .i32_to_i16_wrap or op == .i32_to_i64 or
                op == .i32_to_u8_wrap or op == .i32_to_u16_wrap or op == .i32_to_u32_wrap or op == .i32_to_u64_wrap or
                op == .u64_to_i8_wrap or op == .u64_to_i16_wrap or op == .u64_to_i32_wrap or op == .u64_to_i64_wrap or
                op == .u64_to_u8_wrap or op == .u64_to_u16_wrap or op == .u64_to_u32_wrap or
                op == .i64_to_i8_wrap or op == .i64_to_i16_wrap or op == .i64_to_i32_wrap or
                op == .i64_to_u8_wrap or op == .i64_to_u16_wrap or op == .i64_to_u32_wrap or op == .i64_to_u64_wrap;
        }
    }.ok;

    // Proc arguments stay live so parameter binding is never perturbed.
    const proc_args = store.getLocalSpan(proc.args);
    for (0..proc_args.len) |i| {
        try markLive(&live, &live_work, allocator, GuardedList.at(proc_args, i));
    }

    try seen.put(allocator, body, {});
    try stack.append(allocator, body);
    while (stack.pop()) |sid| {
        try all_stmts.append(allocator, sid);
        const stmt = store.getCFStmtImmediate(sid).*;
        switch (stmt) {
            .set_local => |s| {
                if (isPureScalarLocal(store, layouts, s.target) and isPureScalarLocal(store, layouts, s.value)) {
                    try copy_edges.append(allocator, .{ .dst = s.target, .src = s.value });
                } else {
                    try markLive(&live, &live_work, allocator, s.target);
                    try markLive(&live, &live_work, allocator, s.value);
                }
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_ref => |s| {
                if ((s.op.kind == .local or s.op.kind == .discriminant) and s.extra == .none and
                    isPureScalarLocal(store, layouts, s.target) and isPureScalarLocal(store, layouts, s.op.source))
                {
                    try copy_edges.append(allocator, .{ .dst = s.target, .src = s.op.source });
                } else {
                    try markLive(&live, &live_work, allocator, s.target);
                    try markLive(&live, &live_work, allocator, s.op.source);
                }
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_literal => |s| {
                if (!isPureScalarLocal(store, layouts, s.target)) {
                    try markLive(&live, &live_work, allocator, s.target);
                }
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_low_level => |s| {
                const is_pure_dead_elim = isPureDeadElimLowLevel(s.op) and
                    !store.stmtRowOrDefault(s.extra).dyn_elem_desc and
                    isPureScalarLocal(store, layouts, s.target);
                const args = store.getLocalSpan(s.args);
                if (is_pure_dead_elim) {
                    // Z3 rule #131: pure non-trapping scalar ops propagate liveness backward from target to args.
                    for (0..args.len) |i| {
                        try copy_edges.append(allocator, .{ .dst = s.target, .src = GuardedList.at(args, i) });
                    }
                } else {
                    for (0..args.len) |i| try markLive(&live, &live_work, allocator, GuardedList.at(args, i));
                    try markLive(&live, &live_work, allocator, s.target);
                }
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_call => |s| {
                const args = store.getLocalSpan(s.args);
                for (0..args.len) |i| try markLive(&live, &live_work, allocator, GuardedList.at(args, i));
                try markLive(&live, &live_work, allocator, s.target);
                if (store.stmtRowOrDefault(s.extra).frame_call == .ordinary) {
                    try pushChild(&seen, &stack, allocator, s.next);
                }
            },
            .assign_call_erased => |s| {
                const data = store.stmtRow(s.data);
                const args = store.getLocalSpan(data.args);
                for (0..args.len) |i| try markLive(&live, &live_work, allocator, GuardedList.at(args, i));
                try markLive(&live, &live_work, allocator, data.closure);
                try markLive(&live, &live_work, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_packed_erased_fn => |s| {
                const data = store.stmtRow(s.data);
                if (data.capture.get()) |c| try markLive(&live, &live_work, allocator, c);
                try markLive(&live, &live_work, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_list => |s| {
                const elems = store.getLocalSpan(s.elems);
                for (0..elems.len) |i| try markLive(&live, &live_work, allocator, GuardedList.at(elems, i));
                try markLive(&live, &live_work, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_struct => |s| {
                const fields = store.getLocalSpan(s.fields);
                for (0..fields.len) |i| try markLive(&live, &live_work, allocator, GuardedList.at(fields, i));
                try markLive(&live, &live_work, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_tag => |s| {
                if (s.payload) |p| {
                    try markLive(&live, &live_work, allocator, p);
                    try markLive(&live, &live_work, allocator, s.target);
                } else if (store.getLocal(s.target).dyn != null) {
                    try markLive(&live, &live_work, allocator, s.target);
                }
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .store_struct => |s| {
                try markLive(&live, &live_work, allocator, s.dest);
                const fields = store.getLocalSpan(s.fields);
                for (0..fields.len) |i| try markLive(&live, &live_work, allocator, GuardedList.at(fields, i));
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .store_tag => |s| {
                try markLive(&live, &live_work, allocator, s.dest);
                if (s.payload) |p| try markLive(&live, &live_work, allocator, p);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .init_uninitialized => |s| {
                try markLive(&live, &live_work, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .dyn => return 0,
            .incref => |s| {
                try markLive(&live, &live_work, allocator, s.value);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .decref => |s| {
                try markLive(&live, &live_work, allocator, s.value);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .decref_if_initialized => |s| {
                try markLive(&live, &live_work, allocator, s.cond);
                try markLive(&live, &live_work, allocator, s.value);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .free => |s| {
                try markLive(&live, &live_work, allocator, s.value);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            inline .arena_enter, .arena_exit => |s| try pushChild(&seen, &stack, allocator, s.next),
            .debug => |s| {
                try markLive(&live, &live_work, allocator, s.message);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .expect => |s| {
                try markLive(&live, &live_work, allocator, s.condition);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .expect_err => |s| try markLive(&live, &live_work, allocator, s.message),
            .switch_stmt => |s| {
                try markLive(&live, &live_work, allocator, s.cond);
                const brs = store.getCFSwitchBranches(s.branches);
                for (0..brs.len) |i| try pushChild(&seen, &stack, allocator, GuardedList.at(brs, i).body);
                try pushChild(&seen, &stack, allocator, s.default_branch);
            },
            .switch_initialized_payload => |s| {
                try markLive(&live, &live_work, allocator, s.cond);
                try markLive(&live, &live_work, allocator, s.payload);
                try pushChild(&seen, &stack, allocator, s.initialized_branch);
                try pushChild(&seen, &stack, allocator, s.uninitialized_branch);
            },
            .join => |s| {
                const jextra = store.stmtRowOrDefault(s.extra);
                const retained = store.getLocalSpan(jextra.retained);
                for (0..retained.len) |i| try markLive(&live, &live_work, allocator, GuardedList.at(retained, i));
                if (!jextra.maybe_uninitialized_params.isEmpty()) {
                    const params = store.getLocalSpan(s.params);
                    for (0..params.len) |i| try markLive(&live, &live_work, allocator, GuardedList.at(params, i));
                }
                try pushChild(&seen, &stack, allocator, s.body);
                try pushChild(&seen, &stack, allocator, s.remainder);
            },
            .str_match => |s| {
                try markLive(&live, &live_work, allocator, s.source);
                try pushChild(&seen, &stack, allocator, s.on_match);
                try pushChild(&seen, &stack, allocator, s.on_miss);
            },
            .str_match_set => |s| {
                try markLive(&live, &live_work, allocator, s.source);
                const arms = store.getStrMatchArms(s.arms);
                for (0..arms.len) |i| {
                    try pushChild(&seen, &stack, allocator, GuardedList.at(arms, i).on_match);
                }
                try pushChild(&seen, &stack, allocator, s.on_miss);
            },
            .ret => |s| try markLive(&live, &live_work, allocator, s.value),
            .crash => |s| switch (s.msg) {
                .local => |l| try markLive(&live, &live_work, allocator, l),
                .literal => {},
            },
            .jump, .runtime_error, .comptime_exhaustiveness_failed => {},
        }
    }

    // Build adjacency list `dst -> [src...]` for O(V + E) backward propagation.
    var rev_adj: collections.DenseMapUnmanaged(LIR.LocalId, std.ArrayList(LIR.LocalId)) = .{};
    defer {
        var it = rev_adj.iterator();
        while (it.next()) |kv| kv.value_ptr.deinit(allocator);
        rev_adj.deinit(allocator);
    }
    for (copy_edges.items) |e| {
        const gop = try rev_adj.getOrPut(allocator, e.dst);
        if (!gop.found_existing) gop.value_ptr.* = .empty;
        try gop.value_ptr.append(allocator, e.src);
    }
    while (live_work.pop()) |dst| {
        if (rev_adj.get(dst)) |srcs| {
            for (srcs.items) |src| {
                try markLive(&live, &live_work, allocator, src);
            }
        }
    }

    // Splice out dead pure-scalar definitions and prune dead join params.
    var rewrites: collections.DenseMapUnmanaged(LIR.CFStmtId, LIR.CFStmtId) = .{};
    defer rewrites.deinit(allocator);
    var changes: u32 = 0;

    for (all_stmts.items) |sid| {
        const stmt = store.getCFStmtImmediate(sid).*;
        switch (stmt) {
            .set_local => |s| {
                if (isPureScalarLocal(store, layouts, s.target) and !live.contains(s.target)) {
                    try rewrites.put(allocator, sid, s.next);
                    changes += 1;
                }
            },
            .assign_ref => |s| {
                if ((s.op.kind == .local or s.op.kind == .discriminant) and s.extra == .none and
                    isPureScalarLocal(store, layouts, s.target) and !live.contains(s.target))
                {
                    try rewrites.put(allocator, sid, s.next);
                    changes += 1;
                }
            },
            .assign_literal => |s| {
                if (isPureScalarLocal(store, layouts, s.target) and !live.contains(s.target)) {
                    try rewrites.put(allocator, sid, s.next);
                    changes += 1;
                }
            },
            .assign_low_level => |s| {
                if (isPureDeadElimLowLevel(s.op) and
                    !store.stmtRowOrDefault(s.extra).dyn_elem_desc and
                    isPureScalarLocal(store, layouts, s.target) and !live.contains(s.target))
                {
                    try rewrites.put(allocator, sid, s.next);
                    changes += 1;
                }
            },
            .assign_tag => |s| {
                if (s.payload == null and store.getLocal(s.target).dyn == null and !live.contains(s.target)) {
                    try rewrites.put(allocator, sid, s.next);
                    changes += 1;
                }
            },
            .join => |s| {
                const jextra = store.stmtRowOrDefault(s.extra);
                if (!jextra.maybe_uninitialized_params.isEmpty()) continue;
                const params = store.getLocalSpan(s.params);
                var any_dead = false;
                for (0..params.len) |i| {
                    const p = GuardedList.at(params, i);
                    if (isPureScalarLocal(store, layouts, p) and !live.contains(p)) {
                        any_dead = true;
                        break;
                    }
                }
                if (any_dead) {
                    var kept: std.ArrayList(LIR.LocalId) = .empty;
                    defer kept.deinit(allocator);
                    for (0..params.len) |i| {
                        const p = GuardedList.at(params, i);
                        if (!isPureScalarLocal(store, layouts, p) or live.contains(p)) {
                            try kept.append(allocator, p);
                        }
                    }
                    const kept_span = try store.addLocalSpan(kept.items);
                    store.getCFStmtPtr(sid).join.params = kept_span;
                    changes += 1;
                }
            },
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_list,
            .assign_struct,
            .init_uninitialized,
            .dyn,
            .store_struct,
            .store_tag,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .debug,
            .expect,
            .expect_err,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .arena_enter,
            .arena_exit,
            .str_match_set,
            .jump,
            .ret,
            .crash,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            => {},
        }
    }

    if (rewrites.count() > 0) {
        try GvnContext.rewriteAllEdges(store, proc_id, allocator, &rewrites);
    }
    return changes;
}

/// Z3-proven (`verify_lir.py` #34) unsigned wraparound subtraction identity:
/// For all unsigned integers `a, b` (`u8`/`u16`/`u32`/`u64`) with no preconditions,
/// `1 <=u (a -_wrap b)` iff `a != b`.
///
/// Rewrites:
///   rem  = num_int_sub_wrap(a, b)          // single-use
///   fits = num_is_lte(const_1, rem)        // single-use
///   switch fits { case v: B_v, default: B_d }
/// into:
///   fits = num_is_eq(a, b)
///   switch fits { case (1 - v): B_v, default: B_d }
/// letting downstream scalar DCE remove `rem` and `LirCodeGen` fuse `CMP a, b; B.EQ slow`.
fn rewriteLte1SubWrapToEqSwitchProc(
    store: *LirStore,
    proc_id: LIR.LirProcSpecId,
    allocator: Allocator,
) Allocator.Error!u32 {
    const body = store.getProcSpec(proc_id).body.get() orelse return 0;

    var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
    defer seen.deinit(allocator);
    var stack: std.ArrayList(LIR.CFStmtId) = .empty;
    defer stack.deinit(allocator);
    var all_stmts: std.ArrayList(LIR.CFStmtId) = .empty;
    defer all_stmts.deinit(allocator);
    var def_count: collections.DenseMapUnmanaged(LIR.LocalId, u32) = .{};
    defer def_count.deinit(allocator);
    var is_const_one: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
    defer is_const_one.deinit(allocator);

    const pushChild = struct {
        fn go(
            s_map: *collections.DenseMapUnmanaged(LIR.CFStmtId, void),
            stk: *std.ArrayList(LIR.CFStmtId),
            alloc: Allocator,
            sid: LIR.CFStmtId,
        ) Allocator.Error!void {
            if (!s_map.contains(sid)) {
                try s_map.put(alloc, sid, {});
                try stk.append(alloc, sid);
            }
        }
    }.go;
    const recordDef = struct {
        fn go(dc: *collections.DenseMapUnmanaged(LIR.LocalId, u32), alloc: Allocator, loc: LIR.LocalId) Allocator.Error!void {
            const gop = try dc.getOrPut(alloc, loc);
            gop.value_ptr.* = if (gop.found_existing) gop.value_ptr.* + 1 else 1;
        }
    }.go;

    try seen.put(allocator, body, {});
    try stack.append(allocator, body);
    while (stack.pop()) |sid| {
        try all_stmts.append(allocator, sid);
        const stmt = store.getCFStmtImmediate(sid).*;
        switch (stmt) {
            .assign_literal => |s| {
                try recordDef(&def_count, allocator, s.target);
                const lay = store.getLocal(s.target).layout_idx;
                if (lay == .u64 or lay == .u32 or lay == .u16 or lay == .u8) {
                    if (s.value == .i64_literal and s.value.i64_literal.value == 1) {
                        try is_const_one.put(allocator, s.target, {});
                    } else if (s.value == .i128_literal and store.stmtRow(s.value.i128_literal).value == 1) {
                        try is_const_one.put(allocator, s.target, {});
                    }
                }
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_low_level => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_ref => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_call => |s| {
                try recordDef(&def_count, allocator, s.target);
                if (store.stmtRowOrDefault(s.extra).frame_call == .ordinary) {
                    try pushChild(&seen, &stack, allocator, s.next);
                }
            },
            .assign_call_erased => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_packed_erased_fn => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_list => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_struct => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_tag => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .set_local => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .init_uninitialized => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .dyn => |s| {
                if (s.target) |t| try recordDef(&def_count, allocator, t);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .store_struct => |s| try pushChild(&seen, &stack, allocator, s.next),
            .store_tag => |s| try pushChild(&seen, &stack, allocator, s.next),
            .incref => |s| try pushChild(&seen, &stack, allocator, s.next),
            .decref => |s| try pushChild(&seen, &stack, allocator, s.next),
            .decref_if_initialized => |s| try pushChild(&seen, &stack, allocator, s.next),
            .free => |s| try pushChild(&seen, &stack, allocator, s.next),
            inline .arena_enter, .arena_exit => |s| try pushChild(&seen, &stack, allocator, s.next),
            .debug => |s| try pushChild(&seen, &stack, allocator, s.next),
            .expect => |s| try pushChild(&seen, &stack, allocator, s.next),
            .switch_stmt => |s| {
                const brs = store.getCFSwitchBranches(s.branches);
                for (0..brs.len) |i| try pushChild(&seen, &stack, allocator, GuardedList.at(brs, i).body);
                try pushChild(&seen, &stack, allocator, s.default_branch);
            },
            .switch_initialized_payload => |s| {
                try pushChild(&seen, &stack, allocator, s.initialized_branch);
                try pushChild(&seen, &stack, allocator, s.uninitialized_branch);
            },
            .join => |s| {
                const params = store.getLocalSpan(s.params);
                for (0..params.len) |i| try recordDef(&def_count, allocator, GuardedList.at(params, i));
                try pushChild(&seen, &stack, allocator, s.body);
                try pushChild(&seen, &stack, allocator, s.remainder);
            },
            .str_match => |s| {
                try pushChild(&seen, &stack, allocator, s.on_match);
                try pushChild(&seen, &stack, allocator, s.on_miss);
            },
            .str_match_set => |s| {
                const arms = store.getStrMatchArms(s.arms);
                for (0..arms.len) |i| try pushChild(&seen, &stack, allocator, GuardedList.at(arms, i).on_match);
                try pushChild(&seen, &stack, allocator, s.on_miss);
            },
            .jump, .ret, .crash, .expect_err, .runtime_error, .comptime_exhaustiveness_failed => {},
        }
    }

    var reads = try body_clone.countReachableReadsWithAllocator(store, body, allocator);
    defer reads.deinit();

    // Propagate constant `1` through single-def `assign_ref(.local)` and `set_local`
    // chains (e.g. `spare_arg = 1` passed into inlined `List.append` / `loop_append_promote`).
    var prop_changed = true;
    while (prop_changed) {
        prop_changed = false;
        for (all_stmts.items) |sid| {
            const st = store.getCFStmtImmediate(sid).*;
            if (st == .assign_ref) {
                const ar = st.assign_ref;
                if ((ar.op.kind == .local or ar.op.kind == .nominal) and
                    (def_count.get(ar.target) orelse 0) == 1 and
                    !is_const_one.contains(ar.target) and
                    (def_count.get(ar.op.source) orelse 0) == 1 and
                    is_const_one.contains(ar.op.source))
                {
                    try is_const_one.put(allocator, ar.target, {});
                    prop_changed = true;
                }
            } else if (st == .set_local) {
                const sl = st.set_local;
                if ((def_count.get(sl.target) orelse 0) == 1 and
                    !is_const_one.contains(sl.target) and
                    (def_count.get(sl.value) orelse 0) == 1 and
                    is_const_one.contains(sl.value))
                {
                    try is_const_one.put(allocator, sl.target, {});
                    prop_changed = true;
                }
            }
        }
    }

    var rewrites: collections.DenseMapUnmanaged(LIR.CFStmtId, LIR.CFStmtId) = .{};
    defer rewrites.deinit(allocator);
    var changes: u32 = 0;
    for (all_stmts.items) |sid| {
        const st1 = store.getCFStmtImmediate(sid).*;
        if (st1 != .assign_low_level) continue;
        const sub = st1.assign_low_level;
        if (sub.op != .num_int_sub_wrap) continue;
        if (store.stmtRowOrDefault(sub.extra).dyn_elem_desc) continue;
        const sub_args = store.getLocalSpan(sub.args);
        if (sub_args.len != 2) continue;
        const a = GuardedList.at(sub_args, 0);
        const b = GuardedList.at(sub_args, 1);
        const lay = store.getLocal(sub.target).layout_idx;
        if (lay != .u64 and lay != .u32 and lay != .u16 and lay != .u8) continue;
        if (store.getLocal(a).layout_idx != lay or store.getLocal(b).layout_idx != lay) continue;
        if ((def_count.get(sub.target) orelse 0) != 1 or reads.get(sub.target) != 1) continue;

        // Step over an optional single-def `assign_literal` (typically `c1 = 1`)
        // between `sub` and `cmp` (Z3 proof #46).
        var lit_sid_opt: ?LIR.CFStmtId = null;
        var cmp_sid = sub.next;
        const st_after_sub = store.getCFStmtImmediate(cmp_sid).*;
        if (st_after_sub == .assign_literal) {
            lit_sid_opt = cmp_sid;
            cmp_sid = st_after_sub.assign_literal.next;
        }
        const st2 = store.getCFStmtImmediate(cmp_sid).*;
        if (st2 != .assign_low_level) continue;
        const cmp = st2.assign_low_level;
        if (cmp.op != .num_is_lte and cmp.op != .num_is_gte and cmp.op != .num_is_lt) continue;
        if (store.stmtRowOrDefault(cmp.extra).dyn_elem_desc) continue;
        const cmp_args = store.getLocalSpan(cmp.args);
        if (cmp_args.len != 2) continue;
        const ca0 = GuardedList.at(cmp_args, 0);
        const ca1 = GuardedList.at(cmp_args, 1);
        const c1: LIR.LocalId, const invert_branch: bool = if (cmp.op == .num_is_lte and ca1 == sub.target)
            .{ ca0, true }
        else if (cmp.op == .num_is_gte and ca0 == sub.target)
            .{ ca1, true }
        else if (cmp.op == .num_is_lt and ca0 == sub.target)
            .{ ca1, false }
        else
            continue;
        if ((def_count.get(c1) orelse 0) != 1 or !is_const_one.contains(c1)) continue;
        if ((def_count.get(cmp.target) orelse 0) != 1 or reads.get(cmp.target) != 1) continue;

        // Step over optional single-use `bool_not` / `bool_likely` wrappers between
        // `cmp` and `switch_stmt` (Z3 proof #46: inverting `cmp.target` flips the
        // switch condition regardless of any `bool_not`/`bool_likely` wrappers).
        var sw_sid = cmp.next;
        var cur_cond = cmp.target;
        var step_n: u32 = 0;
        while (step_n < 2) : (step_n += 1) {
            const st_cur = store.getCFStmtImmediate(sw_sid).*;
            if (st_cur != .assign_low_level) break;
            const w = st_cur.assign_low_level;
            if ((w.op != .bool_not and w.op != .bool_likely) or store.stmtRowOrDefault(w.extra).dyn_elem_desc) break;
            const w_args = store.getLocalSpan(w.args);
            if (w_args.len != 1 or GuardedList.at(w_args, 0) != cur_cond) break;
            if ((def_count.get(w.target) orelse 0) != 1 or reads.get(w.target) != 1) break;
            cur_cond = w.target;
            sw_sid = w.next;
        }
        const st3 = store.getCFStmtImmediate(sw_sid).*;
        if (st3 != .switch_stmt) continue;
        const sw = st3.switch_stmt;
        if (sw.cond != cur_cond) continue;
        const brs = store.getCFSwitchBranches(sw.branches);
        if (brs.len != 1) continue;
        const br0 = GuardedList.at(brs, 0);
        if (br0.value != 0 and br0.value != 1) continue;

        const eq_args = try store.addLocalSpan(&.{ a, b });
        const cmp_ptr = &store.getCFStmtPtr(cmp_sid).assign_low_level;
        cmp_ptr.op = .num_is_eq;
        cmp_ptr.args = eq_args;
        if (invert_branch) {
            const flipped_br = try store.addCFSwitchBranches(&.{.{
                .value = if (br0.value == 1) 0 else 1,
                .body = br0.body,
            }});
            store.getCFStmtPtr(sw_sid).switch_stmt.branches = flipped_br;
        }
        // If an intermediate `assign_literal` was only defining the dead `c1 = 1`
        // constant, skip it too; otherwise preserve it on the path to `cmp_sid`.
        const replacement_sid = if (lit_sid_opt) |lit_sid| blk_rep: {
            const lit_t = store.getCFStmtImmediate(lit_sid).assign_literal.target;
            break :blk_rep if (lit_t == c1 and reads.get(c1) == 1) cmp_sid else lit_sid;
        } else cmp_sid;
        try rewrites.put(allocator, sid, replacement_sid);
        changes += 1;
    }
    if (rewrites.count() > 0) {
        try GvnContext.rewriteAllEdges(store, proc_id, allocator, &rewrites);
    }
    return changes;
}

/// Z3-proven (`verify_lir.py` #35) tiny tail-continuation join inliner.
///
/// Inlines a non-recursive join `j` (with `2..12` jump sites) whose `body` is a tiny
/// straight-line chain (`<= 6` statements) of pure non-trapping integer `add`/`sub`,
/// scalar `assign_ref(.local)`, and `set_local` ending in `jump target_jp` (`target_jp != j.id`),
/// cloning the tail directly at each `jump j` site so hot loops eliminate the extra forward
/// branch to the tail trampoline (`b tail; add idx, #1; b loop` -> `add idx, #1; b loop`).
fn inlineTinyTailJoinsProc(
    store: *LirStore,
    layouts: ?*const layout_mod.Store,
    proc_id: LIR.LirProcSpecId,
    allocator: Allocator,
) Allocator.Error!u32 {
    const body = store.getProcSpec(proc_id).body.get() orelse return 0;

    var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
    defer seen.deinit(allocator);
    var stack: std.ArrayList(LIR.CFStmtId) = .empty;
    defer stack.deinit(allocator);
    var all_stmts: std.ArrayList(LIR.CFStmtId) = .empty;
    defer all_stmts.deinit(allocator);
    var all_joins: std.ArrayList(LIR.CFStmtId) = .empty;
    defer all_joins.deinit(allocator);
    var jump_counts: collections.DenseMapUnmanaged(LIR.JoinPointId, u32) = .{};
    defer jump_counts.deinit(allocator);
    var def_count: collections.DenseMapUnmanaged(LIR.LocalId, u32) = .{};
    defer def_count.deinit(allocator);

    const pushChild = struct {
        fn go(
            s_map: *collections.DenseMapUnmanaged(LIR.CFStmtId, void),
            stk: *std.ArrayList(LIR.CFStmtId),
            alloc: Allocator,
            sid: LIR.CFStmtId,
        ) Allocator.Error!void {
            if (!s_map.contains(sid)) {
                try s_map.put(alloc, sid, {});
                try stk.append(alloc, sid);
            }
        }
    }.go;
    const recordDef = struct {
        fn go(dc: *collections.DenseMapUnmanaged(LIR.LocalId, u32), alloc: Allocator, loc: LIR.LocalId) Allocator.Error!void {
            const gop = try dc.getOrPut(alloc, loc);
            gop.value_ptr.* = if (gop.found_existing) gop.value_ptr.* + 1 else 1;
        }
    }.go;

    try seen.put(allocator, body, {});
    try stack.append(allocator, body);
    while (stack.pop()) |sid| {
        try all_stmts.append(allocator, sid);
        const stmt = store.getCFStmtImmediate(sid).*;
        switch (stmt) {
            .assign_literal => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_low_level => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_ref => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_call => |s| {
                try recordDef(&def_count, allocator, s.target);
                if (store.stmtRowOrDefault(s.extra).frame_call == .ordinary) {
                    try pushChild(&seen, &stack, allocator, s.next);
                }
            },
            .assign_call_erased => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_packed_erased_fn => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_list => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_struct => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .assign_tag => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .set_local => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .init_uninitialized => |s| {
                try recordDef(&def_count, allocator, s.target);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .dyn => |s| {
                if (s.target) |t| try recordDef(&def_count, allocator, t);
                try pushChild(&seen, &stack, allocator, s.next);
            },
            .store_struct => |s| try pushChild(&seen, &stack, allocator, s.next),
            .store_tag => |s| try pushChild(&seen, &stack, allocator, s.next),
            .incref => |s| try pushChild(&seen, &stack, allocator, s.next),
            .decref => |s| try pushChild(&seen, &stack, allocator, s.next),
            .decref_if_initialized => |s| try pushChild(&seen, &stack, allocator, s.next),
            .free => |s| try pushChild(&seen, &stack, allocator, s.next),
            inline .arena_enter, .arena_exit => |s| try pushChild(&seen, &stack, allocator, s.next),
            .debug => |s| try pushChild(&seen, &stack, allocator, s.next),
            .expect => |s| try pushChild(&seen, &stack, allocator, s.next),
            .switch_stmt => |s| {
                const brs = store.getCFSwitchBranches(s.branches);
                for (0..brs.len) |i| try pushChild(&seen, &stack, allocator, GuardedList.at(brs, i).body);
                try pushChild(&seen, &stack, allocator, s.default_branch);
            },
            .switch_initialized_payload => |s| {
                try pushChild(&seen, &stack, allocator, s.initialized_branch);
                try pushChild(&seen, &stack, allocator, s.uninitialized_branch);
            },
            .join => |s| {
                try all_joins.append(allocator, sid);
                const params = store.getLocalSpan(s.params);
                for (0..params.len) |i| try recordDef(&def_count, allocator, GuardedList.at(params, i));
                try pushChild(&seen, &stack, allocator, s.body);
                try pushChild(&seen, &stack, allocator, s.remainder);
            },
            .str_match => |s| {
                try pushChild(&seen, &stack, allocator, s.on_match);
                try pushChild(&seen, &stack, allocator, s.on_miss);
            },
            .str_match_set => |s| {
                const arms = store.getStrMatchArms(s.arms);
                for (0..arms.len) |i| try pushChild(&seen, &stack, allocator, GuardedList.at(arms, i).on_match);
                try pushChild(&seen, &stack, allocator, s.on_miss);
            },
            .jump => |jmp| {
                const jg = try jump_counts.getOrPut(allocator, jmp.target);
                jg.value_ptr.* = if (jg.found_existing) jg.value_ptr.* +| 1 else 1;
            },
            .ret, .crash, .expect_err, .runtime_error, .comptime_exhaustiveness_failed => {},
        }
    }

    var reads = try body_clone.countReachableReadsWithAllocator(store, body, allocator);
    defer reads.deinit();

    var rewrites: collections.DenseMapUnmanaged(LIR.CFStmtId, LIR.CFStmtId) = .{};
    defer rewrites.deinit(allocator);
    var inlined_join_ids: collections.DenseMapUnmanaged(LIR.JoinPointId, void) = .{};
    defer inlined_join_ids.deinit(allocator);
    var referenced_target_join_ids: collections.DenseMapUnmanaged(LIR.JoinPointId, void) = .{};
    defer referenced_target_join_ids.deinit(allocator);
    var new_locals: std.ArrayList(LIR.LocalId) = .empty;
    defer new_locals.deinit(allocator);
    var changes: u32 = 0;

    for (all_joins.items) |join_sid| {
        const j = store.getCFStmtImmediate(join_sid).join;
        const jextra = store.stmtRowOrDefault(j.extra);
        if (!jextra.maybe_uninitialized_params.isEmpty() or store.getLocalSpan(jextra.retained).len != 0) continue;
        const jcnt = jump_counts.get(j.id) orelse 0;
        if (jcnt < 1 or jcnt > 12) continue;

        // Preserve pure 2-arm non-trapping scalar CSEL-eligible diamonds (e.g. `find_min_cost_path`
        // `(best_cost, best_link)` update) so `LirCodeGen`'s `csel_diamond_joins` lowers them
        // branchlessly instead of duplicating `j.body` into both switch arms.
        // Walk past any straight-line prefix in `j.remainder` to reach the final `switch_stmt`.
        const jparams = store.getLocalSpan(j.params);
        if ((jcnt == 2 or jcnt == 3) and jparams.len >= 1 and jparams.len <= 2) {
            var rem_cur = j.remainder;
            var rem_steps: usize = 0;
            while (rem_steps < 32) : (rem_steps += 1) {
                const rem = store.getCFStmtImmediate(rem_cur).*;
                if (rem == .assign_literal) {
                    rem_cur = rem.assign_literal.next;
                } else if (rem == .assign_ref) {
                    rem_cur = rem.assign_ref.next;
                } else if (rem == .assign_low_level) {
                    rem_cur = rem.assign_low_level.next;
                } else if (rem == .set_local) {
                    rem_cur = rem.set_local.next;
                } else {
                    break;
                }
            }
            const rem = store.getCFStmtImmediate(rem_cur).*;
            if (rem == .switch_stmt) {
                const brs = store.getCFSwitchBranches(rem.switch_stmt.branches);
                if (brs.len == 1) {
                    const isPureCselArm = struct {
                        fn ok(st_store: *const LirStore, start: LIR.CFStmtId, target_jp: LIR.JoinPointId, allow_checked: bool) bool {
                            var c = start;
                            var steps: usize = 0;
                            while (steps < 8) : (steps += 1) {
                                const s = st_store.getCFStmtImmediate(c).*;
                                switch (s) {
                                    .jump => |jmp| return jmp.target == target_jp,
                                    .assign_literal => |lit| c = lit.next,
                                    .assign_ref => |r| {
                                        if (r.op.kind != .local and r.op.kind != .nominal) return false;
                                        c = r.next;
                                    },
                                    .set_local => |sl| c = sl.next,
                                    .assign_low_level => |ll| {
                                        if (st_store.stmtRowOrDefault(ll.extra).dyn_elem_desc) return false;
                                        const is_pure_op = ll.op == .u64_to_u32_wrap or
                                            ll.op == .num_bitwise_or or
                                            ll.op == .num_plus or
                                            ll.op == .num_minus or
                                            ll.op == .num_int_add_wrap or
                                            ll.op == .num_int_add_proven_cannot_overflow or
                                            ll.op == .num_int_sub_wrap or
                                            ll.op == .num_int_sub_proven_cannot_overflow;
                                        const is_checked_op = allow_checked and (ll.op == .num_shift_right_zf_by or
                                            ll.op == .num_div_trunc_by or
                                            ll.op == .num_int_mul_crash_on_overflow or
                                            ll.op == .num_int_add_crash_on_overflow);
                                        if (!is_pure_op and !is_checked_op) return false;
                                        c = ll.next;
                                    },
                                    .assign_tag => |at| {
                                        // Z3 rule #246: payload-free tags (e.g. `Bool.False` / `Bool.True`) are pure scalar constants.
                                        if (at.payload != null) return false;
                                        c = at.next;
                                    },
                                    .assign_call,
                                    .assign_call_erased,
                                    .assign_packed_erased_fn,
                                    .assign_list,
                                    .assign_struct,
                                    .init_uninitialized,
                                    .dyn,
                                    .store_struct,
                                    .store_tag,
                                    .incref,
                                    .decref,
                                    .decref_if_initialized,
                                    .free,
                                    .debug,
                                    .expect,
                                    .expect_err,
                                    .join,
                                    .switch_stmt,
                                    .switch_initialized_payload,
                                    .arena_enter,
                                    .arena_exit,
                                    .str_match,
                                    .str_match_set,
                                    .ret,
                                    .crash,
                                    .runtime_error,
                                    .comptime_exhaustiveness_failed,
                                    => return false,
                                }
                            }
                            return false;
                        }
                        fn isNestedRangeSwitch(st_store: *const LirStore, start: LIR.CFStmtId, target_jp: LIR.JoinPointId) bool {
                            var c = start;
                            var steps: usize = 0;
                            while (steps < 8) : (steps += 1) {
                                const s = st_store.getCFStmtImmediate(c).*;
                                switch (s) {
                                    .assign_literal => |lit| c = lit.next,
                                    .assign_ref => |r| c = r.next,
                                    .assign_low_level => |ll| c = ll.next,
                                    .switch_stmt => |sw2| {
                                        const brs2 = st_store.getCFSwitchBranches(sw2.branches);
                                        if (brs2.len != 1) return false;
                                        return ok(st_store, GuardedList.at(brs2, 0).body, target_jp, false) and
                                            ok(st_store, sw2.default_branch, target_jp, false);
                                    },
                                    .assign_call,
                                    .assign_call_erased,
                                    .assign_packed_erased_fn,
                                    .assign_list,
                                    .assign_struct,
                                    .assign_tag,
                                    .set_local,
                                    .init_uninitialized,
                                    .dyn,
                                    .store_struct,
                                    .store_tag,
                                    .incref,
                                    .decref,
                                    .decref_if_initialized,
                                    .free,
                                    .debug,
                                    .expect,
                                    .expect_err,
                                    .join,
                                    .jump,
                                    .switch_initialized_payload,
                                    .arena_enter,
                                    .arena_exit,
                                    .str_match,
                                    .str_match_set,
                                    .ret,
                                    .crash,
                                    .runtime_error,
                                    .comptime_exhaustiveness_failed,
                                    => return false,
                                }
                            }
                            return false;
                        }
                        fn hasOpInArm(st_store: *const LirStore, start: LIR.CFStmtId, target_jp: LIR.JoinPointId, want_mul: bool) bool {
                            var c = start;
                            var steps: usize = 0;
                            var found = false;
                            while (steps < 8) : (steps += 1) {
                                const s = st_store.getCFStmtImmediate(c).*;
                                switch (s) {
                                    .jump => |jmp| return found and jmp.target == target_jp,
                                    .assign_literal => |lit| c = lit.next,
                                    .assign_ref => |r| {
                                        if (r.op.kind != .local and r.op.kind != .nominal) return false;
                                        c = r.next;
                                    },
                                    .set_local => |sl| c = sl.next,
                                    .assign_low_level => |ll| {
                                        if (st_store.stmtRowOrDefault(ll.extra).dyn_elem_desc) return false;
                                        if (want_mul) {
                                            if (ll.op == .num_int_mul_crash_on_overflow) {
                                                found = true;
                                            } else if (ll.op != .num_int_add_crash_on_overflow and
                                                ll.op != .num_int_add_proven_cannot_overflow and
                                                ll.op != .num_int_add_wrap)
                                            {
                                                return false;
                                            }
                                        } else {
                                            if (ll.op == .num_shift_right_zf_by or ll.op == .num_div_trunc_by) {
                                                found = true;
                                            } else {
                                                return false;
                                            }
                                        }
                                        c = ll.next;
                                    },
                                    .assign_call,
                                    .assign_call_erased,
                                    .assign_packed_erased_fn,
                                    .assign_list,
                                    .assign_struct,
                                    .assign_tag,
                                    .init_uninitialized,
                                    .dyn,
                                    .store_struct,
                                    .store_tag,
                                    .incref,
                                    .decref,
                                    .decref_if_initialized,
                                    .free,
                                    .debug,
                                    .expect,
                                    .expect_err,
                                    .join,
                                    .switch_stmt,
                                    .switch_initialized_payload,
                                    .arena_enter,
                                    .arena_exit,
                                    .str_match,
                                    .str_match_set,
                                    .ret,
                                    .crash,
                                    .runtime_error,
                                    .comptime_exhaustiveness_failed,
                                    => return false,
                                }
                            }
                            return false;
                        }
                    };
                    const b0_body = GuardedList.at(brs, 0).body;
                    const def_body = rem.switch_stmt.default_branch;
                    const is_collatz_checked = jcnt == 2 and jparams.len == 1 and
                        ((isPureCselArm.hasOpInArm(store, b0_body, j.id, false) and isPureCselArm.hasOpInArm(store, def_body, j.id, true)) or
                            (isPureCselArm.hasOpInArm(store, b0_body, j.id, true) and isPureCselArm.hasOpInArm(store, def_body, j.id, false)));
                    if (jcnt == 2 and
                        ((isPureCselArm.ok(store, b0_body, j.id, false) and isPureCselArm.ok(store, def_body, j.id, false)) or
                            is_collatz_checked))
                    {
                        continue;
                    }
                    // Z3 rule #233a: preserve 2-level disjunctive range-check CSEL diamonds (`jcnt == 3`,
                    // e.g. `if (diff > -1 || diff < -3) dec = False`) so range-check fusion + CSEL fires.
                    if (jcnt == 3 and
                        ((isPureCselArm.ok(store, b0_body, j.id, false) and isPureCselArm.isNestedRangeSwitch(store, def_body, j.id)) or
                            (isPureCselArm.ok(store, def_body, j.id, false) and isPureCselArm.isNestedRangeSwitch(store, b0_body, j.id))))
                    {
                        continue;
                    }
                }
            } else if (rem == .join and jcnt == 2 and jparams.len == 1) {
                // Z3 rule #249: preserve 0-param short-circuit OR join inside a `CselDiamondJoin`
                // remainder (`join j params=[p] { rem: join j_or params=[] { rem: c1 || c2 -> jump j_or else (p=cur; jump j); body: p=0; jump j } }`,
                // e.g. `aoc_parse_160k`'s `dec = if diff > -1 || diff < -3 { False } else { dec }`).
                const or_j = rem.join;
                if (store.getLocalSpan(or_j.params).len == 0) {
                    const isSimpleJumpArm = struct {
                        fn ok(st_store: *const LirStore, start: LIR.CFStmtId, target_jp: LIR.JoinPointId) bool {
                            var c = start;
                            var steps: usize = 0;
                            while (steps < 8) : (steps += 1) {
                                const s = st_store.getCFStmtImmediate(c).*;
                                switch (s) {
                                    .jump => |jmp| return jmp.target == target_jp,
                                    .assign_literal => |lit| c = lit.next,
                                    .assign_ref => |r| {
                                        if (r.op.kind != .local and r.op.kind != .nominal) return false;
                                        c = r.next;
                                    },
                                    .assign_tag => |at| {
                                        if (at.payload != null) return false;
                                        c = at.next;
                                    },
                                    .set_local => |sl| c = sl.next,
                                    .assign_low_level,
                                    .assign_call,
                                    .assign_call_erased,
                                    .assign_packed_erased_fn,
                                    .assign_list,
                                    .assign_struct,
                                    .init_uninitialized,
                                    .dyn,
                                    .store_struct,
                                    .store_tag,
                                    .incref,
                                    .decref,
                                    .decref_if_initialized,
                                    .free,
                                    .debug,
                                    .expect,
                                    .expect_err,
                                    .join,
                                    .switch_stmt,
                                    .switch_initialized_payload,
                                    .arena_enter,
                                    .arena_exit,
                                    .str_match,
                                    .str_match_set,
                                    .ret,
                                    .crash,
                                    .runtime_error,
                                    .comptime_exhaustiveness_failed,
                                    => return false,
                                }
                            }
                            return false;
                        }
                        fn isOrSwitchTo(st_store: *const LirStore, start: LIR.CFStmtId, or_jp: LIR.JoinPointId, outer_jp: LIR.JoinPointId) bool {
                            var c = start;
                            var steps: usize = 0;
                            while (steps < 16) : (steps += 1) {
                                const s = st_store.getCFStmtImmediate(c).*;
                                if (s == .assign_literal) {
                                    c = s.assign_literal.next;
                                } else if (s == .assign_ref) {
                                    c = s.assign_ref.next;
                                } else if (s == .assign_low_level) {
                                    c = s.assign_low_level.next;
                                } else if (s == .switch_stmt) {
                                    const brs = st_store.getCFSwitchBranches(s.switch_stmt.branches);
                                    if (brs.len != 1) return false;
                                    const a0 = GuardedList.at(brs, 0).body;
                                    const ad = s.switch_stmt.default_branch;
                                    // Match 1-level OR arm (`a0 -> or_jp`, `ad -> nested switch(or_jp, outer_jp)` or vice versa).
                                    if (ok(st_store, a0, or_jp) and (ok(st_store, ad, outer_jp) or isLeafSwitch(st_store, ad, or_jp, outer_jp))) return true;
                                    if (ok(st_store, ad, or_jp) and (ok(st_store, a0, outer_jp) or isLeafSwitch(st_store, a0, or_jp, outer_jp))) return true;
                                    return false;
                                } else {
                                    return false;
                                }
                            }
                            return false;
                        }
                        fn isLeafSwitch(st_store: *const LirStore, start: LIR.CFStmtId, or_jp: LIR.JoinPointId, outer_jp: LIR.JoinPointId) bool {
                            var c = start;
                            var steps: usize = 0;
                            while (steps < 8) : (steps += 1) {
                                const s = st_store.getCFStmtImmediate(c).*;
                                if (s == .assign_literal) {
                                    c = s.assign_literal.next;
                                } else if (s == .assign_ref) {
                                    c = s.assign_ref.next;
                                } else if (s == .assign_low_level) {
                                    c = s.assign_low_level.next;
                                } else if (s == .switch_stmt) {
                                    const brs = st_store.getCFSwitchBranches(s.switch_stmt.branches);
                                    if (brs.len != 1) return false;
                                    const a0 = GuardedList.at(brs, 0).body;
                                    const ad = s.switch_stmt.default_branch;
                                    return (ok(st_store, a0, or_jp) and ok(st_store, ad, outer_jp)) or
                                        (ok(st_store, ad, or_jp) and ok(st_store, a0, outer_jp));
                                } else {
                                    return false;
                                }
                            }
                            return false;
                        }
                    };
                    if (isSimpleJumpArm.ok(store, or_j.body, j.id) and
                        isSimpleJumpArm.isOrSwitchTo(store, or_j.remainder, or_j.id, j.id))
                    {
                        continue;
                    }
                }
            }
        }

        // Collect straight-line tiny tail body ending in `jump target != j.id`:
        // either <= 6 statements with pure scalar add/sub/ref + set_local, OR up to
        // 16 pure `set_local` parameter-forwarding statements (zero ALU duplication).
        var chain: [17]LIR.CFStmtId = undefined;
        var chain_len: usize = 0;
        var local_defs: [6]LIR.LocalId = undefined;
        var local_defs_len: usize = 0;
        var only_set_locals = true;
        var cur = j.body;
        var ok = false;
        while (chain_len < chain.len) {
            chain[chain_len] = cur;
            chain_len += 1;
            const st = store.getCFStmtImmediate(cur).*;
            if (st == .jump) {
                ok = st.jump.target != j.id;
                break;
            }
            if (st == .set_local) {
                if (chain_len >= 17) break;
                cur = st.set_local.next;
            } else {
                only_set_locals = false;
                if (chain_len >= 7 or local_defs_len >= local_defs.len) break;
                if (st == .assign_ref and st.assign_ref.op.kind == .local and
                    st.assign_ref.extra == .none and isPureScalarLocal(store, layouts, st.assign_ref.target) and
                    (def_count.get(st.assign_ref.target) orelse 0) == 1)
                {
                    local_defs[local_defs_len] = st.assign_ref.target;
                    local_defs_len += 1;
                    cur = st.assign_ref.next;
                } else if (st == .assign_low_level and !store.stmtRowOrDefault(st.assign_low_level.extra).dyn_elem_desc and
                    isPureScalarLocal(store, layouts, st.assign_low_level.target) and
                    (def_count.get(st.assign_low_level.target) orelse 0) == 1 and
                    (st.assign_low_level.op == .num_int_add_wrap or
                        st.assign_low_level.op == .num_int_add_proven_cannot_overflow or
                        st.assign_low_level.op == .num_int_add_crash_on_overflow or
                        st.assign_low_level.op == .num_int_sub_wrap or
                        st.assign_low_level.op == .num_int_sub_proven_cannot_overflow or
                        st.assign_low_level.op == .num_int_sub_crash_on_overflow))
                {
                    local_defs[local_defs_len] = st.assign_low_level.target;
                    local_defs_len += 1;
                    cur = st.assign_low_level.next;
                } else {
                    break;
                }
            }
        }
        if (!ok or chain_len < 2) continue;
        if (!only_set_locals and chain_len > 7) continue;

        // Every local defined inside `j.body` must be read solely inside `j.body`.
        var defs_private = true;
        for (local_defs[0..local_defs_len]) |dloc| {
            var in_body_reads: u32 = 0;
            for (chain[0..chain_len]) |csid| {
                const cst = store.getCFStmtImmediate(csid).*;
                if (cst == .set_local and cst.set_local.value == dloc) in_body_reads += 1;
                if (cst == .assign_ref and cst.assign_ref.op.source == dloc) in_body_reads += 1;
                if (cst == .assign_low_level) {
                    const cargs = store.getLocalSpan(cst.assign_low_level.args);
                    for (0..cargs.len) |ai| {
                        if (GuardedList.at(cargs, ai) == dloc) in_body_reads += 1;
                    }
                }
            }
            if (reads.get(dloc) != in_body_reads) {
                defs_private = false;
                break;
            }
        }
        if (!defs_private) continue;

        // Ensure all jumps to `j.id` reside inside `j.remainder` (none in `j.body` or elsewhere).
        var jumps_in_rem: std.ArrayList(LIR.CFStmtId) = .empty;
        defer jumps_in_rem.deinit(allocator);
        var rseen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
        defer rseen.deinit(allocator);
        var rstack: std.ArrayList(LIR.CFStmtId) = .empty;
        defer rstack.deinit(allocator);
        try rseen.put(allocator, j.remainder, {});
        try rstack.append(allocator, j.remainder);
        while (rstack.pop()) |rsid| {
            const rst = store.getCFStmtImmediate(rsid).*;
            switch (rst) {
                .jump => |jmp| {
                    if (jmp.target == j.id) try jumps_in_rem.append(allocator, rsid);
                },
                .assign_literal => |s| try pushChild(&rseen, &rstack, allocator, s.next),
                .assign_low_level => |s| try pushChild(&rseen, &rstack, allocator, s.next),
                .assign_ref => |s| try pushChild(&rseen, &rstack, allocator, s.next),
                .assign_call => |s| {
                    if (store.stmtRowOrDefault(s.extra).frame_call == .ordinary) {
                        try pushChild(&rseen, &rstack, allocator, s.next);
                    }
                },
                .assign_call_erased => |s| try pushChild(&rseen, &rstack, allocator, s.next),
                .assign_packed_erased_fn => |s| try pushChild(&rseen, &rstack, allocator, s.next),
                .assign_list => |s| try pushChild(&rseen, &rstack, allocator, s.next),
                .assign_struct => |s| try pushChild(&rseen, &rstack, allocator, s.next),
                .assign_tag => |s| try pushChild(&rseen, &rstack, allocator, s.next),
                .set_local => |s| try pushChild(&rseen, &rstack, allocator, s.next),
                .init_uninitialized => |s| try pushChild(&rseen, &rstack, allocator, s.next),
                .dyn => |s| try pushChild(&rseen, &rstack, allocator, s.next),
                .store_struct => |s| try pushChild(&rseen, &rstack, allocator, s.next),
                .store_tag => |s| try pushChild(&rseen, &rstack, allocator, s.next),
                .incref => |s| try pushChild(&rseen, &rstack, allocator, s.next),
                .decref => |s| try pushChild(&rseen, &rstack, allocator, s.next),
                .decref_if_initialized => |s| try pushChild(&rseen, &rstack, allocator, s.next),
                .free => |s| try pushChild(&rseen, &rstack, allocator, s.next),
                inline .arena_enter, .arena_exit => |s| try pushChild(&rseen, &rstack, allocator, s.next),
                .debug => |s| try pushChild(&rseen, &rstack, allocator, s.next),
                .expect => |s| try pushChild(&rseen, &rstack, allocator, s.next),
                .switch_stmt => |s| {
                    const brs = store.getCFSwitchBranches(s.branches);
                    for (0..brs.len) |i| try pushChild(&rseen, &rstack, allocator, GuardedList.at(brs, i).body);
                    try pushChild(&rseen, &rstack, allocator, s.default_branch);
                },
                .switch_initialized_payload => |s| {
                    try pushChild(&rseen, &rstack, allocator, s.initialized_branch);
                    try pushChild(&rseen, &rstack, allocator, s.uninitialized_branch);
                },
                .join => |s| {
                    try pushChild(&rseen, &rstack, allocator, s.body);
                    try pushChild(&rseen, &rstack, allocator, s.remainder);
                },
                .str_match => |s| {
                    try pushChild(&rseen, &rstack, allocator, s.on_match);
                    try pushChild(&rseen, &rstack, allocator, s.on_miss);
                },
                .str_match_set => |s| {
                    const arms = store.getStrMatchArms(s.arms);
                    for (0..arms.len) |i| try pushChild(&rseen, &rstack, allocator, GuardedList.at(arms, i).on_match);
                    try pushChild(&rseen, &rstack, allocator, s.on_miss);
                },
                .ret, .crash, .expect_err, .runtime_error, .comptime_exhaustiveness_failed => {},
            }
        }
        if (jumps_in_rem.items.len != jcnt) continue;
        // Never inline two joins in the same batch when one jumps to the other (either
        // order would leave newly cloned `jump`s targeting a spliced-out `JoinPointId`),
        // nor when any statement in `chain` or `jumps_in_rem` is already scheduled for rewrite.
        const target_jp = store.getCFStmtImmediate(chain[chain_len - 1]).jump.target;
        var conflict = rewrites.contains(join_sid) or
            inlined_join_ids.contains(target_jp) or
            referenced_target_join_ids.contains(j.id);
        if (!conflict) {
            for (chain[0..chain_len]) |csid| {
                if (rewrites.contains(csid)) {
                    conflict = true;
                    break;
                }
            }
        }
        if (!conflict) {
            for (jumps_in_rem.items) |jsid| {
                if (rewrites.contains(jsid)) {
                    conflict = true;
                    break;
                }
            }
        }
        if (conflict) continue;

        try inlined_join_ids.put(allocator, j.id, {});
        try referenced_target_join_ids.put(allocator, target_jp, {});

        // Clone `chain` at each `jump j` site from back to front with fresh SSA locals
        // for any private defs inside `j.body` (preserving single-def ALU coalescing), and
        // splice out `join j`.
        for (jumps_in_rem.items) |jsid| {
            var fresh_defs: [6]LIR.LocalId = undefined;
            for (local_defs[0..local_defs_len], 0..) |dloc, di| {
                const fl = try store.addLocal(store.getLocal(dloc));
                fresh_defs[di] = fl;
                try new_locals.append(allocator, fl);
            }
            const remapLoc = struct {
                fn go(orig: []const LIR.LocalId, fresh: []const LIR.LocalId, loc: LIR.LocalId) LIR.LocalId {
                    for (orig, 0..) |o, i| {
                        if (o == loc) return fresh[i];
                    }
                    return loc;
                }
            }.go;

            var next_id = try store.addCFStmt(
                store.getCFStmtImmediate(chain[chain_len - 1]).*,
                store.stmtOrigin(chain[chain_len - 1]),
            );
            var ci: usize = chain_len - 1;
            while (ci > 0) {
                ci -= 1;
                var cloned = store.getCFStmtImmediate(chain[ci]).*;
                if (cloned == .set_local) {
                    cloned.set_local.value = remapLoc(local_defs[0..local_defs_len], fresh_defs[0..local_defs_len], cloned.set_local.value);
                    cloned.set_local.next = next_id;
                } else if (cloned == .assign_ref) {
                    cloned.assign_ref.target = remapLoc(local_defs[0..local_defs_len], fresh_defs[0..local_defs_len], cloned.assign_ref.target);
                    cloned.assign_ref.op.source = remapLoc(local_defs[0..local_defs_len], fresh_defs[0..local_defs_len], cloned.assign_ref.op.source);
                    cloned.assign_ref.next = next_id;
                } else if (cloned == .assign_low_level) {
                    cloned.assign_low_level.target = remapLoc(local_defs[0..local_defs_len], fresh_defs[0..local_defs_len], cloned.assign_low_level.target);
                    const cargs = store.getLocalSpan(cloned.assign_low_level.args);
                    if (cargs.len == 2) {
                        const a0 = remapLoc(local_defs[0..local_defs_len], fresh_defs[0..local_defs_len], GuardedList.at(cargs, 0));
                        const a1 = remapLoc(local_defs[0..local_defs_len], fresh_defs[0..local_defs_len], GuardedList.at(cargs, 1));
                        cloned.assign_low_level.args = try store.addLocalSpan(&.{ a0, a1 });
                    }
                    cloned.assign_low_level.next = next_id;
                }
                next_id = try store.addCFStmt(cloned, store.stmtOrigin(chain[ci]));
            }
            try rewrites.put(allocator, jsid, next_id);
        }
        try rewrites.put(allocator, join_sid, j.remainder);
        changes += 1;
    }

    if (rewrites.count() > 0) {
        try GvnContext.rewriteAllEdges(store, proc_id, allocator, &rewrites);
    }
    if (new_locals.items.len > 0) {
        const proc = store.getProcSpecImmediate(proc_id);
        const old = store.getLocalSpan(proc.frame_locals);
        var merged = try std.ArrayList(LIR.LocalId).initCapacity(allocator, old.len + new_locals.items.len);
        defer merged.deinit(allocator);
        for (0..old.len) |i| merged.appendAssumeCapacity(GuardedList.at(old, i));
        merged.appendSliceAssumeCapacity(new_locals.items);
        const lessThan = struct {
            fn f(_: void, a: LIR.LocalId, b: LIR.LocalId) bool {
                return @backingInt(a) < @backingInt(b);
            }
        }.f;
        std.mem.sort(LIR.LocalId, merged.items, {}, lessThan);
        var unique_len: usize = 0;
        for (merged.items) |loc| {
            if (unique_len == 0 or merged.items[unique_len - 1] != loc) {
                merged.items[unique_len] = loc;
                unique_len += 1;
            }
        }
        const merged_span = try store.addLocalSpan(merged.items[0..unique_len]);
        store.getProcSpecPtr(proc_id).frame_locals = merged_span;
    }
    return changes;
}

/// Z3-proven (`verify_peepholes.py` #157) straight-line `set_local` copy forwarding
/// and dead-intermediate elimination before `jump target_jp`.
///
/// After multi-param flag threading and multi-hop tail-trampoline inlining, a fast path
/// often ends with stacked `set_local` chains (`j1_x := v; j2_x := j1_x; loop_x := j2_x; jump loop`).
/// This pass forwards pure scalar `set_local` values through the chain and removes any
/// intermediate pure scalar `set_local(mid, _)` that is neither read later in the chain
/// nor live-in at `target_jp.body`.
fn forwardChainedSetLocalsProc(
    store: *LirStore,
    layouts: ?*const layout_mod.Store,
    proc_id: LIR.LirProcSpecId,
    allocator: Allocator,
) Allocator.Error!u32 {
    const body = store.getProcSpec(proc_id).body.get() orelse return 0;

    var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
    defer seen.deinit(allocator);
    var stack: std.ArrayList(LIR.CFStmtId) = .empty;
    defer stack.deinit(allocator);
    var all_stmts: std.ArrayList(LIR.CFStmtId) = .empty;
    defer all_stmts.deinit(allocator);
    var join_bodies: collections.DenseMapUnmanaged(LIR.JoinPointId, LIR.CFStmtId) = .{};
    defer join_bodies.deinit(allocator);
    var in_degree: collections.DenseMapUnmanaged(LIR.CFStmtId, u32) = .{};
    defer in_degree.deinit(allocator);
    var set_pred: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
    defer set_pred.deinit(allocator);

    const pushEdge = struct {
        fn go(
            s_map: *collections.DenseMapUnmanaged(LIR.CFStmtId, void),
            stk: *std.ArrayList(LIR.CFStmtId),
            indeg: *collections.DenseMapUnmanaged(LIR.CFStmtId, u32),
            alloc: Allocator,
            child: LIR.CFStmtId,
        ) Allocator.Error!void {
            const gop = try indeg.getOrPut(alloc, child);
            gop.value_ptr.* = if (gop.found_existing) gop.value_ptr.* +| 1 else 1;
            if (!s_map.contains(child)) {
                try s_map.put(alloc, child, {});
                try stk.append(alloc, child);
            }
        }
    }.go;

    try seen.put(allocator, body, {});
    try stack.append(allocator, body);
    while (stack.pop()) |sid| {
        try all_stmts.append(allocator, sid);
        switch (store.getCFStmtImmediate(sid).*) {
            .set_local => |s| {
                try set_pred.put(allocator, s.next, {});
                try pushEdge(&seen, &stack, &in_degree, allocator, s.next);
            },
            .join => |s| {
                try join_bodies.put(allocator, s.id, s.body);
                try pushEdge(&seen, &stack, &in_degree, allocator, s.body);
                try pushEdge(&seen, &stack, &in_degree, allocator, s.remainder);
            },
            .assign_call => |s| {
                if (store.stmtRowOrDefault(s.extra).frame_call == .ordinary) {
                    try pushEdge(&seen, &stack, &in_degree, allocator, s.next);
                }
            },
            inline .assign_literal, .assign_low_level, .assign_ref, .assign_call_erased, .assign_packed_erased_fn, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .init_uninitialized, .dyn, .incref, .decref, .decref_if_initialized, .free, .arena_enter, .arena_exit, .debug, .expect => |s| {
                try pushEdge(&seen, &stack, &in_degree, allocator, s.next);
            },
            .switch_stmt => |s| {
                const brs = store.getCFSwitchBranches(s.branches);
                for (0..brs.len) |i| try pushEdge(&seen, &stack, &in_degree, allocator, GuardedList.at(brs, i).body);
                try pushEdge(&seen, &stack, &in_degree, allocator, s.default_branch);
            },
            .switch_initialized_payload => |s| {
                try pushEdge(&seen, &stack, &in_degree, allocator, s.initialized_branch);
                try pushEdge(&seen, &stack, &in_degree, allocator, s.uninitialized_branch);
            },
            .str_match => |s| {
                try pushEdge(&seen, &stack, &in_degree, allocator, s.on_match);
                try pushEdge(&seen, &stack, &in_degree, allocator, s.on_miss);
            },
            .str_match_set => |s| {
                const arms = store.getStrMatchArms(s.arms);
                for (0..arms.len) |i| try pushEdge(&seen, &stack, &in_degree, allocator, GuardedList.at(arms, i).on_match);
                try pushEdge(&seen, &stack, &in_degree, allocator, s.on_miss);
            },
            .jump, .ret, .crash, .expect_err, .runtime_error, .comptime_exhaustiveness_failed => {},
        }
    }

    const isLocalLiveInAt = struct {
        fn check(
            st: *const LirStore,
            jbodies: *const collections.DenseMapUnmanaged(LIR.JoinPointId, LIR.CFStmtId),
            start: LIR.CFStmtId,
            needle: LIR.LocalId,
            alloc: Allocator,
        ) Allocator.Error!bool {
            const ReadChecker = struct {
                needle: LIR.LocalId,
                found: bool = false,
                fn onRead(ctx: *@This(), loc: LIR.LocalId) void {
                    if (loc == ctx.needle) ctx.found = true;
                }
            };
            var visited: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
            defer visited.deinit(alloc);
            var w: std.ArrayList(LIR.CFStmtId) = .empty;
            defer w.deinit(alloc);
            try visited.put(alloc, start, {});
            try w.append(alloc, start);
            var visits: usize = 0;
            while (w.pop()) |cur_sid| {
                visits += 1;
                if (visits > 512) return true; // conservative cap
                const cf = st.getCFStmtImmediate(cur_sid).*;
                var rc: ReadChecker = .{ .needle = needle };
                body_clone.forEachStmtRead(st, cf, &rc, ReadChecker.onRead);
                if (rc.found) return true;
                // A pure overwrite `set_local(needle, v)` (already checked `v != needle` above)
                // kills `needle` along this path.
                if (cf == .set_local and cf.set_local.target == needle) continue;
                switch (cf) {
                    .join => |j| {
                        // Follow CFG entry (`remainder`), not `body` directly (`jump` enters `body`).
                        if (!visited.contains(j.remainder)) {
                            try visited.put(alloc, j.remainder, {});
                            try w.append(alloc, j.remainder);
                        }
                    },
                    .jump => |jmp| {
                        if (jbodies.get(jmp.target)) |tb| {
                            if (!visited.contains(tb)) {
                                try visited.put(alloc, tb, {});
                                try w.append(alloc, tb);
                            }
                        } else return true;
                    },
                    .assign_call => |s| {
                        if (st.stmtRowOrDefault(s.extra).frame_call == .ordinary and !visited.contains(s.next)) {
                            try visited.put(alloc, s.next, {});
                            try w.append(alloc, s.next);
                        }
                    },
                    inline .set_local, .assign_literal, .assign_low_level, .assign_ref, .assign_call_erased, .assign_packed_erased_fn, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .init_uninitialized, .dyn, .incref, .decref, .decref_if_initialized, .free, .arena_enter, .arena_exit, .debug, .expect => |s| {
                        if (!visited.contains(s.next)) {
                            try visited.put(alloc, s.next, {});
                            try w.append(alloc, s.next);
                        }
                    },
                    .switch_stmt => |s| {
                        const brs = st.getCFSwitchBranches(s.branches);
                        for (0..brs.len) |i| {
                            const b = GuardedList.at(brs, i).body;
                            if (!visited.contains(b)) {
                                try visited.put(alloc, b, {});
                                try w.append(alloc, b);
                            }
                        }
                        if (!visited.contains(s.default_branch)) {
                            try visited.put(alloc, s.default_branch, {});
                            try w.append(alloc, s.default_branch);
                        }
                    },
                    .switch_initialized_payload => |s| {
                        for ([_]LIR.CFStmtId{ s.initialized_branch, s.uninitialized_branch }) |b| {
                            if (!visited.contains(b)) {
                                try visited.put(alloc, b, {});
                                try w.append(alloc, b);
                            }
                        }
                    },
                    .str_match => |s| {
                        for ([_]LIR.CFStmtId{ s.on_match, s.on_miss }) |b| {
                            if (!visited.contains(b)) {
                                try visited.put(alloc, b, {});
                                try w.append(alloc, b);
                            }
                        }
                    },
                    .str_match_set => |s| {
                        const arms = st.getStrMatchArms(s.arms);
                        for (0..arms.len) |i| {
                            const b = GuardedList.at(arms, i).on_match;
                            if (!visited.contains(b)) {
                                try visited.put(alloc, b, {});
                                try w.append(alloc, b);
                            }
                        }
                        if (!visited.contains(s.on_miss)) {
                            try visited.put(alloc, s.on_miss, {});
                            try w.append(alloc, s.on_miss);
                        }
                    },
                    .ret, .crash, .expect_err, .runtime_error, .comptime_exhaustiveness_failed => {},
                }
            }
            return false;
        }
    }.check;

    var rewrites: collections.DenseMapUnmanaged(LIR.CFStmtId, LIR.CFStmtId) = .{};
    defer rewrites.deinit(allocator);
    var changes: u32 = 0;

    for (all_stmts.items) |head_sid| {
        if (store.getCFStmtImmediate(head_sid).* != .set_local) continue;
        // Start only at chain heads (either multiple preds or predecessor isn't `set_local`).
        if ((in_degree.get(head_sid) orelse 0) == 1 and set_pred.contains(head_sid)) continue;

        var chain: [32]LIR.CFStmtId = undefined;
        var chain_len: usize = 0;
        var set_count: usize = 0;
        var cur = head_sid;
        var target_jp: ?LIR.JoinPointId = null;
        while (chain_len < chain.len) {
            const st = store.getCFStmtImmediate(cur).*;
            if (st == .set_local) {
                if (chain_len > 0 and (in_degree.get(cur) orelse 0) != 1) break;
                chain[chain_len] = cur;
                chain_len += 1;
                set_count += 1;
                cur = st.set_local.next;
            } else if (st == .assign_low_level and chain_len > 0 and (in_degree.get(cur) orelse 0) == 1 and
                st.assign_low_level.extra == .none and
                isPureScalarLocal(store, layouts, st.assign_low_level.target) and
                (st.assign_low_level.op == .num_int_add_wrap or
                    st.assign_low_level.op == .num_int_add_proven_cannot_overflow or
                    st.assign_low_level.op == .num_int_sub_wrap or
                    st.assign_low_level.op == .num_int_sub_proven_cannot_overflow))
            {
                // Z3 #191: step across independent pure scalar ALU ops (e.g. `i1 = i + 1` in `dec_finance`)
                // so surrounding 64/128-bit `set_local` chains still forward and drop dead copies.
                chain[chain_len] = cur;
                chain_len += 1;
                cur = st.assign_low_level.next;
            } else if (st == .jump) {
                target_jp = st.jump.target;
                break;
            } else break;
        }
        if (set_count < 2 or target_jp == null) continue;

        // Pass 1: forward pure scalar & 128-bit scalar (`Dec`/`I128`/`U128`, Z3 #191) values along the chain.
        const Alias = struct { dst: LIR.LocalId, src: LIR.LocalId };
        var aliases: [32]Alias = undefined;
        var alias_len: usize = 0;
        for (chain[0..chain_len]) |csid| {
            const st_ptr = store.getCFStmtPtr(csid);
            if (st_ptr.* == .set_local) {
                const sl_ptr = &st_ptr.set_local;
                var resolved_val = sl_ptr.value;
                if (isPureScalarOr128Local(store, layouts, resolved_val)) {
                    for (aliases[0..alias_len]) |al| {
                        if (al.dst == resolved_val) {
                            resolved_val = al.src;
                            break;
                        }
                    }
                    if (resolved_val != sl_ptr.value) {
                        sl_ptr.value = resolved_val;
                        changes += 1;
                    }
                }
                // Invalidate any alias writing or reading `sl_ptr.target`.
                var keep: usize = 0;
                for (aliases[0..alias_len]) |al| {
                    if (al.dst != sl_ptr.target and al.src != sl_ptr.target) {
                        aliases[keep] = al;
                        keep += 1;
                    }
                }
                alias_len = keep;
                if (isPureScalarOr128Local(store, layouts, sl_ptr.target) and sl_ptr.target != resolved_val and alias_len < aliases.len) {
                    aliases[alias_len] = .{ .dst = sl_ptr.target, .src = resolved_val };
                    alias_len += 1;
                }
            } else if (st_ptr.* == .assign_low_level) {
                const ll_ptr = &st_ptr.assign_low_level;
                const ll_args = store.getLocalSpan(ll_ptr.args);
                if (ll_args.len == 2) {
                    var a0 = GuardedList.at(ll_args, 0);
                    var a1 = GuardedList.at(ll_args, 1);
                    var arg_changed = false;
                    if (isPureScalarLocal(store, layouts, a0)) {
                        for (aliases[0..alias_len]) |al| {
                            if (al.dst == a0) {
                                a0 = al.src;
                                arg_changed = true;
                                break;
                            }
                        }
                    }
                    if (isPureScalarLocal(store, layouts, a1)) {
                        for (aliases[0..alias_len]) |al| {
                            if (al.dst == a1) {
                                a1 = al.src;
                                arg_changed = true;
                                break;
                            }
                        }
                    }
                    if (arg_changed) {
                        ll_ptr.args = try store.addLocalSpan(&.{ a0, a1 });
                        changes += 1;
                    }
                }
                var keep: usize = 0;
                for (aliases[0..alias_len]) |al| {
                    if (al.dst != ll_ptr.target and al.src != ll_ptr.target) {
                        aliases[keep] = al;
                        keep += 1;
                    }
                }
                alias_len = keep;
            }
        }

        // Pass 2: drop pure scalar & 128-bit `set_local`s in the chain that are unread later in
        // the chain and not live-in at `target_jp.body`.
        const target_body = join_bodies.get(target_jp.?) orelse continue;
        var dropped: [32]bool = @splat(false);
        var idx: usize = chain_len;
        while (idx > 0) {
            idx -= 1;
            const csid = chain[idx];
            const st_cur = store.getCFStmtImmediate(csid).*;
            if (st_cur != .set_local) continue;
            const sl = st_cur.set_local;
            if (!isPureScalarOr128Local(store, layouts, sl.target)) continue;
            var used_later = false;
            var overwritten_later = false;
            for (idx + 1..chain_len) |j| {
                if (dropped[j]) continue;
                const later_st = store.getCFStmtImmediate(chain[j]).*;
                if (later_st == .set_local) {
                    const later = later_st.set_local;
                    if (later.value == sl.target) {
                        used_later = true;
                        break;
                    }
                    if (later.target == sl.target) {
                        overwritten_later = true;
                        break;
                    }
                } else if (later_st == .assign_low_level) {
                    const ll_args = store.getLocalSpan(later_st.assign_low_level.args);
                    for (0..ll_args.len) |ai| {
                        if (GuardedList.at(ll_args, ai) == sl.target) {
                            used_later = true;
                            break;
                        }
                    }
                    if (used_later) break;
                    if (later_st.assign_low_level.target == sl.target) {
                        overwritten_later = true;
                        break;
                    }
                }
            }
            if (used_later) continue;
            if (!overwritten_later and try isLocalLiveInAt(store, &join_bodies, target_body, sl.target, allocator)) {
                continue;
            }
            dropped[idx] = true;
            try rewrites.put(allocator, csid, sl.next);
            changes += 1;
        }
    }

    if (rewrites.count() > 0) {
        try GvnContext.rewriteAllEdges(store, proc_id, allocator, &rewrites);
    }
    return changes;
}

/// Z3-proven (`verify_lir.py` #36) pure `str_get_utf8_byte_unsafe` sinking past a
/// non-loop cold-reserve `join`.
///
/// Rewrites:
///   `b = str_get_utf8_byte_unsafe(s, idx); join j { remainder: R, body: B }`
/// into:
///   `join j { remainder: R, body: b = str_get_utf8_byte_unsafe(s, idx); B }`
/// whenever `j` has `in_degree == 1`, `j` is non-loop, `b` is never referenced in `R`,
/// and `R` neither modifies `s`/`idx` nor decrefs/frees `s`. This keeps `b` call-free
/// across a cold `list_reserve_for_append` inside `R` so `b` stays in a caller-saved GPR.
fn sinkPureStrBytePastJoinProc(
    store: *LirStore,
    layouts: ?*const layout_mod.Store,
    proc_id: LIR.LirProcSpecId,
    allocator: Allocator,
) Allocator.Error!u32 {
    const body = store.getProcSpec(proc_id).body.get() orelse return 0;

    var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
    defer seen.deinit(allocator);
    var stack: std.ArrayList(LIR.CFStmtId) = .empty;
    defer stack.deinit(allocator);
    var all_stmts: std.ArrayList(LIR.CFStmtId) = .empty;
    defer all_stmts.deinit(allocator);
    var in_degree: collections.DenseMapUnmanaged(LIR.CFStmtId, u32) = .{};
    defer in_degree.deinit(allocator);
    var def_count: collections.DenseMapUnmanaged(LIR.LocalId, u32) = .{};
    defer def_count.deinit(allocator);

    const recordEdge = struct {
        fn go(
            s_map: *collections.DenseMapUnmanaged(LIR.CFStmtId, void),
            stk: *std.ArrayList(LIR.CFStmtId),
            indeg: *collections.DenseMapUnmanaged(LIR.CFStmtId, u32),
            alloc: Allocator,
            sid: LIR.CFStmtId,
        ) Allocator.Error!void {
            const ig = try indeg.getOrPut(alloc, sid);
            ig.value_ptr.* = if (ig.found_existing) ig.value_ptr.* +| 1 else 1;
            if (!s_map.contains(sid)) {
                try s_map.put(alloc, sid, {});
                try stk.append(alloc, sid);
            }
        }
    }.go;
    const recordDef = struct {
        fn go(dc: *collections.DenseMapUnmanaged(LIR.LocalId, u32), alloc: Allocator, loc: LIR.LocalId) Allocator.Error!void {
            const gop = try dc.getOrPut(alloc, loc);
            gop.value_ptr.* = if (gop.found_existing) gop.value_ptr.* +| 1 else 1;
        }
    }.go;

    try seen.put(allocator, body, {});
    try stack.append(allocator, body);
    while (stack.pop()) |sid| {
        try all_stmts.append(allocator, sid);
        const stmt = store.getCFStmtImmediate(sid).*;
        switch (stmt) {
            .assign_literal => |s| {
                try recordDef(&def_count, allocator, s.target);
                try recordEdge(&seen, &stack, &in_degree, allocator, s.next);
            },
            .assign_low_level => |s| {
                try recordDef(&def_count, allocator, s.target);
                try recordEdge(&seen, &stack, &in_degree, allocator, s.next);
            },
            .assign_ref => |s| {
                try recordDef(&def_count, allocator, s.target);
                try recordEdge(&seen, &stack, &in_degree, allocator, s.next);
            },
            .assign_call => |s| {
                try recordDef(&def_count, allocator, s.target);
                if (store.stmtRowOrDefault(s.extra).frame_call == .ordinary) {
                    try recordEdge(&seen, &stack, &in_degree, allocator, s.next);
                }
            },
            .assign_call_erased => |s| {
                try recordDef(&def_count, allocator, s.target);
                try recordEdge(&seen, &stack, &in_degree, allocator, s.next);
            },
            .assign_packed_erased_fn => |s| {
                try recordDef(&def_count, allocator, s.target);
                try recordEdge(&seen, &stack, &in_degree, allocator, s.next);
            },
            .assign_list => |s| {
                try recordDef(&def_count, allocator, s.target);
                try recordEdge(&seen, &stack, &in_degree, allocator, s.next);
            },
            .assign_struct => |s| {
                try recordDef(&def_count, allocator, s.target);
                try recordEdge(&seen, &stack, &in_degree, allocator, s.next);
            },
            .assign_tag => |s| {
                try recordDef(&def_count, allocator, s.target);
                try recordEdge(&seen, &stack, &in_degree, allocator, s.next);
            },
            .set_local => |s| {
                try recordDef(&def_count, allocator, s.target);
                try recordEdge(&seen, &stack, &in_degree, allocator, s.next);
            },
            .init_uninitialized => |s| {
                try recordDef(&def_count, allocator, s.target);
                try recordEdge(&seen, &stack, &in_degree, allocator, s.next);
            },
            .dyn => |s| {
                if (s.target) |t| try recordDef(&def_count, allocator, t);
                try recordEdge(&seen, &stack, &in_degree, allocator, s.next);
            },
            .store_struct => |s| try recordEdge(&seen, &stack, &in_degree, allocator, s.next),
            .store_tag => |s| try recordEdge(&seen, &stack, &in_degree, allocator, s.next),
            .incref => |s| try recordEdge(&seen, &stack, &in_degree, allocator, s.next),
            .decref => |s| try recordEdge(&seen, &stack, &in_degree, allocator, s.next),
            .decref_if_initialized => |s| try recordEdge(&seen, &stack, &in_degree, allocator, s.next),
            .free => |s| try recordEdge(&seen, &stack, &in_degree, allocator, s.next),
            inline .arena_enter, .arena_exit => |s| try recordEdge(&seen, &stack, &in_degree, allocator, s.next),
            .debug => |s| try recordEdge(&seen, &stack, &in_degree, allocator, s.next),
            .expect => |s| try recordEdge(&seen, &stack, &in_degree, allocator, s.next),
            .switch_stmt => |s| {
                const brs = store.getCFSwitchBranches(s.branches);
                for (0..brs.len) |i| try recordEdge(&seen, &stack, &in_degree, allocator, GuardedList.at(brs, i).body);
                try recordEdge(&seen, &stack, &in_degree, allocator, s.default_branch);
            },
            .switch_initialized_payload => |s| {
                try recordEdge(&seen, &stack, &in_degree, allocator, s.initialized_branch);
                try recordEdge(&seen, &stack, &in_degree, allocator, s.uninitialized_branch);
            },
            .join => |s| {
                const params = store.getLocalSpan(s.params);
                for (0..params.len) |i| try recordDef(&def_count, allocator, GuardedList.at(params, i));
                try recordEdge(&seen, &stack, &in_degree, allocator, s.body);
                try recordEdge(&seen, &stack, &in_degree, allocator, s.remainder);
            },
            .str_match => |s| {
                try recordEdge(&seen, &stack, &in_degree, allocator, s.on_match);
                try recordEdge(&seen, &stack, &in_degree, allocator, s.on_miss);
            },
            .str_match_set => |s| {
                const arms = store.getStrMatchArms(s.arms);
                for (0..arms.len) |i| try recordEdge(&seen, &stack, &in_degree, allocator, GuardedList.at(arms, i).on_match);
                try recordEdge(&seen, &stack, &in_degree, allocator, s.on_miss);
            },
            .jump, .ret, .crash, .expect_err, .runtime_error, .comptime_exhaustiveness_failed => {},
        }
    }

    var rewrites: collections.DenseMapUnmanaged(LIR.CFStmtId, LIR.CFStmtId) = .{};
    defer rewrites.deinit(allocator);
    var changes: u32 = 0;

    for (all_stmts.items) |sid| {
        const st = store.getCFStmtImmediate(sid).*;
        if (st != .assign_low_level) continue;
        const ll = st.assign_low_level;
        if (ll.op != .str_get_utf8_byte_unsafe) continue;
        if (store.stmtRowOrDefault(ll.extra).dyn_elem_desc) continue;
        const args = store.getLocalSpan(ll.args);
        if (args.len != 2) continue;
        const b_loc = ll.target;
        const s_loc = GuardedList.at(args, 0);
        const idx_loc = GuardedList.at(args, 1);
        if (!isPureScalarLocal(store, layouts, b_loc)) continue;
        if ((def_count.get(b_loc) orelse 0) != 1) continue;

        const j_sid = ll.next;
        if ((in_degree.get(j_sid) orelse 0) != 1) continue;
        if (rewrites.contains(sid) or rewrites.contains(j_sid)) continue;
        const jst = store.getCFStmtImmediate(j_sid).*;
        if (jst != .join) continue;
        const j = jst.join;

        // Verify `j` is non-loop (no `jump j.id` inside `j.body`).
        var is_loop = false;
        {
            var bseen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
            defer bseen.deinit(allocator);
            var bstack: std.ArrayList(LIR.CFStmtId) = .empty;
            defer bstack.deinit(allocator);
            try bseen.put(allocator, j.body, {});
            try bstack.append(allocator, j.body);
            while (bstack.pop()) |bsid| {
                const bst = store.getCFStmtImmediate(bsid).*;
                if (bst == .jump and bst.jump.target == j.id) {
                    is_loop = true;
                    break;
                }
                var kids: [2]LIR.CFStmtId = undefined;
                var nkids: usize = 0;
                switch (bst) {
                    .assign_literal => |s| {
                        kids[0] = s.next;
                        nkids = 1;
                    },
                    .assign_low_level => |s| {
                        kids[0] = s.next;
                        nkids = 1;
                    },
                    .assign_ref => |s| {
                        kids[0] = s.next;
                        nkids = 1;
                    },
                    .assign_call => |s| {
                        if (store.stmtRowOrDefault(s.extra).frame_call == .ordinary) {
                            kids[0] = s.next;
                            nkids = 1;
                        }
                    },
                    .assign_call_erased => |s| {
                        kids[0] = s.next;
                        nkids = 1;
                    },
                    .assign_packed_erased_fn => |s| {
                        kids[0] = s.next;
                        nkids = 1;
                    },
                    .assign_list => |s| {
                        kids[0] = s.next;
                        nkids = 1;
                    },
                    .assign_struct => |s| {
                        kids[0] = s.next;
                        nkids = 1;
                    },
                    .assign_tag => |s| {
                        kids[0] = s.next;
                        nkids = 1;
                    },
                    .set_local => |s| {
                        kids[0] = s.next;
                        nkids = 1;
                    },
                    .init_uninitialized => |s| {
                        kids[0] = s.next;
                        nkids = 1;
                    },
                    .dyn => |s| {
                        kids[0] = s.next;
                        nkids = 1;
                    },
                    .store_struct => |s| {
                        kids[0] = s.next;
                        nkids = 1;
                    },
                    .store_tag => |s| {
                        kids[0] = s.next;
                        nkids = 1;
                    },
                    .incref => |s| {
                        kids[0] = s.next;
                        nkids = 1;
                    },
                    .decref => |s| {
                        kids[0] = s.next;
                        nkids = 1;
                    },
                    .decref_if_initialized => |s| {
                        kids[0] = s.next;
                        nkids = 1;
                    },
                    .free => |s| {
                        kids[0] = s.next;
                        nkids = 1;
                    },
                    inline .arena_enter, .arena_exit => |s| {
                        kids[0] = s.next;
                        nkids = 1;
                    },
                    .debug => |s| {
                        kids[0] = s.next;
                        nkids = 1;
                    },
                    .expect => |s| {
                        kids[0] = s.next;
                        nkids = 1;
                    },
                    .join => |s| {
                        kids[0] = s.body;
                        kids[1] = s.remainder;
                        nkids = 2;
                    },
                    .switch_initialized_payload => |s| {
                        kids[0] = s.initialized_branch;
                        kids[1] = s.uninitialized_branch;
                        nkids = 2;
                    },
                    .str_match => |s| {
                        kids[0] = s.on_match;
                        kids[1] = s.on_miss;
                        nkids = 2;
                    },
                    .switch_stmt => |s| {
                        const brs = store.getCFSwitchBranches(s.branches);
                        for (0..brs.len) |bi| {
                            const k = GuardedList.at(brs, bi).body;
                            if (!bseen.contains(k)) {
                                try bseen.put(allocator, k, {});
                                try bstack.append(allocator, k);
                            }
                        }
                        kids[0] = s.default_branch;
                        nkids = 1;
                    },
                    .str_match_set => |s| {
                        const arms = store.getStrMatchArms(s.arms);
                        for (0..arms.len) |ai| {
                            const k = GuardedList.at(arms, ai).on_match;
                            if (!bseen.contains(k)) {
                                try bseen.put(allocator, k, {});
                                try bstack.append(allocator, k);
                            }
                        }
                        kids[0] = s.on_miss;
                        nkids = 1;
                    },
                    .jump, .ret, .crash, .expect_err, .runtime_error, .comptime_exhaustiveness_failed => {},
                }
                for (kids[0..nkids]) |k| {
                    if (!bseen.contains(k)) {
                        try bseen.put(allocator, k, {});
                        try bstack.append(allocator, k);
                    }
                }
            }
        }
        if (is_loop) continue;

        // Verify `j.remainder` never mentions `b_loc`, never writes `s_loc`/`idx_loc`,
        // never decrefs/frees `s_loc`, and never contains `.dyn`.
        var b_set: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
        defer b_set.deinit(allocator);
        try b_set.put(allocator, b_loc, {});

        var rem_ok = true;
        var has_jump_to_j = false;
        {
            var rseen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
            defer rseen.deinit(allocator);
            var rstack: std.ArrayList(LIR.CFStmtId) = .empty;
            defer rstack.deinit(allocator);
            try rseen.put(allocator, j.remainder, {});
            try rstack.append(allocator, j.remainder);
            while (rstack.pop()) |rsid| {
                const rst = store.getCFStmtImmediate(rsid).*;
                if (stmtMentionsAnyInSet(store, rst, &b_set)) {
                    rem_ok = false;
                    break;
                }
                const writesLoc = struct {
                    fn check(st_in: LIR.CFStmt, loc: LIR.LocalId, st_store: *const LirStore) bool {
                        return switch (st_in) {
                            .assign_literal => |s| s.target == loc,
                            .assign_ref => |s| s.target == loc,
                            .assign_low_level => |s| s.target == loc,
                            .assign_call => |s| s.target == loc,
                            .assign_call_erased => |s| s.target == loc,
                            .assign_packed_erased_fn => |s| s.target == loc,
                            .assign_list => |s| s.target == loc,
                            .assign_struct => |s| s.target == loc,
                            .assign_tag => |s| s.target == loc,
                            .store_struct => |s| s.dest == loc,
                            .store_tag => |s| s.dest == loc,
                            .set_local => |s| s.target == loc,
                            .init_uninitialized => |s| s.target == loc,
                            .switch_initialized_payload => |s| s.payload == loc,
                            .join => |jn| blk: {
                                const jps = st_store.getLocalSpan(jn.params);
                                for (0..jps.len) |pi| {
                                    if (GuardedList.at(jps, pi) == loc) break :blk true;
                                }
                                break :blk false;
                            },
                            .dyn => true,
                            .decref => |s| s.value == loc,
                            .decref_if_initialized => |s| s.value == loc,
                            .free => |s| s.value == loc,
                            .incref,
                            .switch_stmt,
                            .arena_enter,
                            .arena_exit,
                            .str_match,
                            .str_match_set,
                            .jump,
                            .ret,
                            .crash,
                            .runtime_error,
                            .comptime_exhaustiveness_failed,
                            .debug,
                            .expect,
                            .expect_err,
                            => false,
                        };
                    }
                }.check;
                if (writesLoc(rst, s_loc, store) or writesLoc(rst, idx_loc, store)) {
                    rem_ok = false;
                    break;
                }
                if (rst == .jump and rst.jump.target == j.id) has_jump_to_j = true;
                const pushNext = struct {
                    fn go(
                        sm: *collections.DenseMapUnmanaged(LIR.CFStmtId, void),
                        stk: *std.ArrayList(LIR.CFStmtId),
                        alloc: Allocator,
                        k: LIR.CFStmtId,
                    ) Allocator.Error!void {
                        if (!sm.contains(k)) {
                            try sm.put(alloc, k, {});
                            try stk.append(alloc, k);
                        }
                    }
                }.go;
                switch (rst) {
                    .assign_literal => |s| try pushNext(&rseen, &rstack, allocator, s.next),
                    .assign_low_level => |s| try pushNext(&rseen, &rstack, allocator, s.next),
                    .assign_ref => |s| try pushNext(&rseen, &rstack, allocator, s.next),
                    .assign_call => |s| {
                        if (store.stmtRowOrDefault(s.extra).frame_call == .ordinary) {
                            try pushNext(&rseen, &rstack, allocator, s.next);
                        }
                    },
                    .assign_call_erased => |s| try pushNext(&rseen, &rstack, allocator, s.next),
                    .assign_packed_erased_fn => |s| try pushNext(&rseen, &rstack, allocator, s.next),
                    .assign_list => |s| try pushNext(&rseen, &rstack, allocator, s.next),
                    .assign_struct => |s| try pushNext(&rseen, &rstack, allocator, s.next),
                    .assign_tag => |s| try pushNext(&rseen, &rstack, allocator, s.next),
                    .set_local => |s| try pushNext(&rseen, &rstack, allocator, s.next),
                    .init_uninitialized => |s| try pushNext(&rseen, &rstack, allocator, s.next),
                    .dyn => |s| try pushNext(&rseen, &rstack, allocator, s.next),
                    .store_struct => |s| try pushNext(&rseen, &rstack, allocator, s.next),
                    .store_tag => |s| try pushNext(&rseen, &rstack, allocator, s.next),
                    .incref => |s| try pushNext(&rseen, &rstack, allocator, s.next),
                    .decref => |s| try pushNext(&rseen, &rstack, allocator, s.next),
                    .decref_if_initialized => |s| try pushNext(&rseen, &rstack, allocator, s.next),
                    .free => |s| try pushNext(&rseen, &rstack, allocator, s.next),
                    inline .arena_enter, .arena_exit => |s| try pushNext(&rseen, &rstack, allocator, s.next),
                    .debug => |s| try pushNext(&rseen, &rstack, allocator, s.next),
                    .expect => |s| try pushNext(&rseen, &rstack, allocator, s.next),
                    .join => |s| {
                        try pushNext(&rseen, &rstack, allocator, s.body);
                        try pushNext(&rseen, &rstack, allocator, s.remainder);
                    },
                    .switch_stmt => |s| {
                        const brs = store.getCFSwitchBranches(s.branches);
                        for (0..brs.len) |bi| try pushNext(&rseen, &rstack, allocator, GuardedList.at(brs, bi).body);
                        try pushNext(&rseen, &rstack, allocator, s.default_branch);
                    },
                    .switch_initialized_payload => |s| {
                        try pushNext(&rseen, &rstack, allocator, s.initialized_branch);
                        try pushNext(&rseen, &rstack, allocator, s.uninitialized_branch);
                    },
                    .str_match => |s| {
                        try pushNext(&rseen, &rstack, allocator, s.on_match);
                        try pushNext(&rseen, &rstack, allocator, s.on_miss);
                    },
                    .str_match_set => |s| {
                        const arms = store.getStrMatchArms(s.arms);
                        for (0..arms.len) |ai| try pushNext(&rseen, &rstack, allocator, GuardedList.at(arms, ai).on_match);
                        try pushNext(&rseen, &rstack, allocator, s.on_miss);
                    },
                    .jump, .ret, .crash, .expect_err, .runtime_error, .comptime_exhaustiveness_failed => {},
                }
            }
        }
        if (!rem_ok or !has_jump_to_j) continue;

        var sunk_ll = ll;
        sunk_ll.next = j.body;
        const new_sid = try store.addCFStmt(.{ .assign_low_level = sunk_ll }, store.stmtOrigin(sid));
        store.getCFStmtPtr(j_sid).join.body = new_sid;
        try rewrites.put(allocator, sid, j_sid);
        changes += 1;
    }

    if (rewrites.count() > 0) {
        try GvnContext.rewriteAllEdges(store, proc_id, allocator, &rewrites);
    }
    return changes;
}

fn stmtMentionsAnyInSet(
    store: *const LirStore,
    stmt: LIR.CFStmt,
    set: *const collections.DenseMapUnmanaged(LIR.LocalId, void),
) bool {
    if (stmtReadsAnyInSet(store, stmt, set)) return true;
    return switch (stmt) {
        .assign_literal => |s| set.contains(s.target),
        .assign_ref => |s| set.contains(s.target),
        .assign_low_level => |s| set.contains(s.target),
        .assign_call => |s| set.contains(s.target),
        .assign_call_erased => |s| set.contains(s.target),
        .assign_packed_erased_fn => |s| set.contains(s.target),
        .assign_list => |s| set.contains(s.target),
        .assign_struct => |s| set.contains(s.target),
        .assign_tag => |s| set.contains(s.target),
        .store_struct => |s| set.contains(s.dest),
        .store_tag => |s| set.contains(s.dest),
        .set_local => |s| set.contains(s.target),
        .init_uninitialized => |s| set.contains(s.target),
        .switch_initialized_payload => |s| set.contains(s.payload),
        .join => |j| blk: {
            const jparams = store.getLocalSpan(j.params);
            for (0..jparams.len) |i| {
                if (set.contains(GuardedList.at(jparams, i))) break :blk true;
            }
            break :blk false;
        },
        .dyn => true,
        .incref,
        .decref,
        .decref_if_initialized,
        .free,
        .switch_stmt,
        .str_match,
        .str_match_set,
        .jump,
        .ret,
        .arena_enter,
        .arena_exit,
        .crash,
        .runtime_error,
        .comptime_exhaustiveness_failed,
        .debug,
        .expect,
        .expect_err,
        => false,
    };
}

/// Post-ARC copy-forwarding and forwarding-join collapse (Z3 `verify_lir.py` #30).
///
/// 1. Bypasses straight-line single-use `set_local(t, s); ...; set_local(d, t)`
///    transfer copies (never touching any local referenced by RC ops, proc args,
///    or live join params).
/// 2. Collapses pure forwarding joins
///    `join j(p_0..p_{k-1}) { remainder: R, body: set q_0:=p_0; ...; jump j_next }`
///    by redirecting `set_local(p_i, v)` -> `set_local(q_i, v)` and `jump j` -> `jump j_next`
///    directly inside `R` when `q_i` never appears in `R` and `p_i` is read only in `j.body`.
fn collapseForwardingJoinsProc(
    store: *LirStore,
    proc_id: LIR.LirProcSpecId,
    allocator: Allocator,
) Allocator.Error!u32 {
    if (store.getProcSpec(proc_id).body.get() == null) return 0;

    var proc_args: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
    defer proc_args.deinit(allocator);
    {
        const pargs = store.getLocalSpan(store.getProcSpec(proc_id).args);
        for (0..pargs.len) |i| try proc_args.put(allocator, GuardedList.at(pargs, i), {});
    }

    var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
    defer seen.deinit(allocator);
    var stack: std.ArrayList(LIR.CFStmtId) = .empty;
    defer stack.deinit(allocator);
    var all_stmts: std.ArrayList(LIR.CFStmtId) = .empty;
    defer all_stmts.deinit(allocator);
    var all_joins: std.ArrayList(LIR.CFStmtId) = .empty;
    defer all_joins.deinit(allocator);
    var stmt_in_deg: collections.DenseMapUnmanaged(LIR.CFStmtId, u32) = .{};
    defer stmt_in_deg.deinit(allocator);
    var set_write_count: collections.DenseMapUnmanaged(LIR.LocalId, u32) = .{};
    defer set_write_count.deinit(allocator);
    var non_set_written: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
    defer non_set_written.deinit(allocator);
    var join_param_count: collections.DenseMapUnmanaged(LIR.LocalId, u32) = .{};
    defer join_param_count.deinit(allocator);
    var jump_counts: collections.DenseMapUnmanaged(LIR.JoinPointId, u32) = .{};
    defer jump_counts.deinit(allocator);
    var rewrites: collections.DenseMapUnmanaged(LIR.CFStmtId, LIR.CFStmtId) = .{};
    defer rewrites.deinit(allocator);

    var total_changes: u32 = 0;

    const bumpStmtIn = struct {
        fn add(m: *collections.DenseMapUnmanaged(LIR.CFStmtId, u32), alloc: Allocator, id: LIR.CFStmtId) Allocator.Error!void {
            const gop = try m.getOrPut(alloc, id);
            gop.value_ptr.* = if (gop.found_existing) gop.value_ptr.* +| 1 else 1;
        }
    }.add;

    var round: usize = 0;
    while (round < 256) : (round += 1) {
        const cur_body = store.getProcSpec(proc_id).body.get() orelse break;
        seen.clearRetainingCapacity();
        stack.clearRetainingCapacity();
        all_stmts.clearRetainingCapacity();
        all_joins.clearRetainingCapacity();
        stmt_in_deg.clearRetainingCapacity();
        set_write_count.clearRetainingCapacity();
        non_set_written.clearRetainingCapacity();
        join_param_count.clearRetainingCapacity();
        jump_counts.clearRetainingCapacity();
        rewrites.clearRetainingCapacity();

        {
            var arg_it = proc_args.iterator();
            while (arg_it.next()) |kv| try non_set_written.put(allocator, kv.key_ptr.*, {});
        }
        try bumpStmtIn(&stmt_in_deg, allocator, cur_body);
        try stack.append(allocator, cur_body);
        var has_dyn = false;
        while (stack.pop()) |sid| {
            const gop = try seen.getOrPut(allocator, sid);
            if (gop.found_existing) continue;
            try all_stmts.append(allocator, sid);
            const st = store.getCFStmtImmediate(sid).*;
            switch (st) {
                .set_local => |s| {
                    const wg = try set_write_count.getOrPut(allocator, s.target);
                    wg.value_ptr.* = if (wg.found_existing) wg.value_ptr.* +| 1 else 1;
                    try bumpStmtIn(&stmt_in_deg, allocator, s.next);
                },
                .assign_literal => |s| {
                    try non_set_written.put(allocator, s.target, {});
                    try bumpStmtIn(&stmt_in_deg, allocator, s.next);
                },
                .assign_ref => |s| {
                    try non_set_written.put(allocator, s.target, {});
                    try bumpStmtIn(&stmt_in_deg, allocator, s.next);
                },
                .assign_low_level => |s| {
                    try non_set_written.put(allocator, s.target, {});
                    try bumpStmtIn(&stmt_in_deg, allocator, s.next);
                },
                .assign_call => |s| {
                    try non_set_written.put(allocator, s.target, {});
                    try bumpStmtIn(&stmt_in_deg, allocator, s.next);
                },
                .assign_call_erased => |s| {
                    try non_set_written.put(allocator, s.target, {});
                    try bumpStmtIn(&stmt_in_deg, allocator, s.next);
                },
                .assign_packed_erased_fn => |s| {
                    try non_set_written.put(allocator, s.target, {});
                    try bumpStmtIn(&stmt_in_deg, allocator, s.next);
                },
                .assign_list => |s| {
                    try non_set_written.put(allocator, s.target, {});
                    try bumpStmtIn(&stmt_in_deg, allocator, s.next);
                },
                .assign_struct => |s| {
                    try non_set_written.put(allocator, s.target, {});
                    try bumpStmtIn(&stmt_in_deg, allocator, s.next);
                },
                .assign_tag => |s| {
                    try non_set_written.put(allocator, s.target, {});
                    try bumpStmtIn(&stmt_in_deg, allocator, s.next);
                },
                .store_struct => |s| {
                    try non_set_written.put(allocator, s.dest, {});
                    try bumpStmtIn(&stmt_in_deg, allocator, s.next);
                },
                .store_tag => |s| {
                    try non_set_written.put(allocator, s.dest, {});
                    try bumpStmtIn(&stmt_in_deg, allocator, s.next);
                },
                .init_uninitialized => |s| {
                    try non_set_written.put(allocator, s.target, {});
                    try bumpStmtIn(&stmt_in_deg, allocator, s.next);
                },
                .free => |s| {
                    try non_set_written.put(allocator, s.value, {});
                    try bumpStmtIn(&stmt_in_deg, allocator, s.next);
                },
                .switch_initialized_payload => |s| {
                    try non_set_written.put(allocator, s.payload, {});
                    try bumpStmtIn(&stmt_in_deg, allocator, s.initialized_branch);
                    try bumpStmtIn(&stmt_in_deg, allocator, s.uninitialized_branch);
                },
                .dyn => {
                    has_dyn = true;
                    break;
                },
                .join => |j| {
                    try all_joins.append(allocator, sid);
                    const jparams = store.getLocalSpan(j.params);
                    for (0..jparams.len) |ji| {
                        const jp = GuardedList.at(jparams, ji);
                        const jg = try join_param_count.getOrPut(allocator, jp);
                        jg.value_ptr.* = if (jg.found_existing) jg.value_ptr.* +| 1 else 1;
                    }
                    const jextra = store.stmtRowOrDefault(j.extra);
                    const retained = store.getLocalSpan(jextra.retained);
                    if (!jextra.maybe_uninitialized_params.isEmpty() or retained.len != 0) {
                        for (0..jparams.len) |ji| try non_set_written.put(allocator, GuardedList.at(jparams, ji), {});
                        for (0..retained.len) |ri| try non_set_written.put(allocator, GuardedList.at(retained, ri), {});
                    }
                    try bumpStmtIn(&stmt_in_deg, allocator, j.remainder);
                    try bumpStmtIn(&stmt_in_deg, allocator, j.body);
                    try bumpStmtIn(&stmt_in_deg, allocator, j.body);
                },
                .switch_stmt => |sw| {
                    const brs = store.getCFSwitchBranches(sw.branches);
                    for (0..brs.len) |bi| try bumpStmtIn(&stmt_in_deg, allocator, GuardedList.at(brs, bi).body);
                    try bumpStmtIn(&stmt_in_deg, allocator, sw.default_branch);
                },
                .str_match => |sm| {
                    try bumpStmtIn(&stmt_in_deg, allocator, sm.on_match);
                    try bumpStmtIn(&stmt_in_deg, allocator, sm.on_miss);
                },
                .str_match_set => |sm| {
                    const arms = store.getStrMatchArms(sm.arms);
                    for (0..arms.len) |ai| try bumpStmtIn(&stmt_in_deg, allocator, GuardedList.at(arms, ai).on_match);
                    try bumpStmtIn(&stmt_in_deg, allocator, sm.on_miss);
                },
                .jump => |jp| {
                    const jg = try jump_counts.getOrPut(allocator, jp.target);
                    jg.value_ptr.* = if (jg.found_existing) jg.value_ptr.* +| 1 else 1;
                },
                .incref => |s| try bumpStmtIn(&stmt_in_deg, allocator, s.next),
                .decref => |s| try bumpStmtIn(&stmt_in_deg, allocator, s.next),
                .decref_if_initialized => |s| try bumpStmtIn(&stmt_in_deg, allocator, s.next),
                inline .arena_enter, .arena_exit => |s| try bumpStmtIn(&stmt_in_deg, allocator, s.next),
                .debug => |s| try bumpStmtIn(&stmt_in_deg, allocator, s.next),
                .expect => |s| try bumpStmtIn(&stmt_in_deg, allocator, s.next),
                .ret, .crash, .runtime_error, .comptime_exhaustiveness_failed, .expect_err => {},
            }
            try body_clone.appendSuccessors(store, &stack, sid, allocator);
        }
        if (has_dyn) return total_changes;

        var reads = try body_clone.countReachableReadsWithAllocator(store, cur_body, allocator);
        defer reads.deinit();

        // Phase A: Single-use straight-line transfer-copy bypass (`set t := s; ...; set d := t`).
        var bypassed: u32 = 0;
        for (all_stmts.items) |sid| {
            if (rewrites.contains(sid)) continue;
            const st = store.getCFStmtImmediate(sid).*;
            if (st != .set_local) continue;
            const sl = st.set_local;
            if (sl.target == sl.value) continue;
            if (non_set_written.contains(sl.target)) continue;
            if ((join_param_count.get(sl.target) orelse 0) != 0) continue;
            if ((set_write_count.get(sl.target) orelse 0) != 1) continue;
            if (reads.get(sl.target) != 1) continue;
            const t_info = store.getLocal(sl.target);
            const s_info = store.getLocal(sl.value);
            if (t_info.dyn != null or s_info.dyn != null or t_info.layout_idx != s_info.layout_idx) continue;

            var cur = sl.next;
            var steps: usize = 0;
            while (steps < 16) : (steps += 1) {
                if ((stmt_in_deg.get(cur) orelse 0) != 1) break;
                if (rewrites.contains(cur)) break;
                const nst = store.getCFStmtImmediate(cur).*;
                if (nst != .set_local) break;
                const nsl = nst.set_local;
                if (nsl.value == sl.target and nsl.target != sl.target) {
                    store.getCFStmtPtr(cur).set_local.value = sl.value;
                    try rewrites.put(allocator, sid, sl.next);
                    bypassed += 1;
                    break;
                }
                if (nsl.target == sl.value or nsl.target == sl.target or nsl.value == sl.target) break;
                cur = nsl.next;
            }
            if (bypassed > 0) break; // re-count reads/edges cleanly
        }
        if (bypassed > 0) {
            total_changes += bypassed;
            try GvnContext.rewriteAllEdges(store, proc_id, allocator, &rewrites);
            continue;
        }

        // Phase B: Pure forwarding-join collapse (`join j(p_0..p_{k-1}) { body: set q_i:=p_i; jump j_next }`).
        var collapsed_join = false;
        for (all_joins.items) |join_sid| {
            const j = store.getCFStmtImmediate(join_sid).join;
            const jextra = store.stmtRowOrDefault(j.extra);
            if (!jextra.maybe_uninitialized_params.isEmpty() or store.getLocalSpan(jextra.retained).len != 0) continue;
            const jparams = store.getLocalSpan(j.params);
            if (jparams.len == 0 or jparams.len > 8) continue;
            if (try hasReachableJumpTo(store, j.body, j.id, allocator)) continue;

            // Match straight-line `set_local(q_i, p_i)*; jump j_next` in `j.body`.
            var p_to_q: collections.DenseMapUnmanaged(LIR.LocalId, LIR.LocalId) = .{};
            defer p_to_q.deinit(allocator);
            var q_set: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
            defer q_set.deinit(allocator);
            var p_set: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
            defer p_set.deinit(allocator);
            for (0..jparams.len) |pi| try p_set.put(allocator, GuardedList.at(jparams, pi), {});

            var cur = j.body;
            var j_next: ?LIR.JoinPointId = null;
            var body_ok = true;
            var steps: usize = 0;
            while (steps <= jparams.len) : (steps += 1) {
                const bst = store.getCFStmtImmediate(cur).*;
                if (bst == .jump) {
                    if (bst.jump.target != j.id) j_next = bst.jump.target;
                    break;
                }
                if (bst != .set_local) {
                    body_ok = false;
                    break;
                }
                const bsl = bst.set_local;
                if (!p_set.contains(bsl.value) or p_set.contains(bsl.target)) {
                    body_ok = false;
                    break;
                }
                if (p_to_q.contains(bsl.value) or q_set.contains(bsl.target)) {
                    body_ok = false;
                    break;
                }
                const p_info = store.getLocal(bsl.value);
                const q_info = store.getLocal(bsl.target);
                if (p_info.dyn != null or q_info.dyn != null or p_info.layout_idx != q_info.layout_idx) {
                    body_ok = false;
                    break;
                }
                try p_to_q.put(allocator, bsl.value, bsl.target);
                try q_set.put(allocator, bsl.target, {});
                cur = bsl.next;
            }
            if (!body_ok or j_next == null or p_to_q.count() != jparams.len) continue;

            // Every `p_i` must be owned solely by `j` (read once in `j.body`, no non-set writes).
            var params_ok = true;
            for (0..jparams.len) |pi| {
                const p = GuardedList.at(jparams, pi);
                if (non_set_written.contains(p) or
                    (join_param_count.get(p) orelse 0) != 1 or
                    reads.get(p) != 1)
                {
                    params_ok = false;
                    break;
                }
            }
            if (!params_ok) continue;

            // Scan `j.remainder`: verify NO `q_i` is read or non-`set_local` written in `j.remainder`,
            // every `set_local(p_i, _)` leads straight-line through `[set_local(p_*, _)]* -> jump j.id`
            // (so sibling branches writing `q_i` for `j_next` never interfere!), and every `set_local`
            // writing `p_i` and every `jump j.id` is accounted for in `j.remainder`.
            var rem_seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
            defer rem_seen.deinit(allocator);
            var rem_stack: std.ArrayList(LIR.CFStmtId) = .empty;
            defer rem_stack.deinit(allocator);
            var rem_set_sids: std.ArrayList(LIR.CFStmtId) = .empty;
            defer rem_set_sids.deinit(allocator);
            var rem_jump_sids: std.ArrayList(LIR.CFStmtId) = .empty;
            defer rem_jump_sids.deinit(allocator);
            var rem_p_writes: collections.DenseMapUnmanaged(LIR.LocalId, u32) = .{};
            defer rem_p_writes.deinit(allocator);
            var rem_ok = true;

            try rem_stack.append(allocator, j.remainder);
            while (rem_stack.pop()) |rsid| {
                const rgop = try rem_seen.getOrPut(allocator, rsid);
                if (rgop.found_existing) continue;
                const rst = store.getCFStmtImmediate(rsid).*;
                if (rst != .set_local and stmtMentionsAnyInSet(store, rst, &q_set)) {
                    rem_ok = false;
                    break;
                }
                if (rst == .set_local and q_set.contains(rst.set_local.value)) {
                    rem_ok = false;
                    break;
                }
                if (rst == .set_local and p_set.contains(rst.set_local.target)) {
                    // Verify this `set_local(p_i, _)` is in a straight-line tail `[set_local(p_*, _)]* -> jump j.id`.
                    var tail = rst.set_local.next;
                    var tail_steps: usize = 0;
                    var hits_j = false;
                    while (tail_steps <= jparams.len) : (tail_steps += 1) {
                        const tst = store.getCFStmtImmediate(tail).*;
                        if (tst == .jump and tst.jump.target == j.id) {
                            hits_j = true;
                            break;
                        }
                        if (tst == .set_local and p_set.contains(tst.set_local.target) and !q_set.contains(tst.set_local.value)) {
                            tail = tst.set_local.next;
                            continue;
                        }
                        break;
                    }
                    if (!hits_j) {
                        rem_ok = false;
                        break;
                    }
                    const wg = try rem_p_writes.getOrPut(allocator, rst.set_local.target);
                    wg.value_ptr.* = if (wg.found_existing) wg.value_ptr.* +| 1 else 1;
                    try rem_set_sids.append(allocator, rsid);
                } else if (rst == .jump and rst.jump.target == j.id) {
                    try rem_jump_sids.append(allocator, rsid);
                }
                try body_clone.appendSuccessors(store, &rem_stack, rsid, allocator);
            }
            if (!rem_ok) continue;
            if (rem_jump_sids.items.len != (jump_counts.get(j.id) orelse 0)) continue;
            for (0..jparams.len) |pi| {
                const p = GuardedList.at(jparams, pi);
                if ((rem_p_writes.get(p) orelse 0) != (set_write_count.get(p) orelse 0)) {
                    rem_ok = false;
                    break;
                }
            }
            if (!rem_ok) continue;

            // Rewrite `set_local(p_i, v)` -> `set_local(q_i, v)`, `jump j` -> `jump j_next`, and splice `join j` -> `j.remainder`!
            for (rem_set_sids.items) |rsid| {
                const sl_ptr = &store.getCFStmtPtr(rsid).set_local;
                sl_ptr.target = p_to_q.get(sl_ptr.target).?;
            }
            for (rem_jump_sids.items) |rsid| {
                store.getCFStmtPtr(rsid).jump.target = j_next.?;
            }
            try rewrites.put(allocator, join_sid, j.remainder);
            collapsed_join = true;
            break;
        }
        if (collapsed_join) {
            total_changes += 1;
            try GvnContext.rewriteAllEdges(store, proc_id, allocator, &rewrites);
            continue;
        }
        break;
    }

    return total_changes;
}

/// Z3-proven (`verify_peepholes.py` #190) post-ARC SROA for 2-field pure-scalar struct
/// join parameters (e.g. inlined `scan_string` `{ next, hash }` and `scan_int` `{ next, val }`).
///
/// Replaces a non-refcounted 2-field pure-scalar `.struct_` join param `p` with two scalar
/// join params `(p0, p1)` whenever every write to `p` is an immediately adjacent single-use
/// `tmp = assign_struct(f0, f1); set_local p = tmp` and every read of `p` is solely
/// `assign_ref(.field, p, 0|1)`. Never touches any refcounted local or RC statement.
fn scalarizePureStructJoinParamsProc(
    store: *LirStore,
    layouts: *const layout_mod.Store,
    proc_id: LIR.LirProcSpecId,
    allocator: Allocator,
) Allocator.Error!u32 {
    const body = store.getProcSpec(proc_id).body.get() orelse return 0;

    var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
    defer seen.deinit(allocator);
    var stack: std.ArrayList(LIR.CFStmtId) = .empty;
    defer stack.deinit(allocator);
    var all_stmts: std.ArrayList(LIR.CFStmtId) = .empty;
    defer all_stmts.deinit(allocator);
    var all_joins: std.ArrayList(LIR.CFStmtId) = .empty;
    defer all_joins.deinit(allocator);
    var stmt_in_deg: collections.DenseMapUnmanaged(LIR.CFStmtId, u32) = .{};
    defer stmt_in_deg.deinit(allocator);
    var def_count: collections.DenseMapUnmanaged(LIR.LocalId, u32) = .{};
    defer def_count.deinit(allocator);
    var non_set_written: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
    defer non_set_written.deinit(allocator);
    var struct_def_of: collections.DenseMapUnmanaged(LIR.LocalId, LIR.CFStmtId) = .{};
    defer struct_def_of.deinit(allocator);
    var extractable_def_of: collections.DenseMapUnmanaged(LIR.LocalId, LIR.CFStmtId) = .{};
    defer extractable_def_of.deinit(allocator);
    var proc_args: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
    defer proc_args.deinit(allocator);
    {
        const pargs = store.getLocalSpan(store.getProcSpec(proc_id).args);
        for (0..pargs.len) |i| {
            const a = GuardedList.at(pargs, i);
            try proc_args.put(allocator, a, {});
            try non_set_written.put(allocator, a, {});
        }
    }

    const bumpDef = struct {
        fn add(
            dc: *collections.DenseMapUnmanaged(LIR.LocalId, u32),
            nsw: *collections.DenseMapUnmanaged(LIR.LocalId, void),
            alloc: Allocator,
            lid: LIR.LocalId,
        ) Allocator.Error!void {
            const gop = try dc.getOrPut(alloc, lid);
            gop.value_ptr.* = if (gop.found_existing) gop.value_ptr.* +| 1 else 1;
            try nsw.put(alloc, lid, {});
        }
    }.add;

    try stack.append(allocator, body);
    {
        const dg = try stmt_in_deg.getOrPut(allocator, body);
        dg.value_ptr.* = 1;
    }
    var has_dyn = false;
    while (stack.pop()) |sid| {
        if ((try seen.getOrPut(allocator, sid)).found_existing) continue;
        try all_stmts.append(allocator, sid);
        const st = store.getCFStmtImmediate(sid).*;
        switch (st) {
            .dyn => {
                has_dyn = true;
                break;
            },
            .assign_struct => |s| {
                try bumpDef(&def_count, &non_set_written, allocator, s.target);
                try struct_def_of.put(allocator, s.target, sid);
            },
            .assign_literal => |s| {
                const gop = try def_count.getOrPut(allocator, s.target);
                gop.value_ptr.* = if (gop.found_existing) gop.value_ptr.* +| 1 else 1;
                if (s.value == .static_data) {
                    try extractable_def_of.put(allocator, s.target, sid);
                } else {
                    try non_set_written.put(allocator, s.target, {});
                }
            },
            .assign_ref => |s| {
                const gop = try def_count.getOrPut(allocator, s.target);
                gop.value_ptr.* = if (gop.found_existing) gop.value_ptr.* +| 1 else 1;
                if (s.op.kind != .local or s.extra != .none) {
                    try non_set_written.put(allocator, s.target, {});
                }
            },
            .assign_low_level => |s| {
                try bumpDef(&def_count, &non_set_written, allocator, s.target);
                if (s.op == .list_get_unsafe and !store.stmtRowOrDefault(s.extra).dyn_elem_desc) {
                    try extractable_def_of.put(allocator, s.target, sid);
                }
            },
            .assign_call => |s| try bumpDef(&def_count, &non_set_written, allocator, s.target),
            .assign_call_erased => |s| try bumpDef(&def_count, &non_set_written, allocator, s.target),
            .assign_packed_erased_fn => |s| try bumpDef(&def_count, &non_set_written, allocator, s.target),
            .assign_list => |s| try bumpDef(&def_count, &non_set_written, allocator, s.target),
            .assign_tag => |s| try bumpDef(&def_count, &non_set_written, allocator, s.target),
            .init_uninitialized => |s| try bumpDef(&def_count, &non_set_written, allocator, s.target),
            .store_struct => |s| try bumpDef(&def_count, &non_set_written, allocator, s.dest),
            .store_tag => |s| try bumpDef(&def_count, &non_set_written, allocator, s.dest),
            .free => |s| try bumpDef(&def_count, &non_set_written, allocator, s.value),
            .switch_initialized_payload => |s| try bumpDef(&def_count, &non_set_written, allocator, s.payload),
            .join => |j| {
                try all_joins.append(allocator, sid);
                const jextra = store.stmtRowOrDefault(j.extra);
                const retained = store.getLocalSpan(jextra.retained);
                for (0..retained.len) |ri| try non_set_written.put(allocator, GuardedList.at(retained, ri), {});
                if (!jextra.maybe_uninitialized_params.isEmpty()) {
                    const jparams = store.getLocalSpan(j.params);
                    for (0..jparams.len) |ji| try non_set_written.put(allocator, GuardedList.at(jparams, ji), {});
                }
            },
            .set_local,
            .incref,
            .decref,
            .decref_if_initialized,
            .jump,
            .switch_stmt,
            .str_match,
            .str_match_set,
            .debug,
            .expect,
            .expect_err,
            .ret,
            .crash,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .arena_enter,
            .arena_exit,
            => {},
        }
        const before_len = stack.items.len;
        try body_clone.appendSuccessors(store, &stack, sid, allocator);
        for (stack.items[before_len..]) |child_sid| {
            const dg = try stmt_in_deg.getOrPut(allocator, child_sid);
            dg.value_ptr.* = if (dg.found_existing) dg.value_ptr.* +| 1 else 1;
        }
    }
    if (has_dyn or all_joins.items.len == 0) return 0;

    var reads = try body_clone.countReachableReadsWithAllocator(store, body, allocator);
    defer reads.deinit();

    var rewrites: collections.DenseMapUnmanaged(LIR.CFStmtId, LIR.CFStmtId) = .{};
    defer rewrites.deinit(allocator);
    var new_locals: std.ArrayList(LIR.LocalId) = .empty;
    defer new_locals.deinit(allocator);
    var changes: u32 = 0;

    const WritePair = struct {
        kind: enum { assign_struct, extract_fields, direct_static_data },
        as_sid: LIR.CFStmtId,
        sl_sid: LIR.CFStmtId,
        is_set_local: bool,
    };
    var write_pairs: std.ArrayList(WritePair) = .empty;
    defer write_pairs.deinit(allocator);
    var field_reads: std.ArrayList(LIR.CFStmtId) = .empty;
    defer field_reads.deinit(allocator);
    var list_set_uses: std.ArrayList(LIR.CFStmtId) = .empty;
    defer list_set_uses.deinit(allocator);
    var seen_params: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
    defer seen_params.deinit(allocator);

    const isPureScalarLayoutIdx = struct {
        fn check(ls: *const layout_mod.Store, lidx: layout_mod.Idx) bool {
            if (lidx == .bool or
                lidx == .u8 or lidx == .i8 or
                lidx == .u16 or lidx == .i16 or
                lidx == .u32 or lidx == .i32 or
                lidx == .u64 or lidx == .i64)
            {
                return true;
            }
            const l = ls.getLayout(lidx);
            if (l.tag == .tag_union and !ls.layoutContainsRefcounted(l)) {
                const info = ls.getTagUnionInfo(l);
                const total_sz = info.data.size.get(ls.targetUsize());
                return total_sz == info.data.discriminant_size and info.data.discriminant_size <= 8;
            }
            return false;
        }
    }.check;

    for (all_joins.items) |join_sid| {
        const j = store.getCFStmtImmediate(join_sid).join;
        const jextra = store.stmtRowOrDefault(j.extra);
        if (!jextra.maybe_uninitialized_params.isEmpty()) continue;
        const jparams = store.getLocalSpan(j.params);
        if (jparams.len == 0) continue;

        var new_jparams: std.ArrayList(LIR.LocalId) = .empty;
        defer new_jparams.deinit(allocator);
        var join_changed = false;

        for (0..jparams.len) |pi| {
            const p = GuardedList.at(jparams, pi);
            const ok_candidate = blk_cand: {
                if (seen_params.contains(p) or proc_args.contains(p) or non_set_written.contains(p)) break :blk_cand false;
                const ploc = store.getLocal(p);
                if (ploc.dyn != null) break :blk_cand false;
                const lay = layouts.getLayout(ploc.layout_idx);
                if (lay.tag != .struct_ or layouts.layoutContainsRefcounted(lay)) break :blk_cand false;

                // Verify the struct has exactly 2 non-padding fields at original indices 0 and 1,
                // both pure scalars (Z3 #190, #211).
                const sidx = lay.getStruct().idx;
                const sdata = layouts.getStructData(sidx);
                const sfields = layouts.struct_fields.sliceRange(sdata.getFields());
                var non_pad: u32 = 0;
                var has_idx0 = false;
                var has_idx1 = false;
                for (0..sfields.len) |fi| {
                    const sf = sfields.get(fi);
                    if (sf.is_padding) continue;
                    non_pad += 1;
                    if (sf.index == 0) has_idx0 = true else if (sf.index == 1) has_idx1 = true;
                }
                if (non_pad != 2 or !has_idx0 or !has_idx1) break :blk_cand false;
                const struct_fl0 = layouts.getStructFieldLayoutByOriginalIndex(sidx, 0);
                const struct_fl1 = layouts.getStructFieldLayoutByOriginalIndex(sidx, 1);
                if (!isPureScalarLayoutIdx(layouts, struct_fl0) or !isPureScalarLayoutIdx(layouts, struct_fl1)) break :blk_cand false;

                write_pairs.clearRetainingCapacity();
                field_reads.clearRetainingCapacity();
                list_set_uses.clearRetainingCapacity();
                var field_layouts: ?[2]layout_mod.Idx = null;

                for (all_stmts.items) |sid| {
                    if (rewrites.contains(sid)) continue;
                    const st = store.getCFStmtImmediate(sid).*;
                    const is_sl_write = st == .set_local and st.set_local.target == p;
                    const is_ref_write = st == .assign_ref and st.assign_ref.op.kind == .local and
                        st.assign_ref.extra == .none and st.assign_ref.target == p;
                    if (is_sl_write or is_ref_write) {
                        const tmp = if (is_sl_write) st.set_local.value else st.assign_ref.op.source;
                        if (tmp == p or (def_count.get(tmp) orelse 0) != 1 or reads.get(tmp) != 1) break :blk_cand false;
                        if ((stmt_in_deg.get(sid) orelse 0) != 1) break :blk_cand false;
                        if (struct_def_of.get(tmp)) |as_sid| {
                            if (rewrites.contains(as_sid)) break :blk_cand false;
                            const as_st = store.getCFStmtImmediate(as_sid).assign_struct;
                            if (as_st.next != sid) break :blk_cand false;
                            const fspan = store.getLocalSpan(as_st.fields);
                            if (fspan.len != 2) break :blk_cand false;
                            const f0 = GuardedList.at(fspan, 0);
                            const f1 = GuardedList.at(fspan, 1);
                            if (f0 == p or f1 == p or f0 == tmp or f1 == tmp) break :blk_cand false;
                            if (!isPureScalarLocal(store, layouts, f0) or !isPureScalarLocal(store, layouts, f1)) break :blk_cand false;
                            const fl0 = store.getLocal(f0).layout_idx;
                            const fl1 = store.getLocal(f1).layout_idx;
                            if (fl0 != struct_fl0 or fl1 != struct_fl1) break :blk_cand false;
                            if (field_layouts) |prev_fl| {
                                if (prev_fl[0] != fl0 or prev_fl[1] != fl1) break :blk_cand false;
                            } else {
                                field_layouts = .{ fl0, fl1 };
                            }
                            try write_pairs.append(allocator, .{ .kind = .assign_struct, .as_sid = as_sid, .sl_sid = sid, .is_set_local = is_sl_write });
                            continue;
                        }
                        if (extractable_def_of.get(tmp)) |def_sid| {
                            if (rewrites.contains(def_sid)) break :blk_cand false;
                            const tmp_loc = store.getLocal(tmp);
                            if (tmp_loc.dyn != null or tmp_loc.layout_idx != ploc.layout_idx) break :blk_cand false;
                            const def_st = store.getCFStmtImmediate(def_sid).*;
                            const def_next = if (def_st == .assign_low_level)
                                def_st.assign_low_level.next
                            else if (def_st == .assign_literal)
                                def_st.assign_literal.next
                            else
                                break :blk_cand false;
                            if (def_next != sid) break :blk_cand false;
                            if (field_layouts) |prev_fl| {
                                if (prev_fl[0] != struct_fl0 or prev_fl[1] != struct_fl1) break :blk_cand false;
                            } else {
                                field_layouts = .{ struct_fl0, struct_fl1 };
                            }
                            try write_pairs.append(allocator, .{ .kind = .extract_fields, .as_sid = def_sid, .sl_sid = sid, .is_set_local = is_sl_write });
                            continue;
                        }
                        break :blk_cand false;
                    }
                    if (st == .assign_literal and st.assign_literal.value == .static_data and st.assign_literal.target == p) {
                        if (field_layouts) |prev_fl| {
                            if (prev_fl[0] != struct_fl0 or prev_fl[1] != struct_fl1) break :blk_cand false;
                        } else {
                            field_layouts = .{ struct_fl0, struct_fl1 };
                        }
                        try write_pairs.append(allocator, .{ .kind = .direct_static_data, .as_sid = sid, .sl_sid = sid, .is_set_local = false });
                        continue;
                    }
                    if (st == .assign_ref and st.assign_ref.op.kind == .field and
                        st.assign_ref.extra == .none and st.assign_ref.op.source == p)
                    {
                        if (st.assign_ref.target == p or st.assign_ref.op.index >= 2) break :blk_cand false;
                        try field_reads.append(allocator, sid);
                        continue;
                    }
                    if (st == .assign_low_level and
                        (st.assign_low_level.op == .list_set or st.assign_low_level.op == .list_set_in_place_unsafe) and
                        !store.stmtRowOrDefault(st.assign_low_level.extra).dyn_elem_desc and
                        st.assign_low_level.target != p)
                    {
                        const ls_args = store.getLocalSpan(st.assign_low_level.args);
                        if (ls_args.len == 3 and
                            GuardedList.at(ls_args, 0) != p and
                            GuardedList.at(ls_args, 1) != p and
                            GuardedList.at(ls_args, 2) == p)
                        {
                            try list_set_uses.append(allocator, sid);
                            continue;
                        }
                    }
                    // Reject if any other statement reads `p`.
                    const ReadCheck = struct {
                        needle: LIR.LocalId,
                        found: bool = false,
                        fn onRead(ctx: *@This(), loc: LIR.LocalId) void {
                            if (loc == ctx.needle) ctx.found = true;
                        }
                    };
                    var rc: ReadCheck = .{ .needle = p };
                    body_clone.forEachStmtRead(store, st, &rc, ReadCheck.onRead);
                    if (rc.found) break :blk_cand false;
                }

                if (write_pairs.items.len == 0 or field_reads.items.len == 0 or field_layouts == null) break :blk_cand false;
                const fl = field_layouts.?;
                for (field_reads.items) |rsid| {
                    const r = store.getCFStmtImmediate(rsid).assign_ref;
                    if (store.getLocal(r.target).layout_idx != fl[r.op.index]) break :blk_cand false;
                }

                // Perform SROA replacement: `p` -> `(p0, p1)`.
                const p0 = try store.addLocal(.{ .layout_idx = fl[0] });
                const p1 = try store.addLocal(.{ .layout_idx = fl[1] });
                try new_locals.append(allocator, p0);
                try new_locals.append(allocator, p1);
                try seen_params.put(allocator, p, {});

                for (write_pairs.items) |wp| {
                    const orig = store.stmtOrigin(wp.sl_sid);
                    switch (wp.kind) {
                        .assign_struct => {
                            const as_st = store.getCFStmtImmediate(wp.as_sid).assign_struct;
                            const fspan = store.getLocalSpan(as_st.fields);
                            const f0 = GuardedList.at(fspan, 0);
                            const f1 = GuardedList.at(fspan, 1);
                            if (wp.is_set_local) {
                                const sl_st = store.getCFStmtImmediate(wp.sl_sid).set_local;
                                const s1 = try store.addCFStmt(.{ .set_local = .{
                                    .target = p1,
                                    .value = f1,
                                    .mode = sl_st.mode,
                                    .next = sl_st.next,
                                } }, orig);
                                const s0 = try store.addCFStmt(.{ .set_local = .{
                                    .target = p0,
                                    .value = f0,
                                    .mode = sl_st.mode,
                                    .next = s1,
                                } }, orig);
                                try rewrites.put(allocator, wp.as_sid, s0);
                            } else {
                                const ref_st = store.getCFStmtImmediate(wp.sl_sid).assign_ref;
                                const s1 = try store.addCFStmt(.{ .assign_ref = .{
                                    .target = p1,
                                    .op = .{ .kind = .local, .source = f1 },
                                    .next = ref_st.next,
                                } }, orig);
                                const s0 = try store.addCFStmt(.{ .assign_ref = .{
                                    .target = p0,
                                    .op = .{ .kind = .local, .source = f0 },
                                    .next = s1,
                                } }, orig);
                                try rewrites.put(allocator, wp.as_sid, s0);
                            }
                        },
                        .extract_fields => {
                            // Z3 #211: extract scalar fields from `list_get_unsafe` or `static_data`
                            // so dead fields vanish and live fields stay in GPRs with zero stack spill.
                            if (wp.is_set_local) {
                                const sl_st = store.getCFStmtImmediate(wp.sl_sid).set_local;
                                const tmp = sl_st.value;
                                const f0_tmp = try store.addLocal(.{ .layout_idx = fl[0] });
                                const f1_tmp = try store.addLocal(.{ .layout_idx = fl[1] });
                                try new_locals.append(allocator, f0_tmp);
                                try new_locals.append(allocator, f1_tmp);
                                const s_set1 = try store.addCFStmt(.{ .set_local = .{
                                    .target = p1,
                                    .value = f1_tmp,
                                    .mode = sl_st.mode,
                                    .next = sl_st.next,
                                } }, orig);
                                const s_set0 = try store.addCFStmt(.{ .set_local = .{
                                    .target = p0,
                                    .value = f0_tmp,
                                    .mode = sl_st.mode,
                                    .next = s_set1,
                                } }, orig);
                                const s_ref1 = try store.addCFStmt(.{ .assign_ref = .{
                                    .target = f1_tmp,
                                    .op = .{ .kind = .field, .source = tmp, .index = 1 },
                                    .next = s_set0,
                                } }, orig);
                                const s_ref0 = try store.addCFStmt(.{ .assign_ref = .{
                                    .target = f0_tmp,
                                    .op = .{ .kind = .field, .source = tmp, .index = 0 },
                                    .next = s_ref1,
                                } }, orig);
                                try rewrites.put(allocator, wp.sl_sid, s_ref0);
                            } else {
                                const ref_st = store.getCFStmtImmediate(wp.sl_sid).assign_ref;
                                const tmp = ref_st.op.source;
                                const s_ref1 = try store.addCFStmt(.{ .assign_ref = .{
                                    .target = p1,
                                    .op = .{ .kind = .field, .source = tmp, .index = 1 },
                                    .next = ref_st.next,
                                } }, orig);
                                const s_ref0 = try store.addCFStmt(.{ .assign_ref = .{
                                    .target = p0,
                                    .op = .{ .kind = .field, .source = tmp, .index = 0 },
                                    .next = s_ref1,
                                } }, orig);
                                try rewrites.put(allocator, wp.sl_sid, s_ref0);
                            }
                        },
                        .direct_static_data => {
                            // Z3 #211: materialize static struct literal into a fresh temp and extract `(p0, p1)`.
                            const al_st = store.getCFStmtImmediate(wp.sl_sid).assign_literal;
                            const tmp = try store.addLocal(.{ .layout_idx = ploc.layout_idx });
                            try new_locals.append(allocator, tmp);
                            const s_ref1 = try store.addCFStmt(.{ .assign_ref = .{
                                .target = p1,
                                .op = .{ .kind = .field, .source = tmp, .index = 1 },
                                .next = al_st.next,
                            } }, orig);
                            const s_ref0 = try store.addCFStmt(.{ .assign_ref = .{
                                .target = p0,
                                .op = .{ .kind = .field, .source = tmp, .index = 0 },
                                .next = s_ref1,
                            } }, orig);
                            const s_lit = try store.addCFStmt(.{ .assign_literal = .{
                                .target = tmp,
                                .value = al_st.value,
                                .next = s_ref0,
                            } }, orig);
                            try rewrites.put(allocator, wp.sl_sid, s_lit);
                        },
                    }
                }
                for (field_reads.items) |rsid| {
                    const r_ptr = &store.getCFStmtPtr(rsid).assign_ref;
                    const fld_idx = r_ptr.op.index;
                    r_ptr.op = .{ .kind = .local, .source = if (fld_idx == 0) p0 else p1 };
                }
                for (list_set_uses.items) |ls_sid| {
                    // Z3 #211: repack `(p0, p1)` only at `list_set`/`list_set_in_place_unsafe` consumer sites.
                    const ls_orig = store.stmtOrigin(ls_sid);
                    var new_ll = store.getCFStmtImmediate(ls_sid).assign_low_level;
                    const old_args = store.getLocalSpan(new_ll.args);
                    const repack = try store.addLocal(.{ .layout_idx = ploc.layout_idx });
                    try new_locals.append(allocator, repack);
                    new_ll.args = try store.addLocalSpan(&.{
                        GuardedList.at(old_args, 0),
                        GuardedList.at(old_args, 1),
                        repack,
                    });
                    const new_ls_sid = try store.addCFStmt(.{ .assign_low_level = new_ll }, ls_orig);
                    const repack_sid = try store.addCFStmt(.{ .assign_struct = .{
                        .target = repack,
                        .fields = try store.addLocalSpan(&.{ p0, p1 }),
                        .next = new_ls_sid,
                    } }, ls_orig);
                    try rewrites.put(allocator, ls_sid, repack_sid);
                }
                try new_jparams.append(allocator, p0);
                try new_jparams.append(allocator, p1);
                join_changed = true;
                changes += 1;
                break :blk_cand true;
            };
            if (!ok_candidate) {
                try new_jparams.append(allocator, p);
            }
        }
        if (join_changed) {
            const jparams_span = try store.addLocalSpan(new_jparams.items);
            store.getCFStmtPtr(join_sid).join.params = jparams_span;
        }
    }

    if (rewrites.count() > 0) {
        try GvnContext.rewriteAllEdges(store, proc_id, allocator, &rewrites);
    }
    if (new_locals.items.len > 0) {
        const proc = store.getProcSpecImmediate(proc_id);
        const old = store.getLocalSpan(proc.frame_locals);
        var merged = try std.ArrayList(LIR.LocalId).initCapacity(allocator, old.len + new_locals.items.len);
        defer merged.deinit(allocator);
        for (0..old.len) |i| merged.appendAssumeCapacity(GuardedList.at(old, i));
        merged.appendSliceAssumeCapacity(new_locals.items);
        const lessThan = struct {
            fn f(_: void, a: LIR.LocalId, b: LIR.LocalId) bool {
                return @backingInt(a) < @backingInt(b);
            }
        }.f;
        std.mem.sort(LIR.LocalId, merged.items, {}, lessThan);
        var unique_len: usize = 0;
        for (merged.items) |loc| {
            if (unique_len == 0 or merged.items[unique_len - 1] != loc) {
                merged.items[unique_len] = loc;
                unique_len += 1;
            }
        }
        const merged_span = try store.addLocalSpan(merged.items[0..unique_len]);
        store.getProcSpecPtr(proc_id).frame_locals = merged_span;
    }
    return changes;
}

fn isPureDeadElimLowLevelOp(op: LowLevel) bool {
    return op == .list_len or
        op == .list_owned_unique or
        op == .list_slack_unique or
        op == .num_int_add_wrap or
        op == .num_int_add_proven_cannot_overflow or
        op == .num_int_sub_wrap or
        op == .num_int_sub_proven_cannot_overflow or
        op == .num_int_mul_wrap or
        op == .num_int_mul_proven_cannot_overflow or
        op == .num_bitwise_and or
        op == .num_bitwise_or or
        op == .num_bitwise_xor or
        op == .num_shift_left_by or
        op == .num_shift_right_by or
        op == .num_shift_right_zf_by or
        op == .num_is_eq or
        op == .num_is_lt or
        op == .num_is_lte or
        op == .num_is_gt or
        op == .num_is_gte or
        op == .bool_not or
        op == .bool_likely or
        op == .u8_to_u16 or op == .u8_to_u32 or op == .u8_to_u64 or
        op == .u8_to_i16 or op == .u8_to_i32 or op == .u8_to_i64 or
        op == .u16_to_u32 or op == .u16_to_u64 or op == .u16_to_i32 or op == .u16_to_i64 or
        op == .u32_to_u64 or op == .u32_to_i64 or
        op == .i8_to_i16 or op == .i8_to_i32 or op == .i8_to_i64 or
        op == .i16_to_i32 or op == .i16_to_i64 or
        op == .i32_to_i64 or
        op == .i8_to_u8_wrap or op == .u8_to_i8_wrap or
        op == .i16_to_u16_wrap or op == .u16_to_i16_wrap or
        op == .i32_to_u32_wrap or op == .u32_to_i32_wrap or
        op == .u64_to_i8_wrap or op == .u64_to_i16_wrap or op == .u64_to_i32_wrap or op == .u64_to_i64_wrap or
        op == .u64_to_u8_wrap or op == .u64_to_u16_wrap or op == .u64_to_u32_wrap or
        op == .i64_to_i8_wrap or op == .i64_to_i16_wrap or op == .i64_to_i32_wrap or
        op == .i64_to_u8_wrap or op == .i64_to_u16_wrap or op == .i64_to_u32_wrap or op == .i64_to_u64_wrap;
}

/// Z3 #193: Flow-sensitive backward-liveness dead pure-scalar write elimination.
/// Eliminates pure non-refcounted scalar writes (`assign_tag` payload-free, `assign_literal`,
/// `assign_ref(.local/.discriminant)`, `set_local`, pure non-trapping `assign_low_level`)
/// whose target is not live-out at that statement—even when the same `LocalId` is redefined
/// and read in another branch (e.g. short-circuit `Bool` `tag v1 d1` / `tag v0 d0` arms).
fn elimFlowSensitiveDeadPureScalarsProc(
    store: *LirStore,
    layouts: ?*const layout_mod.Store,
    proc_id: LIR.LirProcSpecId,
    allocator: Allocator,
) Allocator.Error!u32 {
    var total_changes: u32 = 0;
    var round: usize = 0;
    while (round < 4) : (round += 1) {
        const proc = store.getProcSpecImmediate(proc_id);
        const body = proc.body.get() orelse return total_changes;

        var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, u32) = .{};
        defer seen.deinit(allocator);
        var all_stmts: std.ArrayList(LIR.CFStmtId) = .empty;
        defer all_stmts.deinit(allocator);
        var stack: std.ArrayList(LIR.CFStmtId) = .empty;
        defer stack.deinit(allocator);
        var join_body_of: collections.DenseMapUnmanaged(LIR.JoinPointId, LIR.CFStmtId) = .{};
        defer join_body_of.deinit(allocator);
        var pinned: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
        defer pinned.deinit(allocator);

        const proc_args = store.getLocalSpan(proc.args);
        for (0..proc_args.len) |i| try pinned.put(allocator, GuardedList.at(proc_args, i), {});

        try stack.append(allocator, body);
        var has_dyn = false;
        while (stack.pop()) |sid| {
            const gop = try seen.getOrPut(allocator, sid);
            if (gop.found_existing) continue;
            gop.value_ptr.* = @intCast(all_stmts.items.len);
            try all_stmts.append(allocator, sid);
            const st = store.getCFStmtImmediate(sid).*;
            if (st == .dyn) {
                has_dyn = true;
                break;
            }
            if (st == .join) {
                try join_body_of.put(allocator, st.join.id, st.join.body);
                const jextra = store.stmtRowOrDefault(st.join.extra);
                const ret_span = store.getLocalSpan(jextra.retained);
                for (0..ret_span.len) |i| try pinned.put(allocator, GuardedList.at(ret_span, i), {});
                const mu_span = store.getLocalSpan(jextra.maybe_uninitialized_params);
                for (0..mu_span.len) |i| try pinned.put(allocator, GuardedList.at(mu_span, i), {});
                const mc_span = store.getLocalSpan(jextra.maybe_uninitialized_conditions);
                for (0..mc_span.len) |i| try pinned.put(allocator, GuardedList.at(mc_span, i), {});
            }
            try body_clone.appendSuccessors(store, &stack, sid, allocator);
        }
        if (has_dyn or all_stmts.items.len == 0) return total_changes;

        // Collect candidate pure scalar locals that have at least one pure-write stmt.
        var cand_idx: collections.DenseMapUnmanaged(LIR.LocalId, u32) = .{};
        defer cand_idx.deinit(allocator);
        var cand_count: u32 = 0;

        const maybeAddCand = struct {
            fn add(
                st_store: *const LirStore,
                ls: ?*const layout_mod.Store,
                pin: *const collections.DenseMapUnmanaged(LIR.LocalId, void),
                ci: *collections.DenseMapUnmanaged(LIR.LocalId, u32),
                cnt: *u32,
                alloc: Allocator,
                loc: LIR.LocalId,
            ) Allocator.Error!void {
                if (pin.contains(loc)) return;
                if (!isPureScalarLocal(st_store, ls, loc)) return;
                const g = try ci.getOrPut(alloc, loc);
                if (!g.found_existing) {
                    g.value_ptr.* = cnt.*;
                    cnt.* += 1;
                }
            }
        }.add;

        for (all_stmts.items) |sid| {
            const st = store.getCFStmtImmediate(sid).*;
            switch (st) {
                .assign_tag => |s| {
                    if (s.payload == null) try maybeAddCand(store, layouts, &pinned, &cand_idx, &cand_count, allocator, s.target);
                },
                .assign_literal => |s| try maybeAddCand(store, layouts, &pinned, &cand_idx, &cand_count, allocator, s.target),
                .assign_ref => |s| {
                    if ((s.op.kind == .local or s.op.kind == .discriminant or s.op.kind == .field) and s.extra == .none) {
                        try maybeAddCand(store, layouts, &pinned, &cand_idx, &cand_count, allocator, s.target);
                    }
                },
                .set_local => |s| try maybeAddCand(store, layouts, &pinned, &cand_idx, &cand_count, allocator, s.target),
                .assign_low_level => |s| {
                    if (isPureDeadElimLowLevelOp(s.op) and !store.stmtRowOrDefault(s.extra).dyn_elem_desc) {
                        try maybeAddCand(store, layouts, &pinned, &cand_idx, &cand_count, allocator, s.target);
                    }
                },
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_list,
                .assign_struct,
                .store_struct,
                .store_tag,
                .init_uninitialized,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .arena_enter,
                .arena_exit,
                .join,
                .jump,
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .debug,
                .expect,
                .expect_err,
                .ret,
                .crash,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .dyn,
                => {},
            }
        }
        if (cand_count == 0) return total_changes;

        const n_stmts = all_stmts.items.len;
        const words: usize = (@as(usize, cand_count) + 63) / 64;
        const total_words = n_stmts * words;
        const use_bits = try allocator.alloc(u64, total_words);
        defer allocator.free(use_bits);
        const def_bits = try allocator.alloc(u64, total_words);
        defer allocator.free(def_bits);
        const live_in = try allocator.alloc(u64, total_words);
        defer allocator.free(live_in);
        const live_out = try allocator.alloc(u64, total_words);
        defer allocator.free(live_out);
        @memset(use_bits, 0);
        @memset(def_bits, 0);
        @memset(live_in, 0);
        @memset(live_out, 0);

        const setBit = struct {
            fn f(bits: []u64, base_off: usize, idx: u32) void {
                bits[base_off + @as(usize, idx >> 6)] |= (@as(u64, 1) << @as(u6, @intCast(idx & 63)));
            }
        }.f;

        const ReadMarker = struct {
            ci: *const collections.DenseMapUnmanaged(LIR.LocalId, u32),
            bits: []u64,
            base_off: usize,
            fn onRead(ctx: *@This(), loc: LIR.LocalId) void {
                if (ctx.ci.get(loc)) |idx| {
                    ctx.bits[ctx.base_off + @as(usize, idx >> 6)] |= (@as(u64, 1) << @as(u6, @intCast(idx & 63)));
                }
            }
        };

        // Build per-statement `use_bits`, `def_bits`, and compact execution CFG successors.
        const succ_starts = try allocator.alloc(u32, n_stmts + 1);
        defer allocator.free(succ_starts);
        var succ_list: std.ArrayList(u32) = .empty;
        defer succ_list.deinit(allocator);

        for (all_stmts.items, 0..) |sid, si| {
            const base_off = si * words;
            const st = store.getCFStmtImmediate(sid).*;
            var rm: ReadMarker = .{ .ci = &cand_idx, .bits = use_bits, .base_off = base_off };
            body_clone.forEachStmtRead(store, st, &rm, ReadMarker.onRead);

            const def_loc_opt: ?LIR.LocalId = switch (st) {
                .assign_literal => |s| s.target,
                .assign_ref => |s| s.target,
                .assign_low_level => |s| s.target,
                .assign_call => |s| s.target,
                .assign_call_erased => |s| s.target,
                .assign_packed_erased_fn => |s| s.target,
                .assign_list => |s| s.target,
                .assign_struct => |s| s.target,
                .assign_tag => |s| s.target,
                .set_local => |s| s.target,
                .init_uninitialized => |s| s.target,
                .switch_initialized_payload => |s| s.payload,
                .store_struct,
                .store_tag,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .arena_enter,
                .arena_exit,
                .join,
                .jump,
                .switch_stmt,
                .str_match,
                .str_match_set,
                .debug,
                .expect,
                .expect_err,
                .ret,
                .crash,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .dyn,
                => null,
            };
            if (def_loc_opt) |dloc| {
                if (cand_idx.get(dloc)) |idx| setBit(def_bits, base_off, idx);
            }

            succ_starts[si] = @intCast(succ_list.items.len);
            switch (st) {
                .join => |j| {
                    if (seen.get(j.remainder)) |ti| try succ_list.append(allocator, ti);
                },
                .jump => |j| {
                    if (join_body_of.get(j.target)) |jb| {
                        if (seen.get(jb)) |ti| try succ_list.append(allocator, ti);
                    }
                },
                .switch_stmt => |s| {
                    const brs = store.getCFSwitchBranches(s.branches);
                    for (0..brs.len) |bi| {
                        if (seen.get(GuardedList.at(brs, bi).body)) |ti| try succ_list.append(allocator, ti);
                    }
                    if (seen.get(s.default_branch)) |ti| try succ_list.append(allocator, ti);
                },
                .switch_initialized_payload => |s| {
                    if (seen.get(s.initialized_branch)) |ti| try succ_list.append(allocator, ti);
                    if (seen.get(s.uninitialized_branch)) |ti| try succ_list.append(allocator, ti);
                },
                .str_match => |s| {
                    if (seen.get(s.on_match)) |ti| try succ_list.append(allocator, ti);
                    if (seen.get(s.on_miss)) |ti| try succ_list.append(allocator, ti);
                },
                .str_match_set => |s| {
                    const arms = store.getStrMatchArms(s.arms);
                    for (0..arms.len) |ai| {
                        if (seen.get(GuardedList.at(arms, ai).on_match)) |ti| try succ_list.append(allocator, ti);
                    }
                    if (seen.get(s.on_miss)) |ti| try succ_list.append(allocator, ti);
                },
                .assign_call => |s| {
                    if (store.stmtRowOrDefault(s.extra).frame_call == .ordinary) {
                        if (seen.get(s.next)) |ti| try succ_list.append(allocator, ti);
                    }
                },
                .assign_literal => |s| {
                    if (seen.get(s.next)) |ti| try succ_list.append(allocator, ti);
                },
                .assign_ref => |s| {
                    if (seen.get(s.next)) |ti| try succ_list.append(allocator, ti);
                },
                .assign_low_level => |s| {
                    if (seen.get(s.next)) |ti| try succ_list.append(allocator, ti);
                },
                .assign_call_erased => |s| {
                    if (seen.get(s.next)) |ti| try succ_list.append(allocator, ti);
                },
                .assign_packed_erased_fn => |s| {
                    if (seen.get(s.next)) |ti| try succ_list.append(allocator, ti);
                },
                .assign_list => |s| {
                    if (seen.get(s.next)) |ti| try succ_list.append(allocator, ti);
                },
                .assign_struct => |s| {
                    if (seen.get(s.next)) |ti| try succ_list.append(allocator, ti);
                },
                .assign_tag => |s| {
                    if (seen.get(s.next)) |ti| try succ_list.append(allocator, ti);
                },
                .store_struct => |s| {
                    if (seen.get(s.next)) |ti| try succ_list.append(allocator, ti);
                },
                .store_tag => |s| {
                    if (seen.get(s.next)) |ti| try succ_list.append(allocator, ti);
                },
                .set_local => |s| {
                    if (seen.get(s.next)) |ti| try succ_list.append(allocator, ti);
                },
                .init_uninitialized => |s| {
                    if (seen.get(s.next)) |ti| try succ_list.append(allocator, ti);
                },
                .incref => |s| {
                    if (seen.get(s.next)) |ti| try succ_list.append(allocator, ti);
                },
                .decref => |s| {
                    if (seen.get(s.next)) |ti| try succ_list.append(allocator, ti);
                },
                .decref_if_initialized => |s| {
                    if (seen.get(s.next)) |ti| try succ_list.append(allocator, ti);
                },
                .free => |s| {
                    if (seen.get(s.next)) |ti| try succ_list.append(allocator, ti);
                },
                inline .arena_enter, .arena_exit => |s| {
                    if (seen.get(s.next)) |ti| try succ_list.append(allocator, ti);
                },
                .debug => |s| {
                    if (seen.get(s.next)) |ti| try succ_list.append(allocator, ti);
                },
                .expect => |s| {
                    if (seen.get(s.next)) |ti| try succ_list.append(allocator, ti);
                },
                .ret, .crash, .runtime_error, .comptime_exhaustiveness_failed, .expect_err, .dyn => {},
            }
        }
        succ_starts[n_stmts] = @intCast(succ_list.items.len);

        // Fixed-point backward liveness: `live_out[s] = U live_in[t]`, `live_in[s] = use[s] U (live_out[s] \ def[s])`.
        var changed = true;
        while (changed) {
            changed = false;
            var si = n_stmts;
            while (si > 0) {
                si -= 1;
                const base_off = si * words;
                const s_start = succ_starts[si];
                const s_end = succ_starts[si + 1];
                for (0..words) |w| {
                    var out_w: u64 = 0;
                    for (succ_list.items[s_start..s_end]) |ti| {
                        out_w |= live_in[@as(usize, ti) * words + w];
                    }
                    const in_w = use_bits[base_off + w] | (out_w & ~def_bits[base_off + w]);
                    if (out_w != live_out[base_off + w] or in_w != live_in[base_off + w]) {
                        live_out[base_off + w] = out_w;
                        live_in[base_off + w] = in_w;
                        changed = true;
                    }
                }
            }
        }

        // Splice out every pure scalar write whose target is NOT live-out at that statement.
        var rewrites: collections.DenseMapUnmanaged(LIR.CFStmtId, LIR.CFStmtId) = .{};
        defer rewrites.deinit(allocator);
        var round_changes: u32 = 0;

        for (all_stmts.items, 0..) |sid, si| {
            const st = store.getCFStmtImmediate(sid).*;
            const dead_info: ?struct { target: LIR.LocalId, next: LIR.CFStmtId } = switch (st) {
                .assign_tag => |s| if (s.payload == null) .{ .target = s.target, .next = s.next } else null,
                .assign_literal => |s| .{ .target = s.target, .next = s.next },
                .assign_ref => |s| if ((s.op.kind == .local or s.op.kind == .discriminant or s.op.kind == .field) and s.extra == .none)
                    .{ .target = s.target, .next = s.next }
                else
                    null,
                .set_local => |s| .{ .target = s.target, .next = s.next },
                .assign_low_level => |s| if (isPureDeadElimLowLevelOp(s.op) and !store.stmtRowOrDefault(s.extra).dyn_elem_desc)
                    .{ .target = s.target, .next = s.next }
                else
                    null,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_list,
                .assign_struct,
                .store_struct,
                .store_tag,
                .init_uninitialized,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .arena_enter,
                .arena_exit,
                .join,
                .jump,
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .debug,
                .expect,
                .expect_err,
                .ret,
                .crash,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .dyn,
                => null,
            };
            const di = dead_info orelse continue;
            const idx = cand_idx.get(di.target) orelse continue;
            const w = live_out[si * words + @as(usize, idx >> 6)];
            if ((w & (@as(u64, 1) << @as(u6, @intCast(idx & 63)))) == 0) {
                try rewrites.put(allocator, sid, di.next);
                round_changes += 1;
            }
        }

        if (round_changes == 0) break;
        try GvnContext.rewriteAllEdges(store, proc_id, allocator, &rewrites);
        total_changes += round_changes;
    }
    return total_changes;
}

/// Z3 #194: Post-ARC non-refcounted `assign_struct` -> `assign_ref(.field)` forwarding
/// and dead `assign_struct` elimination.
/// Handles both straight-line struct-pack-then-unpack blocks (e.g. `scan_string`'s
/// `{ next, hash }`) and uniform-field multi-exit struct packs (e.g. `scan_int`'s
/// `{ acc, pos }` across `join j8`), eliminating 16-byte stack spills completely.
/// Z3 rule #231: Hoist the second pure scalar `assign_ref(.field, elem, f2)` of a 2-use
/// non-refcounted struct `elem = list_get_unsafe(list, i)` right next to its first `.field`
/// extraction (`ar1.next`) when reachable within 16 pure/switch statements without crossing
/// any `.join`, `.jump`, or call. Enables `LirCodeGen`'s `fused_list_get_field_stmts == 2`
/// to load only the 2 needed fields directly from `[ptr + idx * esz + f_off]` with zero stack copy.
fn hoistListGetFieldExtractsProc(
    store: *LirStore,
    layouts: *const layout_mod.Store,
    proc_id: LIR.LirProcSpecId,
    allocator: Allocator,
) Allocator.Error!u32 {
    var total_rewrites: u32 = 0;
    var iter: usize = 0;
    while (iter < 16) : (iter += 1) {
        const rw = try hoistListGetFieldExtractsOnce(store, layouts, proc_id, allocator);
        total_rewrites += rw;
        if (rw == 0) break;
    }
    return total_rewrites;
}

fn hoistListGetFieldExtractsOnce(
    store: *LirStore,
    layouts: *const layout_mod.Store,
    proc_id: LIR.LirProcSpecId,
    allocator: Allocator,
) Allocator.Error!u32 {
    const proc = store.getProcSpecImmediate(proc_id);
    const body = proc.body.get() orelse return 0;

    var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
    defer seen.deinit(allocator);
    var all_stmts: std.ArrayList(LIR.CFStmtId) = .empty;
    defer all_stmts.deinit(allocator);
    var stack: std.ArrayList(LIR.CFStmtId) = .empty;
    defer stack.deinit(allocator);
    var in_deg: collections.DenseMapUnmanaged(LIR.CFStmtId, u32) = .{};
    defer in_deg.deinit(allocator);
    var def_count: collections.DenseMapUnmanaged(LIR.LocalId, u32) = .{};
    defer def_count.deinit(allocator);
    var use_count: collections.DenseMapUnmanaged(LIR.LocalId, u32) = .{};
    defer use_count.deinit(allocator);
    var pinned: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
    defer pinned.deinit(allocator);

    const proc_args = store.getLocalSpan(proc.args);
    for (0..proc_args.len) |i| try pinned.put(allocator, GuardedList.at(proc_args, i), {});

    const bumpStmt = struct {
        fn run(m: *collections.DenseMapUnmanaged(LIR.CFStmtId, u32), alloc: Allocator, k: LIR.CFStmtId) Allocator.Error!void {
            const gop = try m.getOrPut(alloc, k);
            if (gop.found_existing) gop.value_ptr.* += 1 else gop.value_ptr.* = 1;
        }
    }.run;
    const bumpLocal = struct {
        fn run(m: *collections.DenseMapUnmanaged(LIR.LocalId, u32), alloc: Allocator, k: LIR.LocalId) Allocator.Error!void {
            const gop = try m.getOrPut(alloc, k);
            if (gop.found_existing) gop.value_ptr.* += 1 else gop.value_ptr.* = 1;
        }
    }.run;

    try stack.append(allocator, body);
    while (stack.pop()) |sid| {
        const gop = try seen.getOrPut(allocator, sid);
        if (gop.found_existing) continue;
        try all_stmts.append(allocator, sid);
        const st = store.getCFStmtImmediate(sid).*;
        switch (st) {
            .dyn => return 0,
            .assign_literal => |s| {
                try bumpLocal(&def_count, allocator, s.target);
                try bumpStmt(&in_deg, allocator, s.next);
            },
            .assign_ref => |s| {
                try bumpLocal(&def_count, allocator, s.target);
                try bumpLocal(&use_count, allocator, s.op.source);
                try bumpStmt(&in_deg, allocator, s.next);
            },
            .assign_low_level => |s| {
                try bumpLocal(&def_count, allocator, s.target);
                if (s.op == .ptr_alloca) try pinned.put(allocator, s.target, {});
                const args = store.getLocalSpan(s.args);
                for (0..args.len) |ai| try bumpLocal(&use_count, allocator, GuardedList.at(args, ai));
                try bumpStmt(&in_deg, allocator, s.next);
            },
            .assign_call => |s| {
                try bumpLocal(&def_count, allocator, s.target);
                const args = store.getLocalSpan(s.args);
                for (0..args.len) |ai| try bumpLocal(&use_count, allocator, GuardedList.at(args, ai));
                if (store.stmtRowOrDefault(s.extra).frame_call == .ordinary) try bumpStmt(&in_deg, allocator, s.next);
            },
            .assign_call_erased => |s| {
                try bumpLocal(&def_count, allocator, s.target);
                const row = store.stmtRow(s.data);
                try bumpLocal(&use_count, allocator, row.closure);
                const args = store.getLocalSpan(row.args);
                for (0..args.len) |ai| try bumpLocal(&use_count, allocator, GuardedList.at(args, ai));
                try bumpStmt(&in_deg, allocator, s.next);
            },
            .assign_packed_erased_fn => |s| {
                try bumpLocal(&def_count, allocator, s.target);
                const row = store.stmtRow(s.data);
                if (row.capture.get()) |cap| try bumpLocal(&use_count, allocator, cap);
                try bumpStmt(&in_deg, allocator, s.next);
            },
            .assign_list => |s| {
                try bumpLocal(&def_count, allocator, s.target);
                const elems = store.getLocalSpan(s.elems);
                for (0..elems.len) |ei| try bumpLocal(&use_count, allocator, GuardedList.at(elems, ei));
                try bumpStmt(&in_deg, allocator, s.next);
            },
            .assign_struct => |s| {
                try bumpLocal(&def_count, allocator, s.target);
                const fields = store.getLocalSpan(s.fields);
                for (0..fields.len) |fi| try bumpLocal(&use_count, allocator, GuardedList.at(fields, fi));
                try bumpStmt(&in_deg, allocator, s.next);
            },
            .assign_tag => |s| {
                try bumpLocal(&def_count, allocator, s.target);
                if (s.payload) |p| try bumpLocal(&use_count, allocator, p);
                try bumpStmt(&in_deg, allocator, s.next);
            },
            .store_struct => |s| {
                try pinned.put(allocator, s.dest, {});
                const fields = store.getLocalSpan(s.fields);
                for (0..fields.len) |fi| try bumpLocal(&use_count, allocator, GuardedList.at(fields, fi));
                try bumpStmt(&in_deg, allocator, s.next);
            },
            .store_tag => |s| {
                try pinned.put(allocator, s.dest, {});
                if (s.payload) |p| try bumpLocal(&use_count, allocator, p);
                try bumpStmt(&in_deg, allocator, s.next);
            },
            .set_local => |s| {
                try pinned.put(allocator, s.target, {});
                try bumpLocal(&use_count, allocator, s.value);
                try bumpStmt(&in_deg, allocator, s.next);
            },
            .init_uninitialized => |s| {
                try pinned.put(allocator, s.target, {});
                try bumpStmt(&in_deg, allocator, s.next);
            },
            .incref => |s| {
                try bumpLocal(&use_count, allocator, s.value);
                try bumpStmt(&in_deg, allocator, s.next);
            },
            .decref => |s| {
                try bumpLocal(&use_count, allocator, s.value);
                try bumpStmt(&in_deg, allocator, s.next);
            },
            .decref_if_initialized => |s| {
                try bumpLocal(&use_count, allocator, s.value);
                try bumpStmt(&in_deg, allocator, s.next);
            },
            .free => |s| {
                try bumpLocal(&use_count, allocator, s.value);
                try bumpStmt(&in_deg, allocator, s.next);
            },
            inline .arena_enter, .arena_exit => |s| try bumpStmt(&in_deg, allocator, s.next),
            .join => |s| {
                const jps = store.getLocalSpan(s.params);
                for (0..jps.len) |pi| try pinned.put(allocator, GuardedList.at(jps, pi), {});
                try bumpStmt(&in_deg, allocator, s.remainder);
                try bumpStmt(&in_deg, allocator, s.body);
            },
            .switch_stmt => |s| {
                try bumpLocal(&use_count, allocator, s.cond);
                const brs = store.getCFSwitchBranches(s.branches);
                for (0..brs.len) |bi| try bumpStmt(&in_deg, allocator, GuardedList.at(brs, bi).body);
                try bumpStmt(&in_deg, allocator, s.default_branch);
            },
            .switch_initialized_payload => |s| {
                try bumpLocal(&use_count, allocator, s.cond);
                try pinned.put(allocator, s.payload, {});
                try bumpStmt(&in_deg, allocator, s.initialized_branch);
                try bumpStmt(&in_deg, allocator, s.uninitialized_branch);
            },
            .str_match => |s| {
                try bumpLocal(&use_count, allocator, s.source);
                try bumpStmt(&in_deg, allocator, s.on_match);
                try bumpStmt(&in_deg, allocator, s.on_miss);
            },
            .str_match_set => |s| {
                try bumpLocal(&use_count, allocator, s.source);
                const arms = store.getStrMatchArms(s.arms);
                for (0..arms.len) |bi| try bumpStmt(&in_deg, allocator, GuardedList.at(arms, bi).on_match);
                try bumpStmt(&in_deg, allocator, s.on_miss);
            },
            .debug => |s| {
                try bumpLocal(&use_count, allocator, s.message);
                try bumpStmt(&in_deg, allocator, s.next);
            },
            .expect => |s| {
                try bumpLocal(&use_count, allocator, s.condition);
                try bumpStmt(&in_deg, allocator, s.next);
            },
            .expect_err => |s| {
                try bumpLocal(&use_count, allocator, s.message);
            },
            .ret => |s| try bumpLocal(&use_count, allocator, s.value),
            .crash => |s| switch (s.msg) {
                .local => |l| try bumpLocal(&use_count, allocator, l),
                .literal => {},
            },
            .jump, .runtime_error, .comptime_exhaustiveness_failed => {},
        }
        try body_clone.appendSuccessors(store, &stack, sid, allocator);
    }

    const isScalarFieldRef = struct {
        fn check(st_store: *const LirStore, ls: *const layout_mod.Store, sid: LIR.CFStmtId, src: LIR.LocalId, struct_idx: layout_mod.StructIdx) bool {
            const st = st_store.getCFStmtImmediate(sid).*;
            if (st != .assign_ref) return false;
            const ar = st.assign_ref;
            if (ar.op.kind != .field or ar.op.source != src or ar.extra != .none) return false;
            if (ar.target == src or st_store.getLocal(ar.target).dyn != null) return false;
            const f_lay_idx = st_store.getLocal(ar.target).layout_idx;
            const is_direct = f_lay_idx == .u8 or f_lay_idx == .i8 or f_lay_idx == .bool or
                f_lay_idx == .u16 or f_lay_idx == .i16 or
                f_lay_idx == .u32 or f_lay_idx == .i32 or
                f_lay_idx == .u64 or f_lay_idx == .i64 or
                f_lay_idx == .f32 or f_lay_idx == .f64;
            if (!is_direct) return false;
            const f_size: u32 = ls.layoutSizeAlign(ls.getLayout(f_lay_idx)).size;
            if (f_size == 0 or f_size != ls.getStructFieldSizeByOriginalIndex(struct_idx, ar.op.index)) return false;
            const f_off: u32 = ls.getStructFieldOffsetByOriginalIndex(struct_idx, ar.op.index);
            return f_off <= 4095 * f_size and @rem(f_off, f_size) == 0;
        }
    }.check;

    const ParentEdge = union(enum) {
        linear_next: LIR.CFStmtId,
        switch_branch: struct { sw_sid: LIR.CFStmtId, branch_idx: usize },
        switch_default: LIR.CFStmtId,
    };
    const WalkItem = struct { edge: ParentEdge, sid: LIR.CFStmtId };

    for (all_stmts.items) |sid| {
        const st = store.getCFStmtImmediate(sid).*;
        if (st != .assign_low_level) continue;
        const ll = st.assign_low_level;
        if (ll.op != .list_get_unsafe or ll.extra != .none) continue;
        if (store.getLocal(ll.target).dyn != null) continue;
        if (pinned.contains(ll.target)) continue;
        if ((def_count.get(ll.target) orelse 0) != 1) continue;
        const t_uses = use_count.get(ll.target) orelse 0;
        if (t_uses < 2 or t_uses > 4) continue;

        const elem_lay = layouts.getLayout(store.getLocal(ll.target).layout_idx);
        if (elem_lay.tag != .struct_) continue;
        if (layouts.layoutContainsRefcounted(elem_lay)) continue;
        const elem_size = layouts.layoutSizeAlign(elem_lay).size;
        if (elem_size == 0 or elem_size > 32) continue;
        const struct_idx = elem_lay.getStruct().idx;

        var ar1_sid = ll.next;
        // Z3 rule #244b: step into a single-pred zero-param `.join`'s remainder when `ll.next` is
        // e.g. `join j_sc params=[] { remainder: ref.field(elem, f0); ... }` (closure_pipe copy-out `keep_if`).
        if ((in_deg.get(ar1_sid) orelse 0) == 1) {
            const nxt_st = store.getCFStmtImmediate(ar1_sid).*;
            if (nxt_st == .join and store.getLocalSpan(nxt_st.join.params).len == 0) {
                ar1_sid = nxt_st.join.remainder;
            }
        }
        if ((in_deg.get(ar1_sid) orelse 0) != 1) continue;
        if (!isScalarFieldRef(store, layouts, ar1_sid, ll.target, struct_idx)) continue;
        const ar1 = store.getCFStmtImmediate(ar1_sid).assign_ref;
        // Already adjacent 2-field extraction!
        if (isScalarFieldRef(store, layouts, ar1.next, ll.target, struct_idx)) continue;

        // Bounded walk from `ar1.next` across pure statements & switches (no joins/jumps/calls)
        // to locate the second `assign_ref(.field, elem, f2)` and hoist it to `ar1.next`.
        var queue: [16]WalkItem = undefined;
        var q_head: usize = 0;
        var q_tail: usize = 0;
        queue[q_tail] = .{ .edge = .{ .linear_next = ar1_sid }, .sid = ar1.next };
        q_tail += 1;

        while (q_head < q_tail) {
            const item = queue[q_head];
            q_head += 1;
            const cur_sid = item.sid;
            if (cur_sid != ar1.next and isScalarFieldRef(store, layouts, cur_sid, ll.target, struct_idx)) {
                if ((in_deg.get(cur_sid) orelse 0) == 1) {
                    const ar2 = store.getCFStmtImmediate(cur_sid).assign_ref;
                    if (ar2.target != ar1.target and !pinned.contains(ar2.target) and (def_count.get(ar2.target) orelse 0) == 1) {
                        const ar2_after = ar2.next;
                        // Splice `cur_sid` out of `item.edge`.
                        switch (item.edge) {
                            .linear_next => |p_sid| {
                                switch (store.getCFStmtPtr(p_sid).*) {
                                    .assign_literal => |*p| p.next = ar2_after,
                                    .assign_ref => |*p| p.next = ar2_after,
                                    .assign_low_level => |*p| p.next = ar2_after,
                                    .assign_struct => |*p| p.next = ar2_after,
                                    .assign_tag => |*p| p.next = ar2_after,
                                    .assign_list => |*p| p.next = ar2_after,
                                    .set_local => |*p| p.next = ar2_after,
                                    .incref => |*p| p.next = ar2_after,
                                    .decref => |*p| p.next = ar2_after,
                                    .assign_call,
                                    .assign_call_erased,
                                    .assign_packed_erased_fn,
                                    .store_struct,
                                    .store_tag,
                                    .init_uninitialized,
                                    .decref_if_initialized,
                                    .free,
                                    .arena_enter,
                                    .arena_exit,
                                    .join,
                                    .jump,
                                    .switch_stmt,
                                    .switch_initialized_payload,
                                    .str_match,
                                    .str_match_set,
                                    .debug,
                                    .expect,
                                    .expect_err,
                                    .ret,
                                    .crash,
                                    .runtime_error,
                                    .comptime_exhaustiveness_failed,
                                    .dyn,
                                    => continue,
                                }
                            },
                            .switch_branch => |sb| {
                                const sw = store.getCFStmtImmediate(sb.sw_sid).switch_stmt;
                                const brs = store.getCFSwitchBranchesMut(sw.branches);
                                GuardedList.atPtr(brs, sb.branch_idx).body = ar2_after;
                            },
                            .switch_default => |sw_sid| {
                                store.getCFStmtPtr(sw_sid).switch_stmt.default_branch = ar2_after;
                            },
                        }
                        // Insert `cur_sid` immediately after `ar1_sid`.
                        store.getCFStmtPtr(cur_sid).assign_ref.next = ar1.next;
                        store.getCFStmtPtr(ar1_sid).assign_ref.next = cur_sid;
                        return 1;
                    }
                }
                continue;
            }
            if ((in_deg.get(cur_sid) orelse 0) != 1 and cur_sid != ar1.next) continue;
            const cur_st = store.getCFStmtImmediate(cur_sid).*;
            switch (cur_st) {
                .assign_literal => |s| if (q_tail < queue.len) {
                    queue[q_tail] = .{ .edge = .{ .linear_next = cur_sid }, .sid = s.next };
                    q_tail += 1;
                },
                .assign_ref => |s| if (q_tail < queue.len) {
                    queue[q_tail] = .{ .edge = .{ .linear_next = cur_sid }, .sid = s.next };
                    q_tail += 1;
                },
                .assign_low_level => |s| if (q_tail < queue.len) {
                    queue[q_tail] = .{ .edge = .{ .linear_next = cur_sid }, .sid = s.next };
                    q_tail += 1;
                },
                .assign_struct => |s| if (q_tail < queue.len) {
                    queue[q_tail] = .{ .edge = .{ .linear_next = cur_sid }, .sid = s.next };
                    q_tail += 1;
                },
                .assign_tag => |s| if (q_tail < queue.len) {
                    queue[q_tail] = .{ .edge = .{ .linear_next = cur_sid }, .sid = s.next };
                    q_tail += 1;
                },
                .switch_stmt => |s| {
                    const brs = store.getCFSwitchBranches(s.branches);
                    for (0..brs.len) |bi| {
                        if (q_tail < queue.len) {
                            queue[q_tail] = .{ .edge = .{ .switch_branch = .{ .sw_sid = cur_sid, .branch_idx = bi } }, .sid = GuardedList.at(brs, bi).body };
                            q_tail += 1;
                        }
                    }
                    if (q_tail < queue.len) {
                        queue[q_tail] = .{ .edge = .{ .switch_default = cur_sid }, .sid = s.default_branch };
                        q_tail += 1;
                    }
                },
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_list,
                .store_struct,
                .store_tag,
                .set_local,
                .init_uninitialized,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .join,
                .jump,
                .switch_initialized_payload,
                .arena_enter,
                .arena_exit,
                .str_match,
                .str_match_set,
                .debug,
                .expect,
                .expect_err,
                .ret,
                .crash,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .dyn,
                => {},
            }
        }
    }

    return 0;
}

fn forwardPostArcStructFieldsProc(
    store: *LirStore,
    layouts: *const layout_mod.Store,
    proc_id: LIR.LirProcSpecId,
    allocator: Allocator,
) Allocator.Error!u32 {
    const proc = store.getProcSpecImmediate(proc_id);
    const body = proc.body.get() orelse return 0;

    var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, u32) = .{};
    defer seen.deinit(allocator);
    var all_stmts: std.ArrayList(LIR.CFStmtId) = .empty;
    defer all_stmts.deinit(allocator);
    var stack: std.ArrayList(LIR.CFStmtId) = .empty;
    defer stack.deinit(allocator);
    var join_body_of: collections.DenseMapUnmanaged(LIR.JoinPointId, LIR.CFStmtId) = .{};
    defer join_body_of.deinit(allocator);
    var pinned: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
    defer pinned.deinit(allocator);
    var non_struct_written: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
    defer non_struct_written.deinit(allocator);
    var struct_defs_by_local: collections.DenseMapUnmanaged(LIR.LocalId, std.ArrayList(LIR.CFStmtId)) = .{};
    defer {
        var it = struct_defs_by_local.iterator();
        while (it.next()) |kv| kv.value_ptr.deinit(allocator);
        struct_defs_by_local.deinit(allocator);
    }

    const proc_args = store.getLocalSpan(proc.args);
    for (0..proc_args.len) |i| try pinned.put(allocator, GuardedList.at(proc_args, i), {});

    try stack.append(allocator, body);
    var has_dyn = false;
    while (stack.pop()) |sid| {
        const gop = try seen.getOrPut(allocator, sid);
        if (gop.found_existing) continue;
        gop.value_ptr.* = @intCast(all_stmts.items.len);
        try all_stmts.append(allocator, sid);
        const st = store.getCFStmtImmediate(sid).*;
        switch (st) {
            .dyn => {
                has_dyn = true;
                break;
            },
            .assign_struct => |s| {
                const dg = try struct_defs_by_local.getOrPut(allocator, s.target);
                if (!dg.found_existing) dg.value_ptr.* = .empty;
                try dg.value_ptr.append(allocator, sid);
            },
            .assign_literal => |s| try non_struct_written.put(allocator, s.target, {}),
            .assign_ref => |s| try non_struct_written.put(allocator, s.target, {}),
            .assign_low_level => |s| try non_struct_written.put(allocator, s.target, {}),
            .assign_call => |s| try non_struct_written.put(allocator, s.target, {}),
            .assign_call_erased => |s| try non_struct_written.put(allocator, s.target, {}),
            .assign_packed_erased_fn => |s| try non_struct_written.put(allocator, s.target, {}),
            .assign_list => |s| try non_struct_written.put(allocator, s.target, {}),
            .assign_tag => |s| try non_struct_written.put(allocator, s.target, {}),
            .set_local => |s| try non_struct_written.put(allocator, s.target, {}),
            .init_uninitialized => |s| try non_struct_written.put(allocator, s.target, {}),
            .store_struct => |s| try non_struct_written.put(allocator, s.dest, {}),
            .store_tag => |s| try non_struct_written.put(allocator, s.dest, {}),
            .free => |s| try non_struct_written.put(allocator, s.value, {}),
            .switch_initialized_payload => |s| try non_struct_written.put(allocator, s.payload, {}),
            .join => |j| {
                try join_body_of.put(allocator, j.id, j.body);
                const jextra = store.stmtRowOrDefault(j.extra);
                const ret_span = store.getLocalSpan(jextra.retained);
                for (0..ret_span.len) |i| try pinned.put(allocator, GuardedList.at(ret_span, i), {});
                const mu_span = store.getLocalSpan(jextra.maybe_uninitialized_params);
                for (0..mu_span.len) |i| try pinned.put(allocator, GuardedList.at(mu_span, i), {});
                const mc_span = store.getLocalSpan(jextra.maybe_uninitialized_conditions);
                for (0..mc_span.len) |i| try pinned.put(allocator, GuardedList.at(mc_span, i), {});
            },
            .incref,
            .decref,
            .decref_if_initialized,
            .jump,
            .switch_stmt,
            .str_match,
            .str_match_set,
            .debug,
            .expect,
            .expect_err,
            .ret,
            .crash,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .arena_enter,
            .arena_exit,
            => {},
        }
        try body_clone.appendSuccessors(store, &stack, sid, allocator);
    }
    if (has_dyn or struct_defs_by_local.count() == 0) return 0;

    // Build compact execution CFG predecessor lists and statement in-degrees.
    const n_stmts = all_stmts.items.len;
    var preds = try allocator.alloc(std.ArrayList(u32), n_stmts);
    defer {
        for (preds) |*pl| pl.deinit(allocator);
        allocator.free(preds);
    }
    for (preds) |*pl| pl.* = .empty;

    for (all_stmts.items, 0..) |sid, si| {
        const si32: u32 = @intCast(si);
        const st = store.getCFStmtImmediate(sid).*;
        switch (st) {
            .join => |j| {
                if (seen.get(j.remainder)) |ti| try preds[ti].append(allocator, si32);
            },
            .jump => |j| {
                if (join_body_of.get(j.target)) |jb| {
                    if (seen.get(jb)) |ti| try preds[ti].append(allocator, si32);
                }
            },
            .switch_stmt => |s| {
                const brs = store.getCFSwitchBranches(s.branches);
                for (0..brs.len) |bi| {
                    if (seen.get(GuardedList.at(brs, bi).body)) |ti| try preds[ti].append(allocator, si32);
                }
                if (seen.get(s.default_branch)) |ti| try preds[ti].append(allocator, si32);
            },
            .switch_initialized_payload => |s| {
                if (seen.get(s.initialized_branch)) |ti| try preds[ti].append(allocator, si32);
                if (seen.get(s.uninitialized_branch)) |ti| try preds[ti].append(allocator, si32);
            },
            .str_match => |s| {
                if (seen.get(s.on_match)) |ti| try preds[ti].append(allocator, si32);
                if (seen.get(s.on_miss)) |ti| try preds[ti].append(allocator, si32);
            },
            .str_match_set => |s| {
                const arms = store.getStrMatchArms(s.arms);
                for (0..arms.len) |ai| {
                    if (seen.get(GuardedList.at(arms, ai).on_match)) |ti| try preds[ti].append(allocator, si32);
                }
                if (seen.get(s.on_miss)) |ti| try preds[ti].append(allocator, si32);
            },
            .assign_call => |s| {
                if (store.stmtRowOrDefault(s.extra).frame_call == .ordinary) {
                    if (seen.get(s.next)) |ti| try preds[ti].append(allocator, si32);
                }
            },
            .assign_literal => |s| {
                if (seen.get(s.next)) |ti| try preds[ti].append(allocator, si32);
            },
            .assign_ref => |s| {
                if (seen.get(s.next)) |ti| try preds[ti].append(allocator, si32);
            },
            .assign_low_level => |s| {
                if (seen.get(s.next)) |ti| try preds[ti].append(allocator, si32);
            },
            .assign_call_erased => |s| {
                if (seen.get(s.next)) |ti| try preds[ti].append(allocator, si32);
            },
            .assign_packed_erased_fn => |s| {
                if (seen.get(s.next)) |ti| try preds[ti].append(allocator, si32);
            },
            .assign_list => |s| {
                if (seen.get(s.next)) |ti| try preds[ti].append(allocator, si32);
            },
            .assign_struct => |s| {
                if (seen.get(s.next)) |ti| try preds[ti].append(allocator, si32);
            },
            .assign_tag => |s| {
                if (seen.get(s.next)) |ti| try preds[ti].append(allocator, si32);
            },
            .store_struct => |s| {
                if (seen.get(s.next)) |ti| try preds[ti].append(allocator, si32);
            },
            .store_tag => |s| {
                if (seen.get(s.next)) |ti| try preds[ti].append(allocator, si32);
            },
            .set_local => |s| {
                if (seen.get(s.next)) |ti| try preds[ti].append(allocator, si32);
            },
            .init_uninitialized => |s| {
                if (seen.get(s.next)) |ti| try preds[ti].append(allocator, si32);
            },
            .incref => |s| {
                if (seen.get(s.next)) |ti| try preds[ti].append(allocator, si32);
            },
            .decref => |s| {
                if (seen.get(s.next)) |ti| try preds[ti].append(allocator, si32);
            },
            .decref_if_initialized => |s| {
                if (seen.get(s.next)) |ti| try preds[ti].append(allocator, si32);
            },
            .free => |s| {
                if (seen.get(s.next)) |ti| try preds[ti].append(allocator, si32);
            },
            inline .arena_enter, .arena_exit => |s| {
                if (seen.get(s.next)) |ti| try preds[ti].append(allocator, si32);
            },
            .debug => |s| {
                if (seen.get(s.next)) |ti| try preds[ti].append(allocator, si32);
            },
            .expect => |s| {
                if (seen.get(s.next)) |ti| try preds[ti].append(allocator, si32);
            },
            .ret, .crash, .runtime_error, .comptime_exhaustiveness_failed, .expect_err, .dyn => {},
        }
    }

    const stmtWriteTarget = struct {
        fn get(st: LIR.CFStmt) ?LIR.LocalId {
            return switch (st) {
                .assign_literal => |s| s.target,
                .assign_ref => |s| s.target,
                .assign_low_level => |s| s.target,
                .assign_call => |s| s.target,
                .assign_call_erased => |s| s.target,
                .assign_packed_erased_fn => |s| s.target,
                .assign_list => |s| s.target,
                .assign_struct => |s| s.target,
                .assign_tag => |s| s.target,
                .set_local => |s| s.target,
                .init_uninitialized => |s| s.target,
                .store_struct => |s| s.dest,
                .store_tag => |s| s.dest,
                .free => |s| s.value,
                .switch_initialized_payload => |s| s.payload,
                .incref,
                .decref,
                .decref_if_initialized,
                .arena_enter,
                .arena_exit,
                .join,
                .jump,
                .switch_stmt,
                .str_match,
                .str_match_set,
                .debug,
                .expect,
                .expect_err,
                .ret,
                .crash,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .dyn,
                => null,
            };
        }
    }.get;

    const linearNext = struct {
        fn get(st_store: *const LirStore, st: LIR.CFStmt) ?LIR.CFStmtId {
            return switch (st) {
                .assign_literal => |s| s.next,
                .assign_ref => |s| s.next,
                .assign_low_level => |s| s.next,
                .assign_call => |s| if (st_store.stmtRowOrDefault(s.extra).frame_call == .ordinary) s.next else null,
                .assign_call_erased => |s| s.next,
                .assign_packed_erased_fn => |s| s.next,
                .assign_list => |s| s.next,
                .assign_struct => |s| s.next,
                .assign_tag => |s| s.next,
                .store_struct => |s| s.next,
                .store_tag => |s| s.next,
                .set_local => |s| s.next,
                .init_uninitialized => |s| s.next,
                .incref => |s| s.next,
                .decref => |s| s.next,
                .decref_if_initialized => |s| s.next,
                .free => |s| s.next,
                inline .arena_enter, .arena_exit => |s| s.next,
                .debug => |s| s.next,
                .expect => |s| s.next,
                .join,
                .jump,
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .expect_err,
                .ret,
                .crash,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .dyn,
                => null,
            };
        }
    }.get;

    var rewrites: collections.DenseMapUnmanaged(LIR.CFStmtId, LIR.CFStmtId) = .{};
    defer rewrites.deinit(allocator);
    var changes: u32 = 0;

    const entry_idx = seen.get(body) orelse return 0;
    var bseen = try allocator.alloc(bool, n_stmts);
    defer allocator.free(bseen);
    var bstack: std.ArrayList(u32) = .empty;
    defer bstack.deinit(allocator);

    var it = struct_defs_by_local.iterator();
    while (it.next()) |kv| {
        const r = kv.key_ptr.*;
        const def_list = kv.value_ptr.items;
        if (def_list.len == 0 or pinned.contains(r) or non_struct_written.contains(r)) continue;
        const rloc = store.getLocal(r);
        if (rloc.dyn != null) continue;
        const rlay = layouts.getLayout(rloc.layout_idx);
        if (rlay.tag != .struct_ or layouts.layoutContainsRefcounted(rlay)) continue;

        // Pass A: Straight-line block forwarding after each `r = assign_struct(fields)`.
        for (def_list) |as_sid| {
            const as_st = store.getCFStmtImmediate(as_sid).assign_struct;
            const fspan = store.getLocalSpan(as_st.fields);
            if (fspan.len == 0) continue;
            var cur = as_st.next;
            var steps: usize = 0;
            while (steps < 32) : (steps += 1) {
                const ci = seen.get(cur) orelse break;
                if (preds[ci].items.len != 1) break;
                const cst = store.getCFStmtImmediate(cur).*;
                if (cst == .assign_ref and cst.assign_ref.op.kind == .field and
                    cst.assign_ref.extra == .none and cst.assign_ref.op.source == r)
                {
                    const fi = cst.assign_ref.op.index;
                    if (fi < fspan.len) {
                        const fl = GuardedList.at(fspan, fi);
                        if (store.getLocal(cst.assign_ref.target).layout_idx == store.getLocal(fl).layout_idx) {
                            store.getCFStmtPtr(cur).assign_ref.op = .{ .kind = .local, .source = fl };
                            changes += 1;
                        }
                    }
                }
                if (stmtWriteTarget(cst)) |wt| {
                    if (wt == r) break;
                    var overwrote_field = false;
                    for (0..fspan.len) |fi| {
                        if (GuardedList.at(fspan, fi) == wt) {
                            overwrote_field = true;
                            break;
                        }
                    }
                    if (overwrote_field) break;
                }
                cur = linearNext(store, cst) orelse break;
            }
        }

        // Pass B: Uniform-field multi-def forwarding verified via backward CFG barrier search.
        const first_fields = store.getLocalSpan(store.getCFStmtImmediate(def_list[0]).assign_struct.fields);
        var uniform_fields = first_fields.len > 0;
        if (uniform_fields) {
            for (def_list[1..]) |as_sid| {
                const fs = store.getLocalSpan(store.getCFStmtImmediate(as_sid).assign_struct.fields);
                if (fs.len != first_fields.len) {
                    uniform_fields = false;
                    break;
                }
                for (0..fs.len) |fi| {
                    if (GuardedList.at(fs, fi) != GuardedList.at(first_fields, fi)) {
                        uniform_fields = false;
                        break;
                    }
                }
                if (!uniform_fields) break;
            }
        }
        if (uniform_fields) {
            var r_field_reads: std.ArrayList(u32) = .empty;
            defer r_field_reads.deinit(allocator);
            var only_valid_field_reads = true;

            const ReadCheck = struct {
                needle: LIR.LocalId,
                found: bool = false,
                fn onRead(ctx: *@This(), loc: LIR.LocalId) void {
                    if (loc == ctx.needle) ctx.found = true;
                }
            };

            for (all_stmts.items, 0..) |sid, si| {
                const st = store.getCFStmtImmediate(sid).*;
                if (st == .assign_ref and st.assign_ref.op.kind == .field and
                    st.assign_ref.extra == .none and st.assign_ref.op.source == r)
                {
                    const fi = st.assign_ref.op.index;
                    if (fi < first_fields.len and
                        store.getLocal(st.assign_ref.target).layout_idx == store.getLocal(GuardedList.at(first_fields, fi)).layout_idx)
                    {
                        try r_field_reads.append(allocator, @intCast(si));
                        continue;
                    }
                }
                var rc: ReadCheck = .{ .needle = r };
                body_clone.forEachStmtRead(store, st, &rc, ReadCheck.onRead);
                if (rc.found) {
                    only_valid_field_reads = false;
                    break;
                }
            }

            if (only_valid_field_reads and r_field_reads.items.len > 0) {
                var def_set: collections.DenseMapUnmanaged(u32, void) = .{};
                defer def_set.deinit(allocator);
                for (def_list) |as_sid| {
                    if (seen.get(as_sid)) |di| try def_set.put(allocator, di, {});
                }
                @memset(bseen, false);
                bstack.clearRetainingCapacity();
                for (r_field_reads.items) |ri| {
                    if (!bseen[ri]) {
                        bseen[ri] = true;
                        try bstack.append(allocator, ri);
                    }
                }
                var safe_to_forward = true;
                while (bstack.pop()) |cur_i| {
                    if (cur_i == entry_idx) {
                        safe_to_forward = false;
                        break;
                    }
                    for (preds[cur_i].items) |pi| {
                        if (def_set.contains(pi)) continue;
                        if (bseen[pi]) continue;
                        const pst = store.getCFStmtImmediate(all_stmts.items[pi]).*;
                        if (stmtWriteTarget(pst)) |wt| {
                            if (wt == r) {
                                safe_to_forward = false;
                                break;
                            }
                            for (0..first_fields.len) |fi| {
                                if (GuardedList.at(first_fields, fi) == wt) {
                                    safe_to_forward = false;
                                    break;
                                }
                            }
                            if (!safe_to_forward) break;
                        }
                        bseen[pi] = true;
                        try bstack.append(allocator, pi);
                    }
                    if (!safe_to_forward) break;
                }
                if (safe_to_forward) {
                    for (r_field_reads.items) |ri| {
                        const rsid = all_stmts.items[ri];
                        const r_ptr = &store.getCFStmtPtr(rsid).assign_ref;
                        r_ptr.op = .{ .kind = .local, .source = GuardedList.at(first_fields, r_ptr.op.index) };
                        changes += 1;
                    }
                }
            }
        }

        // Pass C: If `r` now has zero reads across the procedure, delete every `assign_struct(target = r)`.
        var any_read = false;
        const ReadCheck2 = struct {
            needle: LIR.LocalId,
            found: bool = false,
            fn onRead(ctx: *@This(), loc: LIR.LocalId) void {
                if (loc == ctx.needle) ctx.found = true;
            }
        };
        for (all_stmts.items) |sid| {
            const st = store.getCFStmtImmediate(sid).*;
            var rc: ReadCheck2 = .{ .needle = r };
            body_clone.forEachStmtRead(store, st, &rc, ReadCheck2.onRead);
            if (rc.found) {
                any_read = true;
                break;
            }
        }
        if (!any_read) {
            for (def_list) |as_sid| {
                const as_st = store.getCFStmtImmediate(as_sid).assign_struct;
                try rewrites.put(allocator, as_sid, as_st.next);
                changes += 1;
            }
        }
    }

    if (rewrites.count() > 0) {
        try GvnContext.rewriteAllEdges(store, proc_id, allocator, &rewrites);
    }
    return changes;
}

/// Z3 #196: Path-sensitive loop-exit bounds-check & redundant `list_get_unsafe` threading.
/// When `c = num_is_lt(p, len); switch c { case 1: lt_body, default: gte_body }` exits
/// through a shared `p2 = ref.local p; g = num_is_gte(p2, len); switch g { 1: oob, def: inb }`:
/// - on `gte_body` (`p >= len`), `g` is proven `1`, so bypass straight to `oob`;
/// - on `lt_body` paths not mutating `(p, len, list)`, `g` is proven `0`, so bypass straight
///   to `inb`—and if `lt_body` already loaded `b = list_get_unsafe(list, p)`, forward an
///   immediate `b2 = list_get_unsafe(list, p2)` at `inb` to `b2 = ref.local b`.
fn threadLoopExitBoundsCheckProc(
    store: *LirStore,
    layouts: ?*const layout_mod.Store,
    proc_id: LIR.LirProcSpecId,
    allocator: Allocator,
) Allocator.Error!u32 {
    const body = store.getProcSpecImmediate(proc_id).body.get() orelse return 0;

    var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
    defer seen.deinit(allocator);
    var all_stmts: std.ArrayList(LIR.CFStmtId) = .empty;
    defer all_stmts.deinit(allocator);
    var stack: std.ArrayList(LIR.CFStmtId) = .empty;
    defer stack.deinit(allocator);

    try stack.append(allocator, body);
    while (stack.pop()) |sid| {
        if ((try seen.getOrPut(allocator, sid)).found_existing) continue;
        try all_stmts.append(allocator, sid);
        const st = store.getCFStmtImmediate(sid).*;
        if (st == .dyn) return 0;
        try body_clone.appendSuccessors(store, &stack, sid, allocator);
    }

    const BoundsExitMatch = struct {
        ref_sid: ?LIR.CFStmtId,
        p2: LIR.LocalId,
        on_oob: LIR.CFStmtId,
        on_inbounds: LIR.CFStmtId,
    };

    const matchBoundsExit = struct {
        fn match(st_store: *const LirStore, start: LIR.CFStmtId, p: LIR.LocalId, len: LIR.LocalId) ?BoundsExitMatch {
            var cur = start;
            var ref_sid: ?LIR.CFStmtId = null;
            var p2 = p;
            const s0 = st_store.getCFStmtImmediate(cur).*;
            if (s0 == .assign_ref and s0.assign_ref.op.kind == .local and
                s0.assign_ref.extra == .none and s0.assign_ref.op.source == p)
            {
                ref_sid = cur;
                p2 = s0.assign_ref.target;
                cur = s0.assign_ref.next;
            }
            const sg = st_store.getCFStmtImmediate(cur).*;
            if (sg != .assign_low_level or sg.assign_low_level.op != .num_is_gte or sg.assign_low_level.extra != .none) return null;
            const gargs = st_store.getLocalSpan(sg.assign_low_level.args);
            if (gargs.len != 2 or GuardedList.at(gargs, 0) != p2 or GuardedList.at(gargs, 1) != len) return null;
            const sw_st = st_store.getCFStmtImmediate(sg.assign_low_level.next).*;
            if (sw_st != .switch_stmt or sw_st.switch_stmt.cond != sg.assign_low_level.target) return null;
            const brs = st_store.getCFSwitchBranches(sw_st.switch_stmt.branches);
            if (brs.len != 1) return null;
            const br = GuardedList.at(brs, 0);
            if (br.value != 1) return null;
            return .{
                .ref_sid = ref_sid,
                .p2 = p2,
                .on_oob = br.body,
                .on_inbounds = sw_st.switch_stmt.default_branch,
            };
        }
    }.match;

    var changes: u32 = 0;

    for (all_stmts.items) |sid| {
        const st = store.getCFStmtImmediate(sid).*;
        if (st != .assign_low_level or st.assign_low_level.op != .num_is_lt or st.assign_low_level.extra != .none) continue;
        const lt_args = store.getLocalSpan(st.assign_low_level.args);
        if (lt_args.len != 2) continue;
        const p = GuardedList.at(lt_args, 0);
        const len = GuardedList.at(lt_args, 1);
        if (!isPureScalarLocal(store, layouts, p) or !isPureScalarLocal(store, layouts, len)) continue;
        const sw_sid = st.assign_low_level.next;
        const sw_st = store.getCFStmtImmediate(sw_sid).*;
        if (sw_st != .switch_stmt or sw_st.switch_stmt.cond != st.assign_low_level.target) continue;
        const sw_brs = store.getCFSwitchBranches(sw_st.switch_stmt.branches);
        if (sw_brs.len != 1) continue;
        const br0 = GuardedList.at(sw_brs, 0);
        if (br0.value != 1) continue;

        const lt_body = br0.body;
        const gte_body = sw_st.switch_stmt.default_branch;

        // 1. On `gte_body` (`p >= len`), `num_is_gte(p2, len)` is proven `1` -> bypass to `on_oob`.
        if (matchBoundsExit(store, gte_body, p, len)) |em| {
            var new_oob = em.on_oob;
            if (em.ref_sid) |rs| {
                const ref_orig = store.stmtOrigin(rs);
                new_oob = try store.addCFStmt(.{ .assign_ref = .{
                    .target = em.p2,
                    .op = .{ .kind = .local, .source = p },
                    .extra = .none,
                    .next = em.on_oob,
                } }, ref_orig);
            }
            store.getCFStmtPtr(sw_sid).switch_stmt.default_branch = new_oob;
            changes += 1;
        }

        // 2. Check if `lt_body` starts with a dominating `b = list_get_unsafe(list, p)`.
        var dom_list: ?LIR.LocalId = null;
        var dom_val: ?LIR.LocalId = null;
        {
            const first_lt = store.getCFStmtImmediate(lt_body).*;
            if (first_lt == .assign_low_level and first_lt.assign_low_level.op == .list_get_unsafe and
                !store.stmtRowOrDefault(first_lt.assign_low_level.extra).dyn_elem_desc)
            {
                const gargs = store.getLocalSpan(first_lt.assign_low_level.args);
                if (gargs.len == 2 and GuardedList.at(gargs, 1) == p and
                    isPureScalarLocal(store, layouts, first_lt.assign_low_level.target))
                {
                    dom_list = GuardedList.at(gargs, 0);
                    dom_val = first_lt.assign_low_level.target;
                }
            }
        }

        // 3. Walk pure non-mutating decision tree inside `lt_body` (`p < len` holds) and bypass
        //    any `matchBoundsExit` directly to `on_inbounds` (plus forward redundant `list_get_unsafe`).
        var lseen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
        defer lseen.deinit(allocator);
        var lstack: std.ArrayList(LIR.CFStmtId) = .empty;
        defer lstack.deinit(allocator);
        try lstack.append(allocator, lt_body);

        const buildInboundsBypass = struct {
            fn build(
                st_store: *LirStore,
                em: BoundsExitMatch,
                p_loc: LIR.LocalId,
                d_list: ?LIR.LocalId,
                d_val: ?LIR.LocalId,
            ) Allocator.Error!LIR.CFStmtId {
                var target = em.on_inbounds;
                if (d_list != null and d_val != null) {
                    var scan = em.on_inbounds;
                    var skipped_zst: ?LIR.CFStmtId = null;
                    const s_inb = st_store.getCFStmtImmediate(scan).*;
                    if (s_inb == .assign_struct and st_store.getLocalSpan(s_inb.assign_struct.fields).len == 0) {
                        skipped_zst = scan;
                        scan = s_inb.assign_struct.next;
                    }
                    const s_get = st_store.getCFStmtImmediate(scan).*;
                    if (s_get == .assign_low_level and s_get.assign_low_level.op == .list_get_unsafe and
                        !st_store.stmtRowOrDefault(s_get.assign_low_level.extra).dyn_elem_desc)
                    {
                        const gargs = st_store.getLocalSpan(s_get.assign_low_level.args);
                        if (gargs.len == 2 and
                            GuardedList.at(gargs, 0) == d_list.? and
                            GuardedList.at(gargs, 1) == em.p2 and
                            st_store.getLocal(s_get.assign_low_level.target).layout_idx == st_store.getLocal(d_val.?).layout_idx)
                        {
                            const get_orig = st_store.stmtOrigin(scan);
                            var forwarded = try st_store.addCFStmt(.{ .assign_ref = .{
                                .target = s_get.assign_low_level.target,
                                .op = .{ .kind = .local, .source = d_val.? },
                                .extra = .none,
                                .next = s_get.assign_low_level.next,
                            } }, get_orig);
                            if (skipped_zst) |zsid| {
                                const zst = st_store.getCFStmtImmediate(zsid).assign_struct;
                                forwarded = try st_store.addCFStmt(.{ .assign_struct = .{
                                    .target = zst.target,
                                    .fields = zst.fields,
                                    .next = forwarded,
                                } }, st_store.stmtOrigin(zsid));
                            }
                            target = forwarded;
                        }
                    }
                }
                if (em.ref_sid) |rs| {
                    target = try st_store.addCFStmt(.{ .assign_ref = .{
                        .target = em.p2,
                        .op = .{ .kind = .local, .source = p_loc },
                        .extra = .none,
                        .next = target,
                    } }, st_store.stmtOrigin(rs));
                }
                return target;
            }
        }.build;

        var steps: usize = 0;
        while (lstack.pop()) |cur_sid| {
            if (steps >= 64) break;
            if ((try lseen.getOrPut(allocator, cur_sid)).found_existing) continue;
            steps += 1;
            const cst = store.getCFStmtImmediate(cur_sid).*;
            switch (cst) {
                .switch_stmt => |sw| {
                    const brs = store.getCFSwitchBranches(sw.branches);
                    for (0..brs.len) |bi| {
                        const br_body = GuardedList.at(brs, bi).body;
                        if (matchBoundsExit(store, br_body, p, len)) |em| {
                            const bypass = try buildInboundsBypass(store, em, p, dom_list, dom_val);
                            const brs_mut = store.getCFSwitchBranchesMut(sw.branches);
                            GuardedList.atPtr(brs_mut, bi).body = bypass;
                            changes += 1;
                        } else {
                            try lstack.append(allocator, br_body);
                        }
                    }
                    if (matchBoundsExit(store, sw.default_branch, p, len)) |em| {
                        const bypass = try buildInboundsBypass(store, em, p, dom_list, dom_val);
                        store.getCFStmtPtr(cur_sid).switch_stmt.default_branch = bypass;
                        changes += 1;
                    } else {
                        try lstack.append(allocator, sw.default_branch);
                    }
                },
                .assign_low_level => |ll| {
                    const wt = ll.target;
                    const is_dom_get = (cur_sid == lt_body and dom_val != null and wt == dom_val.?);
                    if (wt == p or wt == len or (dom_list != null and wt == dom_list.?) or
                        (!is_dom_get and dom_val != null and wt == dom_val.?)) continue;
                    if (!is_dom_get and !isPureDeadElimLowLevelOp(ll.op)) continue;
                    if (matchBoundsExit(store, ll.next, p, len)) |em| {
                        const bypass = try buildInboundsBypass(store, em, p, dom_list, dom_val);
                        store.getCFStmtPtr(cur_sid).assign_low_level.next = bypass;
                        changes += 1;
                    } else {
                        try lstack.append(allocator, ll.next);
                    }
                },
                .assign_literal => |al| {
                    const wt = al.target;
                    if (wt == p or wt == len or (dom_list != null and wt == dom_list.?) or (dom_val != null and wt == dom_val.?)) continue;
                    try lstack.append(allocator, al.next);
                },
                .assign_ref => |ar| {
                    const wt = ar.target;
                    if (wt == p or wt == len or (dom_list != null and wt == dom_list.?) or (dom_val != null and wt == dom_val.?)) continue;
                    try lstack.append(allocator, ar.next);
                },
                .assign_tag => |at| {
                    const wt = at.target;
                    if (wt == p or wt == len or (dom_list != null and wt == dom_list.?) or (dom_val != null and wt == dom_val.?)) continue;
                    try lstack.append(allocator, at.next);
                },
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_list,
                .assign_struct,
                .store_struct,
                .store_tag,
                .set_local,
                .init_uninitialized,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .arena_enter,
                .arena_exit,
                .join,
                .jump,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .debug,
                .expect,
                .expect_err,
                .ret,
                .crash,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .dyn,
                => {},
            }
        }
    }

    return changes;
}

fn foldPostArcProvenUniqueProc(
    store: *LirStore,
    layouts: ?*const layout_mod.Store,
    proc_id: LIR.LirProcSpecId,
    allocator: Allocator,
) Allocator.Error!u32 {
    const initial_body = store.getProcSpec(proc_id).body.get() orelse return 0;

    var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
    defer seen.deinit(allocator);
    var stack: std.ArrayList(LIR.CFStmtId) = .empty;
    defer stack.deinit(allocator);

    // Step 1: Materialize ARC-proven `list_owned_unique(unique=0x1)` as scalar literal `1`.
    var folded_unique: u32 = 0;
    var has_join = false;
    try stack.append(allocator, initial_body);
    while (stack.pop()) |sid| {
        const gop = try seen.getOrPut(allocator, sid);
        if (gop.found_existing) continue;
        const st = store.getCFStmtImmediate(sid).*;
        if (st == .join) has_join = true;
        if (st == .assign_low_level) {
            const ll = st.assign_low_level;
            const ll_extra = store.stmtRowOrDefault(ll.extra);
            if (ll.op == .list_owned_unique and (ll_extra.unique_args & 1) != 0 and
                !ll_extra.dyn_elem_desc and
                isPureScalarLocal(store, layouts, ll.target))
            {
                const layout_idx = store.getLocal(ll.target).layout_idx;
                store.getCFStmtPtr(sid).* = .{ .assign_literal = .{
                    .target = ll.target,
                    .value = .{ .i64_literal = .{ .value = 1, .layout_idx = layout_idx } },
                    .next = ll.next,
                } };
                folded_unique += 1;
            }
        }
        try body_clone.appendSuccessors(store, &stack, sid, allocator);
    }
    if (folded_unique == 0 and !has_join) return 0;

    var total_changes: u32 = folded_unique;

    var proc_args: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
    defer proc_args.deinit(allocator);
    {
        const pargs = store.getLocalSpan(store.getProcSpec(proc_id).args);
        for (0..pargs.len) |i| try proc_args.put(allocator, GuardedList.at(pargs, i), {});
    }

    const SetWrite = struct { sid: LIR.CFStmtId, target: LIR.LocalId, value: LIR.LocalId, next: LIR.CFStmtId };
    const AliasDef = struct { sid: LIR.CFStmtId, target: LIR.LocalId, source: LIR.LocalId, next: LIR.CFStmtId };

    var def_count: collections.DenseMapUnmanaged(LIR.LocalId, u32) = .{};
    defer def_count.deinit(allocator);
    var non_set_written: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
    defer non_set_written.deinit(allocator);
    var set_written: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
    defer set_written.deinit(allocator);
    var lit_val: collections.DenseMapUnmanaged(LIR.LocalId, i64) = .{};
    defer lit_val.deinit(allocator);
    var ref_local_src: collections.DenseMapUnmanaged(LIR.LocalId, LIR.LocalId) = .{};
    defer ref_local_src.deinit(allocator);
    var join_params_set: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
    defer join_params_set.deinit(allocator);
    var set_writes: std.ArrayList(SetWrite) = .empty;
    defer set_writes.deinit(allocator);
    var alias_defs: std.ArrayList(AliasDef) = .empty;
    defer alias_defs.deinit(allocator);
    var all_stmts: std.ArrayList(LIR.CFStmtId) = .empty;
    defer all_stmts.deinit(allocator);
    var all_joins: std.ArrayList(LIR.CFStmtId) = .empty;
    defer all_joins.deinit(allocator);
    var all_switches: std.ArrayList(LIR.CFStmtId) = .empty;
    defer all_switches.deinit(allocator);
    var all_low_levels: std.ArrayList(LIR.CFStmtId) = .empty;
    defer all_low_levels.deinit(allocator);
    var join_bodies: collections.DenseMapUnmanaged(LIR.JoinPointId, LIR.CFStmtId) = .{};
    defer join_bodies.deinit(allocator);
    var ll_def: collections.DenseMapUnmanaged(LIR.LocalId, LIR.CFStmtId) = .{};
    defer ll_def.deinit(allocator);
    var stmt_in_deg: collections.DenseMapUnmanaged(LIR.CFStmtId, u32) = .{};
    defer stmt_in_deg.deinit(allocator);
    var jump_counts: collections.DenseMapUnmanaged(LIR.JoinPointId, u32) = .{};
    defer jump_counts.deinit(allocator);
    var single_jump_stmt: collections.DenseMapUnmanaged(LIR.JoinPointId, LIR.CFStmtId) = .{};
    defer single_jump_stmt.deinit(allocator);
    var const_map: collections.DenseMapUnmanaged(LIR.LocalId, i64) = .{};
    defer const_map.deinit(allocator);
    var rewrites: collections.DenseMapUnmanaged(LIR.CFStmtId, LIR.CFStmtId) = .{};
    defer rewrites.deinit(allocator);
    var dead_closure: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
    defer dead_closure.deinit(allocator);
    var dead_join_params: collections.DenseMapUnmanaged(LIR.LocalId, void) = .{};
    defer dead_join_params.deinit(allocator);
    var kept_params: std.ArrayList(LIR.LocalId) = .empty;
    defer kept_params.deinit(allocator);

    const bumpDef = struct {
        fn add(
            dc: *collections.DenseMapUnmanaged(LIR.LocalId, u32),
            nsw: *collections.DenseMapUnmanaged(LIR.LocalId, void),
            alloc: Allocator,
            lid: LIR.LocalId,
        ) Allocator.Error!void {
            const gop = try dc.getOrPut(alloc, lid);
            gop.value_ptr.* = if (gop.found_existing) gop.value_ptr.* +| 1 else 1;
            try nsw.put(alloc, lid, {});
        }
    }.add;

    var round: usize = 0;
    while (round < 64) : (round += 1) {
        const cur_body = store.getProcSpec(proc_id).body.get() orelse break;
        seen.clearRetainingCapacity();
        stack.clearRetainingCapacity();
        def_count.clearRetainingCapacity();
        non_set_written.clearRetainingCapacity();
        set_written.clearRetainingCapacity();
        lit_val.clearRetainingCapacity();
        ref_local_src.clearRetainingCapacity();
        join_params_set.clearRetainingCapacity();
        set_writes.clearRetainingCapacity();
        alias_defs.clearRetainingCapacity();
        all_stmts.clearRetainingCapacity();
        all_joins.clearRetainingCapacity();
        all_switches.clearRetainingCapacity();
        all_low_levels.clearRetainingCapacity();
        join_bodies.clearRetainingCapacity();
        ll_def.clearRetainingCapacity();
        stmt_in_deg.clearRetainingCapacity();
        jump_counts.clearRetainingCapacity();
        single_jump_stmt.clearRetainingCapacity();
        const_map.clearRetainingCapacity();
        rewrites.clearRetainingCapacity();

        {
            var arg_it = proc_args.iterator();
            while (arg_it.next()) |kv| {
                try non_set_written.put(allocator, kv.key_ptr.*, {});
            }
        }

        try stack.append(allocator, cur_body);
        while (stack.pop()) |sid| {
            const gop = try seen.getOrPut(allocator, sid);
            if (gop.found_existing) continue;
            try all_stmts.append(allocator, sid);
            const st = store.getCFStmtImmediate(sid).*;
            switch (st) {
                .assign_literal => |s| {
                    try bumpDef(&def_count, &non_set_written, allocator, s.target);
                    if (isPureScalarLocal(store, layouts, s.target)) {
                        switch (s.value) {
                            .i64_literal => |lit| try lit_val.put(allocator, s.target, lit.value),
                            .i128_literal => |lit_id| {
                                const lit = store.stmtRow(lit_id);
                                if (lit.value >= std.math.minInt(i64) and lit.value <= std.math.maxInt(i64)) {
                                    try lit_val.put(allocator, s.target, @intCast(lit.value));
                                }
                            },
                            .f64_literal, .f32_literal, .dec_literal, .str_literal, .static_data, .bytes_literal, .proc_ref => {},
                        }
                    }
                },
                .assign_ref => |s| {
                    try bumpDef(&def_count, &non_set_written, allocator, s.target);
                    if (s.op.kind == .local and s.extra == .none and isPureScalarLocal(store, layouts, s.target)) {
                        try ref_local_src.put(allocator, s.target, s.op.source);
                        try alias_defs.append(allocator, .{
                            .sid = sid,
                            .target = s.target,
                            .source = s.op.source,
                            .next = s.next,
                        });
                    }
                },
                .set_local => |s| {
                    try set_written.put(allocator, s.target, {});
                    try set_writes.append(allocator, .{ .sid = sid, .target = s.target, .value = s.value, .next = s.next });
                },
                .init_uninitialized => |s| try bumpDef(&def_count, &non_set_written, allocator, s.target),
                .assign_low_level => |s| {
                    try bumpDef(&def_count, &non_set_written, allocator, s.target);
                    try all_low_levels.append(allocator, sid);
                    if (s.extra == .none and isPureScalarLocal(store, layouts, s.target) and
                        (s.op == .num_is_eq or s.op == .bool_not))
                    {
                        try ll_def.put(allocator, s.target, sid);
                    }
                },
                .assign_call => |s| try bumpDef(&def_count, &non_set_written, allocator, s.target),
                .assign_call_erased => |s| try bumpDef(&def_count, &non_set_written, allocator, s.target),
                .assign_packed_erased_fn => |s| try bumpDef(&def_count, &non_set_written, allocator, s.target),
                .assign_list => |s| try bumpDef(&def_count, &non_set_written, allocator, s.target),
                .assign_struct => |s| try bumpDef(&def_count, &non_set_written, allocator, s.target),
                .assign_tag => |s| {
                    try bumpDef(&def_count, &non_set_written, allocator, s.target);
                    // Z3 #181: payload-free scalar tags (e.g. `Bool.True` = 1, `Bool.False` = 0)
                    // are constant scalar values for post-ARC greatest-fixed-point propagation.
                    if (s.payload == null and isPureScalarLocal(store, layouts, s.target)) {
                        try lit_val.put(allocator, s.target, @intCast(s.discriminant));
                    }
                },
                .store_struct => |s| try bumpDef(&def_count, &non_set_written, allocator, s.dest),
                .store_tag => |s| try bumpDef(&def_count, &non_set_written, allocator, s.dest),
                .free => |s| try bumpDef(&def_count, &non_set_written, allocator, s.value),
                .switch_initialized_payload => |s| try bumpDef(&def_count, &non_set_written, allocator, s.payload),
                .dyn => |s| {
                    if (s.target) |t| try bumpDef(&def_count, &non_set_written, allocator, t);
                },
                .join => |j| {
                    try all_joins.append(allocator, sid);
                    try join_bodies.put(allocator, j.id, j.body);
                    const jextra = store.stmtRowOrDefault(j.extra);
                    const jparams = store.getLocalSpan(j.params);
                    const retained = store.getLocalSpan(jextra.retained);
                    // Z3 #39: `retained` only governs refcounted environment locals;
                    // pure scalar join params (such as `list_owned_unique` flags) may
                    // still be constant-propagated whenever `maybe_uninitialized_params`
                    // is empty (join splicing/pruning below keeps its `retained.len == 0` guard).
                    if (jextra.maybe_uninitialized_params.isEmpty()) {
                        for (0..jparams.len) |ji| {
                            const jp = GuardedList.at(jparams, ji);
                            if (isPureScalarLocal(store, layouts, jp)) {
                                try join_params_set.put(allocator, jp, {});
                            }
                        }
                    } else {
                        for (0..jparams.len) |ji| try non_set_written.put(allocator, GuardedList.at(jparams, ji), {});
                    }
                    for (0..retained.len) |ri| try non_set_written.put(allocator, GuardedList.at(retained, ri), {});
                },
                .switch_stmt => try all_switches.append(allocator, sid),
                .jump => |jp| {
                    const jgop = try jump_counts.getOrPut(allocator, jp.target);
                    if (jgop.found_existing) {
                        jgop.value_ptr.* +|= 1;
                    } else {
                        jgop.value_ptr.* = 1;
                        try single_jump_stmt.put(allocator, jp.target, sid);
                    }
                },
                .incref,
                .decref,
                .decref_if_initialized,
                .str_match,
                .str_match_set,
                .debug,
                .expect,
                .expect_err,
                .ret,
                .crash,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .arena_enter,
                .arena_exit,
                => {},
            }
            const before_len = stack.items.len;
            try body_clone.appendSuccessors(store, &stack, sid, allocator);
            for (stack.items[before_len..]) |child_sid| {
                const dg = try stmt_in_deg.getOrPut(allocator, child_sid);
                dg.value_ptr.* = if (dg.found_existing) dg.value_ptr.* +| 1 else 1;
            }
        }
        {
            const root_dg = try stmt_in_deg.getOrPut(allocator, cur_body);
            root_dg.value_ptr.* = if (root_dg.found_existing) root_dg.value_ptr.* +| 1 else 1;
        }

        // Helper: follow immutable single-def `assign_ref(.local)` chain.
        const resolveImmutableAlias = struct {
            fn go(
                start: LIR.LocalId,
                dc: *const collections.DenseMapUnmanaged(LIR.LocalId, u32),
                sw: *const collections.DenseMapUnmanaged(LIR.LocalId, void),
                pa: *const collections.DenseMapUnmanaged(LIR.LocalId, void),
                rls: *const collections.DenseMapUnmanaged(LIR.LocalId, LIR.LocalId),
            ) LIR.LocalId {
                var cur = start;
                var hops: usize = 0;
                while (hops < 8) : (hops += 1) {
                    if (pa.contains(cur) or sw.contains(cur) or (dc.get(cur) orelse 0) != 1) break;
                    const next = rls.get(cur) orelse break;
                    if (next == cur) break;
                    cur = next;
                }
                return cur;
            }
        }.go;

        // Seed `const_map` with single-def scalar literals.
        {
            var lit_it = lit_val.iterator();
            while (lit_it.next()) |kv| {
                const lid = kv.key_ptr.*;
                if (!proc_args.contains(lid) and !set_written.contains(lid) and (def_count.get(lid) orelse 0) == 1) {
                    try const_map.put(allocator, lid, kv.value_ptr.*);
                }
            }
        }
        // Reachability-aware post-ARC SCCP across nested scalar join-parameter cycles
        // (Z3 #39 & #185): only traverse reachable statements from `cur_body`, following
        // only matching `switch_stmt` branches when the scrutinee evaluates to a constant
        // (including single-def `num_is_eq` / `bool_not`), so unreachable `is_unique != 1`
        // slow-path branches never poison loop-carried uniqueness flags with `.bot`.
        var sccp_seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
        defer sccp_seen.deinit(allocator);
        {
            const Lattice = union(enum) { top, val: i64, bot };
            var lattice: collections.DenseMapUnmanaged(LIR.LocalId, Lattice) = .{};
            defer lattice.deinit(allocator);
            {
                var jp_it = join_params_set.iterator();
                while (jp_it.next()) |kv| {
                    const jp = kv.key_ptr.*;
                    if (const_map.contains(jp) or non_set_written.contains(jp)) continue;
                    try lattice.put(allocator, jp, .top);
                }
                // Z3 #199: also include pure-scalar locals defined solely by `assign_ref(.local)`
                // (e.g. multi-arm uniqueness aliases `l152`/`l154` across `list_set` specialization)
                // in the reachability-aware SCCP lattice.
                var alias_def_counts: collections.DenseMapUnmanaged(LIR.LocalId, u32) = .{};
                defer alias_def_counts.deinit(allocator);
                for (alias_defs.items) |ad| {
                    const ag = try alias_def_counts.getOrPut(allocator, ad.target);
                    ag.value_ptr.* = if (ag.found_existing) ag.value_ptr.* +| 1 else 1;
                }
                var ac_it = alias_def_counts.iterator();
                while (ac_it.next()) |kv| {
                    const lid = kv.key_ptr.*;
                    if (const_map.contains(lid) or proc_args.contains(lid) or set_written.contains(lid)) continue;
                    if ((def_count.get(lid) orelse 0) == kv.value_ptr.*) {
                        try lattice.put(allocator, lid, .top);
                    }
                }
            }

            const evalLattice = struct {
                fn go(
                    st_store: *const LirStore,
                    lid: LIR.LocalId,
                    depth: u8,
                    dc: *const collections.DenseMapUnmanaged(LIR.LocalId, u32),
                    sw: *const collections.DenseMapUnmanaged(LIR.LocalId, void),
                    pa: *const collections.DenseMapUnmanaged(LIR.LocalId, void),
                    rls: *const collections.DenseMapUnmanaged(LIR.LocalId, LIR.LocalId),
                    cm: *const collections.DenseMapUnmanaged(LIR.LocalId, i64),
                    lat: *const collections.DenseMapUnmanaged(LIR.LocalId, Lattice),
                    lld: *const collections.DenseMapUnmanaged(LIR.LocalId, LIR.CFStmtId),
                ) Lattice {
                    const r = resolveImmutableAlias(lid, dc, sw, pa, rls);
                    if (cm.get(r)) |c| return .{ .val = c };
                    if (lat.get(r)) |ls| return ls;
                    if (depth < 4 and !pa.contains(r) and !sw.contains(r) and (dc.get(r) orelse 0) == 1) {
                        if (lld.get(r)) |ll_sid| {
                            const ll = st_store.getCFStmtImmediate(ll_sid).assign_low_level;
                            const ll_args = st_store.getLocalSpan(ll.args);
                            if (ll.op == .num_is_eq and ll_args.len == 2) {
                                const a0 = GuardedList.at(ll_args, 0);
                                const a1 = GuardedList.at(ll_args, 1);
                                if (st_store.getLocal(a0).layout_idx == st_store.getLocal(a1).layout_idx) {
                                    const v0 = go(st_store, a0, depth + 1, dc, sw, pa, rls, cm, lat, lld);
                                    const v1 = go(st_store, a1, depth + 1, dc, sw, pa, rls, cm, lat, lld);
                                    if (v0 == .bot or v1 == .bot) return .bot;
                                    if (v0 == .top or v1 == .top) return .top;
                                    return .{ .val = if (v0.val == v1.val) @as(i64, 1) else @as(i64, 0) };
                                }
                            } else if (ll.op == .bool_not and ll_args.len == 1) {
                                const v0 = go(st_store, GuardedList.at(ll_args, 0), depth + 1, dc, sw, pa, rls, cm, lat, lld);
                                return switch (v0) {
                                    .top => .top,
                                    .bot => .bot,
                                    .val => |c0| .{ .val = if (c0 == 0) @as(i64, 1) else @as(i64, 0) },
                                };
                            }
                        }
                    }
                    return .bot;
                }
            }.go;

            var sccp_stack: std.ArrayList(LIR.CFStmtId) = .empty;
            defer sccp_stack.deinit(allocator);

            var changed = true;
            var prop_iter: usize = 0;
            while (changed and prop_iter < 64) : (prop_iter += 1) {
                changed = false;
                sccp_seen.clearRetainingCapacity();
                sccp_stack.clearRetainingCapacity();
                try sccp_stack.append(allocator, cur_body);
                while (sccp_stack.pop()) |sid| {
                    if ((try sccp_seen.getOrPut(allocator, sid)).found_existing) continue;
                    const st = store.getCFStmtImmediate(sid).*;
                    switch (st) {
                        .join => |j| {
                            // `j.body` is only reachable when a reachable `.jump` targets `j.id`.
                            try sccp_stack.append(allocator, j.remainder);
                        },
                        .jump => |jmp| {
                            if (join_bodies.get(jmp.target)) |jb| {
                                try sccp_stack.append(allocator, jb);
                            }
                        },
                        .switch_stmt => |sw| {
                            const cv = evalLattice(store, sw.cond, 0, &def_count, &set_written, &proc_args, &ref_local_src, &const_map, &lattice, &ll_def);
                            switch (cv) {
                                .top => {},
                                .val => |c| {
                                    const branches = store.getCFSwitchBranches(sw.branches);
                                    var chosen = sw.default_branch;
                                    for (0..branches.len) |bi| {
                                        const br = GuardedList.at(branches, bi);
                                        if (c >= 0 and br.value == @as(u64, @intCast(c))) {
                                            chosen = br.body;
                                            break;
                                        }
                                    }
                                    try sccp_stack.append(allocator, chosen);
                                },
                                .bot => {
                                    const branches = store.getCFSwitchBranches(sw.branches);
                                    for (0..branches.len) |bi| {
                                        try sccp_stack.append(allocator, GuardedList.at(branches, bi).body);
                                    }
                                    try sccp_stack.append(allocator, sw.default_branch);
                                },
                            }
                        },
                        .set_local => |sl| {
                            try sccp_stack.append(allocator, sl.next);
                            if (lattice.getPtr(sl.target)) |ptr| {
                                if (ptr.* != .bot) {
                                    const resolved = resolveImmutableAlias(sl.value, &def_count, &set_written, &proc_args, &ref_local_src);
                                    if (resolved != sl.target) {
                                        const incoming = evalLattice(store, resolved, 0, &def_count, &set_written, &proc_args, &ref_local_src, &const_map, &lattice, &ll_def);
                                        switch (incoming) {
                                            .top => {},
                                            .bot => {
                                                ptr.* = .bot;
                                                changed = true;
                                            },
                                            .val => |c| switch (ptr.*) {
                                                .top => {
                                                    ptr.* = .{ .val = c };
                                                    changed = true;
                                                },
                                                .val => |prev_c| if (prev_c != c) {
                                                    ptr.* = .bot;
                                                    changed = true;
                                                },
                                                .bot => {},
                                            },
                                        }
                                    }
                                }
                            }
                        },
                        .assign_ref => |ar| {
                            try sccp_stack.append(allocator, ar.next);
                            if (ar.op.kind == .local and ar.extra == .none) {
                                if (lattice.getPtr(ar.target)) |ptr| {
                                    if (ptr.* != .bot) {
                                        const resolved = resolveImmutableAlias(ar.op.source, &def_count, &set_written, &proc_args, &ref_local_src);
                                        if (resolved != ar.target) {
                                            const incoming = evalLattice(store, resolved, 0, &def_count, &set_written, &proc_args, &ref_local_src, &const_map, &lattice, &ll_def);
                                            switch (incoming) {
                                                .top => {},
                                                .bot => {
                                                    ptr.* = .bot;
                                                    changed = true;
                                                },
                                                .val => |c| switch (ptr.*) {
                                                    .top => {
                                                        ptr.* = .{ .val = c };
                                                        changed = true;
                                                    },
                                                    .val => |prev_c| if (prev_c != c) {
                                                        ptr.* = .bot;
                                                        changed = true;
                                                    },
                                                    .bot => {},
                                                },
                                            }
                                        }
                                    }
                                }
                            }
                        },
                        .assign_literal,
                        .init_uninitialized,
                        .assign_low_level,
                        .assign_call,
                        .assign_call_erased,
                        .assign_packed_erased_fn,
                        .assign_list,
                        .assign_struct,
                        .assign_tag,
                        .store_struct,
                        .store_tag,
                        .incref,
                        .decref,
                        .decref_if_initialized,
                        .free,
                        .arena_enter,
                        .arena_exit,
                        .switch_initialized_payload,
                        .str_match,
                        .str_match_set,
                        .debug,
                        .expect,
                        .expect_err,
                        .ret,
                        .crash,
                        .runtime_error,
                        .comptime_exhaustiveness_failed,
                        .dyn,
                        => try body_clone.appendSuccessors(store, &sccp_stack, sid, allocator),
                    }
                }
            }
            var commit_it = lattice.iterator();
            while (commit_it.next()) |kv| {
                if (kv.value_ptr.* == .val) {
                    try const_map.put(allocator, kv.key_ptr.*, kv.value_ptr.val);
                }
            }
        }

        // Step 2a: Fold any reachable `switch_stmt` whose scrutinee resolves to a known constant.
        for (all_switches.items) |sw_sid| {
            if (!sccp_seen.contains(sw_sid)) continue;
            const sw = store.getCFStmtImmediate(sw_sid).switch_stmt;
            const resolved = resolveImmutableAlias(sw.cond, &def_count, &set_written, &proc_args, &ref_local_src);
            const const_val = const_map.get(resolved) orelse continue;
            const branches = store.getCFSwitchBranches(sw.branches);
            var chosen = sw.default_branch;
            for (0..branches.len) |bi| {
                const br = GuardedList.at(branches, bi);
                if (const_val >= 0 and br.value == @as(u64, @intCast(const_val))) {
                    chosen = br.body;
                    break;
                }
            }
            try rewrites.put(allocator, sw_sid, chosen);
        }
        if (rewrites.count() > 0) {
            total_changes += @intCast(rewrites.count());
            try GvnContext.rewriteAllEdges(store, proc_id, allocator, &rewrites);
            continue;
        }

        // Step 2a-ii (Z3 #181): Fold reachable pure scalar `num_is_eq` and `bool_not` whose
        // operands resolve to known constants in `const_map`.
        var folded_ll: u32 = 0;
        for (all_low_levels.items) |ll_sid| {
            if (!sccp_seen.contains(ll_sid)) continue;
            const ll = store.getCFStmtImmediate(ll_sid).assign_low_level;
            if (ll.extra != .none or !isPureScalarLocal(store, layouts, ll.target)) continue;
            const ll_args = store.getLocalSpan(ll.args);
            const folded_val: ?i64 = if (ll.op == .num_is_eq) blk_eq: {
                if (ll_args.len != 2) break :blk_eq null;
                const a0 = resolveImmutableAlias(GuardedList.at(ll_args, 0), &def_count, &set_written, &proc_args, &ref_local_src);
                const a1 = resolveImmutableAlias(GuardedList.at(ll_args, 1), &def_count, &set_written, &proc_args, &ref_local_src);
                if (store.getLocal(a0).layout_idx != store.getLocal(a1).layout_idx) break :blk_eq null;
                const c0 = const_map.get(a0) orelse break :blk_eq null;
                const c1 = const_map.get(a1) orelse break :blk_eq null;
                break :blk_eq if (c0 == c1) @as(i64, 1) else @as(i64, 0);
            } else if (ll.op == .bool_not) blk_not: {
                if (ll_args.len != 1) break :blk_not null;
                const a0 = resolveImmutableAlias(GuardedList.at(ll_args, 0), &def_count, &set_written, &proc_args, &ref_local_src);
                const c0 = const_map.get(a0) orelse break :blk_not null;
                break :blk_not if (c0 == 0) @as(i64, 1) else @as(i64, 0);
            } else null;
            if (folded_val) |val| {
                const layout_idx = store.getLocal(ll.target).layout_idx;
                store.getCFStmtPtr(ll_sid).* = .{ .assign_literal = .{
                    .target = ll.target,
                    .value = .{ .i64_literal = .{ .value = val, .layout_idx = layout_idx } },
                    .next = ll.next,
                } };
                folded_ll += 1;
            }
        }
        if (folded_ll > 0) {
            total_changes += folded_ll;
            continue;
        }

        // Step 2a-iii (Z3 #186): Forward `set_local x = v` directly into an immediately
        // following single-predecessor `switch_stmt(x)` / `bool_likely(x)` / `bool_not(x)`
        // so short-circuit `||`/`&&` join params drop to 0 reads and Step 2c deletes all
        // dead `set_local x = 0/1` writes across every arm.
        var forwarded_sw: u32 = 0;
        for (set_writes.items) |w| {
            if (!isPureScalarLocal(store, layouts, w.target) or !isPureScalarLocal(store, layouts, w.value)) continue;
            if (w.target == w.value) continue;
            if ((stmt_in_deg.get(w.next) orelse 0) != 1) continue;
            const next_st = store.getCFStmtImmediate(w.next).*;
            if (next_st == .switch_stmt and next_st.switch_stmt.cond == w.target) {
                store.getCFStmtPtr(w.next).switch_stmt.cond = w.value;
                forwarded_sw += 1;
            } else if (next_st == .assign_ref and next_st.assign_ref.op.kind == .discriminant and
                next_st.assign_ref.extra == .none and next_st.assign_ref.op.source == w.target and
                store.getLocal(w.target).layout_idx == store.getLocal(w.value).layout_idx)
            {
                // Z3 #189: forward `set_local x = v; d = discriminant(x)` -> `d = discriminant(v)`
                // so payload-free `Bool` tag-union join params drop to 0 reads.
                store.getCFStmtPtr(w.next).assign_ref.op.source = w.value;
                forwarded_sw += 1;
            } else if (next_st == .assign_low_level and
                (next_st.assign_low_level.op == .bool_likely or next_st.assign_low_level.op == .bool_not) and
                next_st.assign_low_level.extra == .none)
            {
                const nargs = store.getLocalSpan(next_st.assign_low_level.args);
                if (nargs.len == 1 and GuardedList.at(nargs, 0) == w.target) {
                    const fwd_args = try store.addLocalSpan(&.{w.value});
                    store.getCFStmtPtr(w.next).assign_low_level.args = fwd_args;
                    forwarded_sw += 1;
                }
            }
        }
        if (forwarded_sw > 0) {
            total_changes += forwarded_sw;
            continue;
        }

        // Step 2a-iv (Z3 #195, #202, #216):
        // (1) Forward `a = assign_ref(.local, v)` into downstream single-predecessor `set_local`,
        //     `assign_low_level`, `assign_struct`, and `switch_stmt` operands across up to 6 hops
        //     that do not overwrite `a` or `v`.
        // (2) Splice out pure-scalar self-assignments `set_local x := x`.
        // (3) Commute `set_local dst := v` ahead of an immediately preceding independent
        //     single-pred non-trapping pure scalar `assign_low_level` so `v = add_crash(dst, 1);
        //     set_local dst := v` becomes directly adjacent for GPR coalescing & `#198` CSET+ADDS.
        var forwarded_ref_set: u32 = 0;
        for (alias_defs.items) |ad| {
            if (store.getLocal(ad.target).layout_idx != store.getLocal(ad.source).layout_idx) continue;
            if (!isPureScalarLocal(store, layouts, ad.source)) continue;
            var cur = ad.next;
            var hops: usize = 0;
            while (hops < 6) : (hops += 1) {
                if ((stmt_in_deg.get(cur) orelse 0) != 1) break;
                const nst = store.getCFStmtImmediate(cur).*;
                if (nst == .set_local) {
                    if (nst.set_local.value == ad.target) {
                        store.getCFStmtPtr(cur).set_local.value = ad.source;
                        forwarded_ref_set += 1;
                    }
                    if (nst.set_local.target == ad.target or nst.set_local.target == ad.source) break;
                    cur = nst.set_local.next;
                } else if (nst == .assign_low_level) {
                    const ll_args = store.getLocalSpan(nst.assign_low_level.args);
                    var has_match = false;
                    for (0..ll_args.len) |ai| {
                        if (GuardedList.at(ll_args, ai) == ad.target) {
                            has_match = true;
                            break;
                        }
                    }
                    if (has_match) {
                        const new_args = try allocator.alloc(LIR.LocalId, ll_args.len);
                        defer allocator.free(new_args);
                        for (0..ll_args.len) |ai| {
                            const a = GuardedList.at(ll_args, ai);
                            new_args[ai] = if (a == ad.target) ad.source else a;
                        }
                        const new_args_span = try store.addLocalSpan(new_args);
                        store.getCFStmtPtr(cur).assign_low_level.args = new_args_span;
                        forwarded_ref_set += 1;
                    }
                    if (nst.assign_low_level.target == ad.target or nst.assign_low_level.target == ad.source) break;
                    cur = nst.assign_low_level.next;
                } else if (nst == .assign_struct) {
                    const sf_fields = store.getLocalSpan(nst.assign_struct.fields);
                    var has_match = false;
                    for (0..sf_fields.len) |fi| {
                        if (GuardedList.at(sf_fields, fi) == ad.target) {
                            has_match = true;
                            break;
                        }
                    }
                    if (has_match) {
                        const new_fields = try allocator.alloc(LIR.LocalId, sf_fields.len);
                        defer allocator.free(new_fields);
                        for (0..sf_fields.len) |fi| {
                            const f = GuardedList.at(sf_fields, fi);
                            new_fields[fi] = if (f == ad.target) ad.source else f;
                        }
                        const new_fields_span = try store.addLocalSpan(new_fields);
                        store.getCFStmtPtr(cur).assign_struct.fields = new_fields_span;
                        forwarded_ref_set += 1;
                    }
                    if (nst.assign_struct.target == ad.target or nst.assign_struct.target == ad.source) break;
                    cur = nst.assign_struct.next;
                } else if (nst == .assign_ref and nst.assign_ref.extra == .none and
                    (nst.assign_ref.op.kind == .local or nst.assign_ref.op.kind == .field or nst.assign_ref.op.kind == .discriminant))
                {
                    if (nst.assign_ref.op.kind == .local and nst.assign_ref.op.source == ad.target) {
                        store.getCFStmtPtr(cur).assign_ref.op.source = ad.source;
                        forwarded_ref_set += 1;
                    }
                    if (nst.assign_ref.target == ad.target or nst.assign_ref.target == ad.source) break;
                    cur = nst.assign_ref.next;
                } else if (nst == .assign_literal) {
                    if (nst.assign_literal.target == ad.target or nst.assign_literal.target == ad.source) break;
                    cur = nst.assign_literal.next;
                } else if (nst == .switch_stmt) {
                    if (nst.switch_stmt.cond == ad.target) {
                        store.getCFStmtPtr(cur).switch_stmt.cond = ad.source;
                        forwarded_ref_set += 1;
                    }
                    break;
                } else {
                    break;
                }
            }
        }
        if (forwarded_ref_set > 0) {
            total_changes += forwarded_ref_set;
            continue;
        }
        // Splice out pure-scalar self-assignments `set_local x := x`.
        var self_set_removed: u32 = 0;
        for (set_writes.items) |w| {
            if (w.target == w.value and isPureScalarLocal(store, layouts, w.target)) {
                try rewrites.put(allocator, w.sid, w.next);
                self_set_removed += 1;
            }
        }
        if (self_set_removed > 0) {
            total_changes += self_set_removed;
            try GvnContext.rewriteAllEdges(store, proc_id, allocator, &rewrites);
            continue;
        }
        // Commute `add_op(dst, 1) -> indep_pure_ll -> set_local(dst, add_op.target)` into
        // `add_op(dst, 1) -> set_local(dst, add_op.target) -> indep_pure_ll`.
        var commuted_sets: u32 = 0;
        for (all_low_levels.items) |ll1_sid| {
            const ll1 = store.getCFStmtImmediate(ll1_sid).assign_low_level;
            if (ll1.extra != .none) continue;
            if (ll1.op != .num_int_add_wrap and ll1.op != .num_int_add_proven_cannot_overflow and ll1.op != .num_int_add_crash_on_overflow) continue;
            if (!isPureScalarLocal(store, layouts, ll1.target)) continue;
            const ll2_sid = ll1.next;
            if ((stmt_in_deg.get(ll2_sid) orelse 0) != 1) continue;
            const ll2_st = store.getCFStmtImmediate(ll2_sid).*;
            if (ll2_st != .assign_low_level) continue;
            const ll2 = ll2_st.assign_low_level;
            if (!isPureDeadElimLowLevelOp(ll2.op) or store.stmtRowOrDefault(ll2.extra).dyn_elem_desc) continue;
            const sl_sid = ll2.next;
            if ((stmt_in_deg.get(sl_sid) orelse 0) != 1) continue;
            const sl_st = store.getCFStmtImmediate(sl_sid).*;
            if (sl_st != .set_local) continue;
            const sl = sl_st.set_local;
            if (sl.value != ll1.target or !isPureScalarLocal(store, layouts, sl.target)) continue;
            if (ll2.target == sl.target or ll2.target == sl.value) continue;
            // Ensure `ll2` does not read `sl.target` or `sl.value`.
            const ll2_args = store.getLocalSpan(ll2.args);
            var conflict = false;
            for (0..ll2_args.len) |ai| {
                const a = GuardedList.at(ll2_args, ai);
                if (a == sl.target or a == sl.value) {
                    conflict = true;
                    break;
                }
            }
            if (conflict) continue;
            // Swap `ll2 -> sl` into `sl -> ll2`: `ll1.next = sl; sl.next = ll2; ll2.next = old_sl_next`.
            const old_sl_next = sl.next;
            store.getCFStmtPtr(ll1_sid).assign_low_level.next = sl_sid;
            store.getCFStmtPtr(sl_sid).set_local.next = ll2_sid;
            store.getCFStmtPtr(ll2_sid).assign_low_level.next = old_sl_next;
            commuted_sets += 1;
            break; // re-scan cleanly next SCCP round
        }
        if (commuted_sets > 0) {
            total_changes += commuted_sets;
            continue;
        }

        // Step 2b: Splice non-loop single-jump `join`s exposed by switch folding.
        var spliced_joins: u32 = 0;
        for (all_joins.items) |join_sid| {
            const j = store.getCFStmtImmediate(join_sid).join;
            const jextra = store.stmtRowOrDefault(j.extra);
            if (!jextra.maybe_uninitialized_params.isEmpty() or store.getLocalSpan(jextra.retained).len != 0) continue;
            if ((jump_counts.get(j.id) orelse 0) != 1) continue;
            const jmp_sid = single_jump_stmt.get(j.id) orelse continue;
            if (try hasReachableJumpTo(store, j.body, j.id, allocator)) continue;
            if (!try hasReachableJumpTo(store, j.remainder, j.id, allocator)) continue;
            if (j.remainder == jmp_sid) {
                try rewrites.put(allocator, join_sid, j.body);
            } else {
                try rewrites.put(allocator, join_sid, j.remainder);
                try rewrites.put(allocator, jmp_sid, j.body);
            }
            spliced_joins += 1;
        }
        if (spliced_joins > 0) {
            total_changes += spliced_joins;
            try GvnContext.rewriteAllEdges(store, proc_id, allocator, &rewrites);
            continue;
        }

        // Step 2c: Eliminate dead scalar self-loop join params & dead scalar `set_local` locals
        // (e.g. unused `list_slack_unique` capacity counters or folded-out `list_owned_unique` flags).
        dead_join_params.clearRetainingCapacity();
        {
            var jp_it = set_written.iterator();
            while (jp_it.next()) |kv| {
                const jp = kv.key_ptr.*;
                if (!isPureScalarLocal(store, layouts, jp) or non_set_written.contains(jp)) continue;
                dead_closure.clearRetainingCapacity();
                try dead_closure.put(allocator, jp, {});
                var grew = true;
                while (grew) {
                    grew = false;
                    for (alias_defs.items) |ad| {
                        if (dead_closure.contains(ad.target)) continue;
                        if (!dead_closure.contains(ad.source)) continue;
                        if (proc_args.contains(ad.target) or set_written.contains(ad.target)) continue;
                        if ((def_count.get(ad.target) orelse 0) != 1) continue;
                        try dead_closure.put(allocator, ad.target, {});
                        grew = true;
                    }
                }
                var has_live_read = false;
                for (all_stmts.items) |sid| {
                    const st = store.getCFStmtImmediate(sid).*;
                    if (st == .set_local and st.set_local.target == jp) continue;
                    if (st == .assign_ref and st.assign_ref.op.kind == .local and st.assign_ref.extra == .none and dead_closure.contains(st.assign_ref.target)) continue;
                    if (stmtReadsAnyInSet(store, st, &dead_closure)) {
                        has_live_read = true;
                        break;
                    }
                }
                if (!has_live_read) {
                    try dead_join_params.put(allocator, jp, {});
                    for (set_writes.items) |w| {
                        if (w.target == jp) try rewrites.put(allocator, w.sid, w.next);
                    }
                    for (alias_defs.items) |ad| {
                        if (dead_closure.contains(ad.target)) try rewrites.put(allocator, ad.sid, ad.next);
                    }
                }
            }
        }
        if (dead_join_params.count() > 0) {
            for (all_joins.items) |join_sid| {
                const j = store.getCFStmtImmediate(join_sid).join;
                const jextra = store.stmtRowOrDefault(j.extra);
                if (!jextra.maybe_uninitialized_params.isEmpty()) continue;
                const jparams = store.getLocalSpan(j.params);
                var has_dead = false;
                for (0..jparams.len) |ji| {
                    if (dead_join_params.contains(GuardedList.at(jparams, ji))) {
                        has_dead = true;
                        break;
                    }
                }
                if (has_dead) {
                    kept_params.clearRetainingCapacity();
                    for (0..jparams.len) |ji| {
                        const lp = GuardedList.at(jparams, ji);
                        if (!dead_join_params.contains(lp)) try kept_params.append(allocator, lp);
                    }
                    const new_span = try store.addLocalSpan(kept_params.items);
                    store.getCFStmtPtr(join_sid).join.params = new_span;
                }
            }
            total_changes += @intCast(dead_join_params.count());
            if (rewrites.count() > 0) {
                try GvnContext.rewriteAllEdges(store, proc_id, allocator, &rewrites);
            }
            continue;
        }

        // Step 2c-ii (Phase R8-b2, Z3 #44/#45): Eliminate loop-invariant self-`set_local`
        // copies (`t = assign_ref(.local, jp); ...; set_local(jp, t)`) inside loop cycles.
        // Soundness requires every alias hop from `val` back to `jp` to be a single-def
        // immutable copy defined INSIDE `cycle_stmts` and `jp` to have zero non-self writes
        // inside `cycle_stmts`, so pre-loop captures (Z3 #45) are never elided.
        {
            var cycle_non_set = collections.DenseMapUnmanaged(LIR.LocalId, void){};
            defer cycle_non_set.deinit(allocator);
            var cycle_alias = collections.DenseMapUnmanaged(LIR.LocalId, LIR.LocalId){};
            defer cycle_alias.deinit(allocator);
            var cycle_stmts = std.ArrayList(LIR.CFStmtId).empty;
            defer cycle_stmts.deinit(allocator);
            var cycle_sets = std.ArrayList(SetWrite).empty;
            defer cycle_sets.deinit(allocator);
            var cycle_param_writes = std.ArrayList(SetWrite).empty;
            defer cycle_param_writes.deinit(allocator);

            for (all_joins.items) |join_sid| {
                const j = store.getCFStmtImmediate(join_sid).join;
                const jextra = store.stmtRowOrDefault(j.extra);
                if (!jextra.maybe_uninitialized_params.isEmpty()) continue;
                try body_clone.collectLoopCycleStmts(store, j, allocator, &cycle_stmts);
                if (cycle_stmts.items.len == 0) continue;

                cycle_non_set.clearRetainingCapacity();
                cycle_alias.clearRetainingCapacity();
                cycle_sets.clearRetainingCapacity();

                for (cycle_stmts.items) |csid| {
                    const st = store.getCFStmtImmediate(csid).*;
                    switch (st) {
                        .set_local => |sl| try cycle_sets.append(allocator, .{
                            .sid = csid,
                            .target = sl.target,
                            .value = sl.value,
                            .next = sl.next,
                        }),
                        .assign_ref => |s| {
                            try cycle_non_set.put(allocator, s.target, {});
                            if (s.op.kind == .local and s.extra == .none and
                                isPureScalarLocal(store, layouts, s.target) and
                                !proc_args.contains(s.target) and
                                !set_written.contains(s.target) and
                                (def_count.get(s.target) orelse 0) == 1)
                            {
                                try cycle_alias.put(allocator, s.target, s.op.source);
                            }
                        },
                        .assign_literal => |s| try cycle_non_set.put(allocator, s.target, {}),
                        .init_uninitialized => |s| try cycle_non_set.put(allocator, s.target, {}),
                        .assign_low_level => |s| try cycle_non_set.put(allocator, s.target, {}),
                        .assign_call => |s| try cycle_non_set.put(allocator, s.target, {}),
                        .assign_call_erased => |s| try cycle_non_set.put(allocator, s.target, {}),
                        .assign_packed_erased_fn => |s| try cycle_non_set.put(allocator, s.target, {}),
                        .assign_list => |s| try cycle_non_set.put(allocator, s.target, {}),
                        .assign_struct => |s| try cycle_non_set.put(allocator, s.target, {}),
                        .assign_tag => |s| try cycle_non_set.put(allocator, s.target, {}),
                        .store_struct => |s| try cycle_non_set.put(allocator, s.dest, {}),
                        .store_tag => |s| try cycle_non_set.put(allocator, s.dest, {}),
                        .free => |s| try cycle_non_set.put(allocator, s.value, {}),
                        .switch_initialized_payload => |s| try cycle_non_set.put(allocator, s.payload, {}),
                        .dyn => |s| if (s.target) |t| try cycle_non_set.put(allocator, t, {}),
                        .join,
                        .jump,
                        .switch_stmt,
                        .str_match,
                        .str_match_set,
                        .incref,
                        .decref,
                        .decref_if_initialized,
                        .debug,
                        .arena_enter,
                        .arena_exit,
                        .expect,
                        .expect_err,
                        .ret,
                        .crash,
                        .runtime_error,
                        .comptime_exhaustiveness_failed,
                        => {},
                    }
                }

                const jparams = store.getLocalSpan(j.params);
                for (0..jparams.len) |ji| {
                    const jp = GuardedList.at(jparams, ji);
                    if (!isPureScalarLocal(store, layouts, jp) or cycle_non_set.contains(jp)) continue;
                    cycle_param_writes.clearRetainingCapacity();
                    var all_self = true;
                    for (cycle_sets.items) |w| {
                        if (w.target != jp) continue;
                        try cycle_param_writes.append(allocator, w);
                        var cur = w.value;
                        var hops: usize = 0;
                        while (cur != jp and hops < 8) : (hops += 1) {
                            cur = cycle_alias.get(cur) orelse break;
                        }
                        if (cur != jp) {
                            all_self = false;
                            break;
                        }
                    }
                    if (all_self and cycle_param_writes.items.len > 0) {
                        for (cycle_param_writes.items) |w| {
                            try rewrites.put(allocator, w.sid, w.next);
                        }
                    }
                }
            }
        }
        if (rewrites.count() > 0) {
            total_changes += @intCast(rewrites.count());
            try GvnContext.rewriteAllEdges(store, proc_id, allocator, &rewrites);
            continue;
        }

        // Step 2d: Pure scalar DCE for newly dead scalar producers (including `list_slack_unique` / `list_len` / payload-free tags).
        var reads = try body_clone.countReachableReadsWithAllocator(store, cur_body, allocator);
        defer reads.deinit();
        for (all_stmts.items) |sid| {
            const st = store.getCFStmtImmediate(sid).*;
            switch (st) {
                .assign_literal => |s| {
                    if (isPureScalarLocal(store, layouts, s.target) and !proc_args.contains(s.target) and reads.get(s.target) == 0) {
                        try rewrites.put(allocator, sid, s.next);
                    }
                },
                .assign_tag => |s| {
                    if (s.payload == null and isPureScalarLocal(store, layouts, s.target) and !proc_args.contains(s.target) and reads.get(s.target) == 0) {
                        try rewrites.put(allocator, sid, s.next);
                    }
                },
                .assign_ref => |s| {
                    if (s.op.kind == .local and s.extra == .none and
                        isPureScalarLocal(store, layouts, s.target) and !proc_args.contains(s.target) and reads.get(s.target) == 0)
                    {
                        try rewrites.put(allocator, sid, s.next);
                    }
                },
                .assign_low_level => |s| {
                    if (isDeadEliminableScalarLowLevel(s.op) and
                        !store.stmtRowOrDefault(s.extra).dyn_elem_desc and
                        isPureScalarLocal(store, layouts, s.target) and !proc_args.contains(s.target) and reads.get(s.target) == 0)
                    {
                        try rewrites.put(allocator, sid, s.next);
                    }
                },
                .set_local,
                .init_uninitialized,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_list,
                .assign_struct,
                .store_struct,
                .store_tag,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .join,
                .jump,
                .switch_stmt,
                .switch_initialized_payload,
                .arena_enter,
                .arena_exit,
                .str_match,
                .str_match_set,
                .ret,
                .crash,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .debug,
                .expect,
                .expect_err,
                .dyn,
                => {},
            }
        }
        if (rewrites.count() > 0) {
            total_changes += @intCast(rewrites.count());
            try GvnContext.rewriteAllEdges(store, proc_id, allocator, &rewrites);
            continue;
        }
        break;
    }

    return total_changes;
}

test "pure_gvn_licm deduplicates immutable field reads across incref/decref and disjoint unique store" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();

    const shared_ptr = try store.addLocal(.{ .layout_idx = .opaque_ptr });
    const unique_ptr = try store.addLocal(.{ .layout_idx = .opaque_ptr });
    const f1 = try store.addLocal(.{ .layout_idx = .u64 });
    const f2 = try store.addLocal(.{ .layout_idx = .u64 });
    const sum = try store.addLocal(.{ .layout_idx = .u64 });

    const s_ret = try store.addCFStmt(.{ .ret = .{ .value = sum } }, .test_fixture);
    const s_add = try store.addCFStmt(.{ .assign_low_level = .{
        .target = sum,
        .op = .num_int_add_wrap,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ f1, f2 }),
        .next = s_ret,
    } }, .test_fixture);
    const s_read2 = try store.addCFStmt(.{ .assign_ref = .{
        .target = f2,
        .op = .{ .kind = .field, .source = shared_ptr, .index = 0 },
        .next = s_add,
    } }, .test_fixture);
    const s_dec = try store.addCFStmt(.{ .decref = .{
        .value = shared_ptr,
        .rc = .{ .concrete = .{ .op = .decref, .layout_idx = .opaque_ptr } },
        .next = s_read2,
    } }, .test_fixture);
    const s_store = try store.addCFStmt(.{ .store_struct = .{
        .dest = unique_ptr,
        .struct_layout = .u64,
        .fields = try store.addLocalSpan(&.{f1}),
        .next = s_dec,
    } }, .test_fixture);
    const s_inc = try store.addCFStmt(.{ .incref = .{
        .value = shared_ptr,
        .rc = .{ .concrete = .{ .op = .incref, .layout_idx = .opaque_ptr } },
        .next = s_store,
    } }, .test_fixture);
    const s_read1 = try store.addCFStmt(.{ .assign_ref = .{
        .target = f1,
        .op = .{ .kind = .field, .source = shared_ptr, .index = 0 },
        .next = s_inc,
    } }, .test_fixture);

    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(10),
        .args = try store.addLocalSpan(&.{ shared_ptr, unique_ptr }),
        .body = .some(s_read1),
        .ret_layout = .u64,
    }, .none);

    const stats = try runProc(&store, &layouts, proc, allocator, &.{shared_ptr});
    try std.testing.expectEqual(@as(u32, 1), stats.gvn_hits);
    try std.testing.expectEqual(@as(u32, 1), stats.reads_reused_across_rc);

    // Second field read was rewritten into a local alias of `f1`.
    const rewritten = store.getCFStmtImmediate(s_read2).assign_ref;
    try std.testing.expectEqual(LIR.RefOp.Kind.local, rewritten.op.kind);
    try std.testing.expectEqual(f1, rewritten.op.source);
}

test "pure_gvn_licm folds algebraic identity x + 0 and commutative GVN" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();

    const x = try store.addLocal(.{ .layout_idx = .u64 });
    const y = try store.addLocal(.{ .layout_idx = .u64 });
    const zero = try store.addLocal(.{ .layout_idx = .u64 });
    const x_plus_0 = try store.addLocal(.{ .layout_idx = .u64 });
    const s1 = try store.addLocal(.{ .layout_idx = .u64 });
    const s2 = try store.addLocal(.{ .layout_idx = .u64 });
    const total = try store.addLocal(.{ .layout_idx = .u64 });

    const st_ret = try store.addCFStmt(.{ .ret = .{ .value = total } }, .test_fixture);
    const st_tot = try store.addCFStmt(.{ .assign_low_level = .{
        .target = total,
        .op = .num_int_add_wrap,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ s1, s2 }),
        .next = st_ret,
    } }, .test_fixture);
    const st_s2 = try store.addCFStmt(.{ .assign_low_level = .{
        .target = s2,
        .op = .num_int_add_wrap,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ y, x_plus_0 }),
        .next = st_tot,
    } }, .test_fixture);
    const st_s1 = try store.addCFStmt(.{ .assign_low_level = .{
        .target = s1,
        .op = .num_int_add_wrap,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ x, y }),
        .next = st_s2,
    } }, .test_fixture);
    const st_id = try store.addCFStmt(.{ .assign_low_level = .{
        .target = x_plus_0,
        .op = .num_int_add_wrap,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ x, zero }),
        .next = st_s1,
    } }, .test_fixture);
    const st_zero = try store.addCFStmt(.{ .assign_literal = .{
        .target = zero,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = st_id,
    } }, .test_fixture);

    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(11),
        .args = try store.addLocalSpan(&.{ x, y }),
        .body = .some(st_zero),
        .ret_layout = .u64,
    }, .none);

    const stats = try runProc(&store, &layouts, proc, allocator, &.{});
    try std.testing.expectEqual(@as(u32, 1), stats.algebraic_folds);
    try std.testing.expectEqual(@as(u32, 1), stats.gvn_hits);
    // `s2 = y + (x + 0)` folded to `s1` via algebraic identity + commutative GVN!
    const rewritten_s2 = store.getCFStmtImmediate(st_s2).assign_ref;
    try std.testing.expectEqual(LIR.RefOp.Kind.local, rewritten_s2.op.kind);
    try std.testing.expectEqual(s1, rewritten_s2.op.source);
}

test "pure_gvn_licm folds tag discriminant, switch_stmt, tag_payload and deletes dead tag" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();

    const v = try store.addLocal(.{ .layout_idx = .u64 });
    const tag_local = try store.addLocal(.{ .layout_idx = .u64 });
    const disc_local = try store.addLocal(.{ .layout_idx = .u8 });
    const payload_local = try store.addLocal(.{ .layout_idx = .u64 });
    const zero_local = try store.addLocal(.{ .layout_idx = .u64 });

    const s_ret_ok = try store.addCFStmt(.{ .ret = .{ .value = payload_local } }, .test_fixture);
    const s_extract = try store.addCFStmt(.{ .assign_ref = .{
        .target = payload_local,
        .op = .{ .kind = .tag_payload, .source = tag_local, .variant_index = 1 },
        .next = s_ret_ok,
    } }, .test_fixture);
    const s_ret_err = try store.addCFStmt(.{ .ret = .{ .value = zero_local } }, .test_fixture);
    const s_zero = try store.addCFStmt(.{ .assign_literal = .{
        .target = zero_local,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = s_ret_err,
    } }, .test_fixture);
    const s_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = disc_local,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_extract }}),
        .default_branch = s_zero,
    } }, .test_fixture);
    const s_disc = try store.addCFStmt(.{ .assign_ref = .{
        .target = disc_local,
        .op = .{ .kind = .discriminant, .source = tag_local },
        .next = s_sw,
    } }, .test_fixture);
    const s_tag = try store.addCFStmt(.{ .assign_tag = .{
        .target = tag_local,
        .variant_index = 1,
        .discriminant = 1,
        .payload = v,
        .next = s_disc,
    } }, .test_fixture);

    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(12),
        .args = try store.addLocalSpan(&.{v}),
        .body = .some(s_tag),
        .ret_layout = .u64,
    }, .none);

    const stats = try runProc(&store, &layouts, proc, allocator, &.{});
    try std.testing.expectEqual(@as(u32, 2), stats.sroa_folds);
    try std.testing.expectEqual(@as(u32, 1), stats.switches_folded);
    try std.testing.expect(stats.dead_stmts_eliminated >= 3);
    // Entire box -> discriminant -> switch -> payload -> ret collapsed down to `ret v`!
    try std.testing.expectEqual(s_ret_ok, store.getProcSpec(proc).body.get().?);
    const rewritten_ret = store.getCFStmtImmediate(s_ret_ok).ret;
    try std.testing.expectEqual(v, rewritten_ret.value);
}

test "pure_gvn_licm hoists loop-invariant shared field read out of join loop" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();

    const shared_ptr = try store.addLocal(.{ .layout_idx = .opaque_ptr });
    const unique_ptr = try store.addLocal(.{ .layout_idx = .opaque_ptr });
    const idx = try store.addLocal(.{ .layout_idx = .u64 });
    const limit = try store.addLocal(.{ .layout_idx = .u64 });
    const cond = try store.addLocal(.{ .layout_idx = .bool });
    const fld = try store.addLocal(.{ .layout_idx = .u64 });
    const one = try store.addLocal(.{ .layout_idx = .u64 });
    const next_idx = try store.addLocal(.{ .layout_idx = .u64 });

    const jp: LIR.JoinPointId = @fromBackingInt(1);
    const s_jump = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const s_ret = try store.addCFStmt(.{ .ret = .{ .value = idx } }, .test_fixture);
    const s_set = try store.addCFStmt(.{ .set_local = .{ .target = idx, .value = next_idx, .mode = .replace_existing, .next = s_jump } }, .test_fixture);
    const s_inc = try store.addCFStmt(.{ .assign_low_level = .{
        .target = next_idx,
        .op = .num_int_add_wrap,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ idx, one }),
        .next = s_set,
    } }, .test_fixture);
    const s_one = try store.addCFStmt(.{ .assign_literal = .{
        .target = one,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = s_inc,
    } }, .test_fixture);
    const s_store = try store.addCFStmt(.{ .store_struct = .{
        .dest = unique_ptr,
        .struct_layout = .u64,
        .fields = try store.addLocalSpan(&.{fld}),
        .next = s_one,
    } }, .test_fixture);
    const s_read = try store.addCFStmt(.{ .assign_ref = .{
        .target = fld,
        .op = .{ .kind = .field, .source = shared_ptr, .index = 0 },
        .next = s_store,
    } }, .test_fixture);
    const s_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_read }}),
        .default_branch = s_ret,
    } }, .test_fixture);
    const s_cmp = try store.addCFStmt(.{ .assign_low_level = .{
        .target = cond,
        .op = .num_is_lt,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ idx, limit }),
        .next = s_sw,
    } }, .test_fixture);
    const s_join = try store.addCFStmt(.{ .join = .{
        .id = jp,
        .params = try store.addLocalSpan(&.{idx}),
        .remainder = s_jump,
        .body = s_cmp,
    } }, .test_fixture);
    const s_limit = try store.addCFStmt(.{ .assign_literal = .{
        .target = limit,
        .value = .{ .i64_literal = .{ .value = 10, .layout_idx = .u64 } },
        .next = s_join,
    } }, .test_fixture);
    const s_zero = try store.addCFStmt(.{ .assign_literal = .{
        .target = idx,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = s_limit,
    } }, .test_fixture);

    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(13),
        .args = try store.addLocalSpan(&.{ shared_ptr, unique_ptr }),
        .body = .some(s_zero),
        .ret_layout = .u64,
    }, .none);

    const stats = try runProc(&store, &layouts, proc, allocator, &.{shared_ptr});
    // Both `fld = ref.field shared_ptr 0` and `one = 1` were hoisted before the join!
    try std.testing.expectEqual(@as(u32, 2), stats.licm_hoisted);
    // `s_join` was replaced in-place by the first hoisted preheader statement.
    try std.testing.expect(store.getCFStmtImmediate(s_join).* != .join);
}

test "foldPostArcProvenUnique folds list_owned_unique(unique=1), switch, single-jump join, and dead slack loop param" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();

    const list_in = try store.addLocal(.{ .layout_idx = .opaque_ptr });
    const uniq_init = try store.addLocal(.{ .layout_idx = .bool });
    const slack_init = try store.addLocal(.{ .layout_idx = .u64 });
    const one_lit = try store.addLocal(.{ .layout_idx = .bool });
    const p_uniq = try store.addLocal(.{ .layout_idx = .bool });
    const p_slack = try store.addLocal(.{ .layout_idx = .u64 });
    const p_slack_copy = try store.addLocal(.{ .layout_idx = .u64 });
    const res_param = try store.addLocal(.{ .layout_idx = .u64 });
    const fast_val = try store.addLocal(.{ .layout_idx = .u64 });
    const slow_val = try store.addLocal(.{ .layout_idx = .u64 });

    const jp_loop: LIR.JoinPointId = @fromBackingInt(1);
    const jp_merge: LIR.JoinPointId = @fromBackingInt(2);

    const s_ret = try store.addCFStmt(.{ .ret = .{ .value = res_param } }, .test_fixture);
    const s_set_u_back = try store.addCFStmt(.{ .set_local = .{ .target = p_uniq, .value = one_lit, .mode = .replace_existing, .next = s_ret } }, .test_fixture);
    const s_set_s_back = try store.addCFStmt(.{ .set_local = .{ .target = p_slack, .value = p_slack_copy, .mode = .replace_existing, .next = s_set_u_back } }, .test_fixture);

    const s_jmp_merge_fast = try store.addCFStmt(.{ .jump = .{ .target = jp_merge } }, .test_fixture);
    const s_set_fast = try store.addCFStmt(.{ .set_local = .{ .target = res_param, .value = fast_val, .mode = .replace_existing, .next = s_jmp_merge_fast } }, .test_fixture);
    const s_fast_lit = try store.addCFStmt(.{ .assign_literal = .{ .target = fast_val, .value = .{ .i64_literal = .{ .value = 42, .layout_idx = .u64 } }, .next = s_set_fast } }, .test_fixture);

    const s_jmp_merge_slow = try store.addCFStmt(.{ .jump = .{ .target = jp_merge } }, .test_fixture);
    const s_set_slow = try store.addCFStmt(.{ .set_local = .{ .target = res_param, .value = slow_val, .mode = .replace_existing, .next = s_jmp_merge_slow } }, .test_fixture);
    const s_slow_lit = try store.addCFStmt(.{ .assign_literal = .{ .target = slow_val, .value = .{ .i64_literal = .{ .value = 99, .layout_idx = .u64 } }, .next = s_set_slow } }, .test_fixture);

    const s_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = p_uniq,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_fast_lit }}),
        .default_branch = s_slow_lit,
    } }, .test_fixture);
    const s_merge = try store.addCFStmt(.{ .join = .{
        .id = jp_merge,
        .params = try store.addLocalSpan(&.{res_param}),
        .remainder = s_sw,
        .body = s_set_s_back,
    } }, .test_fixture);
    const s_copy_slack = try store.addCFStmt(.{ .assign_ref = .{
        .target = p_slack_copy,
        .op = .{ .kind = .local, .source = p_slack },
        .next = s_merge,
    } }, .test_fixture);
    const s_jmp_loop = try store.addCFStmt(.{ .jump = .{ .target = jp_loop } }, .test_fixture);
    const s_set_u_init = try store.addCFStmt(.{ .set_local = .{ .target = p_uniq, .value = uniq_init, .mode = .replace_existing, .next = s_jmp_loop } }, .test_fixture);
    const s_set_s_init = try store.addCFStmt(.{ .set_local = .{ .target = p_slack, .value = slack_init, .mode = .replace_existing, .next = s_set_u_init } }, .test_fixture);
    const s_join_loop = try store.addCFStmt(.{ .join = .{
        .id = jp_loop,
        .params = try store.addLocalSpan(&.{ p_uniq, p_slack }),
        .remainder = s_set_s_init,
        .body = s_copy_slack,
    } }, .test_fixture);
    const s_one = try store.addCFStmt(.{ .assign_literal = .{ .target = one_lit, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .bool } }, .next = s_join_loop } }, .test_fixture);
    const s_slack = try store.addCFStmt(.{ .assign_low_level = .{
        .target = slack_init,
        .op = .list_slack_unique,
        .rc_effect = try store.addRcEffect(.none()),
        .extra = try store.addStmtRow(LIR.LowLevelExtra, .{ .unique_args = 1 }),
        .args = try store.addLocalSpan(&.{list_in}),
        .next = s_one,
    } }, .test_fixture);
    const s_uniq = try store.addCFStmt(.{ .assign_low_level = .{
        .target = uniq_init,
        .op = .list_owned_unique,
        .rc_effect = try store.addRcEffect(.none()),
        .extra = try store.addStmtRow(LIR.LowLevelExtra, .{ .unique_args = 1 }),
        .args = try store.addLocalSpan(&.{list_in}),
        .next = s_slack,
    } }, .test_fixture);

    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(14),
        .args = try store.addLocalSpan(&.{list_in}),
        .body = .some(s_uniq),
        .ret_layout = .u64,
    }, .none);

    const changes = try foldPostArcProvenUnique(&store, null, allocator);
    try std.testing.expect(changes >= 4);
    // Entire `list_owned_unique`, `list_slack_unique`, `switch`, `jp_merge`, `jp_loop`, `p_uniq`, `p_slack` collapsed straight to `fast_val = 42; set res_param := fast_val; ret res_param`!
    const root_after = store.getProcSpec(proc).body.get().?;
    try std.testing.expectEqual(s_fast_lit, root_after);
}

test "inlineTinyTailJoinsProc never leaves dangling jumps when nested tail joins chain" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();

    const cond = try store.addLocal(.{ .layout_idx = .u64 });
    const x_var = try store.addLocal(.{ .layout_idx = .u64 });
    const one = try store.addLocal(.{ .layout_idx = .u64 });
    const t1 = try store.addLocal(.{ .layout_idx = .u64 });
    const t2 = try store.addLocal(.{ .layout_idx = .u64 });

    const jp_outer: LIR.JoinPointId = @fromBackingInt(1);
    const jp_mid: LIR.JoinPointId = @fromBackingInt(2);
    const jp_inner: LIR.JoinPointId = @fromBackingInt(3);

    const s_ret = try store.addCFStmt(.{ .ret = .{ .value = x_var } }, .test_fixture);

    // jp_mid body: t2 = x_var + one; set x_var := t2; jump jp_outer
    const s_mid_jmp = try store.addCFStmt(.{ .jump = .{ .target = jp_outer } }, .test_fixture);
    const s_mid_set = try store.addCFStmt(.{ .set_local = .{ .target = x_var, .value = t2, .mode = .replace_existing, .next = s_mid_jmp } }, .test_fixture);
    const s_mid_add = try store.addCFStmt(.{ .assign_low_level = .{
        .target = t2,
        .op = .num_int_add_wrap,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ x_var, one }),
        .next = s_mid_set,
    } }, .test_fixture);

    // jp_inner body: t1 = x_var + one; set x_var := t1; jump jp_mid
    const s_in_jmp = try store.addCFStmt(.{ .jump = .{ .target = jp_mid } }, .test_fixture);
    const s_in_set = try store.addCFStmt(.{ .set_local = .{ .target = x_var, .value = t1, .mode = .replace_existing, .next = s_in_jmp } }, .test_fixture);
    const s_in_add = try store.addCFStmt(.{ .assign_low_level = .{
        .target = t1,
        .op = .num_int_add_wrap,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ x_var, one }),
        .next = s_in_set,
    } }, .test_fixture);

    // 2 jumps to jp_inner and 1 direct jump to jp_mid (total 2 jumps to jp_mid: 1 direct + 1 from jp_inner.body)
    const s_j_in_0 = try store.addCFStmt(.{ .jump = .{ .target = jp_inner } }, .test_fixture);
    const s_j_in_1 = try store.addCFStmt(.{ .jump = .{ .target = jp_inner } }, .test_fixture);
    const s_j_mid_dir = try store.addCFStmt(.{ .jump = .{ .target = jp_mid } }, .test_fixture);
    const s_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try store.addCFSwitchBranches(&.{
            .{ .value = 0, .body = s_j_in_0 },
            .{ .value = 1, .body = s_j_in_1 },
        }),
        .default_branch = s_j_mid_dir,
    } }, .test_fixture);

    const s_join_inner = try store.addCFStmt(.{ .join = .{
        .id = jp_inner,
        .params = try store.addLocalSpan(&.{}),
        .remainder = s_sw,
        .body = s_in_add,
    } }, .test_fixture);
    const s_join_mid = try store.addCFStmt(.{ .join = .{
        .id = jp_mid,
        .params = try store.addLocalSpan(&.{}),
        .remainder = s_join_inner,
        .body = s_mid_add,
    } }, .test_fixture);
    const s_join_outer = try store.addCFStmt(.{ .join = .{
        .id = jp_outer,
        .params = try store.addLocalSpan(&.{}),
        .remainder = s_join_mid,
        .body = s_ret,
    } }, .test_fixture);
    const s_one = try store.addCFStmt(.{ .assign_literal = .{
        .target = one,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = s_join_outer,
    } }, .test_fixture);

    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(15),
        .args = try store.addLocalSpan(&.{ cond, x_var }),
        .frame_locals = try store.addLocalSpan(&.{ cond, x_var, one, t1, t2 }),
        .body = .some(s_one),
        .ret_layout = .u64,
    }, .none);

    const changes = try inlineTinyTailJoinsProc(&store, null, proc, allocator);
    try std.testing.expectEqual(@as(u32, 1), changes);

    // Every reachable `jump` must target a `join` that is still reachable in the proc!
    var defined_jps: collections.DenseMapUnmanaged(LIR.JoinPointId, void) = .{};
    defer defined_jps.deinit(allocator);
    var jumped_jps: std.ArrayList(LIR.JoinPointId) = .empty;
    defer jumped_jps.deinit(allocator);
    var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
    defer seen.deinit(allocator);
    var stk: std.ArrayList(LIR.CFStmtId) = .empty;
    defer stk.deinit(allocator);
    try stk.append(allocator, store.getProcSpec(proc).body.get().?);
    while (stk.pop()) |sid| {
        const gop = try seen.getOrPut(allocator, sid);
        if (gop.found_existing) continue;
        const st = store.getCFStmtImmediate(sid).*;
        if (st == .join) {
            try defined_jps.put(allocator, st.join.id, {});
            try stk.append(allocator, st.join.body);
            try stk.append(allocator, st.join.remainder);
        } else if (st == .jump) {
            try jumped_jps.append(allocator, st.jump.target);
        } else if (st == .switch_stmt) {
            const brs = store.getCFSwitchBranches(st.switch_stmt.branches);
            for (0..brs.len) |i| try stk.append(allocator, GuardedList.at(brs, i).body);
            try stk.append(allocator, st.switch_stmt.default_branch);
        } else if (st == .assign_literal) {
            try stk.append(allocator, st.assign_literal.next);
        } else if (st == .assign_low_level) {
            try stk.append(allocator, st.assign_low_level.next);
        } else if (st == .set_local) {
            try stk.append(allocator, st.set_local.next);
        } else if (st == .ret) {} else {
            return error.UnexpectedStmt;
        }
    }
    for (jumped_jps.items) |jp| {
        try std.testing.expect(defined_jps.contains(jp));
    }
}

test "sinkPureStrBytePastJoinProc sinks str_get_utf8_byte_unsafe past clean join and skips decref" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();

    const s_loc = try store.addLocal(.{ .layout_idx = .str });
    const idx_loc = try store.addLocal(.{ .layout_idx = .u64 });
    const b_loc = try store.addLocal(.{ .layout_idx = .u8 });
    const p_loc = try store.addLocal(.{ .layout_idx = .u64 });
    const jp_cold: LIR.JoinPointId = @fromBackingInt(1);

    const s_ret = try store.addCFStmt(.{ .ret = .{ .value = b_loc } }, .test_fixture);
    const s_jmp = try store.addCFStmt(.{ .jump = .{ .target = jp_cold } }, .test_fixture);
    const s_set = try store.addCFStmt(.{ .set_local = .{ .target = p_loc, .value = idx_loc, .mode = .replace_existing, .next = s_jmp } }, .test_fixture);
    const s_join = try store.addCFStmt(.{ .join = .{
        .id = jp_cold,
        .params = try store.addLocalSpan(&.{p_loc}),
        .remainder = s_set,
        .body = s_ret,
    } }, .test_fixture);
    const s_byte = try store.addCFStmt(.{ .assign_low_level = .{
        .target = b_loc,
        .op = .str_get_utf8_byte_unsafe,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ s_loc, idx_loc }),
        .next = s_join,
    } }, .test_fixture);

    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(16),
        .args = try store.addLocalSpan(&.{ s_loc, idx_loc }),
        .frame_locals = try store.addLocalSpan(&.{ s_loc, idx_loc, b_loc, p_loc }),
        .body = .some(s_byte),
        .ret_layout = .u8,
    }, .none);

    const changes = try sinkPureStrBytePastJoinProc(&store, null, proc, allocator);
    try std.testing.expectEqual(@as(u32, 1), changes);
    // Entry is now `s_join`, and `s_join.body` begins with the sunk `str_get_utf8_byte_unsafe`.
    const root_after = store.getProcSpec(proc).body.get().?;
    try std.testing.expectEqual(s_join, root_after);
    const j_after = store.getCFStmtImmediate(s_join).join;
    const body_st = store.getCFStmtImmediate(j_after.body).*;
    try std.testing.expect(body_st == .assign_low_level and body_st.assign_low_level.op == .str_get_utf8_byte_unsafe);
    try std.testing.expectEqual(s_ret, body_st.assign_low_level.next);
}

test "pure_gvn_licm constant-folds sub and u64_to_u8_wrap for lz_hash shift count" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();

    const seq = try store.addLocal(.{ .layout_idx = .u32 });
    const c32 = try store.addLocal(.{ .layout_idx = .u64 });
    const c15 = try store.addLocal(.{ .layout_idx = .u64 });
    const diff = try store.addLocal(.{ .layout_idx = .u64 });
    const sh = try store.addLocal(.{ .layout_idx = .u8 });
    const shifted = try store.addLocal(.{ .layout_idx = .u32 });

    const s_ret = try store.addCFStmt(.{ .ret = .{ .value = shifted } }, .test_fixture);
    const s_shr = try store.addCFStmt(.{ .assign_low_level = .{
        .target = shifted,
        .op = .num_shift_right_zf_by,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ seq, sh }),
        .next = s_ret,
    } }, .test_fixture);
    const s_wrap = try store.addCFStmt(.{ .assign_low_level = .{
        .target = sh,
        .op = .u64_to_u8_wrap,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{diff}),
        .next = s_shr,
    } }, .test_fixture);
    const s_sub = try store.addCFStmt(.{ .assign_low_level = .{
        .target = diff,
        .op = .num_int_sub_proven_cannot_overflow,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ c32, c15 }),
        .next = s_wrap,
    } }, .test_fixture);
    const s_c15 = try store.addCFStmt(.{ .assign_literal = .{
        .target = c15,
        .value = .{ .i64_literal = .{ .value = 15, .layout_idx = .u64 } },
        .next = s_sub,
    } }, .test_fixture);
    const s_c32 = try store.addCFStmt(.{ .assign_literal = .{
        .target = c32,
        .value = .{ .i64_literal = .{ .value = 32, .layout_idx = .u64 } },
        .next = s_c15,
    } }, .test_fixture);

    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(17),
        .args = try store.addLocalSpan(&.{seq}),
        .frame_locals = try store.addLocalSpan(&.{ seq, c32, c15, diff, sh, shifted }),
        .body = .some(s_c32),
        .ret_layout = .u32,
    }, .none);

    const stats = try runProc(&store, &layouts, proc, allocator, &.{});
    try std.testing.expect(stats.algebraic_folds >= 2);
    const wrap_after = store.getCFStmtImmediate(s_wrap).*;
    try std.testing.expect(wrap_after == .assign_literal);
    try std.testing.expectEqual(@as(i64, 17), wrap_after.assign_literal.value.i64_literal.value);
    try std.testing.expectEqual(layout_mod.Idx.u8, wrap_after.assign_literal.value.i64_literal.layout_idx);
}

test "foldPostArcProvenUnique elides in-cycle self set_local copy but preserves pre-loop capture" {
    const allocator = std.testing.allocator;
    // Positive case: `t = assign_ref(.local, slack)` inside cycle, `set_local(slack, t)` elided.
    {
        var store = LirStore.init(allocator);
        defer store.deinit();

        const n = try store.addLocal(.{ .layout_idx = .u64 });
        const slack_in = try store.addLocal(.{ .layout_idx = .u64 });
        const i = try store.addLocal(.{ .layout_idx = .u64 });
        const slack = try store.addLocal(.{ .layout_idx = .u64 });
        const t = try store.addLocal(.{ .layout_idx = .u64 });
        const c0 = try store.addLocal(.{ .layout_idx = .u64 });
        const c1 = try store.addLocal(.{ .layout_idx = .u64 });
        const cond = try store.addLocal(.{ .layout_idx = .bool });
        const ni = try store.addLocal(.{ .layout_idx = .u64 });
        const jp_loop: LIR.JoinPointId = @fromBackingInt(1);

        const s_exit = try store.addCFStmt(.{ .ret = .{ .value = slack } }, .test_fixture);
        const s_jmp = try store.addCFStmt(.{ .jump = .{ .target = jp_loop } }, .test_fixture);
        const s_ss = try store.addCFStmt(.{ .set_local = .{ .target = slack, .value = t, .mode = .replace_existing, .next = s_jmp } }, .test_fixture);
        const s_si = try store.addCFStmt(.{ .set_local = .{ .target = i, .value = ni, .mode = .replace_existing, .next = s_ss } }, .test_fixture);
        const s_inc = try store.addCFStmt(.{ .assign_low_level = .{
            .target = ni,
            .op = .num_int_add_wrap,
            .rc_effect = try store.addRcEffect(.none()),
            .args = try store.addLocalSpan(&.{ i, c1 }),
            .next = s_si,
        } }, .test_fixture);
        const s_copy = try store.addCFStmt(.{ .assign_ref = .{
            .target = t,
            .op = .{ .kind = .local, .source = slack },
            .next = s_inc,
        } }, .test_fixture);
        const s_sw = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_copy }}),
            .default_branch = s_exit,
            .continuation = null,
        } }, .test_fixture);
        const s_cmp = try store.addCFStmt(.{ .assign_low_level = .{
            .target = cond,
            .op = .num_is_lt,
            .rc_effect = try store.addRcEffect(.none()),
            .args = try store.addLocalSpan(&.{ i, n }),
            .next = s_sw,
        } }, .test_fixture);
        const s_enter = try store.addCFStmt(.{ .jump = .{ .target = jp_loop } }, .test_fixture);
        const s_join = try store.addCFStmt(.{ .join = .{
            .id = jp_loop,
            .params = try store.addLocalSpan(&.{ i, slack }),
            .remainder = s_enter,
            .body = s_cmp,
        } }, .test_fixture);
        const s_init_s = try store.addCFStmt(.{ .set_local = .{ .target = slack, .value = slack_in, .mode = .initialize_join_param, .next = s_join } }, .test_fixture);
        const s_init_i = try store.addCFStmt(.{ .set_local = .{ .target = i, .value = c0, .mode = .initialize_join_param, .next = s_init_s } }, .test_fixture);
        const s_c1 = try store.addCFStmt(.{ .assign_literal = .{ .target = c1, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = s_init_i } }, .test_fixture);
        const s_c0 = try store.addCFStmt(.{ .assign_literal = .{ .target = c0, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = s_c1 } }, .test_fixture);

        _ = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(18),
            .args = try store.addLocalSpan(&.{ n, slack_in }),
            .frame_locals = try store.addLocalSpan(&.{ n, slack_in, i, slack, t, c0, c1, cond, ni }),
            .body = .some(s_c0),
            .ret_layout = .u64,
        }, .none);

        const changes = try foldPostArcProvenUnique(&store, null, allocator);
        try std.testing.expect(changes >= 2);
        // `s_si` now jumps straight to `s_jmp` (bypassing `s_ss`), and `s_copy` is dead-eliminated.
        try std.testing.expectEqual(s_jmp, store.getCFStmtImmediate(s_si).set_local.next);
        try std.testing.expectEqual(s_inc, GuardedList.at(store.getCFSwitchBranches(store.getCFStmtImmediate(s_sw).switch_stmt.branches), 0).body);
    }

    // Negative case (Z3 #45): `t = assign_ref(.local, slack)` defined BEFORE loop entry; MUST keep `set_local(slack, t)`.
    {
        var store = LirStore.init(allocator);
        defer store.deinit();

        const a = try store.addLocal(.{ .layout_idx = .u64 });
        const b = try store.addLocal(.{ .layout_idx = .u64 });
        const i = try store.addLocal(.{ .layout_idx = .u64 });
        const slack = try store.addLocal(.{ .layout_idx = .u64 });
        const t = try store.addLocal(.{ .layout_idx = .u64 });
        const c0 = try store.addLocal(.{ .layout_idx = .u64 });
        const c1 = try store.addLocal(.{ .layout_idx = .u64 });
        const cond = try store.addLocal(.{ .layout_idx = .bool });
        const ni = try store.addLocal(.{ .layout_idx = .u64 });
        const jp_loop: LIR.JoinPointId = @fromBackingInt(1);

        const s_exit = try store.addCFStmt(.{ .ret = .{ .value = slack } }, .test_fixture);
        const s_jmp = try store.addCFStmt(.{ .jump = .{ .target = jp_loop } }, .test_fixture);
        const s_ss = try store.addCFStmt(.{ .set_local = .{ .target = slack, .value = t, .mode = .replace_existing, .next = s_jmp } }, .test_fixture);
        const s_si = try store.addCFStmt(.{ .set_local = .{ .target = i, .value = ni, .mode = .replace_existing, .next = s_ss } }, .test_fixture);
        const s_inc = try store.addCFStmt(.{ .assign_low_level = .{
            .target = ni,
            .op = .num_int_add_wrap,
            .rc_effect = try store.addRcEffect(.none()),
            .args = try store.addLocalSpan(&.{ i, c1 }),
            .next = s_si,
        } }, .test_fixture);
        const s_sw = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_inc }}),
            .default_branch = s_exit,
            .continuation = null,
        } }, .test_fixture);
        const s_cmp = try store.addCFStmt(.{ .assign_low_level = .{
            .target = cond,
            .op = .num_is_lt,
            .rc_effect = try store.addRcEffect(.none()),
            .args = try store.addLocalSpan(&.{ i, c1 }),
            .next = s_sw,
        } }, .test_fixture);
        const s_enter = try store.addCFStmt(.{ .jump = .{ .target = jp_loop } }, .test_fixture);
        const s_join = try store.addCFStmt(.{ .join = .{
            .id = jp_loop,
            .params = try store.addLocalSpan(&.{ i, slack }),
            .remainder = s_enter,
            .body = s_cmp,
        } }, .test_fixture);
        const s_init_i = try store.addCFStmt(.{ .set_local = .{ .target = i, .value = c0, .mode = .initialize_join_param, .next = s_join } }, .test_fixture);
        const s_set_b = try store.addCFStmt(.{ .set_local = .{ .target = slack, .value = b, .mode = .replace_existing, .next = s_init_i } }, .test_fixture);
        const s_copy = try store.addCFStmt(.{ .assign_ref = .{ .target = t, .op = .{ .kind = .local, .source = slack }, .next = s_set_b } }, .test_fixture);
        const s_set_a = try store.addCFStmt(.{ .set_local = .{ .target = slack, .value = a, .mode = .initialize_join_param, .next = s_copy } }, .test_fixture);
        const s_c1 = try store.addCFStmt(.{ .assign_literal = .{ .target = c1, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = s_set_a } }, .test_fixture);
        const s_c0 = try store.addCFStmt(.{ .assign_literal = .{ .target = c0, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = s_c1 } }, .test_fixture);

        _ = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(19),
            .args = try store.addLocalSpan(&.{ a, b }),
            .frame_locals = try store.addLocalSpan(&.{ a, b, i, slack, t, c0, c1, cond, ni }),
            .body = .some(s_c0),
            .ret_layout = .u64,
        }, .none);

        _ = try foldPostArcProvenUnique(&store, null, allocator);
        // `s_si` MUST still flow into `s_ss` (`set_local(slack, t)`).
        try std.testing.expectEqual(s_ss, store.getCFStmtImmediate(s_si).set_local.next);
    }
}

test "PureGvnLicm post-LICM GVN deduplicates identical list_len hoisted from disjoint switch arms" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();

    const list_param = try store.addLocal(.{ .layout_idx = .u64 });
    const op_param = try store.addLocal(.{ .layout_idx = .u64 });
    const len_a = try store.addLocal(.{ .layout_idx = .u64 });
    const len_b = try store.addLocal(.{ .layout_idx = .u64 });
    const acc = try store.addLocal(.{ .layout_idx = .u64 });
    const acc_a = try store.addLocal(.{ .layout_idx = .u64 });
    const acc_b = try store.addLocal(.{ .layout_idx = .u64 });
    const c0 = try store.addLocal(.{ .layout_idx = .u64 });
    const jp_loop: LIR.JoinPointId = @fromBackingInt(1);

    const s_ret = try store.addCFStmt(.{ .ret = .{ .value = acc } }, .test_fixture);
    const s_jmp_a = try store.addCFStmt(.{ .jump = .{ .target = jp_loop } }, .test_fixture);
    const s_set_a = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = acc_a, .mode = .replace_existing, .next = s_jmp_a } }, .test_fixture);
    const s_add_a = try store.addCFStmt(.{ .assign_low_level = .{
        .target = acc_a,
        .op = .num_int_add_wrap,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ acc, len_a }),
        .next = s_set_a,
    } }, .test_fixture);
    const s_len_a = try store.addCFStmt(.{ .assign_low_level = .{
        .target = len_a,
        .op = .list_len,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{list_param}),
        .next = s_add_a,
    } }, .test_fixture);

    const s_jmp_b = try store.addCFStmt(.{ .jump = .{ .target = jp_loop } }, .test_fixture);
    const s_set_b = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = acc_b, .mode = .replace_existing, .next = s_jmp_b } }, .test_fixture);
    const s_add_b = try store.addCFStmt(.{ .assign_low_level = .{
        .target = acc_b,
        .op = .num_int_add_wrap,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ acc, len_b }),
        .next = s_set_b,
    } }, .test_fixture);
    const s_len_b = try store.addCFStmt(.{ .assign_low_level = .{
        .target = len_b,
        .op = .list_len,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{list_param}),
        .next = s_add_b,
    } }, .test_fixture);

    const s_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = op_param,
        .branches = try store.addCFSwitchBranches(&.{
            .{ .value = 0, .body = s_len_a },
            .{ .value = 1, .body = s_len_b },
        }),
        .default_branch = s_ret,
        .continuation = null,
    } }, .test_fixture);
    const s_enter = try store.addCFStmt(.{ .jump = .{ .target = jp_loop } }, .test_fixture);
    const s_join = try store.addCFStmt(.{ .join = .{
        .id = jp_loop,
        .params = try store.addLocalSpan(&.{acc}),
        .remainder = s_enter,
        .body = s_sw,
    } }, .test_fixture);
    const s_init_acc = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = c0, .mode = .initialize_join_param, .next = s_join } }, .test_fixture);
    const s_c0 = try store.addCFStmt(.{ .assign_literal = .{ .target = c0, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = s_init_acc } }, .test_fixture);

    const proc_id = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(20),
        .args = try store.addLocalSpan(&.{ list_param, op_param }),
        .frame_locals = try store.addLocalSpan(&.{ list_param, op_param, len_a, len_b, acc, acc_a, acc_b, c0 }),
        .body = .some(s_c0),
        .ret_layout = .u64,
    }, .none);

    const stats = try runProc(&store, &layouts, proc_id, allocator, &.{list_param});
    try std.testing.expect(stats.licm_hoisted >= 2);
    try std.testing.expect(stats.gvn_hits >= 1);

    // Count remaining `list_len` statements reachable from proc body: must be collapsed to 1!
    var seen = collections.DenseMapUnmanaged(LIR.CFStmtId, void){};
    defer seen.deinit(allocator);
    var work: std.ArrayList(LIR.CFStmtId) = .empty;
    defer work.deinit(allocator);
    try work.append(allocator, store.getProcSpec(proc_id).body.get().?);
    var list_len_count: usize = 0;
    while (work.pop()) |sid| {
        if ((try seen.getOrPut(allocator, sid)).found_existing) continue;
        switch (store.getCFStmtImmediate(sid).*) {
            .assign_low_level => |ll| {
                if (ll.op == .list_len) list_len_count += 1;
                try work.append(allocator, ll.next);
            },
            .assign_literal => |s| try work.append(allocator, s.next),
            .assign_ref => |s| try work.append(allocator, s.next),
            .set_local => |s| try work.append(allocator, s.next),
            .join => |j| {
                try work.append(allocator, j.remainder);
                try work.append(allocator, j.body);
            },
            .switch_stmt => |sw| {
                const brs = store.getCFSwitchBranches(sw.branches);
                for (0..brs.len) |bi| try work.append(allocator, GuardedList.at(brs, bi).body);
                try work.append(allocator, sw.default_branch);
            },
            .jump,
            .ret,
            .crash,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .expect_err,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .init_uninitialized,
            .store_struct,
            .store_tag,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .arena_enter,
            .arena_exit,
            .debug,
            .expect,
            .dyn,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            => {},
        }
    }
    try std.testing.expectEqual(@as(usize, 1), list_len_count);
}

test "PureGvnLicm preserves dominating checked ops across acyclic join (Z3 #164)" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();

    const base_arg = try store.addLocal(.{ .layout_idx = .u64 });
    const e_arg = try store.addLocal(.{ .layout_idx = .u64 });
    const flag_arg = try store.addLocal(.{ .layout_idx = .bool });
    const idx0 = try store.addLocal(.{ .layout_idx = .u64 });
    const idx1 = try store.addLocal(.{ .layout_idx = .u64 });
    const j_res = try store.addLocal(.{ .layout_idx = .u64 });
    const c1 = try store.addLocal(.{ .layout_idx = .u64 });
    const c2 = try store.addLocal(.{ .layout_idx = .u64 });
    const out = try store.addLocal(.{ .layout_idx = .u64 });
    const jp: LIR.JoinPointId = @fromBackingInt(1);

    const s_ret = try store.addCFStmt(.{ .ret = .{ .value = out } }, .test_fixture);
    const s_out = try store.addCFStmt(.{ .assign_low_level = .{
        .target = out,
        .op = .num_int_add_wrap,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ j_res, idx1 }),
        .next = s_ret,
    } }, .test_fixture);
    // Recomputes `base_arg + e_arg` (checked) inside the acyclic join body: must GVN-hit `idx0`!
    const s_idx1 = try store.addCFStmt(.{ .assign_low_level = .{
        .target = idx1,
        .op = .num_int_add_crash_on_overflow,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ base_arg, e_arg }),
        .next = s_out,
    } }, .test_fixture);

    const s_jmp1 = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const s_set1 = try store.addCFStmt(.{ .set_local = .{ .target = j_res, .value = c1, .mode = .initialize_join_param, .next = s_jmp1 } }, .test_fixture);
    const s_c1 = try store.addCFStmt(.{ .assign_literal = .{ .target = c1, .value = .{ .i64_literal = .{ .value = 10, .layout_idx = .u64 } }, .next = s_set1 } }, .test_fixture);

    const s_jmp2 = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const s_set2 = try store.addCFStmt(.{ .set_local = .{ .target = j_res, .value = c2, .mode = .initialize_join_param, .next = s_jmp2 } }, .test_fixture);
    const s_c2 = try store.addCFStmt(.{ .assign_literal = .{ .target = c2, .value = .{ .i64_literal = .{ .value = 20, .layout_idx = .u64 } }, .next = s_set2 } }, .test_fixture);

    const s_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = flag_arg,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_c1 }}),
        .default_branch = s_c2,
        .continuation = null,
    } }, .test_fixture);
    const s_join = try store.addCFStmt(.{ .join = .{
        .id = jp,
        .params = try store.addLocalSpan(&.{j_res}),
        .remainder = s_sw,
        .body = s_idx1,
    } }, .test_fixture);
    const s_idx0 = try store.addCFStmt(.{ .assign_low_level = .{
        .target = idx0,
        .op = .num_int_add_crash_on_overflow,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ base_arg, e_arg }),
        .next = s_join,
    } }, .test_fixture);

    const proc_id = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(21),
        .args = try store.addLocalSpan(&.{ base_arg, e_arg, flag_arg }),
        .frame_locals = try store.addLocalSpan(&.{ base_arg, e_arg, flag_arg, idx0, idx1, j_res, c1, c2, out }),
        .body = .some(s_idx0),
        .ret_layout = .u64,
    }, .none);

    const stats = try runProc(&store, &layouts, proc_id, allocator, &.{});
    try std.testing.expect(stats.gvn_hits >= 1);
    const body_stmt = store.getCFStmtImmediate(s_idx1).*;
    try std.testing.expect(body_stmt == .assign_ref);
    try std.testing.expectEqual(idx0, body_stmt.assign_ref.op.source);
}

test "PureGvnLicm deduplicates and LICM-hoists dec_literal out of loops (Z3 #168)" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();

    const cond_arg = try store.addLocal(.{ .layout_idx = .bool });
    const d1 = try store.addLocal(.{ .layout_idx = .dec });
    const d2 = try store.addLocal(.{ .layout_idx = .dec });
    const acc = try store.addLocal(.{ .layout_idx = .dec });
    const sum = try store.addLocal(.{ .layout_idx = .dec });
    const init_d = try store.addLocal(.{ .layout_idx = .dec });
    const jp: LIR.JoinPointId = @fromBackingInt(1);

    const s_ret = try store.addCFStmt(.{ .ret = .{ .value = acc } }, .test_fixture);
    const s_back = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const s_set = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = sum, .mode = .replace_existing, .next = s_back } }, .test_fixture);
    const s_add = try store.addCFStmt(.{ .assign_low_level = .{
        .target = sum,
        .op = .num_int_add_wrap,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ d1, d2 }),
        .next = s_set,
    } }, .test_fixture);
    const s_d2 = try store.addCFStmt(.{ .assign_literal = .{
        .target = d2,
        .value = .{ .dec_literal = 50_000_000_000_000_000_000_000 },
        .next = s_add,
    } }, .test_fixture);
    const s_d1 = try store.addCFStmt(.{ .assign_literal = .{
        .target = d1,
        .value = .{ .dec_literal = 50_000_000_000_000_000_000_000 },
        .next = s_d2,
    } }, .test_fixture);
    const s_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond_arg,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_d1 }}),
        .default_branch = s_ret,
        .continuation = null,
    } }, .test_fixture);
    const s_enter = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const s_join = try store.addCFStmt(.{ .join = .{
        .id = jp,
        .params = try store.addLocalSpan(&.{acc}),
        .remainder = s_enter,
        .body = s_sw,
    } }, .test_fixture);
    const s_init_acc = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = init_d, .mode = .initialize_join_param, .next = s_join } }, .test_fixture);
    const s_init = try store.addCFStmt(.{ .assign_literal = .{
        .target = init_d,
        .value = .{ .dec_literal = 0 },
        .next = s_init_acc,
    } }, .test_fixture);

    const proc_id = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(22),
        .args = try store.addLocalSpan(&.{cond_arg}),
        .frame_locals = try store.addLocalSpan(&.{ cond_arg, d1, d2, acc, sum, init_d }),
        .body = .some(s_init),
        .ret_layout = .dec,
    }, .none);

    const stats = try runProc(&store, &layouts, proc_id, allocator, &.{});
    try std.testing.expect(stats.gvn_hits >= 1);
    try std.testing.expect(stats.licm_hoisted >= 1);
}

test "PureGvnLicm does not hoist multi-variant tag_payload_struct through local alias out of switch" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();

    // Two-variant tag union like Try(U64, Str): variant 0 = Str, variant 1 = U64.
    const try_layout = try layouts.putTagUnion(&.{ .str, .u64 });

    const try_arg = try store.addLocal(.{ .layout_idx = try_layout });
    const try_alias = try store.addLocal(.{ .layout_idx = try_layout });
    const disc = try store.addLocal(.{ .layout_idx = .u32 });
    const err_str = try store.addLocal(.{ .layout_idx = .str });
    const str_len = try store.addLocal(.{ .layout_idx = .u64 });
    const i_param = try store.addLocal(.{ .layout_idx = .u64 });
    const acc_param = try store.addLocal(.{ .layout_idx = .u64 });
    const zero = try store.addLocal(.{ .layout_idx = .u64 });
    const one = try store.addLocal(.{ .layout_idx = .u64 });
    const limit = try store.addLocal(.{ .layout_idx = .u64 });
    const cmp = try store.addLocal(.{ .layout_idx = .bool });
    const next_i = try store.addLocal(.{ .layout_idx = .u64 });
    const next_acc_err = try store.addLocal(.{ .layout_idx = .u64 });
    const next_acc_ok = try store.addLocal(.{ .layout_idx = .u64 });
    const jp: LIR.JoinPointId = @fromBackingInt(1);

    // Loop exit
    const s_ret = try store.addCFStmt(.{ .ret = .{ .value = acc_param } }, .test_fixture);

    // Case 0 (Err Str): extract variant-0 payload through alias, add its len, loop back
    const s_back_err = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const s_set_acc_err = try store.addCFStmt(.{ .set_local = .{ .target = acc_param, .value = next_acc_err, .mode = .replace_existing, .next = s_back_err } }, .test_fixture);
    const s_set_i_err = try store.addCFStmt(.{ .set_local = .{ .target = i_param, .value = next_i, .mode = .replace_existing, .next = s_set_acc_err } }, .test_fixture);
    const s_add_err = try store.addCFStmt(.{ .assign_low_level = .{ .target = next_acc_err, .op = .num_int_add_wrap, .args = try store.addLocalSpan(&.{ acc_param, str_len }), .rc_effect = .none, .next = s_set_i_err } }, .test_fixture);
    const s_str_len = try store.addCFStmt(.{ .assign_low_level = .{ .target = str_len, .op = .str_count_utf8_bytes, .args = try store.addLocalSpan(&.{err_str}), .rc_effect = .none, .next = s_add_err } }, .test_fixture);
    const s_payload = try store.addCFStmt(.{ .assign_ref = .{
        .target = err_str,
        .op = .{ .kind = .tag_payload_struct, .source = try_alias, .variant_index = 0, .tag_discriminant = 0 },
        .next = s_str_len,
    } }, .test_fixture);

    // Default (Ok U64): do NOT touch variant-0 payload
    const s_back_ok = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const s_set_acc_ok = try store.addCFStmt(.{ .set_local = .{ .target = acc_param, .value = next_acc_ok, .mode = .replace_existing, .next = s_back_ok } }, .test_fixture);
    const s_set_i_ok = try store.addCFStmt(.{ .set_local = .{ .target = i_param, .value = next_i, .mode = .replace_existing, .next = s_set_acc_ok } }, .test_fixture);
    const s_add_ok = try store.addCFStmt(.{ .assign_low_level = .{ .target = next_acc_ok, .op = .num_int_add_wrap, .args = try store.addLocalSpan(&.{ acc_param, one }), .rc_effect = .none, .next = s_set_i_ok } }, .test_fixture);

    const s_sw_tag = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = disc,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = s_payload }}),
        .default_branch = s_add_ok,
        .continuation = null,
    } }, .test_fixture);
    const s_disc = try store.addCFStmt(.{ .assign_ref = .{
        .target = disc,
        .op = .{ .kind = .discriminant, .source = try_alias },
        .next = s_sw_tag,
    } }, .test_fixture);
    const s_alias = try store.addCFStmt(.{ .assign_ref = .{
        .target = try_alias,
        .op = .{ .kind = .local, .source = try_arg },
        .next = s_disc,
    } }, .test_fixture);
    const s_inc_i = try store.addCFStmt(.{ .assign_low_level = .{
        .target = next_i,
        .op = .num_int_add_wrap,
        .args = try store.addLocalSpan(&.{ i_param, one }),
        .rc_effect = .none,
        .next = s_alias,
    } }, .test_fixture);
    const s_one = try store.addCFStmt(.{ .assign_literal = .{
        .target = one,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = s_inc_i,
    } }, .test_fixture);
    const s_sw_loop = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cmp,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_one }}),
        .default_branch = s_ret,
        .continuation = null,
    } }, .test_fixture);
    const s_cmp = try store.addCFStmt(.{ .assign_low_level = .{
        .target = cmp,
        .op = .num_is_lt,
        .args = try store.addLocalSpan(&.{ i_param, limit }),
        .rc_effect = .none,
        .next = s_sw_loop,
    } }, .test_fixture);

    const s_enter = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const s_init_acc = try store.addCFStmt(.{ .set_local = .{ .target = acc_param, .value = zero, .mode = .initialize_join_param, .next = s_enter } }, .test_fixture);
    const s_init_i = try store.addCFStmt(.{ .set_local = .{ .target = i_param, .value = zero, .mode = .initialize_join_param, .next = s_init_acc } }, .test_fixture);
    const s_join = try store.addCFStmt(.{ .join = .{
        .id = jp,
        .params = try store.addLocalSpan(&.{ i_param, acc_param }),
        .body = s_cmp,
        .remainder = s_init_i,
    } }, .test_fixture);
    const s_zero = try store.addCFStmt(.{ .assign_literal = .{
        .target = zero,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = s_join,
    } }, .test_fixture);

    const proc_id = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(9991),
        .args = try store.addLocalSpan(&.{ try_arg, limit }),
        .frame_locals = try store.addLocalSpan(&.{ try_arg, try_alias, disc, err_str, str_len, i_param, acc_param, zero, one, limit, cmp, next_i, next_acc_err, next_acc_ok }),
        .body = .some(s_zero),
        .ret_layout = .u64,
    }, .none);

    _ = try runProc(&store, &layouts, proc_id, allocator, &.{try_arg});

    // Walk preheader from `s_zero` until the `.join` statement:
    // `disc = ref.discriminant try_arg` and `one = 1` may be hoisted,
    // but `err_str = ref.tag_payload_struct try_arg v0` and `str_len` MUST NOT
    // appear before the loop join!
    var cur = store.getProcSpec(proc_id).body.get().?;
    var saw_disc_hoisted = false;
    var saw_join = false;
    for (0..32) |_| {
        const stmt = store.getCFStmtImmediate(cur).*;
        if (stmt == .join) {
            saw_join = true;
            break;
        } else if (stmt == .assign_ref) {
            const ar = stmt.assign_ref;
            try std.testing.expect(ar.op.kind != .tag_payload_struct);
            if (ar.op.kind == .discriminant) saw_disc_hoisted = true;
            cur = ar.next;
        } else if (stmt == .assign_literal) {
            cur = stmt.assign_literal.next;
        } else if (stmt == .assign_low_level) {
            const ll = stmt.assign_low_level;
            try std.testing.expect(ll.op != .str_count_utf8_bytes);
            cur = ll.next;
        } else {
            break;
        }
    }
    try std.testing.expect(saw_join);
    try std.testing.expect(saw_disc_hoisted);
}

test "PureGvnLicm hoists single-variant tag_payload_struct out of join loop" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();

    // Single-variant nominal wrapper `[Wrap(U64)]`: always variant 0, safe to hoist.
    const single_tu = try layouts.putTagUnion(&.{.u64});

    const tu_arg = try store.addLocal(.{ .layout_idx = single_tu });
    const payload = try store.addLocal(.{ .layout_idx = .u64 });
    const i_param = try store.addLocal(.{ .layout_idx = .u64 });
    const acc_param = try store.addLocal(.{ .layout_idx = .u64 });
    const zero = try store.addLocal(.{ .layout_idx = .u64 });
    const one = try store.addLocal(.{ .layout_idx = .u64 });
    const limit = try store.addLocal(.{ .layout_idx = .u64 });
    const cmp = try store.addLocal(.{ .layout_idx = .bool });
    const next_i = try store.addLocal(.{ .layout_idx = .u64 });
    const next_acc = try store.addLocal(.{ .layout_idx = .u64 });
    const jp: LIR.JoinPointId = @fromBackingInt(1);

    const s_ret = try store.addCFStmt(.{ .ret = .{ .value = acc_param } }, .test_fixture);
    const s_back = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const s_set_acc = try store.addCFStmt(.{ .set_local = .{ .target = acc_param, .value = next_acc, .mode = .replace_existing, .next = s_back } }, .test_fixture);
    const s_set_i = try store.addCFStmt(.{ .set_local = .{ .target = i_param, .value = next_i, .mode = .replace_existing, .next = s_set_acc } }, .test_fixture);
    const s_add = try store.addCFStmt(.{ .assign_low_level = .{ .target = next_acc, .op = .num_int_add_wrap, .args = try store.addLocalSpan(&.{ acc_param, payload }), .rc_effect = .none, .next = s_set_i } }, .test_fixture);
    const s_payload = try store.addCFStmt(.{ .assign_ref = .{
        .target = payload,
        .op = .{ .kind = .tag_payload_struct, .source = tu_arg, .variant_index = 0, .tag_discriminant = 0 },
        .next = s_add,
    } }, .test_fixture);
    const s_inc_i = try store.addCFStmt(.{ .assign_low_level = .{ .target = next_i, .op = .num_int_add_wrap, .args = try store.addLocalSpan(&.{ i_param, one }), .rc_effect = .none, .next = s_payload } }, .test_fixture);
    const s_one = try store.addCFStmt(.{ .assign_literal = .{ .target = one, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = s_inc_i } }, .test_fixture);
    const s_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cmp,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_one }}),
        .default_branch = s_ret,
        .continuation = null,
    } }, .test_fixture);
    const s_cmp = try store.addCFStmt(.{ .assign_low_level = .{ .target = cmp, .op = .num_is_lt, .args = try store.addLocalSpan(&.{ i_param, limit }), .rc_effect = .none, .next = s_sw } }, .test_fixture);

    const s_enter = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const s_init_acc = try store.addCFStmt(.{ .set_local = .{ .target = acc_param, .value = zero, .mode = .initialize_join_param, .next = s_enter } }, .test_fixture);
    const s_init_i = try store.addCFStmt(.{ .set_local = .{ .target = i_param, .value = zero, .mode = .initialize_join_param, .next = s_init_acc } }, .test_fixture);
    const s_join = try store.addCFStmt(.{ .join = .{
        .id = jp,
        .params = try store.addLocalSpan(&.{ i_param, acc_param }),
        .body = s_cmp,
        .remainder = s_init_i,
    } }, .test_fixture);
    const s_zero = try store.addCFStmt(.{ .assign_literal = .{ .target = zero, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = s_join } }, .test_fixture);

    const proc_id = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(9992),
        .args = try store.addLocalSpan(&.{ tu_arg, limit }),
        .frame_locals = try store.addLocalSpan(&.{ tu_arg, payload, i_param, acc_param, zero, one, limit, cmp, next_i, next_acc }),
        .body = .some(s_zero),
        .ret_layout = .u64,
    }, .none);

    _ = try runProc(&store, &layouts, proc_id, allocator, &.{tu_arg});

    var cur = store.getProcSpec(proc_id).body.get().?;
    var saw_payload_hoisted = false;
    var saw_join = false;
    for (0..32) |_| {
        const stmt = store.getCFStmtImmediate(cur).*;
        if (stmt == .join) {
            saw_join = true;
            break;
        } else if (stmt == .assign_ref) {
            const ar = stmt.assign_ref;
            if (ar.op.kind == .tag_payload_struct and ar.target == payload) saw_payload_hoisted = true;
            cur = ar.next;
        } else if (stmt == .assign_literal) {
            cur = stmt.assign_literal.next;
        } else {
            break;
        }
    }
    try std.testing.expect(saw_join);
    try std.testing.expect(saw_payload_hoisted);
}

test "foldPostArcProvenUnique propagates payload-free assign_tag through loop join and folds eq/switch" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();

    // Models the dijkstra_512 pattern: a uniqueness flag join param initialized
    // from `assign_tag` (`Bool.True` = 1), updated on loop backedge from `assign_tag`
    // (`Bool.True` = 1), tested by `num_is_eq(flag, 1)` + `switch_stmt`.
    const n_arg = try store.addLocal(.{ .layout_idx = .u64 });
    const flag_param = try store.addLocal(.{ .layout_idx = .bool });
    const t_init = try store.addLocal(.{ .layout_idx = .bool });
    const t_back = try store.addLocal(.{ .layout_idx = .bool });
    const one_b = try store.addLocal(.{ .layout_idx = .bool });
    const eq_res = try store.addLocal(.{ .layout_idx = .bool });
    const res_ok = try store.addLocal(.{ .layout_idx = .u64 });
    const res_dead = try store.addLocal(.{ .layout_idx = .u64 });
    const jp: LIR.JoinPointId = @fromBackingInt(1);

    const s_ret_ok = try store.addCFStmt(.{ .ret = .{ .value = res_ok } }, .test_fixture);
    const s_lit_ok = try store.addCFStmt(.{ .assign_literal = .{
        .target = res_ok,
        .value = .{ .i64_literal = .{ .value = 42, .layout_idx = .u64 } },
        .next = s_ret_ok,
    } }, .test_fixture);
    const s_ret_dead = try store.addCFStmt(.{ .ret = .{ .value = res_dead } }, .test_fixture);
    const s_lit_dead = try store.addCFStmt(.{ .assign_literal = .{
        .target = res_dead,
        .value = .{ .i64_literal = .{ .value = 99, .layout_idx = .u64 } },
        .next = s_ret_dead,
    } }, .test_fixture);

    const s_back = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const s_set_back = try store.addCFStmt(.{ .set_local = .{
        .target = flag_param,
        .value = t_back,
        .mode = .replace_existing,
        .next = s_back,
    } }, .test_fixture);
    const s_tag_back = try store.addCFStmt(.{ .assign_tag = .{
        .target = t_back,
        .variant_index = 1,
        .discriminant = 1,
        .payload = null,
        .next = s_set_back,
    } }, .test_fixture);
    const s_n_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = n_arg,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = s_lit_ok }}),
        .default_branch = s_tag_back,
        .continuation = null,
    } }, .test_fixture);

    const s_flag_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = eq_res,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_n_sw }}),
        .default_branch = s_lit_dead,
        .continuation = null,
    } }, .test_fixture);
    const s_eq = try store.addCFStmt(.{ .assign_low_level = .{
        .target = eq_res,
        .op = .num_is_eq,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ flag_param, one_b }),
        .next = s_flag_sw,
    } }, .test_fixture);
    const s_one = try store.addCFStmt(.{ .assign_literal = .{
        .target = one_b,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .bool } },
        .next = s_eq,
    } }, .test_fixture);

    const s_enter = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const s_join = try store.addCFStmt(.{ .join = .{
        .id = jp,
        .params = try store.addLocalSpan(&.{flag_param}),
        .remainder = s_enter,
        .body = s_one,
    } }, .test_fixture);
    const s_set_init = try store.addCFStmt(.{ .set_local = .{
        .target = flag_param,
        .value = t_init,
        .mode = .initialize_join_param,
        .next = s_join,
    } }, .test_fixture);
    const s_tag_init = try store.addCFStmt(.{ .assign_tag = .{
        .target = t_init,
        .variant_index = 1,
        .discriminant = 1,
        .payload = null,
        .next = s_set_init,
    } }, .test_fixture);

    const proc_id = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(23),
        .args = try store.addLocalSpan(&.{n_arg}),
        .frame_locals = try store.addLocalSpan(&.{ n_arg, flag_param, t_init, t_back, one_b, eq_res, res_ok, res_dead }),
        .body = .some(s_tag_init),
        .ret_layout = .u64,
    }, .none);

    const rw = try foldPostArcProvenUnique(&store, null, allocator);
    try std.testing.expect(rw >= 2);
    // The dead `res_dead` branch must be unreachable after folding `eq_res` and `s_flag_sw`.
    var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
    defer seen.deinit(allocator);
    var stack: std.ArrayList(LIR.CFStmtId) = .empty;
    defer stack.deinit(allocator);
    try stack.append(allocator, store.getProcSpec(proc_id).body.get().?);
    while (stack.pop()) |sid| {
        if ((try seen.getOrPut(allocator, sid)).found_existing) continue;
        try std.testing.expect(sid != s_lit_dead);
        try std.testing.expect(sid != s_flag_sw);
        try body_clone.appendSuccessors(&store, &stack, sid, allocator);
    }
}

test "foldPostArcProvenUnique SCCP proves uniqueness flag constant despite bot write in unreachable else arm (Z3 #185)" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();

    // Models dijkstra_512 sift_down: entry sets flag = True (1). Inside loop:
    //   switch flag {
    //     1 => if n == 0 return 42 else { flag = 1; jump loop }
    //     default => { flag = unknown_arg; jump loop }   <-- unreachable .bot write!
    //   }
    const n_arg = try store.addLocal(.{ .layout_idx = .u64 });
    const unknown_arg = try store.addLocal(.{ .layout_idx = .bool });
    const flag_param = try store.addLocal(.{ .layout_idx = .bool });
    const t_init = try store.addLocal(.{ .layout_idx = .bool });
    const t_back = try store.addLocal(.{ .layout_idx = .bool });
    const res_ok = try store.addLocal(.{ .layout_idx = .u64 });
    const jp: LIR.JoinPointId = @fromBackingInt(1);

    const s_ret_ok = try store.addCFStmt(.{ .ret = .{ .value = res_ok } }, .test_fixture);
    const s_lit_ok = try store.addCFStmt(.{ .assign_literal = .{
        .target = res_ok,
        .value = .{ .i64_literal = .{ .value = 42, .layout_idx = .u64 } },
        .next = s_ret_ok,
    } }, .test_fixture);

    const s_back_hot = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const s_set_hot = try store.addCFStmt(.{ .set_local = .{
        .target = flag_param,
        .value = t_back,
        .mode = .replace_existing,
        .next = s_back_hot,
    } }, .test_fixture);
    const s_tag_hot = try store.addCFStmt(.{ .assign_tag = .{
        .target = t_back,
        .variant_index = 1,
        .discriminant = 1,
        .payload = null,
        .next = s_set_hot,
    } }, .test_fixture);
    const s_n_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = n_arg,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = s_lit_ok }}),
        .default_branch = s_tag_hot,
        .continuation = null,
    } }, .test_fixture);

    const s_back_cold = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const s_set_cold = try store.addCFStmt(.{ .set_local = .{
        .target = flag_param,
        .value = unknown_arg,
        .mode = .replace_existing,
        .next = s_back_cold,
    } }, .test_fixture);

    const s_flag_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = flag_param,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_n_sw }}),
        .default_branch = s_set_cold,
        .continuation = null,
    } }, .test_fixture);

    const s_enter = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const s_join = try store.addCFStmt(.{ .join = .{
        .id = jp,
        .params = try store.addLocalSpan(&.{flag_param}),
        .remainder = s_enter,
        .body = s_flag_sw,
    } }, .test_fixture);
    const s_set_init = try store.addCFStmt(.{ .set_local = .{
        .target = flag_param,
        .value = t_init,
        .mode = .initialize_join_param,
        .next = s_join,
    } }, .test_fixture);
    const s_tag_init = try store.addCFStmt(.{ .assign_tag = .{
        .target = t_init,
        .variant_index = 1,
        .discriminant = 1,
        .payload = null,
        .next = s_set_init,
    } }, .test_fixture);

    const proc_id = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(24),
        .args = try store.addLocalSpan(&.{ n_arg, unknown_arg }),
        .frame_locals = try store.addLocalSpan(&.{ n_arg, unknown_arg, flag_param, t_init, t_back, res_ok }),
        .body = .some(s_tag_init),
        .ret_layout = .u64,
    }, .none);

    const rw = try foldPostArcProvenUnique(&store, null, allocator);
    try std.testing.expect(rw >= 1);
    var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
    defer seen.deinit(allocator);
    var stack: std.ArrayList(LIR.CFStmtId) = .empty;
    defer stack.deinit(allocator);
    try stack.append(allocator, store.getProcSpec(proc_id).body.get().?);
    while (stack.pop()) |sid| {
        if ((try seen.getOrPut(allocator, sid)).found_existing) continue;
        try std.testing.expect(sid != s_flag_sw);
        try std.testing.expect(sid != s_set_cold);
        try body_clone.appendSuccessors(&store, &stack, sid, allocator);
    }
}

test "foldPostArcProvenUnique forwards set_local into single-pred switch and deletes dead short-circuit writes (Z3 #186)" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();

    const a_arg = try store.addLocal(.{ .layout_idx = .bool });
    const b_arg = try store.addLocal(.{ .layout_idx = .bool });
    const cond_res = try store.addLocal(.{ .layout_idx = .bool });
    const one_b = try store.addLocal(.{ .layout_idx = .bool });
    const r1 = try store.addLocal(.{ .layout_idx = .u64 });
    const r0 = try store.addLocal(.{ .layout_idx = .u64 });

    const s_ret1 = try store.addCFStmt(.{ .ret = .{ .value = r1 } }, .test_fixture);
    const s_lit1 = try store.addCFStmt(.{ .assign_literal = .{
        .target = r1,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = s_ret1,
    } }, .test_fixture);
    const s_ret0 = try store.addCFStmt(.{ .ret = .{ .value = r0 } }, .test_fixture);
    const s_lit0 = try store.addCFStmt(.{ .assign_literal = .{
        .target = r0,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = s_ret0,
    } }, .test_fixture);

    // Arm A (short-circuit): cond_res = 1; jump/goto r1
    const s_set_a = try store.addCFStmt(.{ .set_local = .{
        .target = cond_res,
        .value = one_b,
        .mode = .replace_existing,
        .next = s_lit1,
    } }, .test_fixture);
    const s_one = try store.addCFStmt(.{ .assign_literal = .{
        .target = one_b,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .bool } },
        .next = s_set_a,
    } }, .test_fixture);

    // Arm B: cond_res = b_arg; switch cond_res { 1 => r1, default => r0 }
    const s_sw_b = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond_res,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_lit1 }}),
        .default_branch = s_lit0,
        .continuation = null,
    } }, .test_fixture);
    const s_set_b = try store.addCFStmt(.{ .set_local = .{
        .target = cond_res,
        .value = b_arg,
        .mode = .replace_existing,
        .next = s_sw_b,
    } }, .test_fixture);

    const s_sw_a = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = a_arg,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_one }}),
        .default_branch = s_set_b,
        .continuation = null,
    } }, .test_fixture);
    // Wrap in a trivial join so `foldPostArcProvenUniqueProc` runs (or `has_join` is true).
    const jp: LIR.JoinPointId = @fromBackingInt(1);
    const s_enter = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const s_join = try store.addCFStmt(.{ .join = .{
        .id = jp,
        .params = try store.addLocalSpan(&.{}),
        .remainder = s_enter,
        .body = s_sw_a,
    } }, .test_fixture);

    const proc_id = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(25),
        .args = try store.addLocalSpan(&.{ a_arg, b_arg }),
        .frame_locals = try store.addLocalSpan(&.{ a_arg, b_arg, cond_res, one_b, r1, r0 }),
        .body = .some(s_join),
        .ret_layout = .u64,
    }, .none);

    const rw = try foldPostArcProvenUnique(&store, null, allocator);
    try std.testing.expect(rw >= 2);
    try std.testing.expectEqual(b_arg, store.getCFStmtImmediate(s_sw_b).switch_stmt.cond);
    var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
    defer seen.deinit(allocator);
    var stack: std.ArrayList(LIR.CFStmtId) = .empty;
    defer stack.deinit(allocator);
    try stack.append(allocator, store.getProcSpec(proc_id).body.get().?);
    while (stack.pop()) |sid| {
        if ((try seen.getOrPut(allocator, sid)).found_existing) continue;
        try std.testing.expect(sid != s_set_a);
        try std.testing.expect(sid != s_set_b);
        try body_clone.appendSuccessors(&store, &stack, sid, allocator);
    }
}

test "foldPostArcProvenUnique forwards 128-bit Dec set_local chains across independent scalar add (Z3 #191)" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();

    const new_bal = try store.addLocal(.{ .layout_idx = .dec });
    const mid_bal = try store.addLocal(.{ .layout_idx = .dec });
    const loop_bal = try store.addLocal(.{ .layout_idx = .dec });
    const i_cur = try store.addLocal(.{ .layout_idx = .u64 });
    const one = try store.addLocal(.{ .layout_idx = .u64 });
    const i_next = try store.addLocal(.{ .layout_idx = .u64 });
    const jp: LIR.JoinPointId = @fromBackingInt(1);

    const s_ret = try store.addCFStmt(.{ .ret = .{ .value = loop_bal } }, .test_fixture);
    const s_jmp = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const s_set_loop_i = try store.addCFStmt(.{ .set_local = .{ .target = i_cur, .value = i_next, .mode = .replace_existing, .next = s_jmp } }, .test_fixture);
    const s_set_loop_bal = try store.addCFStmt(.{ .set_local = .{ .target = loop_bal, .value = mid_bal, .mode = .replace_existing, .next = s_set_loop_i } }, .test_fixture);
    const s_add_i = try store.addCFStmt(.{ .assign_low_level = .{
        .target = i_next,
        .op = .num_int_add_proven_cannot_overflow,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ i_cur, one }),
        .next = s_set_loop_bal,
    } }, .test_fixture);
    const s_set_mid = try store.addCFStmt(.{ .set_local = .{ .target = mid_bal, .value = new_bal, .mode = .replace_existing, .next = s_add_i } }, .test_fixture);
    const s_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = i_cur,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = s_ret }}),
        .default_branch = s_set_mid,
        .continuation = null,
    } }, .test_fixture);
    const s_enter = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const s_join = try store.addCFStmt(.{ .join = .{
        .id = jp,
        .params = try store.addLocalSpan(&.{ loop_bal, i_cur }),
        .remainder = s_enter,
        .body = s_sw,
    } }, .test_fixture);

    const proc_id = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(26),
        .args = try store.addLocalSpan(&.{ new_bal, one }),
        .frame_locals = try store.addLocalSpan(&.{ new_bal, mid_bal, loop_bal, i_cur, one, i_next }),
        .body = .some(s_join),
        .ret_layout = .dec,
    }, .none);

    const rw = try foldPostArcProvenUnique(&store, null, allocator);
    try std.testing.expect(rw >= 2);
    // `s_set_loop_bal` now reads `new_bal` directly and dead `s_set_mid` is unreachable!
    try std.testing.expectEqual(new_bal, store.getCFStmtImmediate(s_set_loop_bal).set_local.value);
    var seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .{};
    defer seen.deinit(allocator);
    var stack: std.ArrayList(LIR.CFStmtId) = .empty;
    defer stack.deinit(allocator);
    try stack.append(allocator, store.getProcSpec(proc_id).body.get().?);
    while (stack.pop()) |sid| {
        if ((try seen.getOrPut(allocator, sid)).found_existing) continue;
        try std.testing.expect(sid != s_set_mid);
        try body_clone.appendSuccessors(&store, &stack, sid, allocator);
    }
}
