//! Exact flow-sensitive shadow-stack Scalar Replacement of Aggregates (`WasmSroa`).
//!
//! Promotes non-escaping (and call/return-synced) shadow-stack frame slots
//! (`$fp + off`) directly into typed WebAssembly locals:
//! - Uses a 4-state symbolic value lattice (`unknown`, `const_i32`, `fp_off`,
//!   `tainted_fp`) so dead scratch locals reused across `if`/`else`/`block`/`loop`
//!   never falsely taint frame slots; a merged frame pointer only taints its
//!   slot region if it is actually read via `local.get` (or popped from stack).
//! - Computes an exact fixed point at every `loop` header by re-simulating the
//!   loop body on backedge changes (rewinding tentative accesses/escapes on retry),
//!   preserving loop-invariant frame pointers like `$17 = $fp + 0` through
//!   arbitrarily nested loops.
//! - Supports exact mixed-width views (`i64.load32_u/s`, `i64.store32`,
//!   `f32`/`i32` and `f64`/`i64` reinterprets, and `i32.load8_u` byte-lane reads
//!   into 4-byte `i32` words such as `RocStr`'s flag byte at `+11` (Z3 W11-W12).

const std = @import("std");
const Allocator = std.mem.Allocator;
const WasmIR = @import("WasmIR.zig");
const WasmCertify = @import("WasmCertify.zig");
const WasmModule = @import("WasmModule.zig");
const Op = WasmModule.Op;
const ValType = WasmModule.ValType;
const BlockType = WasmModule.BlockType;
const Inst = WasmIR.Inst;

const TaintSet = struct {
    slot_mask: u128 = 0,
    pos_from: ?i32 = null,
    neg_from: ?i32 = null,

    fn eql(a: TaintSet, b: TaintSet) bool {
        return a.slot_mask == b.slot_mask and a.pos_from == b.pos_from and a.neg_from == b.neg_from;
    }

    fn fromOffset(slots: []const WasmIR.FrameSlot, off: i32) TaintSet {
        if (off >= 0) {
            if (findContainingSlot(slots, off)) |si| {
                if (si < max_tracked_slots) {
                    return .{ .slot_mask = @as(u128, 1) << @as(u7, @intCast(si)) };
                }
            }
            return .{ .pos_from = off };
        }
        return .{ .neg_from = off };
    }

    fn merge(a: TaintSet, b: TaintSet) TaintSet {
        return .{
            .slot_mask = a.slot_mask | b.slot_mask,
            .pos_from = if (a.pos_from) |ap| (if (b.pos_from) |bp| @min(ap, bp) else ap) else b.pos_from,
            .neg_from = if (a.neg_from) |an| (if (b.neg_from) |bn| @min(an, bn) else an) else b.neg_from,
        };
    }
};

const SymVal = union(enum) {
    unknown,
    const_i32: i32,
    fp_off: i32,
    /// Ambiguous frame pointer confined to the exact positive slot mask and/or
    /// conservative positive/negative bounds in `TaintSet`. Never mixes positive
    /// persistent slots with negative scratch slots into `taint.all`.
    tainted: TaintSet,

    fn eql(a: SymVal, b: SymVal) bool {
        return switch (a) {
            .unknown => b == .unknown,
            .const_i32 => |ca| b == .const_i32 and b.const_i32 == ca,
            .fp_off => |oa| b == .fp_off and b.fp_off == oa,
            .tainted => |ta| b == .tainted and TaintSet.eql(ta, b.tainted),
        };
    }

    fn toTaintSet(slots: []const WasmIR.FrameSlot, v: SymVal) ?TaintSet {
        return switch (v) {
            .fp_off => |o| TaintSet.fromOffset(slots, o),
            .tainted => |ts| ts,
            .unknown, .const_i32 => null,
        };
    }

    /// Monotone join of two symbolic values at a control-flow merge.
    fn join(slots: []const WasmIR.FrameSlot, a: SymVal, b: SymVal) SymVal {
        if (eql(a, b)) return a;
        const ta = toTaintSet(slots, a);
        const tb = toTaintSet(slots, b);
        if (ta) |sa| {
            if (tb) |sb| return .{ .tainted = TaintSet.merge(sa, sb) };
            return .{ .tainted = sa };
        }
        if (tb) |sb| return .{ .tainted = sb };
        return .unknown;
    }
};

const FrameInfo = struct {
    fp_local: u32,
    prologue_len: usize,
    epilogue_start: usize,
    epilogue_len: usize,
    min_off: i32,
    max_off: i32,
};

const AccessKind = enum {
    load,
    store,
};

const FrameAccess = struct {
    pc: usize,
    off: i32,
    width: u32,
    kind: AccessKind,
    opcode: u8,
};

const max_exact_escape_slots = 4;

const EscapeSite = struct {
    pc: usize,
    in_loop: bool,
    flush_only: bool = false,
    /// Exact persistent `FrameSlot` indices touched by this escape site (when known).
    exact_slots: [max_exact_escape_slots]u32 = @splat(0),
    exact_slot_len: u8 = 0,
    /// Conservative positive offset lower bound used only when an escape offset
    /// did not match any recorded `FrameSlot` or exceeded `max_exact_escape_slots`.
    min_pos_off: ?i32 = null,
    min_neg_off: ?i32 = null,
};

const max_tracked_slots = 128;

const TaintBounds = struct {
    /// Per-slot exact taint bitmask for recorded `FrameSlot` indices `< 128`.
    slot_tainted: [max_tracked_slots]bool = @splat(false),
    pos_from: ?i32 = null,
    neg_from: ?i32 = null,
    all: bool = false,

    fn taintOffset(self: *TaintBounds, slots: []const WasmIR.FrameSlot, off: i32) void {
        if (off == std.math.minInt(i32)) {
            self.all = true;
            return;
        }
        if (off >= 0) {
            if (findContainingSlot(slots, off)) |si| {
                if (si < max_tracked_slots) {
                    self.slot_tainted[si] = true;
                    return;
                }
            }
            if (self.pos_from) |cur| {
                if (off < cur) self.pos_from = off;
            } else {
                self.pos_from = off;
            }
        } else {
            if (self.neg_from) |cur| {
                if (off < cur) self.neg_from = off;
            } else {
                self.neg_from = off;
            }
        }
    }

    fn taintRange(self: *TaintBounds, off: i32) void {
        if (off == std.math.minInt(i32)) {
            self.all = true;
            return;
        }
        if (off >= 0) {
            if (self.pos_from) |cur| {
                if (off < cur) self.pos_from = off;
            } else {
                self.pos_from = off;
            }
        } else {
            if (self.neg_from) |cur| {
                if (off < cur) self.neg_from = off;
            } else {
                self.neg_from = off;
            }
        }
    }

    fn taintSlotMask(self: *TaintBounds, mask: u128) void {
        var bits = mask;
        while (bits != 0) {
            const si: usize = @ctz(bits);
            bits &= bits - 1;
            if (si < max_tracked_slots) self.slot_tainted[si] = true;
        }
    }

    fn taintSet(self: *TaintBounds, ts: TaintSet) void {
        if (ts.slot_mask != 0) self.taintSlotMask(ts.slot_mask);
        if (ts.pos_from) |p| self.taintRange(p);
        if (ts.neg_from) |n| self.taintRange(n);
    }

    fn taintIfTainted(self: *TaintBounds, _: []const WasmIR.FrameSlot, v: SymVal) void {
        switch (v) {
            .tainted => |ts| self.taintSet(ts),
            .unknown, .const_i32, .fp_off => {},
        }
    }

    fn taintIfAnyFp(self: *TaintBounds, slots: []const WasmIR.FrameSlot, v: SymVal) void {
        switch (v) {
            .tainted => |ts| self.taintSet(ts),
            .fp_off => |o| self.taintOffset(slots, o),
            .unknown, .const_i32 => {},
        }
    }

    fn isTainted(self: TaintBounds, slots: []const WasmIR.FrameSlot, off: i32) bool {
        if (self.all) return true;
        if (off >= 0) {
            if (findContainingSlot(slots, off)) |si| {
                if (si < max_tracked_slots and self.slot_tainted[si]) return true;
            }
            if (self.pos_from) |p| return off >= p;
            return false;
        } else {
            if (self.neg_from) |n| return off >= n;
            return false;
        }
    }
};

fn findContainingSlot(slots: []const WasmIR.FrameSlot, off: i32) ?u32 {
    for (slots, 0..) |s, i| {
        const end = s.start + @as(i32, @intCast(s.size));
        if (off >= s.start and off < end) return @intCast(i);
    }
    return null;
}

const PromotedField = struct {
    off: i32,
    width: u32,
    val_type: ValType,
    local_idx: u32,
};

const RewriteKind = union(enum) {
    direct: u32,
    /// Read byte lane `lane` (`0..3` for `i32`, `0..7` for `i64`) of promoted integer field `field_idx` (Z3 W12).
    byte_lane_read: struct { field_idx: u32, lane: u3 },
    /// Plain 8-byte `i64.load` / `i64.store` split across two promoted 4-byte `i32` halves.
    split_i64_pair: struct { lo_fi: u32, hi_fi: u32 },
};

const SimFrame = struct {
    kind: enum { func, block, loop, if_then, if_else },
    start_height: usize,
    result_count: usize,
    open_pc: usize = 0,
    unreachable_stack: bool = false,
    /// Saved entry locals for `if_then` (restored at `else`) or `loop` header fixed point.
    entry_locals: ?[]SymVal = null,
    /// Saved `then`-end locals (when reachable) for merging at `if`'s `end`.
    then_locals: ?[]SymVal = null,
    then_reachable: bool = false,
    /// Merged locals from all `br`/`br_if`/`br_table` edges targeting this block's exit
    /// (or targeting this loop's header!).
    exit_locals: ?[]SymVal = null,
    exit_reachable: bool = false,
    exit_result: ?SymVal = null,
    then_result: ?SymVal = null,
    /// Loop retry state: checkpoints for rewinding tentative records on backedge retry.
    loop_acc_mark: usize = 0,
    loop_esc_mark: usize = 0,
    loop_taint_mark: TaintBounds = .{},
    loop_retries: u8 = 0,

    fn deinit(self: *SimFrame, allocator: Allocator) void {
        if (self.entry_locals) |s| allocator.free(s);
        if (self.then_locals) |s| allocator.free(s);
        if (self.exit_locals) |s| allocator.free(s);
    }
};

/// Promote eligible shadow-stack frame fields of `func` into typed Wasm locals.
/// Returns `true` if any field was promoted.
pub fn promoteFrameSlots(
    allocator: Allocator,
    func: *WasmIR.Func,
    resolver: ?WasmCertify.SigResolver,
) Allocator.Error!bool {
    const info = findFrameInfo(func) orelse return false;
    const sig_res = resolver orelse return false;
    const insts = func.insts.items;
    const n_locals = func.local_types.items.len;

    var accesses: std.ArrayList(FrameAccess) = .empty;
    defer accesses.deinit(allocator);
    var escapes: std.ArrayList(EscapeSite) = .empty;
    defer escapes.deinit(allocator);
    var taint: TaintBounds = .{};

    const ok = try analyzeFlowSensitive(
        allocator,
        func,
        sig_res,
        info,
        n_locals,
        &accesses,
        &escapes,
        &taint,
    );
    if (!ok or taint.all or accesses.items.len == 0) return false;

    // Partition non-tainted accesses into primary fields (`width` 1, 4, or 8)
    // plus read-only byte-lane reads (`i32.load8_u` inside a 4-byte `i32` field).
    const sorted = try allocator.dupe(FrameAccess, accesses.items);
    defer allocator.free(sorted);
    std.mem.sort(FrameAccess, sorted, {}, struct {
        fn lessThan(_: void, a: FrameAccess, b: FrameAccess) bool {
            if (a.off != b.off) return a.off < b.off;
            if (a.width != b.width) return a.width > b.width;
            return a.pc < b.pc;
        }
    }.lessThan);

    var fields: std.ArrayList(PromotedField) = .empty;
    defer fields.deinit(allocator);

    var idx: usize = 0;
    while (idx < sorted.len) {
        const off = sorted[idx].off;
        const width = sorted[idx].width;
        var group_end = idx + 1;
        while (group_end < sorted.len and sorted[group_end].off == off and sorted[group_end].width == width) {
            group_end += 1;
        }

        if (!taint.isTainted(func.frame_slots, off)) {
            var conflict = false;
            var split_i64_base: ?i32 = null;
            for (sorted) |other| {
                if (other.off == off and other.width == width) continue;
                const a_end = off + @as(i32, @intCast(width));
                const b_end = other.off + @as(i32, @intCast(other.width));
                if (other.off < a_end and off < b_end) {
                    if ((width == 4 or width == 8) and other.kind == .load and other.opcode == Op.i32_load8_u and
                        other.off >= off and b_end <= a_end)
                    {
                        continue;
                    }
                    if (width == 4 and other.width == 8 and
                        (other.opcode == Op.i64_load or other.opcode == Op.i64_store) and
                        (other.off == off or other.off + 4 == off))
                    {
                        if (split_i64_base == null or split_i64_base.? == other.off) {
                            split_i64_base = other.off;
                            continue;
                        }
                    }
                    conflict = true;
                    break;
                }
            }
            if (!conflict) {
                if (split_i64_base) |base| {
                    // Verify the entire 8-byte `[base, base+8)` range is clean and compatible with two 4-byte `i32` halves.
                    if (taint.isTainted(func.frame_slots, base) or taint.isTainted(func.frame_slots, base + 4)) {
                        conflict = true;
                    } else {
                        for (sorted) |other| {
                            const o_end = other.off + @as(i32, @intCast(other.width));
                            if (other.off < base + 8 and base < o_end) {
                                const ok_8 = other.width == 8 and other.off == base and
                                    (other.opcode == Op.i64_load or other.opcode == Op.i64_store);
                                const ok_4 = other.width == 4 and (other.off == base or other.off == base + 4);
                                const ok_1 = other.kind == .load and other.opcode == Op.i32_load8_u and
                                    other.off >= base and o_end <= base + 8;
                                if (!ok_8 and !ok_4 and !ok_1) {
                                    conflict = true;
                                    break;
                                }
                            }
                        }
                    }
                }
            }
            if (!conflict) {
                if (split_i64_base) |base| {
                    for ([_]i32{ base, base + 4 }) |half_off| {
                        if (findFieldIdx(fields.items, half_off, 4) == null) {
                            try fields.append(allocator, .{
                                .off = half_off,
                                .width = 4,
                                .val_type = .i32,
                                .local_idx = 0,
                            });
                        }
                    }
                } else if (findFieldIdx(fields.items, off, width) == null) {
                    if (chooseFieldValType(width, sorted[idx..group_end])) |vt| {
                        var final_vt = vt;
                        if ((width == 4 and final_vt == .f32) or (width == 8 and final_vt == .f64)) {
                            const span: i32 = @intCast(width);
                            for (sorted) |other| {
                                if (other.kind == .load and other.opcode == Op.i32_load8_u and
                                    other.off >= off and other.off < off + span)
                                {
                                    final_vt = if (width == 4) .i32 else .i64;
                                    break;
                                }
                            }
                        }
                        try fields.append(allocator, .{
                            .off = off,
                            .width = width,
                            .val_type = final_vt,
                            .local_idx = 0,
                        });
                    }
                }
            }
        }
        idx = group_end;
    }

    if (fields.items.len == 0) return false;

    // Filter out fields whose promotion would require flushing > 8 fields at an in-loop escape site.
    for (escapes.items) |esc| {
        if (!esc.in_loop) continue;
        var cnt: usize = 0;
        for (fields.items) |f| {
            if (fieldAffectedByEscape(func.frame_slots, f, esc)) cnt += 1;
        }
        if (cnt > 16) {
            var w: usize = 0;
            for (fields.items) |f| {
                if (!fieldAffectedByEscape(func.frame_slots, f, esc)) {
                    fields.items[w] = f;
                    w += 1;
                }
            }
            fields.items.len = w;
        }
    }

    if (fields.items.len == 0) return false;

    // Allocate fresh Wasm locals for all surviving promoted fields.
    for (fields.items) |*f| {
        f.local_idx = try func.newLocal(f.val_type);
    }

    const inst_count = insts.len;
    const pc_rewrite = try allocator.alloc(?RewriteKind, inst_count);
    defer allocator.free(pc_rewrite);
    @memset(pc_rewrite, null);

    var need_split_tmp64 = false;
    for (accesses.items) |acc| {
        if (findFieldIdx(fields.items, acc.off, acc.width)) |fi| {
            pc_rewrite[acc.pc] = .{ .direct = fi };
        } else if (acc.kind == .load and acc.opcode == Op.i32_load8_u) {
            if (findContainingIntField(fields.items, acc.off)) |hit| {
                pc_rewrite[acc.pc] = .{ .byte_lane_read = .{ .field_idx = hit.fi, .lane = hit.lane } };
            }
        } else if (acc.width == 8 and (acc.opcode == Op.i64_load or acc.opcode == Op.i64_store)) {
            if (findFieldIdx(fields.items, acc.off, 4)) |lo_fi| {
                if (findFieldIdx(fields.items, acc.off + 4, 4)) |hi_fi| {
                    if (fields.items[lo_fi].val_type == .i32 and fields.items[hi_fi].val_type == .i32) {
                        pc_rewrite[acc.pc] = .{ .split_i64_pair = .{ .lo_fi = lo_fi, .hi_fi = hi_fi } };
                        if (acc.kind == .store) need_split_tmp64 = true;
                    }
                }
            }
        }
    }

    const split_tmp64: u32 = if (need_split_tmp64) try func.newLocal(.i64) else 0;

    const pc_escape = try allocator.alloc(?u32, inst_count);
    defer allocator.free(pc_escape);
    @memset(pc_escape, null);
    for (escapes.items, 0..) |esc, ei| {
        pc_escape[esc.pc] = @intCast(ei);
    }

    var out: std.ArrayList(Inst) = .empty;
    defer out.deinit(allocator);
    try out.ensureTotalCapacity(allocator, inst_count + fields.items.len * 4);

    for (insts, 0..) |inst, pc| {
        if (pc_rewrite[pc]) |rw| {
            switch (rw) {
                .direct => |fi| {
                    const f = fields.items[fi];
                    if (inst == .mem_load) {
                        const m = inst.mem_load;
                        try out.append(allocator, .drop);
                        try out.append(allocator, .{ .local_get = f.local_idx });
                        try appendLoadViewConversion(allocator, &out, f.val_type, m.opcode);
                    } else if (inst == .mem_store) {
                        const m = inst.mem_store;
                        try appendStoreViewConversion(allocator, &out, f.val_type, m.opcode);
                        try out.append(allocator, .{ .local_set = f.local_idx });
                        try out.append(allocator, .drop);
                    } else {
                        unreachable; // pc_rewrite only marks mem_load and mem_store
                    }
                },
                .byte_lane_read => |bl| {
                    const f = fields.items[bl.field_idx];
                    try out.append(allocator, .drop);
                    try out.append(allocator, .{ .local_get = f.local_idx });
                    const shift: i32 = @as(i32, bl.lane) * 8;
                    if (f.val_type == .i32) {
                        if (shift > 0) {
                            try out.append(allocator, .{ .i32_const = .{ .value = shift } });
                            try out.append(allocator, .{ .simple = Op.i32_shr_u });
                        }
                        if (bl.lane < 3) {
                            try out.append(allocator, .{ .i32_const = .{ .value = 0xFF } });
                            try out.append(allocator, .{ .simple = Op.i32_and });
                        }
                    } else {
                        if (shift > 0) {
                            try out.append(allocator, .{ .i64_const = shift });
                            try out.append(allocator, .{ .simple = Op.i64_shr_u });
                        }
                        try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
                        if (bl.lane < 7) {
                            try out.append(allocator, .{ .i32_const = .{ .value = 0xFF } });
                            try out.append(allocator, .{ .simple = Op.i32_and });
                        }
                    }
                },
                .split_i64_pair => |sp| {
                    const lo_loc = fields.items[sp.lo_fi].local_idx;
                    const hi_loc = fields.items[sp.hi_fi].local_idx;
                    if (inst == .mem_load) {
                        try out.append(allocator, .drop);
                        try out.append(allocator, .{ .local_get = lo_loc });
                        try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
                        try out.append(allocator, .{ .local_get = hi_loc });
                        try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
                        try out.append(allocator, .{ .i64_const = 32 });
                        try out.append(allocator, .{ .simple = Op.i64_shl });
                        try out.append(allocator, .{ .simple = Op.i64_or });
                    } else if (inst == .mem_store) {
                        // Pop value into `split_tmp64` and drop address immediately so
                        // `WasmOpt` folds dead address computation directly across `local.set`.
                        try out.append(allocator, .{ .local_set = split_tmp64 });
                        try out.append(allocator, .drop);
                        try out.append(allocator, .{ .local_get = split_tmp64 });
                        try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
                        try out.append(allocator, .{ .local_set = lo_loc });
                        try out.append(allocator, .{ .local_get = split_tmp64 });
                        try out.append(allocator, .{ .i64_const = 32 });
                        try out.append(allocator, .{ .simple = Op.i64_shr_u });
                        try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
                        try out.append(allocator, .{ .local_set = hi_loc });
                    } else {
                        unreachable; // pc_rewrite only marks mem_load and mem_store
                    }
                },
            }
            continue;
        }

        if (pc_escape[pc]) |ei| {
            const esc = escapes.items[ei];
            for (fields.items) |f| {
                if (fieldAffectedByEscape(func.frame_slots, f, esc)) {
                    try emitFlushField(allocator, &out, info.fp_local, f);
                }
            }
            try out.append(allocator, inst);
            if (!esc.flush_only) {
                for (fields.items) |f| {
                    if (fieldAffectedByEscape(func.frame_slots, f, esc)) {
                        try emitReloadField(allocator, &out, info.fp_local, f);
                    }
                }
            }
            continue;
        }

        try out.append(allocator, inst);
    }

    func.insts.clearRetainingCapacity();
    try func.insts.appendSlice(allocator, out.items);
    return true;
}

fn findFrameInfo(func: *const WasmIR.Func) ?FrameInfo {
    if (func.frame_bytes == 0) return null;
    const insts = func.insts.items;
    if (insts.len < 8) return null;
    if (insts[0] != .global_get) return null;

    var frame_c: i32 = 0;
    var fp: u32 = 0;
    var fp_write_pc: usize = 0;
    var after_fp_pc: usize = 0;

    if (insts[1] == .local_tee) {
        frame_c = 0;
        fp = insts[1].local_tee;
        fp_write_pc = 1;
        after_fp_pc = 2;
    } else if (insts[1] == .i32_const and insts[1].i32_const.reloc == null and insts[1].i32_const.deferred == null and
        insts[1].i32_const.value >= 0 and
        insts[2] == .simple and insts[2].simple == Op.i32_sub and
        insts[3] == .local_tee)
    {
        frame_c = insts[1].i32_const.value;
        fp = insts[3].local_tee;
        fp_write_pc = 3;
        after_fp_pc = 4;
    } else {
        return null;
    }
    if (fp < func.param_count) return null;

    var prologue_len: usize = 0;
    var scratch_bytes: i32 = 0;
    if (after_fp_pc < insts.len and insts[after_fp_pc] == .global_set) {
        prologue_len = after_fp_pc + 1;
    } else if (after_fp_pc + 2 < insts.len and
        insts[after_fp_pc] == .i32_const and insts[after_fp_pc].i32_const.reloc == null and insts[after_fp_pc].i32_const.deferred == null and
        insts[after_fp_pc].i32_const.value > 0 and
        insts[after_fp_pc + 1] == .simple and insts[after_fp_pc + 1].simple == Op.i32_sub and
        insts[after_fp_pc + 2] == .global_set)
    {
        scratch_bytes = insts[after_fp_pc].i32_const.value;
        prologue_len = after_fp_pc + 3;
    } else {
        return null;
    }

    const total_i64 = @as(i64, frame_c) + @as(i64, scratch_bytes);
    if (total_i64 <= 0 or total_i64 != @as(i64, func.frame_bytes)) return null;

    var ep_start: ?usize = null;
    const scan_from = if (insts.len > 8) insts.len - 8 else prologue_len;
    var k: usize = @max(prologue_len, scan_from);
    if (frame_c == 0) {
        while (k + 2 <= insts.len) : (k += 1) {
            if (insts[k] == .local_get and insts[k].local_get == fp and insts[k + 1] == .global_set) {
                ep_start = k;
                break;
            }
        }
    } else {
        while (k + 4 <= insts.len) : (k += 1) {
            if (insts[k] == .local_get and insts[k].local_get == fp and
                insts[k + 1] == .i32_const and insts[k + 1].i32_const.reloc == null and
                insts[k + 1].i32_const.deferred == null and insts[k + 1].i32_const.value == frame_c and
                insts[k + 2] == .simple and insts[k + 2].simple == Op.i32_add and
                insts[k + 3] == .global_set)
            {
                ep_start = k;
                break;
            }
        }
    }
    const ep = ep_start orelse return null;

    for (insts, 0..) |inst, pc| {
        if (pc == fp_write_pc) continue;
        if ((inst == .local_set and inst.local_set == fp) or (inst == .local_tee and inst.local_tee == fp)) {
            return null;
        }
    }

    return .{
        .fp_local = fp,
        .prologue_len = prologue_len,
        .epilogue_start = ep,
        .epilogue_len = if (frame_c == 0) 2 else 4,
        .min_off = -scratch_bytes,
        .max_off = frame_c,
    };
}

fn blockResultCount(bt: BlockType) usize {
    return if (bt == .void) 0 else 1;
}

fn popSym(stack: *std.ArrayList(SymVal), frame: *const SimFrame) SymVal {
    if (stack.items.len <= frame.start_height) return .unknown;
    return stack.pop().?;
}

fn joinLocalStates(slots: []const WasmIR.FrameSlot, dst: []SymVal, src: []const SymVal) bool {
    var changed = false;
    for (dst, src) |*d, s| {
        const joined = SymVal.join(slots, d.*, s);
        if (!SymVal.eql(d.*, joined)) {
            d.* = joined;
            changed = true;
        }
    }
    return changed;
}

fn mergeIntoTarget(
    allocator: Allocator,
    slots: []const WasmIR.FrameSlot,
    target: *SimFrame,
    cur_locals: []const SymVal,
    result_val: ?SymVal,
) Allocator.Error!void {
    if (!target.exit_reachable) {
        target.exit_locals = try allocator.dupe(SymVal, cur_locals);
        target.exit_reachable = true;
        target.exit_result = result_val;
    } else {
        _ = joinLocalStates(slots, target.exit_locals.?, cur_locals);
        if (result_val) |rv| {
            if (target.exit_result) |er| {
                target.exit_result = SymVal.join(slots, er, rv);
            }
        }
    }
}

fn analyzeFlowSensitive(
    allocator: Allocator,
    func: *const WasmIR.Func,
    resolver: WasmCertify.SigResolver,
    info: FrameInfo,
    n_locals: usize,
    accesses: *std.ArrayList(FrameAccess),
    escapes: *std.ArrayList(EscapeSite),
    taint: *TaintBounds,
) Allocator.Error!bool {
    const insts = func.insts.items;
    const cur_locals = try allocator.alloc(SymVal, n_locals);
    defer allocator.free(cur_locals);
    @memset(cur_locals, .unknown);
    cur_locals[info.fp_local] = .{ .fp_off = 0 };

    var frames: std.ArrayList(SimFrame) = .empty;
    defer {
        for (frames.items) |*f| f.deinit(allocator);
        frames.deinit(allocator);
    }
    var stack: std.ArrayList(SymVal) = .empty;
    defer stack.deinit(allocator);

    try frames.append(allocator, .{
        .kind = .func,
        .start_height = 0,
        .result_count = func.result_types.items.len,
    });

    var loop_depth: usize = 0;
    var pc: usize = 0;

    while (pc < insts.len) : (pc += 1) {
        if (pc < info.prologue_len) continue;
        if (pc >= info.epilogue_start and pc < info.epilogue_start + info.epilogue_len) continue;

        if (frames.items.len == 0) return false;
        const top = &frames.items[frames.items.len - 1];
        const inst = insts[pc];

        switch (inst) {
            .nop => {},
            .unreachable_op => {
                stack.shrinkRetainingCapacity(top.start_height);
                top.unreachable_stack = true;
            },
            .block => |bt| {
                const sh = stack.items.len;
                try frames.append(allocator, .{
                    .kind = .block,
                    .start_height = sh,
                    .result_count = blockResultCount(bt),
                    .open_pc = pc,
                    .unreachable_stack = top.unreachable_stack,
                });
            },
            .loop => |bt| {
                const sh = stack.items.len;
                const saved = try allocator.dupe(SymVal, cur_locals);
                loop_depth += 1;
                try frames.append(allocator, .{
                    .kind = .loop,
                    .start_height = sh,
                    .result_count = blockResultCount(bt),
                    .open_pc = pc,
                    .unreachable_stack = top.unreachable_stack,
                    .entry_locals = saved,
                    .loop_acc_mark = accesses.items.len,
                    .loop_esc_mark = escapes.items.len,
                    .loop_taint_mark = taint.*,
                });
            },
            .if_then => |bt| {
                const cond = popSym(&stack, top);
                taint.taintIfAnyFp(func.frame_slots, cond);
                const sh = stack.items.len;
                const saved = try allocator.dupe(SymVal, cur_locals);
                try frames.append(allocator, .{
                    .kind = .if_then,
                    .start_height = sh,
                    .result_count = blockResultCount(bt),
                    .open_pc = pc,
                    .unreachable_stack = top.unreachable_stack,
                    .entry_locals = saved,
                });
            },
            .else_branch => {
                if (top.kind != .if_then) return false;
                if (!top.unreachable_stack) {
                    if (top.result_count == 1) {
                        top.then_result = popSym(&stack, top);
                    }
                    top.then_locals = try allocator.dupe(SymVal, cur_locals);
                    top.then_reachable = true;
                }
                @memcpy(cur_locals, top.entry_locals.?);
                top.kind = .if_else;
                top.unreachable_stack = frames.items[frames.items.len - 2].unreachable_stack;
                stack.shrinkRetainingCapacity(top.start_height);
            },
            .end => {
                // Check loop backedge fixed-point convergence before popping a loop frame!
                if (top.kind == .loop and top.exit_reachable) {
                    const header_changed = joinLocalStates(func.frame_slots, top.entry_locals.?, top.exit_locals.?);
                    if (header_changed) {
                        if (top.loop_retries >= 4) {
                            taint.all = true;
                            return false;
                        }
                        top.loop_retries += 1;
                        // Rewind tentative accesses/escapes/taint from this loop pass and re-simulate.
                        accesses.items.len = top.loop_acc_mark;
                        escapes.items.len = top.loop_esc_mark;
                        taint.* = top.loop_taint_mark;
                        allocator.free(top.exit_locals.?);
                        top.exit_locals = null;
                        top.exit_reachable = false;
                        @memcpy(cur_locals, top.entry_locals.?);
                        stack.shrinkRetainingCapacity(top.start_height);
                        top.unreachable_stack = frames.items[frames.items.len - 2].unreachable_stack;
                        pc = top.open_pc; // loop increment advances to `open_pc + 1`
                        continue;
                    }
                }

                var finished = frames.pop().?;
                defer finished.deinit(allocator);
                if (finished.kind == .loop) loop_depth -= 1;

                const fall_val: ?SymVal = if (!finished.unreachable_stack and finished.result_count == 1)
                    popSym(&stack, &finished)
                else
                    null;

                if (frames.items.len == 0) {
                    if (fall_val) |rv| {
                        switch (rv) {
                            .fp_off => |o| {
                                var esc: EscapeSite = .{ .pc = info.epilogue_start, .in_loop = false, .flush_only = true };
                                recordEscapeOffset(func.frame_slots, &esc, o);
                                try escapes.append(allocator, esc);
                            },
                            .tainted => |ts| taint.taintSet(ts),
                            .unknown, .const_i32 => {},
                        }
                    }
                    break;
                }

                var out_val: SymVal = .unknown;
                var has_out_val = false;
                var merged_reachable = false;

                switch (finished.kind) {
                    .if_then => {
                        if (!finished.unreachable_stack) {
                            _ = joinLocalStates(func.frame_slots, cur_locals, finished.entry_locals.?);
                        } else {
                            @memcpy(cur_locals, finished.entry_locals.?);
                        }
                        merged_reachable = true;
                    },
                    .if_else => {
                        if (finished.then_reachable and !finished.unreachable_stack) {
                            _ = joinLocalStates(func.frame_slots, cur_locals, finished.then_locals.?);
                            merged_reachable = true;
                            if (finished.result_count == 1) {
                                out_val = SymVal.join(func.frame_slots, finished.then_result orelse .unknown, fall_val orelse .unknown);
                                has_out_val = true;
                            }
                        } else if (finished.then_reachable) {
                            @memcpy(cur_locals, finished.then_locals.?);
                            merged_reachable = true;
                            out_val = finished.then_result orelse .unknown;
                            has_out_val = finished.result_count == 1;
                        } else if (!finished.unreachable_stack) {
                            merged_reachable = true;
                            out_val = fall_val orelse .unknown;
                            has_out_val = finished.result_count == 1;
                        }
                    },
                    .block => {
                        if (!finished.unreachable_stack) {
                            merged_reachable = true;
                            out_val = fall_val orelse .unknown;
                            has_out_val = finished.result_count == 1;
                        }
                        if (finished.exit_reachable) {
                            if (!merged_reachable) {
                                @memcpy(cur_locals, finished.exit_locals.?);
                                merged_reachable = true;
                                out_val = finished.exit_result orelse .unknown;
                                has_out_val = finished.result_count == 1;
                            } else {
                                _ = joinLocalStates(func.frame_slots, cur_locals, finished.exit_locals.?);
                                if (finished.result_count == 1) {
                                    out_val = SymVal.join(func.frame_slots, out_val, finished.exit_result orelse .unknown);
                                }
                            }
                        }
                    },
                    .loop => {
                        if (!finished.unreachable_stack) {
                            merged_reachable = true;
                            out_val = fall_val orelse .unknown;
                            has_out_val = finished.result_count == 1;
                        }
                    },
                    .func => unreachable, // handled by frames.items.len == 0 above
                }

                stack.shrinkRetainingCapacity(finished.start_height);
                if (finished.result_count == 1) {
                    try stack.append(allocator, if (has_out_val) out_val else .unknown);
                }
                frames.items[frames.items.len - 1].unreachable_stack = !merged_reachable;
            },
            .br => |depth| {
                if (depth >= frames.items.len) return false;
                const target = &frames.items[frames.items.len - 1 - depth];
                const arity: usize = if (target.kind == .loop) 0 else target.result_count;
                const rv: ?SymVal = if (arity == 1) popSym(&stack, top) else null;
                if (!top.unreachable_stack) {
                    try mergeIntoTarget(allocator, func.frame_slots, target, cur_locals, rv);
                }
                stack.shrinkRetainingCapacity(top.start_height);
                top.unreachable_stack = true;
            },
            .br_if => |depth| {
                const cond = popSym(&stack, top);
                taint.taintIfAnyFp(func.frame_slots, cond);
                if (depth >= frames.items.len) return false;
                const target = &frames.items[frames.items.len - 1 - depth];
                const arity: usize = if (target.kind == .loop) 0 else target.result_count;
                const rv: ?SymVal = if (arity == 1 and stack.items.len > top.start_height)
                    stack.items[stack.items.len - 1]
                else
                    null;
                if (!top.unreachable_stack) {
                    try mergeIntoTarget(allocator, func.frame_slots, target, cur_locals, rv);
                }
            },
            .br_table => |span| {
                const idx_v = popSym(&stack, top);
                taint.taintIfAnyFp(func.frame_slots, idx_v);
                const labels = func.brTableSlice(span);
                const def_depth = labels[labels.len - 1];
                if (def_depth >= frames.items.len) return false;
                const def_target = &frames.items[frames.items.len - 1 - def_depth];
                const arity: usize = if (def_target.kind == .loop) 0 else def_target.result_count;
                const rv: ?SymVal = if (arity == 1) popSym(&stack, top) else null;
                if (!top.unreachable_stack) {
                    for (labels) |lbl| {
                        if (lbl >= frames.items.len) return false;
                        try mergeIntoTarget(allocator, func.frame_slots, &frames.items[frames.items.len - 1 - lbl], cur_locals, rv);
                    }
                }
                stack.shrinkRetainingCapacity(top.start_height);
                top.unreachable_stack = true;
            },
            .ret => {
                if (func.result_types.items.len == 1) {
                    const rv = popSym(&stack, top);
                    switch (rv) {
                        .fp_off => |o| {
                            var esc: EscapeSite = .{ .pc = pc, .in_loop = loop_depth > 0, .flush_only = true };
                            recordEscapeOffset(func.frame_slots, &esc, o);
                            try escapes.append(allocator, esc);
                        },
                        .tainted => |ts| taint.taintSet(ts),
                        .unknown, .const_i32 => {},
                    }
                }
                stack.shrinkRetainingCapacity(top.start_height);
                top.unreachable_stack = true;
            },
            .call => |c| {
                const sig = resolver.funcSig(c) orelse return false;
                var esc: EscapeSite = .{ .pc = pc, .in_loop = loop_depth > 0 };
                var has_esc = false;
                for (0..sig.params.len) |_| {
                    const arg = popSym(&stack, top);
                    switch (arg) {
                        .fp_off => |o| {
                            recordEscapeOffset(func.frame_slots, &esc, o);
                            has_esc = true;
                        },
                        .tainted => |ts| taint.taintSet(ts),
                        .unknown, .const_i32 => {},
                    }
                }
                if (has_esc) try escapes.append(allocator, esc);
                for (0..sig.results.len) |_| try stack.append(allocator, .unknown);
            },
            .call_indirect => |ci| {
                taint.taintIfAnyFp(func.frame_slots, popSym(&stack, top));
                const sig = resolver.typeSig(ci.type_idx) orelse return false;
                var esc: EscapeSite = .{ .pc = pc, .in_loop = loop_depth > 0 };
                var has_esc = false;
                for (0..sig.params.len) |_| {
                    const arg = popSym(&stack, top);
                    switch (arg) {
                        .fp_off => |o| {
                            recordEscapeOffset(func.frame_slots, &esc, o);
                            has_esc = true;
                        },
                        .tainted => |ts| taint.taintSet(ts),
                        .unknown, .const_i32 => {},
                    }
                }
                if (has_esc) try escapes.append(allocator, esc);
                for (0..sig.results.len) |_| try stack.append(allocator, .unknown);
            },
            .drop => {
                _ = popSym(&stack, top);
            },
            .select => {
                taint.taintIfAnyFp(func.frame_slots, popSym(&stack, top));
                const v2 = popSym(&stack, top);
                const v1 = popSym(&stack, top);
                try stack.append(allocator, SymVal.join(func.frame_slots, v1, v2));
            },
            .local_get => |loc| {
                try stack.append(allocator, cur_locals[loc]);
            },
            .local_set => |loc| {
                cur_locals[loc] = popSym(&stack, top);
            },
            .local_tee => |loc| {
                const v = popSym(&stack, top);
                cur_locals[loc] = v;
                try stack.append(allocator, v);
            },
            .global_get => try stack.append(allocator, .unknown),
            .global_set => {
                const v = popSym(&stack, top);
                if (v == .fp_off or v == .tainted) {
                    taint.all = true;
                    return false;
                }
            },
            .mem_load => |m| {
                const addr = popSym(&stack, top);
                switch (addr) {
                    .fp_off => |base| {
                        const width = memOpWidth(m.opcode) orelse return false;
                        const eff = std.math.add(i32, base, std.math.cast(i32, m.offset) orelse return false) catch return false;
                        if (eff < info.min_off or eff + @as(i32, @intCast(width)) > info.max_off) {
                            taint.taintOffset(func.frame_slots, base);
                        } else {
                            try accesses.append(allocator, .{ .pc = pc, .off = eff, .width = width, .kind = .load, .opcode = m.opcode });
                        }
                    },
                    .tainted => |ts| taint.taintSet(ts),
                    .unknown, .const_i32 => {},
                }
                try stack.append(allocator, .unknown);
            },
            .mem_store => |m| {
                const val = popSym(&stack, top);
                const addr = popSym(&stack, top);
                taint.taintIfAnyFp(func.frame_slots, val);
                switch (addr) {
                    .fp_off => |base| {
                        const width = memOpWidth(m.opcode) orelse return false;
                        const eff = std.math.add(i32, base, std.math.cast(i32, m.offset) orelse return false) catch return false;
                        if (eff < info.min_off or eff + @as(i32, @intCast(width)) > info.max_off) {
                            taint.taintOffset(func.frame_slots, base);
                        } else {
                            try accesses.append(allocator, .{ .pc = pc, .off = eff, .width = width, .kind = .store, .opcode = m.opcode });
                        }
                    },
                    .tainted => |ts| taint.taintSet(ts),
                    .unknown, .const_i32 => {},
                }
            },
            .memory_size => try stack.append(allocator, .unknown),
            .memory_grow => {
                taint.taintIfAnyFp(func.frame_slots, popSym(&stack, top));
                try stack.append(allocator, .unknown);
            },
            .i32_const => |c| {
                if (c.reloc == null and c.deferred == null) {
                    try stack.append(allocator, .{ .const_i32 = c.value });
                } else {
                    try stack.append(allocator, .unknown);
                }
            },
            .i64_const, .f32_const, .f64_const => try stack.append(allocator, .unknown),
            .simple => |op| {
                const arity = simpleArity(op) orelse return false;
                if (arity.pops == 2) {
                    const b = popSym(&stack, top);
                    const a = popSym(&stack, top);
                    if (op == Op.i32_add) {
                        if (a == .fp_off and b == .const_i32) {
                            if (std.math.add(i32, a.fp_off, b.const_i32)) |sum| {
                                if (sum >= info.min_off and sum <= info.max_off) {
                                    try stack.append(allocator, .{ .fp_off = sum });
                                    continue;
                                }
                            } else |_| {}
                            taint.taintOffset(func.frame_slots, a.fp_off);
                            try stack.append(allocator, .unknown);
                            continue;
                        }
                        if (b == .fp_off and a == .const_i32) {
                            if (std.math.add(i32, b.fp_off, a.const_i32)) |sum| {
                                if (sum >= info.min_off and sum <= info.max_off) {
                                    try stack.append(allocator, .{ .fp_off = sum });
                                    continue;
                                }
                            } else |_| {}
                            taint.taintOffset(func.frame_slots, b.fp_off);
                            try stack.append(allocator, .unknown);
                            continue;
                        }
                    } else if (op == Op.i32_sub and a == .fp_off and b == .const_i32) {
                        if (std.math.sub(i32, a.fp_off, b.const_i32)) |diff| {
                            if (diff >= info.min_off and diff <= info.max_off) {
                                try stack.append(allocator, .{ .fp_off = diff });
                                continue;
                            }
                        } else |_| {}
                        taint.taintOffset(func.frame_slots, a.fp_off);
                        try stack.append(allocator, .unknown);
                        continue;
                    }
                    taint.taintIfAnyFp(func.frame_slots, a);
                    taint.taintIfAnyFp(func.frame_slots, b);
                    try stack.append(allocator, .unknown);
                } else if (arity.pops == 1) {
                    const a = popSym(&stack, top);
                    if (op != Op.i32_eqz) {
                        taint.taintIfAnyFp(func.frame_slots, a);
                    }
                    try stack.append(allocator, .unknown);
                }
            },
            .prefixed => |p| {
                if (p.prefix == Op.misc_prefix) {
                    switch (p.sub_opcode) {
                        0x00...0x07 => {
                            taint.taintIfAnyFp(func.frame_slots, popSym(&stack, top));
                            try stack.append(allocator, .unknown);
                        },
                        Op.memory_copy => {
                            const len_v = popSym(&stack, top);
                            const src_v = popSym(&stack, top);
                            const dst_v = popSym(&stack, top);
                            taint.taintIfAnyFp(func.frame_slots, len_v);
                            taint.taintIfTainted(func.frame_slots, src_v);
                            taint.taintIfTainted(func.frame_slots, dst_v);
                            if (src_v == .fp_off or dst_v == .fp_off) {
                                var esc: EscapeSite = .{ .pc = pc, .in_loop = loop_depth > 0 };
                                if (src_v == .fp_off) recordEscapeOffset(func.frame_slots, &esc, src_v.fp_off);
                                if (dst_v == .fp_off) recordEscapeOffset(func.frame_slots, &esc, dst_v.fp_off);
                                try escapes.append(allocator, esc);
                            }
                        },
                        Op.memory_fill => {
                            const len_v = popSym(&stack, top);
                            const val_v = popSym(&stack, top);
                            const dst_v = popSym(&stack, top);
                            taint.taintIfAnyFp(func.frame_slots, len_v);
                            taint.taintIfAnyFp(func.frame_slots, val_v);
                            taint.taintIfTainted(func.frame_slots, dst_v);
                            if (dst_v == .fp_off) {
                                var esc: EscapeSite = .{ .pc = pc, .in_loop = loop_depth > 0 };
                                recordEscapeOffset(func.frame_slots, &esc, dst_v.fp_off);
                                try escapes.append(allocator, esc);
                            }
                        },
                        else => return false,
                    }
                } else {
                    return false;
                }
            },
        }
    }

    return true;
}

fn recordEscapeOffset(slots: []const WasmIR.FrameSlot, esc: *EscapeSite, off: i32) void {
    if (off >= 0) {
        if (findContainingSlot(slots, off)) |si| {
            for (esc.exact_slots[0..esc.exact_slot_len]) |existing| {
                if (existing == si) return;
            }
            if (esc.exact_slot_len < max_exact_escape_slots) {
                esc.exact_slots[esc.exact_slot_len] = si;
                esc.exact_slot_len += 1;
                return;
            }
        }
        if (esc.min_pos_off) |cur| {
            if (off < cur) esc.min_pos_off = off;
        } else {
            esc.min_pos_off = off;
        }
    } else {
        if (esc.min_neg_off) |cur| {
            if (off < cur) esc.min_neg_off = off;
        } else {
            esc.min_neg_off = off;
        }
    }
}

fn fieldAffectedByEscape(slots: []const WasmIR.FrameSlot, f: PromotedField, esc: EscapeSite) bool {
    if (f.off >= 0) {
        if (esc.exact_slot_len > 0) {
            if (findContainingSlot(slots, f.off)) |fi| {
                for (esc.exact_slots[0..esc.exact_slot_len]) |si| {
                    if (si == fi) return true;
                }
            }
        }
        if (esc.min_pos_off) |mpo| return f.off >= mpo;
        return false;
    } else {
        if (esc.min_neg_off) |mno| return f.off >= mno;
        return false;
    }
}

fn findFieldIdx(fields: []const PromotedField, off: i32, width: u32) ?u32 {
    for (fields, 0..) |f, i| {
        if (f.off == off and f.width == width) return @intCast(i);
    }
    return null;
}

fn findContainingIntField(fields: []const PromotedField, byte_off: i32) ?struct { fi: u32, lane: u3 } {
    for (fields, 0..) |f, i| {
        if (f.width == 4 and f.val_type == .i32 and byte_off >= f.off and byte_off < f.off + 4) {
            return .{ .fi = @intCast(i), .lane = @intCast(byte_off - f.off) };
        }
        if (f.width == 8 and f.val_type == .i64 and byte_off >= f.off and byte_off < f.off + 8) {
            return .{ .fi = @intCast(i), .lane = @intCast(byte_off - f.off) };
        }
    }
    return null;
}

fn memOpWidth(op: u8) ?u32 {
    const table = comptime blk: {
        var t: [256]?u32 = @splat(null);
        for ([_]u8{ Op.i32_load8_s, Op.i32_load8_u, Op.i64_load8_s, Op.i64_load8_u, Op.i32_store8, Op.i64_store8 }) |k| t[k] = 1;
        for ([_]u8{ Op.i32_load16_s, Op.i32_load16_u, Op.i64_load16_s, Op.i64_load16_u, Op.i32_store16, Op.i64_store16 }) |k| t[k] = 2;
        for ([_]u8{ Op.i32_load, Op.f32_load, Op.i64_load32_s, Op.i64_load32_u, Op.i32_store, Op.f32_store, Op.i64_store32 }) |k| t[k] = 4;
        for ([_]u8{ Op.i64_load, Op.f64_load, Op.i64_store, Op.f64_store }) |k| t[k] = 8;
        break :blk t;
    };
    return table[op];
}

fn chooseFieldValType(width: u32, group: []const FrameAccess) ?ValType {
    switch (width) {
        1 => {
            for (group) |a| {
                if (a.opcode != Op.i32_load8_u and a.opcode != Op.i32_load8_s and a.opcode != Op.i32_store8) return null;
            }
            return .i32;
        },
        2 => {
            for (group) |a| {
                if (a.opcode != Op.i32_load16_u and a.opcode != Op.i32_load16_s and a.opcode != Op.i32_store16) return null;
            }
            return .i32;
        },
        4 => {
            var all_f32 = true;
            for (group) |a| {
                if (a.opcode == Op.f32_load or a.opcode == Op.f32_store) {
                    continue;
                } else if (a.opcode == Op.i32_load or a.opcode == Op.i32_store or
                    a.opcode == Op.i64_load32_u or a.opcode == Op.i64_load32_s or a.opcode == Op.i64_store32)
                {
                    all_f32 = false;
                } else {
                    return null;
                }
            }
            return if (all_f32) .f32 else .i32;
        },
        8 => {
            var all_f64 = true;
            for (group) |a| {
                if (a.opcode == Op.f64_load or a.opcode == Op.f64_store) {
                    continue;
                } else if (a.opcode == Op.i64_load or a.opcode == Op.i64_store) {
                    all_f64 = false;
                } else {
                    return null;
                }
            }
            return if (all_f64) .f64 else .i64;
        },
        else => return null,
    }
}

fn appendLoadViewConversion(allocator: Allocator, out: *std.ArrayList(Inst), vt: ValType, load_op: u8) Allocator.Error!void {
    if (load_op == Op.i32_load or load_op == Op.i64_load or load_op == Op.i32_load8_u or load_op == Op.i32_load16_u) {
        return;
    } else if (load_op == Op.i32_load8_s) {
        try out.append(allocator, .{ .simple = Op.i32_extend8_s });
    } else if (load_op == Op.i32_load16_s) {
        try out.append(allocator, .{ .simple = Op.i32_extend16_s });
    } else if (load_op == Op.f32_load) {
        if (vt == .i32) try out.append(allocator, .{ .simple = Op.f32_reinterpret_i32 });
    } else if (load_op == Op.f64_load) {
        if (vt == .i64) try out.append(allocator, .{ .simple = Op.f64_reinterpret_i64 });
    } else if (load_op == Op.i64_load32_u) {
        try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
    } else if (load_op == Op.i64_load32_s) {
        try out.append(allocator, .{ .simple = Op.i64_extend_i32_s });
    } else {
        unreachable; // chooseFieldValType restricts allowed load opcodes
    }
}

fn appendStoreViewConversion(allocator: Allocator, out: *std.ArrayList(Inst), vt: ValType, store_op: u8) Allocator.Error!void {
    if (store_op == Op.i32_store or store_op == Op.i64_store) {
        return;
    } else if (store_op == Op.i32_store8) {
        try out.append(allocator, .{ .i32_const = .{ .value = 0xFF } });
        try out.append(allocator, .{ .simple = Op.i32_and });
    } else if (store_op == Op.i32_store16) {
        try out.append(allocator, .{ .i32_const = .{ .value = 0xFFFF } });
        try out.append(allocator, .{ .simple = Op.i32_and });
    } else if (store_op == Op.f32_store) {
        if (vt == .i32) try out.append(allocator, .{ .simple = Op.i32_reinterpret_f32 });
    } else if (store_op == Op.f64_store) {
        if (vt == .i64) try out.append(allocator, .{ .simple = Op.i64_reinterpret_f64 });
    } else if (store_op == Op.i64_store32) {
        try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
    } else {
        unreachable; // chooseFieldValType restricts allowed store opcodes
    }
}

fn emitFlushField(allocator: Allocator, out: *std.ArrayList(Inst), fp_local: u32, f: PromotedField) Allocator.Error!void {
    try out.append(allocator, .{ .local_get = fp_local });
    const mem_off: u32 = if (f.off >= 0) @intCast(f.off) else blk: {
        try out.append(allocator, .{ .i32_const = .{ .value = -f.off } });
        try out.append(allocator, .{ .simple = Op.i32_sub });
        break :blk 0;
    };
    try out.append(allocator, .{ .local_get = f.local_idx });
    const store_op: u8 = switch (f.width) {
        1 => Op.i32_store8,
        2 => Op.i32_store16,
        4 => if (f.val_type == .f32) Op.f32_store else Op.i32_store,
        8 => if (f.val_type == .f64) Op.f64_store else Op.i64_store,
        else => unreachable, // chooseFieldValType only permits widths 1, 2, 4, 8
    };
    try out.append(allocator, .{ .mem_store = .{ .opcode = store_op, .align_log2 = 0, .offset = mem_off } });
}

fn emitReloadField(allocator: Allocator, out: *std.ArrayList(Inst), fp_local: u32, f: PromotedField) Allocator.Error!void {
    try out.append(allocator, .{ .local_get = fp_local });
    const mem_off: u32 = if (f.off >= 0) @intCast(f.off) else blk: {
        try out.append(allocator, .{ .i32_const = .{ .value = -f.off } });
        try out.append(allocator, .{ .simple = Op.i32_sub });
        break :blk 0;
    };
    const load_op: u8 = switch (f.width) {
        1 => Op.i32_load8_u,
        2 => Op.i32_load16_u,
        4 => if (f.val_type == .f32) Op.f32_load else Op.i32_load,
        8 => if (f.val_type == .f64) Op.f64_load else Op.i64_load,
        else => unreachable, // chooseFieldValType only permits widths 1, 2, 4, 8
    };
    try out.append(allocator, .{ .mem_load = .{ .opcode = load_op, .align_log2 = 0, .offset = mem_off } });
    try out.append(allocator, .{ .local_set = f.local_idx });
}

fn simpleArity(op: u8) ?struct { pops: u8 } {
    return switch (op) {
        0x45, 0x50, 0x67...0x69, 0x79...0x7B, 0x8B...0x91, 0x99...0x9F, 0xA7...0xC4 => .{ .pops = 1 },
        0x46...0x4F, 0x51...0x66, 0x6A...0x78, 0x7C...0x8A, 0x92...0x98, 0xA0...0xA6 => .{ .pops = 2 },
        else => null,
    };
}
