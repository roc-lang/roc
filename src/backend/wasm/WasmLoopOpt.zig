//! Z3-verified structured loop optimizations over `WasmIR.Func` (`WasmLoopOpt`).
//!
//! Implements formal loop versioning, bounds/overflow-check hoisting, pointer
//! strength reduction, and 4x unrolling for canonical counted WebAssembly loops:
//! - Shape A (Z3 W17): strided `i32.store8` loops with loop-invariant bounds and
//!   checked unsigned step addition (hoists bounds + overflow checks out of the
//!   loop and lowers to 4x-unrolled 32-bit pointer stores).
//! - Shape B (Z3 W18): counted 8-byte `i64.load` checked-addition reduction loops
//!   (lowers to 4x-unrolled `offset=0/8/16/24` pointer induction with exact
//!   first-overflow trap preservation).
//! - Shape C (Z3 W20 + W28): counted contiguous 1-byte / 8-byte / 16-byte fill
//!   loops (lowers zero fills to bulk-memory `memory.fill` when enabled, and
//!   non-zero 8/16-byte fills to 4x-unrolled pointer stores).
//! - Shape D (Z3 W21): counted bounds-checked `i32.load8_u == const` counting
//!   loops (lowers to 4x-unrolled branchless `offset=0/1/2/3` counting).
//! - Shape E (Z3 W25): counted 8-byte element copy loops (lowers to `memory.copy`).
//! - Shape F (Z3 W27): bidirectional branchless 8-byte merge loops (hoists empty
//!   guards + header loads and runs a tight 32-bit pointer-induction fast loop).

const std = @import("std");
const Allocator = std.mem.Allocator;
const WasmIR = @import("WasmIR.zig");
const WasmModule = @import("WasmModule.zig");
const Op = WasmModule.Op;
const Inst = WasmIR.Inst;

/// Run structured loop optimizations on `func` in place.
/// Returns `true` if any loop was transformed.
pub fn optimizeLoops(allocator: Allocator, func: *WasmIR.Func, allow_bulk_memory: bool) Allocator.Error!bool {
    const insts = func.insts.items;
    if (insts.len < 20) return false;

    const match_end = try allocator.alloc(u32, insts.len);
    defer allocator.free(match_end);
    @memset(match_end, std.math.maxInt(u32));

    const match_else = try allocator.alloc(u32, insts.len);
    defer allocator.free(match_else);
    @memset(match_else, std.math.maxInt(u32));

    var open_stack: std.ArrayList(u32) = .empty;
    defer open_stack.deinit(allocator);

    for (insts, 0..) |inst, pc| {
        switch (inst) {
            .block, .loop, .if_then => try open_stack.append(allocator, @intCast(pc)),
            .else_branch => {
                if (open_stack.items.len == 0) return false;
                match_else[open_stack.items[open_stack.items.len - 1]] = @intCast(pc);
            },
            .end => {
                if (open_stack.items.len > 0) {
                    const open_pc = open_stack.pop().?;
                    match_end[open_pc] = @intCast(pc);
                }
            },
            .nop,
            .br,
            .br_if,
            .br_table,
            .ret,
            .unreachable_op,
            .call,
            .call_indirect,
            .drop,
            .select,
            .local_get,
            .local_set,
            .local_tee,
            .global_get,
            .global_set,
            .mem_load,
            .mem_store,
            .memory_size,
            .memory_grow,
            .i32_const,
            .i64_const,
            .f32_const,
            .f64_const,
            .simple,
            .prefixed,
            => {},
        }
    }
    if (open_stack.items.len != 0) return false;

    const Insertion = struct {
        at_pc: usize,
        payload: std.ArrayList(Inst),
    };
    var insertions: std.ArrayList(Insertion) = .empty;
    defer {
        for (insertions.items) |*ins| ins.payload.deinit(allocator);
        insertions.deinit(allocator);
    }

    const n_locals = func.local_types.items.len;
    const mod_mask = try allocator.alloc(bool, n_locals);
    defer allocator.free(mod_mask);

    for (insts, 0..) |inst, loop_pc| {
        if (inst != .loop or inst.loop != .void) continue;
        const loop_end = match_end[loop_pc];
        if (loop_end == std.math.maxInt(u32)) continue;

        if (matchShapeAStridedStore(insts, loop_pc, loop_end, match_end, match_else, mod_mask)) |shape_a| {
            var code: std.ArrayList(Inst) = .empty;
            errdefer code.deinit(allocator);
            try emitShapeAFastPath(allocator, func, shape_a, &code);
            try insertions.append(allocator, .{ .at_pc = shape_a.insert_pc, .payload = code });
            continue;
        }

        if (matchShapeBCheckedSum(insts, loop_pc, loop_end, match_end, match_else, mod_mask)) |shape_b| {
            var code: std.ArrayList(Inst) = .empty;
            errdefer code.deinit(allocator);
            try emitShapeBFastPath(allocator, func, shape_b, &code);
            try insertions.append(allocator, .{ .at_pc = shape_b.insert_pc, .payload = code });
            continue;
        }

        if (allow_bulk_memory) {
            if (matchShapeCByteFill(insts, loop_pc, loop_end, match_end, match_else, mod_mask)) |shape_c| {
                var code: std.ArrayList(Inst) = .empty;
                errdefer code.deinit(allocator);
                try emitShapeCFastPath(allocator, func, shape_c, &code);
                try insertions.append(allocator, .{ .at_pc = shape_c.insert_pc, .payload = code });
                continue;
            }
            if (matchShapeECopyI64(insts, loop_pc, loop_end, match_end, match_else, mod_mask)) |shape_e| {
                var code: std.ArrayList(Inst) = .empty;
                errdefer code.deinit(allocator);
                try emitShapeEFastPath(allocator, func, shape_e, &code);
                try insertions.append(allocator, .{ .at_pc = shape_e.insert_pc, .payload = code });
                continue;
            }
        }

        if (matchShapeCWordFill(insts, loop_pc, loop_end, match_end, match_else, mod_mask)) |shape_cw| {
            var code: std.ArrayList(Inst) = .empty;
            errdefer code.deinit(allocator);
            try emitShapeCWordFastPath(allocator, func, shape_cw, allow_bulk_memory, &code);
            try insertions.append(allocator, .{ .at_pc = shape_cw.insert_pc, .payload = code });
            continue;
        }

        if (matchShapeDCountEqU8(insts, loop_pc, loop_end, match_end, match_else, mod_mask)) |shape_d| {
            var code: std.ArrayList(Inst) = .empty;
            errdefer code.deinit(allocator);
            try emitShapeDFastPath(allocator, func, shape_d, &code);
            try insertions.append(allocator, .{ .at_pc = shape_d.insert_pc, .payload = code });
            continue;
        }

        if (matchShapeFBidirMerge(insts, loop_pc, loop_end, match_end, match_else, mod_mask)) |shape_f| {
            var code: std.ArrayList(Inst) = .empty;
            errdefer code.deinit(allocator);
            try emitShapeFFastPath(allocator, func, shape_f, &code);
            try insertions.append(allocator, .{ .at_pc = shape_f.insert_pc, .payload = code });
            continue;
        }
    }

    if (insertions.items.len == 0) return false;

    var total_extra: usize = 0;
    for (insertions.items) |ins| total_extra += ins.payload.items.len;

    var out: std.ArrayList(Inst) = .empty;
    defer out.deinit(allocator);
    try out.ensureTotalCapacity(allocator, insts.len + total_extra);

    var ins_idx: usize = 0;
    for (insts, 0..) |inst, pc| {
        while (ins_idx < insertions.items.len and insertions.items[ins_idx].at_pc == pc) : (ins_idx += 1) {
            out.appendSliceAssumeCapacity(insertions.items[ins_idx].payload.items);
        }
        out.appendAssumeCapacity(inst);
    }

    func.insts.clearRetainingCapacity();
    try func.insts.appendSlice(allocator, out.items);
    return true;
}

const ShapeA = struct {
    insert_pc: usize,
    idx_loc: u32,
    limit_loc: u32,
    step_loc: u32,
    base_loc: u32,
    len_src: union(enum) {
        u32_local: u32,
        u64_local: u32,
    },
    len_u64_dst: ?u32,
    tmp_i32_dst: ?u32,
    next_loc: u32,
    val_leaf: Inst,
};

fn computeModMask(insts: []const Inst, start: usize, end: usize, mod_mask: []bool) bool {
    @memset(mod_mask, false);
    for (insts[start..end]) |sub| {
        switch (sub) {
            .loop => return false,
            .local_set => |l| if (l < mod_mask.len) {
                mod_mask[l] = true;
            },
            .local_tee => |l| if (l < mod_mask.len) {
                mod_mask[l] = true;
            },
            .nop,
            .block,
            .if_then,
            .else_branch,
            .end,
            .br,
            .br_if,
            .br_table,
            .ret,
            .unreachable_op,
            .call,
            .call_indirect,
            .drop,
            .select,
            .local_get,
            .global_get,
            .global_set,
            .mem_load,
            .mem_store,
            .memory_size,
            .memory_grow,
            .i32_const,
            .i64_const,
            .f32_const,
            .f64_const,
            .simple,
            .prefixed,
            => {},
        }
    }
    return true;
}

fn isLocalReadOutside(insts: []const Inst, start: usize, end: usize, loc: u32) bool {
    for (insts[0..start]) |inst| {
        if (inst == .local_get and inst.local_get == loc) return true;
    }
    for (insts[end..]) |inst| {
        if (inst == .local_get and inst.local_get == loc) return true;
    }
    return false;
}

fn isInvariantLocal(loc: u32, mod_mask: []const bool) bool {
    return loc < mod_mask.len and !mod_mask[loc];
}

fn isPlainZeroConst(inst: Inst) bool {
    return inst == .i32_const and inst.i32_const.reloc == null and inst.i32_const.deferred == null;
}

const CheckedAddMatch = struct {
    lhs: u32,
    rhs: u32,
    next_loc: u32,
    trap_if_pc: usize,
};

/// Match unsigned 64-bit checked addition in either operand order:
/// - `local.get a; local.get b; i64.add; local.tee next; local.get (a|b); i64.lt_u; if`
/// - `local.get (a|b); local.get a; local.get b; i64.add; local.tee next; i64.gt_u; if`
fn matchCheckedU64Add(insts: []const Inst, p: usize, limit: usize) ?CheckedAddMatch {
    if (p + 7 >= limit) return null;
    // Order 1 (emitted by `WasmCodeGen`): `(a + b) <u cmp_loc`
    if (insts[p] == .local_get and insts[p + 1] == .local_get and
        insts[p + 2] == .simple and insts[p + 2].simple == Op.i64_add and
        insts[p + 3] == .local_tee and insts[p + 4] == .local_get and
        insts[p + 5] == .simple and insts[p + 5].simple == Op.i64_lt_u)
    {
        const a = insts[p].local_get;
        const b = insts[p + 1].local_get;
        const cmp = insts[p + 4].local_get;
        if (cmp == a or cmp == b) {
            return .{ .lhs = a, .rhs = b, .next_loc = insts[p + 3].local_tee, .trap_if_pc = p + 6 };
        }
    }
    // Order 2 (flipped form): `cmp_loc >u (a + b)`
    if (insts[p] == .local_get and insts[p + 1] == .local_get and insts[p + 2] == .local_get and
        insts[p + 3] == .simple and insts[p + 3].simple == Op.i64_add and
        insts[p + 4] == .local_tee and
        insts[p + 5] == .simple and insts[p + 5].simple == Op.i64_gt_u)
    {
        const cmp = insts[p].local_get;
        const a = insts[p + 1].local_get;
        const b = insts[p + 2].local_get;
        if (cmp == a or cmp == b) {
            return .{ .lhs = a, .rhs = b, .next_loc = insts[p + 4].local_tee, .trap_if_pc = p + 6 };
        }
    }
    return null;
}

const CheckedAddOneMatch = struct {
    src: u32,
    next_loc: u32,
    trap_if_pc: usize,
};

/// Match unsigned 64-bit checked `+ 1` in either operand order:
/// - `local.get x; i64.const 1; i64.add; local.tee next; local.get x; i64.lt_u; if`
/// - `i64.const 1; local.get x; i64.add; local.tee next; local.get x; i64.lt_u; if`
/// - `local.get x; local.get x; i64.const 1; i64.add; local.tee next; i64.gt_u; if`
fn matchCheckedU64AddOne(insts: []const Inst, p: usize, limit: usize) ?CheckedAddOneMatch {
    if (p + 7 >= limit) return null;
    // Order 1a: `(x + 1) <u x`
    if (insts[p] == .local_get and insts[p + 1] == .i64_const and insts[p + 1].i64_const == 1 and
        insts[p + 2] == .simple and insts[p + 2].simple == Op.i64_add and
        insts[p + 3] == .local_tee and insts[p + 4] == .local_get and
        insts[p + 4].local_get == insts[p].local_get and
        insts[p + 5] == .simple and insts[p + 5].simple == Op.i64_lt_u)
    {
        return .{ .src = insts[p].local_get, .next_loc = insts[p + 3].local_tee, .trap_if_pc = p + 6 };
    }
    // Order 1b: `(1 + x) <u x`
    if (insts[p] == .i64_const and insts[p].i64_const == 1 and insts[p + 1] == .local_get and
        insts[p + 2] == .simple and insts[p + 2].simple == Op.i64_add and
        insts[p + 3] == .local_tee and insts[p + 4] == .local_get and
        insts[p + 4].local_get == insts[p + 1].local_get and
        insts[p + 5] == .simple and insts[p + 5].simple == Op.i64_lt_u)
    {
        return .{ .src = insts[p + 1].local_get, .next_loc = insts[p + 3].local_tee, .trap_if_pc = p + 6 };
    }
    // Order 2: `x >u (x + 1)` or `x >u (1 + x)`
    if (insts[p] == .local_get and
        insts[p + 3] == .simple and insts[p + 3].simple == Op.i64_add and
        insts[p + 4] == .local_tee and
        insts[p + 5] == .simple and insts[p + 5].simple == Op.i64_gt_u)
    {
        const x = insts[p].local_get;
        const ok = (insts[p + 1] == .local_get and insts[p + 1].local_get == x and insts[p + 2] == .i64_const and insts[p + 2].i64_const == 1) or
            (insts[p + 1] == .i64_const and insts[p + 1].i64_const == 1 and insts[p + 2] == .local_get and insts[p + 2].local_get == x);
        if (ok) {
            return .{ .src = x, .next_loc = insts[p + 4].local_tee, .trap_if_pc = p + 6 };
        }
    }
    return null;
}

fn isFlatTrapIf(insts: []const Inst, if_pc: usize, match_end: []const u32, match_else: []const u32) ?usize {
    if (if_pc >= insts.len or insts[if_pc] != .if_then or insts[if_pc].if_then != .void) return null;
    if (match_else[if_pc] != std.math.maxInt(u32)) return null;
    const end_pc = match_end[if_pc];
    if (end_pc == std.math.maxInt(u32) or end_pc <= if_pc + 1) return null;
    if (insts[end_pc - 1] != .unreachable_op) return null;
    for (insts[if_pc + 1 .. end_pc]) |inst| {
        switch (inst) {
            .block, .loop, .if_then, .else_branch, .end, .br, .br_if, .br_table => return null,
            .nop,
            .ret,
            .unreachable_op,
            .call,
            .call_indirect,
            .drop,
            .select,
            .local_get,
            .local_set,
            .local_tee,
            .global_get,
            .global_set,
            .mem_load,
            .mem_store,
            .memory_size,
            .memory_grow,
            .i32_const,
            .i64_const,
            .f32_const,
            .f64_const,
            .simple,
            .prefixed,
            => {},
        }
    }
    return end_pc;
}

/// Match Z3 W17 strided `i32.store8` loop (e.g. Sieve of Eratosthenes inner marking loop).
fn matchShapeAStridedStore(
    insts: []const Inst,
    loop_pc: usize,
    loop_end: usize,
    match_end: []const u32,
    match_else: []const u32,
    mod_mask: []bool,
) ?ShapeA {
    // Expect header: `local.get A; local.get B; (i64.ge_u | i64.le_u); if .void`
    if (loop_pc + 5 >= loop_end) return null;
    const a_inst = insts[loop_pc + 1];
    const b_inst = insts[loop_pc + 2];
    const cmp_inst = insts[loop_pc + 3];
    const if_pc = loop_pc + 4;
    if (a_inst != .local_get or b_inst != .local_get or cmp_inst != .simple) return null;
    if (insts[if_pc] != .if_then or insts[if_pc].if_then != .void) return null;

    const hdr_end = match_end[if_pc];
    if (hdr_end == std.math.maxInt(u32) or hdr_end >= loop_end) return null;
    const hdr_else = match_else[if_pc];
    const then_end: usize = if (hdr_else != std.math.maxInt(u32)) hdr_else else hdr_end;

    var idx_loc: u32 = 0;
    var limit_loc: u32 = 0;
    if (cmp_inst.simple == Op.i64_ge_u) {
        limit_loc = a_inst.local_get;
        idx_loc = b_inst.local_get;
    } else if (cmp_inst.simple == Op.i64_le_u) {
        idx_loc = a_inst.local_get;
        limit_loc = b_inst.local_get;
    } else {
        return null;
    }
    if (idx_loc == limit_loc) return null;

    var p = if_pc + 1;
    // Optional `len64 = i64.extend_i32_u(len32)`
    var len_u32: ?u32 = null;
    var len_u64: ?u32 = null;
    if (p + 3 < then_end and
        insts[p] == .local_get and
        insts[p + 1] == .simple and insts[p + 1].simple == Op.i64_extend_i32_u and
        insts[p + 2] == .local_set)
    {
        len_u32 = insts[p].local_get;
        len_u64 = insts[p + 2].local_set;
        p += 3;
    }

    // Bounds check: `(len >u idx | idx <u len); if .void`
    if (p + 4 >= then_end) return null;
    var blen: u32 = 0;
    if (insts[p] == .local_get and insts[p + 1] == .local_get and insts[p + 2] == .simple and insts[p + 3] == .if_then and insts[p + 3].if_then == .void) {
        const l0 = insts[p].local_get;
        const l1 = insts[p + 1].local_get;
        const bcmp = insts[p + 2].simple;
        if (bcmp == Op.i64_gt_u and l1 == idx_loc) {
            blen = l0;
        } else if (bcmp == Op.i64_lt_u and l0 == idx_loc) {
            blen = l1;
        } else {
            return null;
        }
        p += 3;
    } else {
        return null;
    }

    const bounds_if_pc = p;
    const bounds_end = match_end[bounds_if_pc];
    if (bounds_end == std.math.maxInt(u32) or bounds_end >= then_end) return null;
    const bounds_else = match_else[bounds_if_pc];
    const inner_end: usize = if (bounds_else != std.math.maxInt(u32)) bounds_else else bounds_end;

    // Compute invariance strictly over the taken fast-path loop body (`if_pc + 1 .. inner_end`),
    // excluding `<exit_body>` (which runs once after loop exit and may update outer loop vars).
    if (!computeModMask(insts, if_pc + 1, inner_end, mod_mask)) return null;
    if (!isInvariantLocal(limit_loc, mod_mask)) return null;

    var resolved_len_src: @FieldType(ShapeA, "len_src") = undefined;
    var len_u64_dst: ?u32 = null;
    if (len_u64 != null and blen == len_u64.?) {
        if (!isInvariantLocal(len_u32.?, mod_mask)) return null;
        resolved_len_src = .{ .u32_local = len_u32.? };
        len_u64_dst = len_u64;
    } else if (isInvariantLocal(blen, mod_mask)) {
        resolved_len_src = .{ .u64_local = blen };
    } else {
        return null;
    }

    // Inside bounds-checked `then`:
    //   1) `idx32 = i32.wrap_i64(idx)` (optional `local.set tmp`) + `i32.add(idx32, base)`
    //   2) `<val_leaf>; i32.store8 offset=0`
    var q = bounds_if_pc + 1;
    var base_loc: u32 = 0;
    var tmp_i32_dst: ?u32 = null;
    if (q + 6 < inner_end and
        insts[q] == .local_get and insts[q].local_get == idx_loc and
        insts[q + 1] == .simple and insts[q + 1].simple == Op.i32_wrap_i64 and
        insts[q + 2] == .local_set)
    {
        const tmp_i32 = insts[q + 2].local_set;
        tmp_i32_dst = tmp_i32;
        q += 3;
        if (q + 3 >= inner_end) return null;
        if (insts[q] == .local_get and insts[q + 1] == .local_get and insts[q + 2] == .simple and insts[q + 2].simple == Op.i32_add) {
            if (insts[q].local_get == tmp_i32) {
                base_loc = insts[q + 1].local_get;
            } else if (insts[q + 1].local_get == tmp_i32) {
                base_loc = insts[q].local_get;
            } else {
                return null;
            }
            q += 3;
        } else {
            return null;
        }
    } else if (q + 4 < inner_end and
        insts[q] == .local_get and insts[q].local_get == idx_loc and
        insts[q + 1] == .simple and insts[q + 1].simple == Op.i32_wrap_i64 and
        insts[q + 2] == .local_get and
        insts[q + 3] == .simple and insts[q + 3].simple == Op.i32_add)
    {
        base_loc = insts[q + 2].local_get;
        q += 4;
    } else if (q + 4 < inner_end and
        insts[q] == .local_get and
        insts[q + 1] == .local_get and insts[q + 1].local_get == idx_loc and
        insts[q + 2] == .simple and insts[q + 2].simple == Op.i32_wrap_i64 and
        insts[q + 3] == .simple and insts[q + 3].simple == Op.i32_add)
    {
        base_loc = insts[q].local_get;
        q += 4;
    } else {
        return null;
    }
    if (!isInvariantLocal(base_loc, mod_mask)) return null;

    if (q + 2 >= inner_end) return null;
    const val_leaf = insts[q];
    if (val_leaf == .local_get) {
        if (!isInvariantLocal(val_leaf.local_get, mod_mask)) return null;
    } else if (!isPlainZeroConst(val_leaf)) {
        return null;
    }
    if (insts[q + 1] != .mem_store or insts[q + 1].mem_store.opcode != Op.i32_store8 or insts[q + 1].mem_store.offset != 0) return null;
    q += 2;

    // Checked `idx += step` in either `(idx + step) <u idx` or `idx >u (idx + step)` order.
    const add_m = matchCheckedU64Add(insts, q, inner_end) orelse return null;
    var step_loc: u32 = 0;
    if (add_m.lhs == idx_loc) {
        step_loc = add_m.rhs;
    } else if (add_m.rhs == idx_loc) {
        step_loc = add_m.lhs;
    } else {
        return null;
    }
    if (!isInvariantLocal(step_loc, mod_mask)) return null;
    const next_loc = add_m.next_loc;

    const trap_end = isFlatTrapIf(insts, add_m.trap_if_pc, match_end, match_else) orelse return null;
    q = trap_end + 1;

    // Expect `local.get next; local.set idx; br 2` right at `inner_end`
    // (`bounds_if` is depth 0, `header if` is depth 1, enclosing `loop` is depth 2).
    if (q + 3 != inner_end) return null;
    if (insts[q] != .local_get or insts[q].local_get != next_loc) return null;
    if (insts[q + 1] != .local_set or insts[q + 1].local_set != idx_loc) return null;
    if (insts[q + 2] != .br or insts[q + 2].br != 2) return null;

    return .{
        .insert_pc = if_pc + 1,
        .idx_loc = idx_loc,
        .limit_loc = limit_loc,
        .step_loc = step_loc,
        .base_loc = base_loc,
        .len_src = resolved_len_src,
        .len_u64_dst = len_u64_dst,
        .tmp_i32_dst = tmp_i32_dst,
        .next_loc = next_loc,
        .val_leaf = val_leaf,
    };
}

/// Emit the Z3 W17 guarded 4x-unrolled 32-bit strided store fast path.
/// Inserted at the start of the header `if`'s `then` branch; exits via `br 2`
/// back to the enclosing `loop` header with `$idx > $limit`.
fn emitShapeAFastPath(
    allocator: Allocator,
    func: *WasmIR.Func,
    s: ShapeA,
    out: *std.ArrayList(Inst),
) Allocator.Error!void {
    const ptr = try func.newLocal(.i32);
    const rem = try func.newLocal(.i32);
    const step32 = try func.newLocal(.i32);
    const step2 = try func.newLocal(.i32);
    const step3 = try func.newLocal(.i32);
    const step4 = try func.newLocal(.i32);

    // Guard (Z3 W17):
    //   limit <u len64 && step >u 0 && step <=u 0x7FFFFFFF && limit <=u (0xFFFFFFFF - step)
    try out.append(allocator, .{ .local_get = s.limit_loc });
    switch (s.len_src) {
        .u32_local => |l32| {
            try out.append(allocator, .{ .local_get = l32 });
            try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
        },
        .u64_local => |l64| try out.append(allocator, .{ .local_get = l64 }),
    }
    try out.append(allocator, .{ .simple = Op.i64_lt_u });

    try out.append(allocator, .{ .local_get = s.step_loc });
    try out.append(allocator, .{ .i64_const = 0 });
    try out.append(allocator, .{ .simple = Op.i64_gt_u });
    try out.append(allocator, .{ .simple = Op.i32_and });

    try out.append(allocator, .{ .local_get = s.step_loc });
    try out.append(allocator, .{ .i64_const = 0x7FFF_FFFF });
    try out.append(allocator, .{ .simple = Op.i64_le_u });
    try out.append(allocator, .{ .simple = Op.i32_and });

    try out.append(allocator, .{ .local_get = s.limit_loc });
    try out.append(allocator, .{ .i64_const = 0xFFFF_FFFF });
    try out.append(allocator, .{ .local_get = s.step_loc });
    try out.append(allocator, .{ .simple = Op.i64_sub });
    try out.append(allocator, .{ .simple = Op.i64_le_u });
    try out.append(allocator, .{ .simple = Op.i32_and });

    try out.append(allocator, .{ .if_then = .void });
    {
        // step32 = wrap(step)
        try out.append(allocator, .{ .local_get = s.step_loc });
        try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
        try out.append(allocator, .{ .local_set = step32 });

        // rem = ((wrap(limit) - wrap(idx)) /u step32) + 1
        try out.append(allocator, .{ .local_get = s.limit_loc });
        try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
        try out.append(allocator, .{ .local_get = s.idx_loc });
        try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
        try out.append(allocator, .{ .simple = Op.i32_sub });
        try out.append(allocator, .{ .local_get = step32 });
        try out.append(allocator, .{ .simple = Op.i32_div_u });
        try out.append(allocator, .{ .i32_const = .{ .value = 1 } });
        try out.append(allocator, .{ .simple = Op.i32_add });
        try out.append(allocator, .{ .local_set = rem });

        // ptr = base + wrap(idx)
        try out.append(allocator, .{ .local_get = s.base_loc });
        try out.append(allocator, .{ .local_get = s.idx_loc });
        try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
        try out.append(allocator, .{ .simple = Op.i32_add });
        try out.append(allocator, .{ .local_set = ptr });

        // 4x unrolled loop when rem >=u 4
        try out.append(allocator, .{ .local_get = rem });
        try out.append(allocator, .{ .i32_const = .{ .value = 4 } });
        try out.append(allocator, .{ .simple = Op.i32_ge_u });
        try out.append(allocator, .{ .if_then = .void });
        {
            // step2 = step32 << 1; step3 = step2 + step32; step4 = step32 << 2
            try out.append(allocator, .{ .local_get = step32 });
            try out.append(allocator, .{ .i32_const = .{ .value = 1 } });
            try out.append(allocator, .{ .simple = Op.i32_shl });
            try out.append(allocator, .{ .local_tee = step2 });
            try out.append(allocator, .{ .local_get = step32 });
            try out.append(allocator, .{ .simple = Op.i32_add });
            try out.append(allocator, .{ .local_set = step3 });
            try out.append(allocator, .{ .local_get = step32 });
            try out.append(allocator, .{ .i32_const = .{ .value = 2 } });
            try out.append(allocator, .{ .simple = Op.i32_shl });
            try out.append(allocator, .{ .local_set = step4 });

            try out.append(allocator, .{ .loop = .void });
            {
                // Store 0: ptr
                try out.append(allocator, .{ .local_get = ptr });
                try out.append(allocator, s.val_leaf);
                try out.append(allocator, .{ .mem_store = .{ .opcode = Op.i32_store8, .align_log2 = 0, .offset = 0 } });
                // Store 1: ptr + step32
                try out.append(allocator, .{ .local_get = ptr });
                try out.append(allocator, .{ .local_get = step32 });
                try out.append(allocator, .{ .simple = Op.i32_add });
                try out.append(allocator, s.val_leaf);
                try out.append(allocator, .{ .mem_store = .{ .opcode = Op.i32_store8, .align_log2 = 0, .offset = 0 } });
                // Store 2: ptr + step2
                try out.append(allocator, .{ .local_get = ptr });
                try out.append(allocator, .{ .local_get = step2 });
                try out.append(allocator, .{ .simple = Op.i32_add });
                try out.append(allocator, s.val_leaf);
                try out.append(allocator, .{ .mem_store = .{ .opcode = Op.i32_store8, .align_log2 = 0, .offset = 0 } });
                // Store 3: ptr + step3
                try out.append(allocator, .{ .local_get = ptr });
                try out.append(allocator, .{ .local_get = step3 });
                try out.append(allocator, .{ .simple = Op.i32_add });
                try out.append(allocator, s.val_leaf);
                try out.append(allocator, .{ .mem_store = .{ .opcode = Op.i32_store8, .align_log2 = 0, .offset = 0 } });

                // ptr += step4
                try out.append(allocator, .{ .local_get = ptr });
                try out.append(allocator, .{ .local_get = step4 });
                try out.append(allocator, .{ .simple = Op.i32_add });
                try out.append(allocator, .{ .local_set = ptr });

                // rem -= 4; br_if 0 (rem >=u 4)
                try out.append(allocator, .{ .local_get = rem });
                try out.append(allocator, .{ .i32_const = .{ .value = 4 } });
                try out.append(allocator, .{ .simple = Op.i32_sub });
                try out.append(allocator, .{ .local_tee = rem });
                try out.append(allocator, .{ .i32_const = .{ .value = 4 } });
                try out.append(allocator, .{ .simple = Op.i32_ge_u });
                try out.append(allocator, .{ .br_if = 0 });
            }
            try out.append(allocator, .end);
        }
        try out.append(allocator, .end);

        // 1x scalar tail loop when rem != 0
        try out.append(allocator, .{ .local_get = rem });
        try out.append(allocator, .{ .if_then = .void });
        {
            try out.append(allocator, .{ .loop = .void });
            {
                try out.append(allocator, .{ .local_get = ptr });
                try out.append(allocator, s.val_leaf);
                try out.append(allocator, .{ .mem_store = .{ .opcode = Op.i32_store8, .align_log2 = 0, .offset = 0 } });
                try out.append(allocator, .{ .local_get = ptr });
                try out.append(allocator, .{ .local_get = step32 });
                try out.append(allocator, .{ .simple = Op.i32_add });
                try out.append(allocator, .{ .local_set = ptr });
                try out.append(allocator, .{ .local_get = rem });
                try out.append(allocator, .{ .i32_const = .{ .value = 1 } });
                try out.append(allocator, .{ .simple = Op.i32_sub });
                try out.append(allocator, .{ .local_tee = rem });
                try out.append(allocator, .{ .br_if = 0 });
            }
            try out.append(allocator, .end);
        }
        try out.append(allocator, .end);

        // Restore exact post-loop locals (`idx`, `next`, `len_u64`, `tmp_i32`) so
        // every local is bit-identical to the original loop (dead writes are removed
        // immediately by `WasmOpt`'s backward liveness pass), then `br 2` back to
        // the enclosing loop header (`cond` is false -> runs original exit body).
        try out.append(allocator, .{ .local_get = ptr });
        try out.append(allocator, .{ .local_get = s.base_loc });
        try out.append(allocator, .{ .simple = Op.i32_sub });
        if (s.tmp_i32_dst) |tmp_dst| {
            try out.append(allocator, .{ .local_get = step32 });
            try out.append(allocator, .{ .simple = Op.i32_sub });
            try out.append(allocator, .{ .local_set = tmp_dst });
            try out.append(allocator, .{ .local_get = ptr });
            try out.append(allocator, .{ .local_get = s.base_loc });
            try out.append(allocator, .{ .simple = Op.i32_sub });
        }
        try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
        try out.append(allocator, .{ .local_set = s.idx_loc });
        if (s.next_loc != s.idx_loc) {
            try out.append(allocator, .{ .local_get = s.idx_loc });
            try out.append(allocator, .{ .local_set = s.next_loc });
        }
        if (s.len_u64_dst) |len_dst| {
            switch (s.len_src) {
                .u32_local => |l32| {
                    try out.append(allocator, .{ .local_get = l32 });
                    try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
                    try out.append(allocator, .{ .local_set = len_dst });
                },
                .u64_local => {},
            }
        }
        try out.append(allocator, .{ .br = 2 });
    }
    try out.append(allocator, .end);
}

const ShapeB = struct {
    insert_pc: usize,
    idx_loc: u32,
    limit_loc: u32,
    base_loc: u32,
    sum_loc: u32,
    next_sum_dst: u32,
    elem_dst: ?u32,
    tmp_i32_dst: ?u32,
    trap_slice: []const Inst,
};

/// Match Z3 W18 counted 8-byte `i64.load` checked-u64-sum loop (e.g. `list_sum_6m`).
fn matchShapeBCheckedSum(
    insts: []const Inst,
    loop_pc: usize,
    loop_end: usize,
    match_end: []const u32,
    match_else: []const u32,
    mod_mask: []bool,
) ?ShapeB {
    if (loop_pc + 12 >= loop_end) return null;
    const a_inst = insts[loop_pc + 1];
    const b_inst = insts[loop_pc + 2];
    const cmp_inst = insts[loop_pc + 3];
    const if_pc = loop_pc + 4;
    if (a_inst != .local_get or b_inst != .local_get or cmp_inst != .simple) return null;
    if (insts[if_pc] != .if_then or insts[if_pc].if_then != .void) return null;

    const hdr_end = match_end[if_pc];
    if (hdr_end == std.math.maxInt(u32) or hdr_end >= loop_end) return null;
    const hdr_else = match_else[if_pc];
    const then_end: usize = if (hdr_else != std.math.maxInt(u32)) hdr_else else hdr_end;

    // Compute invariance strictly over the taken loop body (`if_pc + 1 .. then_end`),
    // excluding `<exit_body>` (which runs once after loop exit).
    if (!computeModMask(insts, if_pc + 1, then_end, mod_mask)) return null;

    var idx_loc: u32 = 0;
    var limit_loc: u32 = 0;
    if (cmp_inst.simple == Op.i64_lt_u) {
        idx_loc = a_inst.local_get;
        limit_loc = b_inst.local_get;
    } else if (cmp_inst.simple == Op.i64_gt_u) {
        limit_loc = a_inst.local_get;
        idx_loc = b_inst.local_get;
    } else {
        return null;
    }
    if (idx_loc == limit_loc or !isInvariantLocal(limit_loc, mod_mask)) return null;

    var p = if_pc + 1;
    // Match `elem = i64.load(base + (wrap(idx) << 3))` (either add order, optional tmp_i32)
    var base_loc: u32 = 0;
    var tmp_i32_dst: ?u32 = null;
    if (p + 8 < then_end and
        insts[p] == .local_get and insts[p].local_get == idx_loc and
        insts[p + 1] == .simple and insts[p + 1].simple == Op.i32_wrap_i64 and
        insts[p + 2] == .local_set)
    {
        const tmp_i32 = insts[p + 2].local_set;
        tmp_i32_dst = tmp_i32;
        p += 3;
        if (p + 5 < then_end and
            insts[p] == .local_get and insts[p].local_get == tmp_i32 and
            insts[p + 1] == .i32_const and insts[p + 1].i32_const.value == 3 and
            insts[p + 2] == .simple and insts[p + 2].simple == Op.i32_shl and
            insts[p + 3] == .local_get and
            insts[p + 4] == .simple and insts[p + 4].simple == Op.i32_add)
        {
            base_loc = insts[p + 3].local_get;
            p += 5;
        } else if (p + 5 < then_end and
            insts[p] == .local_get and
            insts[p + 1] == .local_get and insts[p + 1].local_get == tmp_i32 and
            insts[p + 2] == .i32_const and insts[p + 2].i32_const.value == 3 and
            insts[p + 3] == .simple and insts[p + 3].simple == Op.i32_shl and
            insts[p + 4] == .simple and insts[p + 4].simple == Op.i32_add)
        {
            base_loc = insts[p].local_get;
            p += 5;
        } else {
            return null;
        }
    } else if (p + 6 < then_end and
        insts[p] == .local_get and insts[p].local_get == idx_loc and
        insts[p + 1] == .simple and insts[p + 1].simple == Op.i32_wrap_i64 and
        insts[p + 2] == .i32_const and insts[p + 2].i32_const.value == 3 and
        insts[p + 3] == .simple and insts[p + 3].simple == Op.i32_shl and
        insts[p + 4] == .local_get and
        insts[p + 5] == .simple and insts[p + 5].simple == Op.i32_add)
    {
        base_loc = insts[p + 4].local_get;
        p += 6;
    } else if (p + 6 < then_end and
        insts[p] == .local_get and
        insts[p + 1] == .local_get and insts[p + 1].local_get == idx_loc and
        insts[p + 2] == .simple and insts[p + 2].simple == Op.i32_wrap_i64 and
        insts[p + 3] == .i32_const and insts[p + 3].i32_const.value == 3 and
        insts[p + 4] == .simple and insts[p + 4].simple == Op.i32_shl and
        insts[p + 5] == .simple and insts[p + 5].simple == Op.i32_add)
    {
        base_loc = insts[p].local_get;
        p += 6;
    } else {
        return null;
    }
    if (!isInvariantLocal(base_loc, mod_mask)) return null;

    if (p + 2 >= then_end) return null;
    if (insts[p] != .mem_load or insts[p].mem_load.opcode != Op.i64_load or insts[p].mem_load.offset != 0) return null;
    if (insts[p + 1] != .local_set) return null;
    const elem_loc = insts[p + 1].local_set;
    p += 2;

    // Checked `sum += elem` in either `(sum + elem) <u sum` or `sum >u (sum + elem)` order.
    const add_m = matchCheckedU64Add(insts, p, then_end) orelse return null;
    var sum_loc: u32 = 0;
    if (add_m.lhs == elem_loc) {
        sum_loc = add_m.rhs;
    } else if (add_m.rhs == elem_loc) {
        sum_loc = add_m.lhs;
    } else {
        return null;
    }
    if (sum_loc == idx_loc or sum_loc == limit_loc or sum_loc == base_loc) return null;
    const next_sum_loc = add_m.next_loc;

    const trap_if_pc = add_m.trap_if_pc;
    const trap_end = isFlatTrapIf(insts, trap_if_pc, match_end, match_else) orelse return null;
    p = trap_end + 1;

    // Expect `local.get next_sum; local.set sum; (idx + 1 -> idx); br 1` right at `then_end`
    // (`header if` is depth 0, enclosing `loop` is depth 1).
    if (p + 7 != then_end) return null;
    if (insts[p] != .local_get or insts[p].local_get != next_sum_loc) return null;
    if (insts[p + 1] != .local_set or insts[p + 1].local_set != sum_loc) return null;
    p += 2;

    const inc_ok = (insts[p] == .local_get and insts[p].local_get == idx_loc and insts[p + 1] == .i64_const and insts[p + 1].i64_const == 1) or
        (insts[p] == .i64_const and insts[p].i64_const == 1 and insts[p + 1] == .local_get and insts[p + 1].local_get == idx_loc);
    if (!inc_ok) return null;
    if (insts[p + 2] != .simple or insts[p + 2].simple != Op.i64_add) return null;
    if (insts[p + 3] != .local_set or insts[p + 3].local_set != idx_loc) return null;
    if (insts[p + 4] != .br or insts[p + 4].br != 1) return null;

    // Restore `elem_loc` on exit only if it is referenced anywhere outside the loop body.
    const elem_dst: ?u32 = if (isLocalReadOutside(insts, if_pc + 1, then_end, elem_loc)) elem_loc else null;

    return .{
        .insert_pc = if_pc + 1,
        .idx_loc = idx_loc,
        .limit_loc = limit_loc,
        .base_loc = base_loc,
        .sum_loc = sum_loc,
        .next_sum_dst = next_sum_loc,
        .elem_dst = elem_dst,
        .tmp_i32_dst = tmp_i32_dst,
        .trap_slice = insts[trap_if_pc + 1 .. trap_end],
    };
}

/// Emit the Z3 W18 guarded 4x-unrolled pointer-induction checked-sum fast path.
fn emitShapeBFastPath(
    allocator: Allocator,
    func: *WasmIR.Func,
    s: ShapeB,
    out: *std.ArrayList(Inst),
) Allocator.Error!void {
    const ptr = try func.newLocal(.i32);
    const rem = try func.newLocal(.i32);
    const next_sum = try func.newLocal(.i64);

    // Guard (Z3 W18): `limit <=u 0x1FFFFFFF` (`idx <u limit` already holds inside `then`).
    try out.append(allocator, .{ .local_get = s.limit_loc });
    try out.append(allocator, .{ .i64_const = 0x1FFF_FFFF });
    try out.append(allocator, .{ .simple = Op.i64_le_u });
    try out.append(allocator, .{ .if_then = .void });
    {
        // block $ok { block $trap { ... br $ok } <trap_slice> }
        try out.append(allocator, .{ .block = .void }); // $ok
        try out.append(allocator, .{ .block = .void }); // $trap
        {
            // ptr = base + (wrap(idx) << 3)
            try out.append(allocator, .{ .local_get = s.base_loc });
            try out.append(allocator, .{ .local_get = s.idx_loc });
            try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
            try out.append(allocator, .{ .i32_const = .{ .value = 3 } });
            try out.append(allocator, .{ .simple = Op.i32_shl });
            try out.append(allocator, .{ .simple = Op.i32_add });
            try out.append(allocator, .{ .local_set = ptr });

            // rem = wrap(limit - idx)
            try out.append(allocator, .{ .local_get = s.limit_loc });
            try out.append(allocator, .{ .local_get = s.idx_loc });
            try out.append(allocator, .{ .simple = Op.i64_sub });
            try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
            try out.append(allocator, .{ .local_set = rem });

            // 4x unrolled loop when rem >=u 4
            try out.append(allocator, .{ .local_get = rem });
            try out.append(allocator, .{ .i32_const = .{ .value = 4 } });
            try out.append(allocator, .{ .simple = Op.i32_ge_u });
            try out.append(allocator, .{ .if_then = .void }); // depth 1 inside $trap
            {
                try out.append(allocator, .{ .loop = .void }); // depth 2 inside $trap -> br_if 2 hits $trap!
                {
                    const offsets = [_]u32{ 0, 8, 16, 24 };
                    const cur_locs = [_]u32{ s.sum_loc, next_sum, s.sum_loc, next_sum };
                    const dst_locs = [_]u32{ next_sum, s.sum_loc, next_sum, s.sum_loc };
                    for (offsets, cur_locs, dst_locs) |off, cur_l, dst_l| {
                        try out.append(allocator, .{ .local_get = cur_l });
                        try out.append(allocator, .{ .local_get = ptr });
                        try out.append(allocator, .{ .mem_load = .{ .opcode = Op.i64_load, .align_log2 = 3, .offset = off } });
                        try out.append(allocator, .{ .local_get = cur_l });
                        try out.append(allocator, .{ .simple = Op.i64_add });
                        try out.append(allocator, .{ .local_tee = dst_l });
                        try out.append(allocator, .{ .simple = Op.i64_gt_u });
                        try out.append(allocator, .{ .br_if = 2 }); // $trap
                    }
                    // ptr += 32
                    try out.append(allocator, .{ .local_get = ptr });
                    try out.append(allocator, .{ .i32_const = .{ .value = 32 } });
                    try out.append(allocator, .{ .simple = Op.i32_add });
                    try out.append(allocator, .{ .local_set = ptr });

                    // rem -= 4; br_if 0 (rem >=u 4)
                    try out.append(allocator, .{ .local_get = rem });
                    try out.append(allocator, .{ .i32_const = .{ .value = 4 } });
                    try out.append(allocator, .{ .simple = Op.i32_sub });
                    try out.append(allocator, .{ .local_tee = rem });
                    try out.append(allocator, .{ .i32_const = .{ .value = 4 } });
                    try out.append(allocator, .{ .simple = Op.i32_ge_u });
                    try out.append(allocator, .{ .br_if = 0 });
                }
                try out.append(allocator, .end);
            }
            try out.append(allocator, .end);

            // 1x scalar tail loop when rem != 0
            try out.append(allocator, .{ .local_get = rem });
            try out.append(allocator, .{ .if_then = .void });
            {
                try out.append(allocator, .{ .loop = .void }); // br_if 2 hits $trap!
                {
                    try out.append(allocator, .{ .local_get = s.sum_loc });
                    try out.append(allocator, .{ .local_get = ptr });
                    try out.append(allocator, .{ .mem_load = .{ .opcode = Op.i64_load, .align_log2 = 3, .offset = 0 } });
                    try out.append(allocator, .{ .local_get = s.sum_loc });
                    try out.append(allocator, .{ .simple = Op.i64_add });
                    try out.append(allocator, .{ .local_tee = next_sum });
                    try out.append(allocator, .{ .simple = Op.i64_gt_u });
                    try out.append(allocator, .{ .br_if = 2 }); // $trap
                    try out.append(allocator, .{ .local_get = next_sum });
                    try out.append(allocator, .{ .local_set = s.sum_loc });
                    try out.append(allocator, .{ .local_get = ptr });
                    try out.append(allocator, .{ .i32_const = .{ .value = 8 } });
                    try out.append(allocator, .{ .simple = Op.i32_add });
                    try out.append(allocator, .{ .local_set = ptr });
                    try out.append(allocator, .{ .local_get = rem });
                    try out.append(allocator, .{ .i32_const = .{ .value = 1 } });
                    try out.append(allocator, .{ .simple = Op.i32_sub });
                    try out.append(allocator, .{ .local_tee = rem });
                    try out.append(allocator, .{ .br_if = 0 });
                }
                try out.append(allocator, .end);
            }
            try out.append(allocator, .end);

            // Finished all elements: restore exact post-loop locals (`idx`, `next_sum`, `tmp_i32`)
            // and jump out of $ok. Dead writes are removed immediately by `WasmOpt` liveness.
            try out.append(allocator, .{ .local_get = s.limit_loc });
            try out.append(allocator, .{ .local_set = s.idx_loc });
            if (s.next_sum_dst != s.sum_loc) {
                try out.append(allocator, .{ .local_get = s.sum_loc });
                try out.append(allocator, .{ .local_set = s.next_sum_dst });
            }
            if (s.elem_dst) |edst| {
                try out.append(allocator, .{ .local_get = ptr });
                try out.append(allocator, .{ .i32_const = .{ .value = 8 } });
                try out.append(allocator, .{ .simple = Op.i32_sub });
                try out.append(allocator, .{ .mem_load = .{ .opcode = Op.i64_load, .align_log2 = 3, .offset = 0 } });
                try out.append(allocator, .{ .local_set = edst });
            }
            if (s.tmp_i32_dst) |tmp_dst| {
                try out.append(allocator, .{ .local_get = s.limit_loc });
                try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
                try out.append(allocator, .{ .i32_const = .{ .value = 1 } });
                try out.append(allocator, .{ .simple = Op.i32_sub });
                try out.append(allocator, .{ .local_set = tmp_dst });
            }
            try out.append(allocator, .{ .br = 1 }); // $ok
        }
        try out.append(allocator, .end); // end $trap
        try out.appendSlice(allocator, s.trap_slice);
        try out.append(allocator, .end); // end $ok
        try out.append(allocator, .{ .br = 2 }); // back to enclosing loop header
    }
    try out.append(allocator, .end);
}

const ShapeC = struct {
    insert_pc: usize,
    idx_loc: u32,
    limit_loc: u32,
    base_loc: u32,
    len32_loc: u32,
    next_len32_dst: ?u32,
    next_idx_dst: u32,
    val_leaf: Inst,
};

/// Match Z3 W20 counted contiguous byte-fill loop (e.g. `sieve_2m` array initialization):
/// `loop { if (limit >u idx | idx <u limit) { store8(base + len32, val); len32 += 1; idx = checked_add(idx, 1); br 1 } }`
fn matchShapeCByteFill(
    insts: []const Inst,
    loop_pc: usize,
    loop_end: usize,
    match_end: []const u32,
    match_else: []const u32,
    mod_mask: []bool,
) ?ShapeC {
    if (loop_pc + 14 >= loop_end) return null;
    const a_inst = insts[loop_pc + 1];
    const b_inst = insts[loop_pc + 2];
    const cmp_inst = insts[loop_pc + 3];
    const if_pc = loop_pc + 4;
    if (a_inst != .local_get or b_inst != .local_get or cmp_inst != .simple) return null;
    if (insts[if_pc] != .if_then or insts[if_pc].if_then != .void) return null;

    const hdr_end = match_end[if_pc];
    if (hdr_end == std.math.maxInt(u32) or hdr_end >= loop_end) return null;
    const hdr_else = match_else[if_pc];
    const then_end: usize = if (hdr_else != std.math.maxInt(u32)) hdr_else else hdr_end;

    if (!computeModMask(insts, if_pc + 1, then_end, mod_mask)) return null;

    var idx_loc: u32 = 0;
    var limit_loc: u32 = 0;
    if (cmp_inst.simple == Op.i64_gt_u) {
        limit_loc = a_inst.local_get;
        idx_loc = b_inst.local_get;
    } else if (cmp_inst.simple == Op.i64_lt_u) {
        idx_loc = a_inst.local_get;
        limit_loc = b_inst.local_get;
    } else {
        return null;
    }
    if (idx_loc == limit_loc or !isInvariantLocal(limit_loc, mod_mask)) return null;

    var p = if_pc + 1;
    // Match `local.get L0; local.get L1; i32.add; <val_leaf>; i32.store8 offset=0`
    if (p + 5 >= then_end) return null;
    if (insts[p] != .local_get or insts[p + 1] != .local_get) return null;
    if (insts[p + 2] != .simple or insts[p + 2].simple != Op.i32_add) return null;
    const addr_a = insts[p].local_get;
    const addr_b = insts[p + 1].local_get;
    const val_leaf = insts[p + 3];
    if (val_leaf == .local_get) {
        if (!isInvariantLocal(val_leaf.local_get, mod_mask)) return null;
    } else if (!isPlainZeroConst(val_leaf)) {
        return null;
    }
    if (insts[p + 4] != .mem_store or insts[p + 4].mem_store.opcode != Op.i32_store8 or insts[p + 4].mem_store.offset != 0) return null;
    p += 5;

    // Match `next_len32 = len32 + 1` (either order)
    if (p + 4 >= then_end) return null;
    var len32_loc: u32 = 0;
    if (insts[p] == .local_get and isPlainZeroConst(insts[p + 1]) and insts[p + 1].i32_const.value == 1) {
        len32_loc = insts[p].local_get;
    } else if (isPlainZeroConst(insts[p]) and insts[p].i32_const.value == 1 and insts[p + 1] == .local_get) {
        len32_loc = insts[p + 1].local_get;
    } else {
        return null;
    }
    if (insts[p + 2] != .simple or insts[p + 2].simple != Op.i32_add) return null;
    if (insts[p + 3] != .local_set) return null;
    const next_len32_loc = insts[p + 3].local_set;
    p += 4;

    var base_loc: u32 = 0;
    if (addr_a == len32_loc and addr_b != len32_loc) {
        base_loc = addr_b;
    } else if (addr_b == len32_loc and addr_a != len32_loc) {
        base_loc = addr_a;
    } else {
        return null;
    }
    if (!isInvariantLocal(base_loc, mod_mask)) return null;

    // Checked `idx += 1` + flat trap `if`
    const add_m = matchCheckedU64AddOne(insts, p, then_end) orelse return null;
    if (add_m.src != idx_loc) return null;
    const trap_end = isFlatTrapIf(insts, add_m.trap_if_pc, match_end, match_else) orelse return null;
    p = trap_end + 1;

    // Match tail local copies (`len32 = next_len32` if distinct, `idx = next_idx` if distinct)
    // in either order, followed by `br 1`.
    var saw_len_copy = (next_len32_loc == len32_loc);
    var saw_idx_copy = (add_m.next_loc == idx_loc);
    while (p + 2 < then_end and insts[p] == .local_get and insts[p + 1] == .local_set) {
        const src_l = insts[p].local_get;
        const dst_l = insts[p + 1].local_set;
        if (!saw_len_copy and src_l == next_len32_loc and dst_l == len32_loc) {
            saw_len_copy = true;
            p += 2;
        } else if (!saw_idx_copy and src_l == add_m.next_loc and dst_l == idx_loc) {
            saw_idx_copy = true;
            p += 2;
        } else {
            return null;
        }
    }
    if (!saw_len_copy or !saw_idx_copy) return null;
    if (p + 1 != then_end or insts[p] != .br or insts[p].br != 1) return null;

    return .{
        .insert_pc = if_pc + 1,
        .idx_loc = idx_loc,
        .limit_loc = limit_loc,
        .base_loc = base_loc,
        .len32_loc = len32_loc,
        .next_len32_dst = if (next_len32_loc != len32_loc) next_len32_loc else null,
        .next_idx_dst = add_m.next_loc,
        .val_leaf = val_leaf,
    };
}

/// Emit the Z3 W20 guarded `memory.fill` fast path for counted byte-fill loops.
fn emitShapeCFastPath(
    allocator: Allocator,
    func: *WasmIR.Func,
    s: ShapeC,
    out: *std.ArrayList(Inst),
) Allocator.Error!void {
    const dst = try func.newLocal(.i32);
    const cnt32 = try func.newLocal(.i32);
    const rem64 = try func.newLocal(.i64);

    // Guard (Z3 W20): `limit <=u 0xFFFFFFFF && (zext64(base + len32) + (limit - idx)) <=u 0xFFFFFFFF`
    try out.append(allocator, .{ .local_get = s.limit_loc });
    try out.append(allocator, .{ .i64_const = 0xFFFF_FFFF });
    try out.append(allocator, .{ .simple = Op.i64_le_u });

    try out.append(allocator, .{ .local_get = s.base_loc });
    try out.append(allocator, .{ .local_get = s.len32_loc });
    try out.append(allocator, .{ .simple = Op.i32_add });
    try out.append(allocator, .{ .local_tee = dst });
    try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
    try out.append(allocator, .{ .local_get = s.limit_loc });
    try out.append(allocator, .{ .local_get = s.idx_loc });
    try out.append(allocator, .{ .simple = Op.i64_sub });
    try out.append(allocator, .{ .local_tee = rem64 });
    try out.append(allocator, .{ .simple = Op.i64_add });
    try out.append(allocator, .{ .i64_const = 0xFFFF_FFFF });
    try out.append(allocator, .{ .simple = Op.i64_le_u });
    try out.append(allocator, .{ .simple = Op.i32_and });

    try out.append(allocator, .{ .if_then = .void });
    {
        // cnt32 = wrap(limit - idx)
        try out.append(allocator, .{ .local_get = rem64 });
        try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
        try out.append(allocator, .{ .local_tee = cnt32 });
        try out.append(allocator, .drop);

        // memory.fill(dst, val, cnt32)
        const extra_start: u32 = @intCast(func.extra_bytes.items.len);
        try func.extra_bytes.append(allocator, 0x00);
        try out.append(allocator, .{ .local_get = dst });
        try out.append(allocator, s.val_leaf);
        try out.append(allocator, .{ .local_get = cnt32 });
        try out.append(allocator, .{ .prefixed = .{
            .prefix = Op.misc_prefix,
            .sub_opcode = Op.memory_fill,
            .extra_start = extra_start,
            .extra_len = 1,
        } });

        // Restore exact post-loop locals (`len32`, `next_len32`, `idx`, `next_idx`)
        try out.append(allocator, .{ .local_get = s.len32_loc });
        try out.append(allocator, .{ .local_get = cnt32 });
        try out.append(allocator, .{ .simple = Op.i32_add });
        try out.append(allocator, .{ .local_set = s.len32_loc });
        if (s.next_len32_dst) |nlen| {
            try out.append(allocator, .{ .local_get = s.len32_loc });
            try out.append(allocator, .{ .local_set = nlen });
        }
        try out.append(allocator, .{ .local_get = s.limit_loc });
        try out.append(allocator, .{ .local_set = s.idx_loc });
        if (s.next_idx_dst != s.idx_loc) {
            try out.append(allocator, .{ .local_get = s.limit_loc });
            try out.append(allocator, .{ .local_set = s.next_idx_dst });
        }
        try out.append(allocator, .{ .br = 2 }); // back to enclosing loop header
    }
    try out.append(allocator, .end);
}

const ShapeD = struct {
    insert_pc: usize,
    idx_loc: u32,
    limit_loc: u32,
    base_loc: u32,
    cnt_loc: u32,
    next_cnt_dst: u32,
    elem_dst: u32,
    tmp_i32_dst: ?u32,
    len_src: union(enum) {
        u32_local: u32,
        u64_local: u32,
    },
    len_u64_dst: ?u32,
    target_byte: i32,
};

fn matchU64IncByOne(insts: []const Inst, p: usize, limit: usize, idx_loc: u32) ?usize {
    if (p + 4 > limit) return null;
    const ok = (insts[p] == .local_get and insts[p].local_get == idx_loc and insts[p + 1] == .i64_const and insts[p + 1].i64_const == 1) or
        (insts[p] == .i64_const and insts[p].i64_const == 1 and insts[p + 1] == .local_get and insts[p + 1].local_get == idx_loc);
    if (!ok) return null;
    if (insts[p + 2] != .simple or insts[p + 2].simple != Op.i64_add) return null;
    if (insts[p + 3] != .local_set) return null;
    const dst = insts[p + 3].local_set;
    if (dst == idx_loc) return p + 4;
    if (p + 6 <= limit and insts[p + 4] == .local_get and insts[p + 4].local_get == dst and
        insts[p + 5] == .local_set and insts[p + 5].local_set == idx_loc)
    {
        return p + 6;
    }
    return null;
}

/// Match Z3 W21 counted bounds-checked `i32.load8_u == const` counting loop
/// (e.g. `sieve_2m` prime-counting loop).
fn matchShapeDCountEqU8(
    insts: []const Inst,
    loop_pc: usize,
    loop_end: usize,
    match_end: []const u32,
    match_else: []const u32,
    mod_mask: []bool,
) ?ShapeD {
    if (loop_pc + 20 >= loop_end) return null;
    const a_inst = insts[loop_pc + 1];
    const b_inst = insts[loop_pc + 2];
    const cmp_inst = insts[loop_pc + 3];
    const if_pc = loop_pc + 4;
    if (a_inst != .local_get or b_inst != .local_get or cmp_inst != .simple) return null;
    if (insts[if_pc] != .if_then or insts[if_pc].if_then != .void) return null;

    const hdr_end = match_end[if_pc];
    if (hdr_end == std.math.maxInt(u32) or hdr_end >= loop_end) return null;
    const hdr_else = match_else[if_pc];
    const then_end: usize = if (hdr_else != std.math.maxInt(u32)) hdr_else else hdr_end;

    if (!computeModMask(insts, if_pc + 1, then_end, mod_mask)) return null;

    var idx_loc: u32 = 0;
    var limit_loc: u32 = 0;
    if (cmp_inst.simple == Op.i64_ge_u) {
        limit_loc = a_inst.local_get;
        idx_loc = b_inst.local_get;
    } else if (cmp_inst.simple == Op.i64_le_u) {
        idx_loc = a_inst.local_get;
        limit_loc = b_inst.local_get;
    } else {
        return null;
    }
    if (idx_loc == limit_loc or !isInvariantLocal(limit_loc, mod_mask)) return null;

    var p = if_pc + 1;
    // Optional `len64 = i64.extend_i32_u(len32)`
    var len_u32: ?u32 = null;
    var len_u64: ?u32 = null;
    if (p + 3 < then_end and
        insts[p] == .local_get and
        insts[p + 1] == .simple and insts[p + 1].simple == Op.i64_extend_i32_u and
        insts[p + 2] == .local_set)
    {
        len_u32 = insts[p].local_get;
        len_u64 = insts[p + 2].local_set;
        p += 3;
    }

    // Optional enclosing `block void` wrapper(s) around `get_if` (0, 1, or 2 nested blocks).
    var get_block_depth: u32 = 0;
    var outer_get_block_end: usize = 0;
    var inner_get_block_end: usize = 0;
    while (get_block_depth < 2 and p < then_end and insts[p] == .block and insts[p].block == .void) {
        const be = match_end[p];
        if (be == std.math.maxInt(u32) or be >= then_end) return null;
        if (get_block_depth == 0) outer_get_block_end = be;
        inner_get_block_end = be;
        get_block_depth += 1;
        p += 1;
    }

    // Bounds check `if (len >u idx | idx <u len)`
    if (p + 4 >= then_end) return null;
    if (insts[p] != .local_get or insts[p + 1] != .local_get or insts[p + 2] != .simple) return null;
    if (insts[p + 3] != .if_then or insts[p + 3].if_then != .void) return null;
    var blen: u32 = 0;
    if (insts[p + 2].simple == Op.i64_gt_u and insts[p + 1].local_get == idx_loc) {
        blen = insts[p].local_get;
    } else if (insts[p + 2].simple == Op.i64_lt_u and insts[p].local_get == idx_loc) {
        blen = insts[p + 1].local_get;
    } else {
        return null;
    }
    const get_if_pc = p + 3;
    const get_if_end = match_end[get_if_pc];
    const get_if_else = match_else[get_if_pc];
    if (get_if_end == std.math.maxInt(u32) or get_if_else == std.math.maxInt(u32)) return null;
    if (get_if_end >= then_end) return null;

    var resolved_len_src: @FieldType(ShapeD, "len_src") = undefined;
    var len_u64_dst: ?u32 = null;
    if (len_u64 != null and blen == len_u64.?) {
        if (!isInvariantLocal(len_u32.?, mod_mask)) return null;
        resolved_len_src = .{ .u32_local = len_u32.? };
        len_u64_dst = len_u64;
    } else if (isInvariantLocal(blen, mod_mask)) {
        resolved_len_src = .{ .u64_local = blen };
    } else {
        return null;
    }

    // Inside `get_if`'s `then` arm: `[tmp = wrap(idx);] b = i32.load8_u(base + idx32); [br 1|2]`
    var q = get_if_pc + 1;
    var base_loc: u32 = 0;
    var tmp_i32: ?u32 = null;
    if (q + 6 <= get_if_else and
        insts[q] == .local_get and insts[q].local_get == idx_loc and
        insts[q + 1] == .simple and insts[q + 1].simple == Op.i32_wrap_i64 and
        insts[q + 2] == .local_set)
    {
        const t = insts[q + 2].local_set;
        tmp_i32 = t;
        q += 3;
        if (q + 3 > get_if_else) return null;
        if (insts[q] == .local_get and insts[q + 1] == .local_get and insts[q + 2] == .simple and insts[q + 2].simple == Op.i32_add) {
            if (insts[q].local_get == t) {
                base_loc = insts[q + 1].local_get;
            } else if (insts[q + 1].local_get == t) {
                base_loc = insts[q].local_get;
            } else {
                return null;
            }
            q += 3;
        } else {
            return null;
        }
    } else if (q + 5 <= get_if_else and
        insts[q] == .local_get and insts[q].local_get == idx_loc and
        insts[q + 1] == .simple and insts[q + 1].simple == Op.i32_wrap_i64 and
        insts[q + 2] == .local_tee and
        insts[q + 3] == .local_get and insts[q + 4] == .simple and insts[q + 4].simple == Op.i32_add)
    {
        tmp_i32 = insts[q + 2].local_tee;
        base_loc = insts[q + 3].local_get;
        q += 5;
    } else if (q + 5 <= get_if_else and
        insts[q] == .local_get and insts[q + 1] == .local_get and insts[q + 1].local_get == idx_loc and
        insts[q + 2] == .simple and insts[q + 2].simple == Op.i32_wrap_i64 and
        insts[q + 3] == .local_tee and
        insts[q + 4] == .simple and insts[q + 4].simple == Op.i32_add)
    {
        base_loc = insts[q].local_get;
        tmp_i32 = insts[q + 3].local_tee;
        q += 5;
    } else if (q + 4 <= get_if_else and
        insts[q] == .local_get and insts[q].local_get == idx_loc and
        insts[q + 1] == .simple and insts[q + 1].simple == Op.i32_wrap_i64 and
        insts[q + 2] == .local_get and insts[q + 3] == .simple and insts[q + 3].simple == Op.i32_add)
    {
        base_loc = insts[q + 2].local_get;
        q += 4;
    } else if (q + 4 <= get_if_else and
        insts[q] == .local_get and insts[q + 1] == .local_get and insts[q + 1].local_get == idx_loc and
        insts[q + 2] == .simple and insts[q + 2].simple == Op.i32_wrap_i64 and
        insts[q + 3] == .simple and insts[q + 3].simple == Op.i32_add)
    {
        base_loc = insts[q].local_get;
        q += 4;
    } else {
        return null;
    }
    if (!isInvariantLocal(base_loc, mod_mask)) return null;

    if (q + 2 > get_if_else) return null;
    if (insts[q] != .mem_load or insts[q].mem_load.opcode != Op.i32_load8_u or insts[q].mem_load.offset != 0) return null;
    if (insts[q + 1] != .local_set) return null;
    const elem_loc = insts[q + 1].local_set;
    q += 2;
    if (get_block_depth > 0) {
        if (q + 1 != get_if_else or insts[q] != .br or (insts[q].br != 1 and insts[q].br != get_block_depth)) return null;
    } else {
        if (q != get_if_else) return null;
    }

    // Inside `get_if`'s `else` arm: `elem = const; [br 1|2]`
    var qe = get_if_else + 1;
    if (qe + 2 > get_if_end) return null;
    if (!isPlainZeroConst(insts[qe])) return null;
    if (insts[qe + 1] != .local_set or insts[qe + 1].local_set != elem_loc) return null;
    qe += 2;
    if (get_block_depth > 0) {
        if (qe + 1 != get_if_end or insts[qe] != .br or (insts[qe].br != 1 and insts[qe].br != get_block_depth)) return null;
        if (get_block_depth == 2) {
            // Verify outer block only wraps inner block (+ optional unreachable)
            var t_chk = inner_get_block_end + 1;
            if (t_chk < outer_get_block_end and insts[t_chk] == .unreachable_op) t_chk += 1;
            if (t_chk != outer_get_block_end) return null;
        }
        p = outer_get_block_end + 1;
    } else {
        if (qe != get_if_end) return null;
        p = get_if_end + 1;
    }

    // Match `if (elem == target_const)` or `if (elem != target_const)` (swapped arms)
    var target_byte: i32 = 0;
    var inverted_cmp = false;
    if (p + 4 <= then_end and insts[p] == .local_get and insts[p].local_get == elem_loc and
        isPlainZeroConst(insts[p + 1]) and insts[p + 2] == .simple and
        (insts[p + 2].simple == Op.i32_eq or insts[p + 2].simple == Op.i32_ne) and
        insts[p + 3] == .if_then and insts[p + 3].if_then == .void)
    {
        target_byte = insts[p + 1].i32_const.value;
        inverted_cmp = insts[p + 2].simple == Op.i32_ne;
        p += 3;
    } else if (p + 4 <= then_end and isPlainZeroConst(insts[p]) and
        insts[p + 1] == .local_get and insts[p + 1].local_get == elem_loc and
        insts[p + 2] == .simple and
        (insts[p + 2].simple == Op.i32_eq or insts[p + 2].simple == Op.i32_ne) and
        insts[p + 3] == .if_then and insts[p + 3].if_then == .void)
    {
        target_byte = insts[p].i32_const.value;
        inverted_cmp = insts[p + 2].simple == Op.i32_ne;
        p += 3;
    } else if (p + 3 <= then_end and insts[p] == .local_get and insts[p].local_get == elem_loc and
        insts[p + 1] == .simple and insts[p + 1].simple == Op.i32_eqz and
        insts[p + 2] == .if_then and insts[p + 2].if_then == .void)
    {
        target_byte = 0;
        p += 2;
    } else {
        return null;
    }
    if (target_byte < 0 or target_byte > 255) return null;

    const cmp_if_pc = p;
    const cmp_if_end = match_end[cmp_if_pc];
    const cmp_if_else = match_else[cmp_if_pc];
    if (cmp_if_end == std.math.maxInt(u32) or cmp_if_end >= then_end) return null;
    if (inverted_cmp and cmp_if_else == std.math.maxInt(u32)) return null;

    const cnt_arm_start: usize = if (inverted_cmp) cmp_if_else + 1 else cmp_if_pc + 1;
    const cnt_arm_end: usize = if (inverted_cmp) cmp_if_end else (if (cmp_if_else != std.math.maxInt(u32)) cmp_if_else else cmp_if_end);

    // Inside counting arm: checked `cnt += 1` + flat trap `if` + `cnt = next_cnt`
    var qt = cnt_arm_start;
    const add_m = matchCheckedU64AddOne(insts, qt, cnt_arm_end) orelse return null;
    const cnt_loc = add_m.src;
    if (cnt_loc == idx_loc or cnt_loc == limit_loc or cnt_loc == base_loc) return null;
    const trap_end = isFlatTrapIf(insts, add_m.trap_if_pc, match_end, match_else) orelse return null;
    qt = trap_end + 1;
    if (add_m.next_loc != cnt_loc) {
        if (qt + 2 > cnt_arm_end) return null;
        if (insts[qt] != .local_get or insts[qt].local_get != add_m.next_loc) return null;
        if (insts[qt + 1] != .local_set or insts[qt + 1].local_set != cnt_loc) return null;
        qt += 2;
    }

    if (cmp_if_else != std.math.maxInt(u32)) {
        const other_arm_start: usize = if (inverted_cmp) cmp_if_pc + 1 else cmp_if_else + 1;
        const other_arm_end: usize = if (inverted_cmp) cmp_if_else else cmp_if_end;
        // Both arms do `idx += 1; br 2`, followed by optional `unreachable` after `cmp_if_end`.
        const qt_after = matchU64IncByOne(insts, qt, cnt_arm_end, idx_loc) orelse return null;
        if (qt_after + 1 != cnt_arm_end or insts[qt_after] != .br or insts[qt_after].br != 2) return null;

        const qe_after = matchU64IncByOne(insts, other_arm_start, other_arm_end, idx_loc) orelse return null;
        if (qe_after + 1 != other_arm_end or insts[qe_after] != .br or insts[qe_after].br != 2) return null;

        var tail = cmp_if_end + 1;
        if (tail < then_end and insts[tail] == .unreachable_op) tail += 1;
        if (tail != then_end) return null;
    } else {
        // Single-arm `if (elem == target) { cnt += 1 }` followed by `idx += 1; br 1`.
        if (qt != cmp_if_end) return null;
        const tail = matchU64IncByOne(insts, cmp_if_end + 1, then_end, idx_loc) orelse return null;
        if (tail + 1 != then_end or insts[tail] != .br or insts[tail].br != 1) return null;
    }

    return .{
        .insert_pc = if_pc + 1,
        .idx_loc = idx_loc,
        .limit_loc = limit_loc,
        .base_loc = base_loc,
        .cnt_loc = cnt_loc,
        .next_cnt_dst = add_m.next_loc,
        .elem_dst = elem_loc,
        .tmp_i32_dst = tmp_i32,
        .len_src = resolved_len_src,
        .len_u64_dst = len_u64_dst,
        .target_byte = target_byte,
    };
}

/// Emit the Z3 W21 guarded 4x-unrolled branchless byte-match counting fast path.
fn emitShapeDFastPath(
    allocator: Allocator,
    func: *WasmIR.Func,
    s: ShapeD,
    out: *std.ArrayList(Inst),
) Allocator.Error!void {
    const ptr = try func.newLocal(.i32);
    const rem = try func.newLocal(.i32);
    const acc = try func.newLocal(.i32);
    const span64 = try func.newLocal(.i64);

    // Guard (Z3 W21):
    //   limit <u len64 && limit <u 0xFFFFFFFF && (zext64(base) + limit) <u 0xFFFFFFFF
    //   && cnt <=u (0xFFFFFFFFFFFFFFFF - ((limit - idx) + 1))
    try out.append(allocator, .{ .local_get = s.limit_loc });
    switch (s.len_src) {
        .u32_local => |l32| {
            try out.append(allocator, .{ .local_get = l32 });
            try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
        },
        .u64_local => |l64| try out.append(allocator, .{ .local_get = l64 }),
    }
    try out.append(allocator, .{ .simple = Op.i64_lt_u });

    try out.append(allocator, .{ .local_get = s.limit_loc });
    try out.append(allocator, .{ .i64_const = 0xFFFF_FFFF });
    try out.append(allocator, .{ .simple = Op.i64_lt_u });
    try out.append(allocator, .{ .simple = Op.i32_and });

    try out.append(allocator, .{ .local_get = s.base_loc });
    try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
    try out.append(allocator, .{ .local_get = s.limit_loc });
    try out.append(allocator, .{ .simple = Op.i64_add });
    try out.append(allocator, .{ .i64_const = 0xFFFF_FFFF });
    try out.append(allocator, .{ .simple = Op.i64_lt_u });
    try out.append(allocator, .{ .simple = Op.i32_and });

    try out.append(allocator, .{ .local_get = s.cnt_loc });
    try out.append(allocator, .{ .i64_const = -1 }); // 0xFFFFFFFFFFFFFFFF
    try out.append(allocator, .{ .local_get = s.limit_loc });
    try out.append(allocator, .{ .local_get = s.idx_loc });
    try out.append(allocator, .{ .simple = Op.i64_sub });
    try out.append(allocator, .{ .local_tee = span64 });
    try out.append(allocator, .{ .i64_const = 1 });
    try out.append(allocator, .{ .simple = Op.i64_add });
    try out.append(allocator, .{ .simple = Op.i64_sub });
    try out.append(allocator, .{ .simple = Op.i64_le_u });
    try out.append(allocator, .{ .simple = Op.i32_and });

    try out.append(allocator, .{ .if_then = .void });
    {
        // ptr = base + wrap(idx)
        try out.append(allocator, .{ .local_get = s.base_loc });
        try out.append(allocator, .{ .local_get = s.idx_loc });
        try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
        try out.append(allocator, .{ .simple = Op.i32_add });
        try out.append(allocator, .{ .local_set = ptr });

        // rem = wrap(limit - idx) + 1
        try out.append(allocator, .{ .local_get = span64 });
        try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
        try out.append(allocator, .{ .i32_const = .{ .value = 1 } });
        try out.append(allocator, .{ .simple = Op.i32_add });
        try out.append(allocator, .{ .local_set = rem });

        // acc = 0
        try out.append(allocator, .{ .i32_const = .{ .value = 0 } });
        try out.append(allocator, .{ .local_set = acc });

        // 4x unrolled branchless loop when rem >=u 4
        try out.append(allocator, .{ .local_get = rem });
        try out.append(allocator, .{ .i32_const = .{ .value = 4 } });
        try out.append(allocator, .{ .simple = Op.i32_ge_u });
        try out.append(allocator, .{ .if_then = .void });
        {
            try out.append(allocator, .{ .loop = .void });
            {
                try out.append(allocator, .{ .local_get = acc });
                for ([_]u32{ 0, 1, 2, 3 }) |off| {
                    try out.append(allocator, .{ .local_get = ptr });
                    try out.append(allocator, .{ .mem_load = .{ .opcode = Op.i32_load8_u, .align_log2 = 0, .offset = off } });
                    if (s.target_byte == 0) {
                        try out.append(allocator, .{ .simple = Op.i32_eqz });
                    } else {
                        try out.append(allocator, .{ .i32_const = .{ .value = s.target_byte } });
                        try out.append(allocator, .{ .simple = Op.i32_eq });
                    }
                    try out.append(allocator, .{ .simple = Op.i32_add });
                }
                try out.append(allocator, .{ .local_set = acc });

                try out.append(allocator, .{ .local_get = ptr });
                try out.append(allocator, .{ .i32_const = .{ .value = 4 } });
                try out.append(allocator, .{ .simple = Op.i32_add });
                try out.append(allocator, .{ .local_set = ptr });

                try out.append(allocator, .{ .local_get = rem });
                try out.append(allocator, .{ .i32_const = .{ .value = 4 } });
                try out.append(allocator, .{ .simple = Op.i32_sub });
                try out.append(allocator, .{ .local_tee = rem });
                try out.append(allocator, .{ .i32_const = .{ .value = 4 } });
                try out.append(allocator, .{ .simple = Op.i32_ge_u });
                try out.append(allocator, .{ .br_if = 0 });
            }
            try out.append(allocator, .end);
        }
        try out.append(allocator, .end);

        // 1x scalar tail loop when rem != 0
        try out.append(allocator, .{ .local_get = rem });
        try out.append(allocator, .{ .if_then = .void });
        {
            try out.append(allocator, .{ .loop = .void });
            {
                try out.append(allocator, .{ .local_get = acc });
                try out.append(allocator, .{ .local_get = ptr });
                try out.append(allocator, .{ .mem_load = .{ .opcode = Op.i32_load8_u, .align_log2 = 0, .offset = 0 } });
                if (s.target_byte == 0) {
                    try out.append(allocator, .{ .simple = Op.i32_eqz });
                } else {
                    try out.append(allocator, .{ .i32_const = .{ .value = s.target_byte } });
                    try out.append(allocator, .{ .simple = Op.i32_eq });
                }
                try out.append(allocator, .{ .simple = Op.i32_add });
                try out.append(allocator, .{ .local_set = acc });

                try out.append(allocator, .{ .local_get = ptr });
                try out.append(allocator, .{ .i32_const = .{ .value = 1 } });
                try out.append(allocator, .{ .simple = Op.i32_add });
                try out.append(allocator, .{ .local_set = ptr });

                try out.append(allocator, .{ .local_get = rem });
                try out.append(allocator, .{ .i32_const = .{ .value = 1 } });
                try out.append(allocator, .{ .simple = Op.i32_sub });
                try out.append(allocator, .{ .local_tee = rem });
                try out.append(allocator, .{ .br_if = 0 });
            }
            try out.append(allocator, .end);
        }
        try out.append(allocator, .end);

        // Restore exact post-loop locals (`cnt`, `next_cnt`, `idx`, `elem`, `tmp_i32`, `len_u64`)
        try out.append(allocator, .{ .local_get = s.cnt_loc });
        try out.append(allocator, .{ .local_get = acc });
        try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
        try out.append(allocator, .{ .simple = Op.i64_add });
        try out.append(allocator, .{ .local_set = s.cnt_loc });
        if (s.next_cnt_dst != s.cnt_loc) {
            try out.append(allocator, .{ .local_get = s.cnt_loc });
            try out.append(allocator, .{ .local_set = s.next_cnt_dst });
        }
        try out.append(allocator, .{ .local_get = ptr });
        try out.append(allocator, .{ .i32_const = .{ .value = 1 } });
        try out.append(allocator, .{ .simple = Op.i32_sub });
        try out.append(allocator, .{ .mem_load = .{ .opcode = Op.i32_load8_u, .align_log2 = 0, .offset = 0 } });
        try out.append(allocator, .{ .local_set = s.elem_dst });
        if (s.tmp_i32_dst) |tmp_dst| {
            try out.append(allocator, .{ .local_get = s.limit_loc });
            try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
            try out.append(allocator, .{ .local_set = tmp_dst });
        }
        try out.append(allocator, .{ .local_get = s.limit_loc });
        try out.append(allocator, .{ .i64_const = 1 });
        try out.append(allocator, .{ .simple = Op.i64_add });
        try out.append(allocator, .{ .local_set = s.idx_loc });
        if (s.len_u64_dst) |len_dst| {
            switch (s.len_src) {
                .u32_local => |l32| {
                    try out.append(allocator, .{ .local_get = l32 });
                    try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
                    try out.append(allocator, .{ .local_set = len_dst });
                },
                .u64_local => {},
            }
        }
        try out.append(allocator, .{ .br = 2 }); // back to enclosing loop header
    }
    try out.append(allocator, .end);
}

const ShapeE = struct {
    insert_pc: usize,
    idx_loc: u32,
    limit_loc: u32,
    src_base: u32,
    dst_base: u32,
    src_off: ?u32,
    dst_off: ?u32,
    src_idx_tmp: ?u32,
    dst_idx_tmp: ?u32,
    src_tmp32: ?u32,
    dst_tmp32: ?u32,
    val_loc: u32,
};

const IdxBinding = struct {
    dst_loc: u32,
    off_loc: ?u32,
};

fn matchOptionalIdxBinding(insts: []const Inst, p: usize, limit: usize, idx_loc: u32, mod_mask: []const bool) ?struct { binding: IdxBinding, next_p: usize } {
    // Form 1: `local.get idx; local.set tmp`
    if (p + 2 <= limit and insts[p] == .local_get and insts[p].local_get == idx_loc and insts[p + 1] == .local_set) {
        const dst = insts[p + 1].local_set;
        if (dst != idx_loc) {
            return .{ .binding = .{ .dst_loc = dst, .off_loc = null }, .next_p = p + 2 };
        }
    }
    // Form 2: `local.get a; local.get b; i64.add; local.set tmp` where one is `idx` and the other is invariant
    if (p + 4 <= limit and insts[p] == .local_get and insts[p + 1] == .local_get and
        insts[p + 2] == .simple and insts[p + 2].simple == Op.i64_add and insts[p + 3] == .local_set)
    {
        const a = insts[p].local_get;
        const b = insts[p + 1].local_get;
        const dst = insts[p + 3].local_set;
        if (dst != idx_loc) {
            if (a == idx_loc and b != idx_loc and isInvariantLocal(b, mod_mask)) {
                return .{ .binding = .{ .dst_loc = dst, .off_loc = b }, .next_p = p + 4 };
            }
            if (b == idx_loc and a != idx_loc and isInvariantLocal(a, mod_mask)) {
                return .{ .binding = .{ .dst_loc = dst, .off_loc = a }, .next_p = p + 4 };
            }
        }
    }
    return null;
}

const Shl3AddrMatch = struct {
    idx_loc: u32,
    base_loc: u32,
    tmp32: ?u32,
    next_p: usize,
};

fn matchShl3Addr(insts: []const Inst, p: usize, limit: usize) ?Shl3AddrMatch {
    // Pattern A: `t = wrap(idx); (t << 3) + base` or `base + (t << 3)`
    if (p + 8 <= limit and insts[p] == .local_get and
        insts[p + 1] == .simple and insts[p + 1].simple == Op.i32_wrap_i64 and
        insts[p + 2] == .local_set)
    {
        const idx_l = insts[p].local_get;
        const t = insts[p + 2].local_set;
        const q = p + 3;
        if (insts[q] == .local_get and insts[q].local_get == t and
            isPlainZeroConst(insts[q + 1]) and insts[q + 1].i32_const.value == 3 and
            insts[q + 2] == .simple and insts[q + 2].simple == Op.i32_shl and
            insts[q + 3] == .local_get and
            insts[q + 4] == .simple and insts[q + 4].simple == Op.i32_add)
        {
            return .{ .idx_loc = idx_l, .base_loc = insts[q + 3].local_get, .tmp32 = t, .next_p = q + 5 };
        }
        if (insts[q] == .local_get and
            insts[q + 1] == .local_get and insts[q + 1].local_get == t and
            isPlainZeroConst(insts[q + 2]) and insts[q + 2].i32_const.value == 3 and
            insts[q + 3] == .simple and insts[q + 3].simple == Op.i32_shl and
            insts[q + 4] == .simple and insts[q + 4].simple == Op.i32_add)
        {
            return .{ .idx_loc = idx_l, .base_loc = insts[q].local_get, .tmp32 = t, .next_p = q + 5 };
        }
    }
    // Pattern B (inline wrap, optional `local.tee t`): `(wrap(idx) << 3) + base` or `base + (wrap(idx) << 3)`
    if (p + 7 <= limit and insts[p] == .local_get and
        insts[p + 1] == .simple and insts[p + 1].simple == Op.i32_wrap_i64 and
        insts[p + 2] == .local_tee and
        isPlainZeroConst(insts[p + 3]) and insts[p + 3].i32_const.value == 3 and
        insts[p + 4] == .simple and insts[p + 4].simple == Op.i32_shl and
        insts[p + 5] == .local_get and
        insts[p + 6] == .simple and insts[p + 6].simple == Op.i32_add)
    {
        return .{ .idx_loc = insts[p].local_get, .base_loc = insts[p + 5].local_get, .tmp32 = insts[p + 2].local_tee, .next_p = p + 7 };
    }
    if (p + 7 <= limit and insts[p] == .local_get and
        insts[p + 1] == .local_get and
        insts[p + 2] == .simple and insts[p + 2].simple == Op.i32_wrap_i64 and
        insts[p + 3] == .local_tee and
        isPlainZeroConst(insts[p + 4]) and insts[p + 4].i32_const.value == 3 and
        insts[p + 5] == .simple and insts[p + 5].simple == Op.i32_shl and
        insts[p + 6] == .simple and insts[p + 6].simple == Op.i32_add)
    {
        return .{ .idx_loc = insts[p + 1].local_get, .base_loc = insts[p].local_get, .tmp32 = insts[p + 3].local_tee, .next_p = p + 7 };
    }
    if (p + 6 <= limit and insts[p] == .local_get and
        insts[p + 1] == .simple and insts[p + 1].simple == Op.i32_wrap_i64 and
        isPlainZeroConst(insts[p + 2]) and insts[p + 2].i32_const.value == 3 and
        insts[p + 3] == .simple and insts[p + 3].simple == Op.i32_shl and
        insts[p + 4] == .local_get and
        insts[p + 5] == .simple and insts[p + 5].simple == Op.i32_add)
    {
        return .{ .idx_loc = insts[p].local_get, .base_loc = insts[p + 4].local_get, .tmp32 = null, .next_p = p + 6 };
    }
    if (p + 6 <= limit and insts[p] == .local_get and
        insts[p + 1] == .local_get and
        insts[p + 2] == .simple and insts[p + 2].simple == Op.i32_wrap_i64 and
        isPlainZeroConst(insts[p + 3]) and insts[p + 3].i32_const.value == 3 and
        insts[p + 4] == .simple and insts[p + 4].simple == Op.i32_shl and
        insts[p + 5] == .simple and insts[p + 5].simple == Op.i32_add)
    {
        return .{ .idx_loc = insts[p + 1].local_get, .base_loc = insts[p].local_get, .tmp32 = null, .next_p = p + 6 };
    }
    return null;
}

/// Match Z3 W25 counted 8-byte element copy loop (e.g. glidesort buffer copy loops):
/// `loop { if (idx <u limit | limit >u idx) { store64(dst + ((idx+d_off)<<3), load64(src + ((idx+s_off)<<3))); idx += 1; br 1 } }`
fn matchShapeECopyI64(
    insts: []const Inst,
    loop_pc: usize,
    loop_end: usize,
    match_end: []const u32,
    match_else: []const u32,
    mod_mask: []bool,
) ?ShapeE {
    if (loop_pc + 18 >= loop_end) return null;
    const a_inst = insts[loop_pc + 1];
    const b_inst = insts[loop_pc + 2];
    const cmp_inst = insts[loop_pc + 3];
    const if_pc = loop_pc + 4;
    if (a_inst != .local_get or b_inst != .local_get or cmp_inst != .simple) return null;
    if (insts[if_pc] != .if_then or insts[if_pc].if_then != .void) return null;

    const hdr_end = match_end[if_pc];
    if (hdr_end == std.math.maxInt(u32) or hdr_end >= loop_end) return null;
    const hdr_else = match_else[if_pc];
    const then_end: usize = if (hdr_else != std.math.maxInt(u32)) hdr_else else hdr_end;

    if (!computeModMask(insts, if_pc + 1, then_end, mod_mask)) return null;

    var idx_loc: u32 = 0;
    var limit_loc: u32 = 0;
    if (cmp_inst.simple == Op.i64_lt_u) {
        idx_loc = a_inst.local_get;
        limit_loc = b_inst.local_get;
    } else if (cmp_inst.simple == Op.i64_gt_u) {
        limit_loc = a_inst.local_get;
        idx_loc = b_inst.local_get;
    } else {
        return null;
    }
    if (idx_loc == limit_loc or !isInvariantLocal(limit_loc, mod_mask)) return null;

    var p = if_pc + 1;
    var bindings: [2]IdxBinding = undefined;
    var n_bind: usize = 0;
    while (n_bind < 2) {
        if (matchOptionalIdxBinding(insts, p, then_end, idx_loc, mod_mask)) |bm| {
            bindings[n_bind] = bm.binding;
            n_bind += 1;
            p = bm.next_p;
        } else {
            break;
        }
    }

    const src_addr = matchShl3Addr(insts, p, then_end) orelse return null;
    if (!isInvariantLocal(src_addr.base_loc, mod_mask)) return null;
    p = src_addr.next_p;

    if (p + 2 >= then_end) return null;
    if (insts[p] != .mem_load or insts[p].mem_load.opcode != Op.i64_load or insts[p].mem_load.offset != 0) return null;
    if (insts[p + 1] != .local_set) return null;
    const val_loc = insts[p + 1].local_set;
    p += 2;

    const dst_addr = matchShl3Addr(insts, p, then_end) orelse return null;
    if (!isInvariantLocal(dst_addr.base_loc, mod_mask)) return null;
    p = dst_addr.next_p;

    if (p + 2 >= then_end) return null;
    if (insts[p] != .local_get or insts[p].local_get != val_loc) return null;
    if (insts[p + 1] != .mem_store or insts[p + 1].mem_store.opcode != Op.i64_store or insts[p + 1].mem_store.offset != 0) return null;
    p += 2;

    const after_inc = matchU64IncByOne(insts, p, then_end, idx_loc) orelse return null;
    if (after_inc + 1 != then_end or insts[after_inc] != .br or insts[after_inc].br != 1) return null;

    var src_off: ?u32 = null;
    var src_idx_tmp: ?u32 = null;
    if (src_addr.idx_loc == idx_loc) {
        src_off = null;
    } else {
        var found = false;
        for (bindings[0..n_bind]) |b| {
            if (b.dst_loc == src_addr.idx_loc) {
                src_off = b.off_loc;
                src_idx_tmp = b.dst_loc;
                found = true;
                break;
            }
        }
        if (!found) return null;
    }

    var dst_off: ?u32 = null;
    var dst_idx_tmp: ?u32 = null;
    if (dst_addr.idx_loc == idx_loc) {
        dst_off = null;
    } else {
        var found = false;
        for (bindings[0..n_bind]) |b| {
            if (b.dst_loc == dst_addr.idx_loc) {
                dst_off = b.off_loc;
                dst_idx_tmp = b.dst_loc;
                found = true;
                break;
            }
        }
        if (!found) return null;
    }

    return .{
        .insert_pc = if_pc + 1,
        .idx_loc = idx_loc,
        .limit_loc = limit_loc,
        .src_base = src_addr.base_loc,
        .dst_base = dst_addr.base_loc,
        .src_off = src_off,
        .dst_off = dst_off,
        .src_idx_tmp = src_idx_tmp,
        .dst_idx_tmp = dst_idx_tmp,
        .src_tmp32 = src_addr.tmp32,
        .dst_tmp32 = dst_addr.tmp32,
        .val_loc = val_loc,
    };
}

/// Emit the Z3 W25 guarded non-overlapping `memory.copy` fast path for counted 8-byte copy loops.
fn emitShapeEFastPath(
    allocator: Allocator,
    func: *WasmIR.Func,
    s: ShapeE,
    out: *std.ArrayList(Inst),
) Allocator.Error!void {
    const cnt64 = try func.newLocal(.i64);
    const bytes64 = try func.newLocal(.i64);
    const src_start64 = try func.newLocal(.i64);
    const dst_start64 = try func.newLocal(.i64);
    const src_end64 = try func.newLocal(.i64);
    const dst_end64 = try func.newLocal(.i64);
    const src_idx_i = try func.newLocal(.i64);
    const dst_idx_i = try func.newLocal(.i64);

    // cnt64 = limit - idx; bytes64 = cnt64 << 3
    // src_idx_i = idx [+ src_off]; dst_idx_i = idx [+ dst_off]
    // Guard (Z3 W25):
    //   cnt64 <=u 0x1FFFFFFF
    //   && (src_idx_i & 0xFFFFFFFF) + cnt64 <=u 0x1FFFFFFF
    //   && (dst_idx_i & 0xFFFFFFFF) + cnt64 <=u 0x1FFFFFFF
    //   && src_start64 + bytes64 <=u 0xFFFFFFFF
    //   && dst_start64 + bytes64 <=u 0xFFFFFFFF
    //   && (dst_end64 <=u src_start64 || src_end64 <=u dst_start64)
    try out.append(allocator, .{ .local_get = s.limit_loc });
    try out.append(allocator, .{ .local_get = s.idx_loc });
    try out.append(allocator, .{ .simple = Op.i64_sub });
    try out.append(allocator, .{ .local_tee = cnt64 });
    try out.append(allocator, .{ .i64_const = 0x1FFF_FFFF });
    try out.append(allocator, .{ .simple = Op.i64_le_u });

    // Compute src_idx_i and check wrap-free index range
    try out.append(allocator, .{ .local_get = s.idx_loc });
    if (s.src_off) |so| {
        try out.append(allocator, .{ .local_get = so });
        try out.append(allocator, .{ .simple = Op.i64_add });
    }
    try out.append(allocator, .{ .local_tee = src_idx_i });
    try out.append(allocator, .{ .i64_const = 0xFFFF_FFFF });
    try out.append(allocator, .{ .simple = Op.i64_and });
    try out.append(allocator, .{ .local_get = cnt64 });
    try out.append(allocator, .{ .simple = Op.i64_add });
    try out.append(allocator, .{ .i64_const = 0x1FFF_FFFF });
    try out.append(allocator, .{ .simple = Op.i64_le_u });
    try out.append(allocator, .{ .simple = Op.i32_and });

    // Compute dst_idx_i and check wrap-free index range
    try out.append(allocator, .{ .local_get = s.idx_loc });
    if (s.dst_off) |do| {
        try out.append(allocator, .{ .local_get = do });
        try out.append(allocator, .{ .simple = Op.i64_add });
    }
    try out.append(allocator, .{ .local_tee = dst_idx_i });
    try out.append(allocator, .{ .i64_const = 0xFFFF_FFFF });
    try out.append(allocator, .{ .simple = Op.i64_and });
    try out.append(allocator, .{ .local_get = cnt64 });
    try out.append(allocator, .{ .simple = Op.i64_add });
    try out.append(allocator, .{ .i64_const = 0x1FFF_FFFF });
    try out.append(allocator, .{ .simple = Op.i64_le_u });
    try out.append(allocator, .{ .simple = Op.i32_and });

    // bytes64 = cnt64 << 3
    try out.append(allocator, .{ .local_get = cnt64 });
    try out.append(allocator, .{ .i64_const = 3 });
    try out.append(allocator, .{ .simple = Op.i64_shl });
    try out.append(allocator, .{ .local_set = bytes64 });

    // src_start64 = zext64(src_base) + ((src_idx_i & 0xFFFFFFFF) << 3); src_end64 = src_start64 + bytes64 <= 0xFFFFFFFF
    try out.append(allocator, .{ .local_get = s.src_base });
    try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
    try out.append(allocator, .{ .local_get = src_idx_i });
    try out.append(allocator, .{ .i64_const = 0x1FFF_FFFF });
    try out.append(allocator, .{ .simple = Op.i64_and });
    try out.append(allocator, .{ .i64_const = 3 });
    try out.append(allocator, .{ .simple = Op.i64_shl });
    try out.append(allocator, .{ .simple = Op.i64_add });
    try out.append(allocator, .{ .local_tee = src_start64 });
    try out.append(allocator, .{ .local_get = bytes64 });
    try out.append(allocator, .{ .simple = Op.i64_add });
    try out.append(allocator, .{ .local_tee = src_end64 });
    try out.append(allocator, .{ .i64_const = 0xFFFF_FFFF });
    try out.append(allocator, .{ .simple = Op.i64_le_u });
    try out.append(allocator, .{ .simple = Op.i32_and });

    // dst_start64 = zext64(dst_base) + ((dst_idx_i & 0xFFFFFFFF) << 3); dst_end64 = dst_start64 + bytes64 <= 0xFFFFFFFF
    try out.append(allocator, .{ .local_get = s.dst_base });
    try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
    try out.append(allocator, .{ .local_get = dst_idx_i });
    try out.append(allocator, .{ .i64_const = 0x1FFF_FFFF });
    try out.append(allocator, .{ .simple = Op.i64_and });
    try out.append(allocator, .{ .i64_const = 3 });
    try out.append(allocator, .{ .simple = Op.i64_shl });
    try out.append(allocator, .{ .simple = Op.i64_add });
    try out.append(allocator, .{ .local_tee = dst_start64 });
    try out.append(allocator, .{ .local_get = bytes64 });
    try out.append(allocator, .{ .simple = Op.i64_add });
    try out.append(allocator, .{ .local_tee = dst_end64 });
    try out.append(allocator, .{ .i64_const = 0xFFFF_FFFF });
    try out.append(allocator, .{ .simple = Op.i64_le_u });
    try out.append(allocator, .{ .simple = Op.i32_and });

    // Non-overlapping: dst_end64 <=u src_start64 || src_end64 <=u dst_start64
    try out.append(allocator, .{ .local_get = dst_end64 });
    try out.append(allocator, .{ .local_get = src_start64 });
    try out.append(allocator, .{ .simple = Op.i64_le_u });
    try out.append(allocator, .{ .local_get = src_end64 });
    try out.append(allocator, .{ .local_get = dst_start64 });
    try out.append(allocator, .{ .simple = Op.i64_le_u });
    try out.append(allocator, .{ .simple = Op.i32_or });
    try out.append(allocator, .{ .simple = Op.i32_and });

    try out.append(allocator, .{ .if_then = .void });
    {
        // memory.copy(dst_start32, src_start32, bytes32)
        const extra_start: u32 = @intCast(func.extra_bytes.items.len);
        try func.extra_bytes.appendSlice(allocator, &.{ 0x00, 0x00 });
        try out.append(allocator, .{ .local_get = dst_start64 });
        try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
        try out.append(allocator, .{ .local_get = src_start64 });
        try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
        try out.append(allocator, .{ .local_get = bytes64 });
        try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
        try out.append(allocator, .{ .prefixed = .{
            .prefix = Op.misc_prefix,
            .sub_opcode = Op.memory_copy,
            .extra_start = extra_start,
            .extra_len = 2,
        } });

        // Restore exact post-loop locals (dead writes deleted immediately by WasmOpt liveness)
        try out.append(allocator, .{ .local_get = s.limit_loc });
        try out.append(allocator, .{ .local_set = s.idx_loc });
        try out.append(allocator, .{ .local_get = src_end64 });
        try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
        try out.append(allocator, .{ .i32_const = .{ .value = 8 } });
        try out.append(allocator, .{ .simple = Op.i32_sub });
        try out.append(allocator, .{ .mem_load = .{ .opcode = Op.i64_load, .align_log2 = 3, .offset = 0 } });
        try out.append(allocator, .{ .local_set = s.val_loc });
        if (s.src_idx_tmp) |st| {
            try out.append(allocator, .{ .local_get = s.limit_loc });
            try out.append(allocator, .{ .i64_const = 1 });
            try out.append(allocator, .{ .simple = Op.i64_sub });
            if (s.src_off) |so| {
                try out.append(allocator, .{ .local_get = so });
                try out.append(allocator, .{ .simple = Op.i64_add });
            }
            try out.append(allocator, .{ .local_set = st });
        }
        if (s.dst_idx_tmp) |dt| {
            try out.append(allocator, .{ .local_get = s.limit_loc });
            try out.append(allocator, .{ .i64_const = 1 });
            try out.append(allocator, .{ .simple = Op.i64_sub });
            if (s.dst_off) |do| {
                try out.append(allocator, .{ .local_get = do });
                try out.append(allocator, .{ .simple = Op.i64_add });
            }
            try out.append(allocator, .{ .local_set = dt });
        }
        if (s.src_tmp32) |t1| {
            try out.append(allocator, .{ .local_get = s.limit_loc });
            try out.append(allocator, .{ .i64_const = 1 });
            try out.append(allocator, .{ .simple = Op.i64_sub });
            if (s.src_off) |so| {
                try out.append(allocator, .{ .local_get = so });
                try out.append(allocator, .{ .simple = Op.i64_add });
            }
            try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
            try out.append(allocator, .{ .local_set = t1 });
        }
        if (s.dst_tmp32) |t2| {
            try out.append(allocator, .{ .local_get = s.limit_loc });
            try out.append(allocator, .{ .i64_const = 1 });
            try out.append(allocator, .{ .simple = Op.i64_sub });
            if (s.dst_off) |do| {
                try out.append(allocator, .{ .local_get = do });
                try out.append(allocator, .{ .simple = Op.i64_add });
            }
            try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
            try out.append(allocator, .{ .local_set = t2 });
        }
        try out.append(allocator, .{ .br = 2 }); // back to enclosing loop header
    }
    try out.append(allocator, .end);
}

const ShapeCWord = struct {
    insert_pc: usize,
    idx_loc: u32,
    limit_leaf: Inst,
    base_loc: u32,
    len32_loc: u32,
    next_len32_dst: ?u32,
    next_idx_dst: ?u32,
    addr_tmp_dst: ?u32,
    stride_shift: u3, // 3 (8B) or 4 (16B)
    val0_leaf: Inst,
    val1_leaf: ?Inst,
};

fn isInvariantI64Leaf(inst: Inst, mod_mask: []const bool) bool {
    return switch (inst) {
        .i64_const => true,
        .local_get => |l| isInvariantLocal(l, mod_mask),
        .nop,
        .block,
        .loop,
        .if_then,
        .else_branch,
        .end,
        .br,
        .br_if,
        .br_table,
        .ret,
        .unreachable_op,
        .call,
        .call_indirect,
        .drop,
        .select,
        .local_set,
        .local_tee,
        .global_get,
        .global_set,
        .mem_load,
        .mem_store,
        .memory_size,
        .memory_grow,
        .i32_const,
        .f32_const,
        .f64_const,
        .simple,
        .prefixed,
        => false,
    };
}

/// Match Z3 W28 counted contiguous 8-byte or 16-byte struct fill loop
/// (e.g. `dijkstra_512` `List.repeat(inf, 512)` and `List.repeat({0, 0}, 4100)`):
/// - `loop { if (idx <u lim | lim >u idx) { store64(base + (len32 << 3), v0); len32 += 1; idx += 1; br 1 } }`
/// - `loop { if (idx <u lim | lim >u idx) { t = base + (len32 << 4); store64(t, v0); store64+8(t, v1); len32 += 1; idx += 1; br 1 } }`
fn matchShapeCWordFill(
    insts: []const Inst,
    loop_pc: usize,
    loop_end: usize,
    match_end: []const u32,
    match_else: []const u32,
    mod_mask: []bool,
) ?ShapeCWord {
    if (loop_pc + 16 >= loop_end) return null;
    const a_inst = insts[loop_pc + 1];
    const b_inst = insts[loop_pc + 2];
    const cmp_inst = insts[loop_pc + 3];
    const if_pc = loop_pc + 4;
    if (cmp_inst != .simple) return null;
    if (insts[if_pc] != .if_then or insts[if_pc].if_then != .void) return null;

    const hdr_end = match_end[if_pc];
    if (hdr_end == std.math.maxInt(u32) or hdr_end >= loop_end) return null;
    const hdr_else = match_else[if_pc];
    const then_end: usize = if (hdr_else != std.math.maxInt(u32)) hdr_else else hdr_end;

    if (!computeModMask(insts, if_pc + 1, then_end, mod_mask)) return null;

    var idx_loc: u32 = 0;
    var limit_leaf: Inst = undefined;
    if (cmp_inst.simple == Op.i64_lt_u and a_inst == .local_get) {
        idx_loc = a_inst.local_get;
        limit_leaf = b_inst;
    } else if (cmp_inst.simple == Op.i64_gt_u and b_inst == .local_get) {
        idx_loc = b_inst.local_get;
        limit_leaf = a_inst;
    } else {
        return null;
    }
    if (!isInvariantI64Leaf(limit_leaf, mod_mask)) return null;
    if (limit_leaf == .local_get and limit_leaf.local_get == idx_loc) return null;

    var p = if_pc + 1;
    // Match address: `(len32 << shift) + base` or `base + (len32 << shift)` where `shift in {3, 4}`.
    var len32_loc: u32 = 0;
    var base_loc: u32 = 0;
    var stride_shift: u3 = 3;
    if (p + 5 < then_end and insts[p] == .local_get and
        isPlainZeroConst(insts[p + 1]) and (insts[p + 1].i32_const.value == 3 or insts[p + 1].i32_const.value == 4) and
        insts[p + 2] == .simple and insts[p + 2].simple == Op.i32_shl and
        insts[p + 3] == .local_get and
        insts[p + 4] == .simple and insts[p + 4].simple == Op.i32_add)
    {
        len32_loc = insts[p].local_get;
        stride_shift = @intCast(insts[p + 1].i32_const.value);
        base_loc = insts[p + 3].local_get;
        p += 5;
    } else if (p + 5 < then_end and insts[p] == .local_get and insts[p + 1] == .local_get and
        isPlainZeroConst(insts[p + 2]) and (insts[p + 2].i32_const.value == 3 or insts[p + 2].i32_const.value == 4) and
        insts[p + 3] == .simple and insts[p + 3].simple == Op.i32_shl and
        insts[p + 4] == .simple and insts[p + 4].simple == Op.i32_add)
    {
        base_loc = insts[p].local_get;
        len32_loc = insts[p + 1].local_get;
        stride_shift = @intCast(insts[p + 2].i32_const.value);
        p += 5;
    } else {
        return null;
    }
    if (len32_loc == base_loc or !isInvariantLocal(base_loc, mod_mask)) return null;

    var addr_tmp_dst: ?u32 = null;
    var val0_leaf: Inst = undefined;
    var val1_leaf: ?Inst = null;
    if (stride_shift == 3) {
        if (p + 2 >= then_end) return null;
        if (!isInvariantI64Leaf(insts[p], mod_mask)) return null;
        if (insts[p + 1] != .mem_store or insts[p + 1].mem_store.opcode != Op.i64_store or insts[p + 1].mem_store.offset != 0) return null;
        val0_leaf = insts[p];
        p += 2;
    } else {
        // 16-byte struct fill: `[local.tee addr_tmp | local.set addr_tmp; local.get addr_tmp]; val0; i64.store offset=0; local.get addr_tmp; val1; i64.store offset=8`
        var addr_tmp: u32 = 0;
        if (p + 6 < then_end and insts[p] == .local_tee) {
            addr_tmp = insts[p].local_tee;
            p += 1;
        } else if (p + 7 < then_end and insts[p] == .local_set and insts[p + 1] == .local_get and
            insts[p].local_set == insts[p + 1].local_get)
        {
            addr_tmp = insts[p].local_set;
            p += 2;
        } else {
            return null;
        }
        addr_tmp_dst = addr_tmp;
        if (p + 5 >= then_end) return null;
        if (!isInvariantI64Leaf(insts[p], mod_mask)) return null;
        if (insts[p + 1] != .mem_store or insts[p + 1].mem_store.opcode != Op.i64_store or insts[p + 1].mem_store.offset != 0) return null;
        if (insts[p + 2] != .local_get or insts[p + 2].local_get != addr_tmp) return null;
        if (!isInvariantI64Leaf(insts[p + 3], mod_mask)) return null;
        if (insts[p + 4] != .mem_store or insts[p + 4].mem_store.opcode != Op.i64_store or insts[p + 4].mem_store.offset != 8) return null;
        val0_leaf = insts[p];
        val1_leaf = insts[p + 3];
        p += 5;
    }

    // Match `next_len32 = len32 + 1` (either order)
    if (p + 4 >= then_end) return null;
    const len_inc_ok = (insts[p] == .local_get and insts[p].local_get == len32_loc and isPlainZeroConst(insts[p + 1]) and insts[p + 1].i32_const.value == 1) or
        (isPlainZeroConst(insts[p]) and insts[p].i32_const.value == 1 and insts[p + 1] == .local_get and insts[p + 1].local_get == len32_loc);
    if (!len_inc_ok) return null;
    if (insts[p + 2] != .simple or insts[p + 2].simple != Op.i32_add) return null;
    if (insts[p + 3] != .local_set) return null;
    const next_len32_loc = insts[p + 3].local_set;
    p += 4;

    // Match `idx += 1` (either checked or unchecked)
    var next_idx_loc: u32 = idx_loc;
    if (matchCheckedU64AddOne(insts, p, then_end)) |add_m| {
        if (add_m.src != idx_loc) return null;
        const trap_end = isFlatTrapIf(insts, add_m.trap_if_pc, match_end, match_else) orelse return null;
        next_idx_loc = add_m.next_loc;
        p = trap_end + 1;
    } else if (p + 4 < then_end and
        ((insts[p] == .local_get and insts[p].local_get == idx_loc and insts[p + 1] == .i64_const and insts[p + 1].i64_const == 1) or
            (insts[p] == .i64_const and insts[p].i64_const == 1 and insts[p + 1] == .local_get and insts[p + 1].local_get == idx_loc)) and
        insts[p + 2] == .simple and insts[p + 2].simple == Op.i64_add and
        insts[p + 3] == .local_set)
    {
        next_idx_loc = insts[p + 3].local_set;
        p += 4;
    } else {
        return null;
    }

    // Match tail local copies (`len32 = next_len32`, `idx = next_idx`) in either order, then `br 1`.
    var saw_len_copy = (next_len32_loc == len32_loc);
    var saw_idx_copy = (next_idx_loc == idx_loc);
    while (p + 2 < then_end and insts[p] == .local_get and insts[p + 1] == .local_set) {
        const src_l = insts[p].local_get;
        const dst_l = insts[p + 1].local_set;
        if (!saw_len_copy and src_l == next_len32_loc and dst_l == len32_loc) {
            saw_len_copy = true;
            p += 2;
        } else if (!saw_idx_copy and src_l == next_idx_loc and dst_l == idx_loc) {
            saw_idx_copy = true;
            p += 2;
        } else {
            return null;
        }
    }
    if (!saw_len_copy or !saw_idx_copy) return null;
    if (p + 1 != then_end or insts[p] != .br or insts[p].br != 1) return null;

    return .{
        .insert_pc = if_pc + 1,
        .idx_loc = idx_loc,
        .limit_leaf = limit_leaf,
        .base_loc = base_loc,
        .len32_loc = len32_loc,
        .next_len32_dst = if (next_len32_loc != len32_loc) next_len32_loc else null,
        .next_idx_dst = if (next_idx_loc != idx_loc) next_idx_loc else null,
        .addr_tmp_dst = addr_tmp_dst,
        .stride_shift = stride_shift,
        .val0_leaf = val0_leaf,
        .val1_leaf = val1_leaf,
    };
}

/// Emit Z3 W28 guarded fast path for counted 8-byte / 16-byte fill loops:
/// - Runtime-zero values with bulk memory enabled -> single `memory.fill`.
/// - Non-zero values -> 4x-unrolled pointer store loop + 1x scalar tail.
fn emitShapeCWordFastPath(
    allocator: Allocator,
    func: *WasmIR.Func,
    s: ShapeCWord,
    allow_bulk_memory: bool,
    out: *std.ArrayList(Inst),
) Allocator.Error!void {
    const ptr = try func.newLocal(.i32);
    const cnt32 = try func.newLocal(.i32);
    const rem = try func.newLocal(.i32);
    const cnt64 = try func.newLocal(.i64);
    const max_elems: i64 = if (s.stride_shift == 3) 0x1FFF_FFFF else 0x0FFF_FFFF;
    const stride: i32 = if (s.stride_shift == 3) 8 else 16;

    // Guard (Z3 W28):
    //   limit <=u max_elems
    //   && (zext64(len32) + (limit - idx)) <=u max_elems
    //   && (zext64(base) + ((zext64(len32) + cnt64) << shift)) <=u 0xFFFFFFFF
    try out.append(allocator, s.limit_leaf);
    try out.append(allocator, .{ .i64_const = max_elems });
    try out.append(allocator, .{ .simple = Op.i64_le_u });

    try out.append(allocator, .{ .local_get = s.len32_loc });
    try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
    try out.append(allocator, s.limit_leaf);
    try out.append(allocator, .{ .local_get = s.idx_loc });
    try out.append(allocator, .{ .simple = Op.i64_sub });
    try out.append(allocator, .{ .local_tee = cnt64 });
    try out.append(allocator, .{ .simple = Op.i64_add });
    try out.append(allocator, .{ .i64_const = max_elems });
    try out.append(allocator, .{ .simple = Op.i64_le_u });
    try out.append(allocator, .{ .simple = Op.i32_and });

    try out.append(allocator, .{ .local_get = s.base_loc });
    try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
    try out.append(allocator, .{ .local_get = s.len32_loc });
    try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
    try out.append(allocator, .{ .local_get = cnt64 });
    try out.append(allocator, .{ .simple = Op.i64_add });
    try out.append(allocator, .{ .i64_const = s.stride_shift });
    try out.append(allocator, .{ .simple = Op.i64_shl });
    try out.append(allocator, .{ .simple = Op.i64_add });
    try out.append(allocator, .{ .i64_const = 0xFFFF_FFFF });
    try out.append(allocator, .{ .simple = Op.i64_le_u });
    try out.append(allocator, .{ .simple = Op.i32_and });

    try out.append(allocator, .{ .if_then = .void });
    {
        // ptr = base + (len32 << shift); cnt32 = wrap(cnt64)
        try out.append(allocator, .{ .local_get = s.base_loc });
        try out.append(allocator, .{ .local_get = s.len32_loc });
        try out.append(allocator, .{ .i32_const = .{ .value = s.stride_shift } });
        try out.append(allocator, .{ .simple = Op.i32_shl });
        try out.append(allocator, .{ .simple = Op.i32_add });
        try out.append(allocator, .{ .local_set = ptr });

        try out.append(allocator, .{ .local_get = cnt64 });
        try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
        try out.append(allocator, .{ .local_set = cnt32 });

        if (allow_bulk_memory) {
            // Runtime check `(v0 [| v1]) == 0` -> single `memory.fill(ptr, 0, cnt32 << shift)`.
            try out.append(allocator, s.val0_leaf);
            if (s.val1_leaf) |v1| {
                try out.append(allocator, v1);
                try out.append(allocator, .{ .simple = Op.i64_or });
            }
            try out.append(allocator, .{ .simple = Op.i64_eqz });
            try out.append(allocator, .{ .if_then = .void });
            {
                const extra_start: u32 = @intCast(func.extra_bytes.items.len);
                try func.extra_bytes.append(allocator, 0x00);
                try out.append(allocator, .{ .local_get = ptr });
                try out.append(allocator, .{ .i32_const = .{ .value = 0 } });
                try out.append(allocator, .{ .local_get = cnt32 });
                try out.append(allocator, .{ .i32_const = .{ .value = s.stride_shift } });
                try out.append(allocator, .{ .simple = Op.i32_shl });
                try out.append(allocator, .{ .prefixed = .{
                    .prefix = Op.misc_prefix,
                    .sub_opcode = Op.memory_fill,
                    .extra_start = extra_start,
                    .extra_len = 1,
                } });
            }
            try out.append(allocator, .else_branch);
        }

        // Non-zero 4x unrolled pointer fill loop + 1x tail
        {
            try out.append(allocator, .{ .local_get = cnt32 });
            try out.append(allocator, .{ .local_tee = rem });
            try out.append(allocator, .{ .i32_const = .{ .value = 4 } });
            try out.append(allocator, .{ .simple = Op.i32_ge_u });
            try out.append(allocator, .{ .if_then = .void });
            {
                try out.append(allocator, .{ .loop = .void });
                {
                    var k: u32 = 0;
                    while (k < 4) : (k += 1) {
                        const off: u32 = k * @as(u32, @intCast(stride));
                        try out.append(allocator, .{ .local_get = ptr });
                        try out.append(allocator, s.val0_leaf);
                        try out.append(allocator, .{ .mem_store = .{ .opcode = Op.i64_store, .align_log2 = 0, .offset = off } });
                        if (s.val1_leaf) |v1| {
                            try out.append(allocator, .{ .local_get = ptr });
                            try out.append(allocator, v1);
                            try out.append(allocator, .{ .mem_store = .{ .opcode = Op.i64_store, .align_log2 = 0, .offset = off + 8 } });
                        }
                    }
                    try out.append(allocator, .{ .local_get = ptr });
                    try out.append(allocator, .{ .i32_const = .{ .value = stride * 4 } });
                    try out.append(allocator, .{ .simple = Op.i32_add });
                    try out.append(allocator, .{ .local_set = ptr });

                    try out.append(allocator, .{ .local_get = rem });
                    try out.append(allocator, .{ .i32_const = .{ .value = 4 } });
                    try out.append(allocator, .{ .simple = Op.i32_sub });
                    try out.append(allocator, .{ .local_tee = rem });
                    try out.append(allocator, .{ .i32_const = .{ .value = 4 } });
                    try out.append(allocator, .{ .simple = Op.i32_ge_u });
                    try out.append(allocator, .{ .br_if = 0 });
                }
                try out.append(allocator, .end);
            }
            try out.append(allocator, .end);

            try out.append(allocator, .{ .local_get = rem });
            try out.append(allocator, .{ .if_then = .void });
            {
                try out.append(allocator, .{ .loop = .void });
                {
                    try out.append(allocator, .{ .local_get = ptr });
                    try out.append(allocator, s.val0_leaf);
                    try out.append(allocator, .{ .mem_store = .{ .opcode = Op.i64_store, .align_log2 = 0, .offset = 0 } });
                    if (s.val1_leaf) |v1| {
                        try out.append(allocator, .{ .local_get = ptr });
                        try out.append(allocator, v1);
                        try out.append(allocator, .{ .mem_store = .{ .opcode = Op.i64_store, .align_log2 = 0, .offset = 8 } });
                    }
                    try out.append(allocator, .{ .local_get = ptr });
                    try out.append(allocator, .{ .i32_const = .{ .value = stride } });
                    try out.append(allocator, .{ .simple = Op.i32_add });
                    try out.append(allocator, .{ .local_set = ptr });

                    try out.append(allocator, .{ .local_get = rem });
                    try out.append(allocator, .{ .i32_const = .{ .value = 1 } });
                    try out.append(allocator, .{ .simple = Op.i32_sub });
                    try out.append(allocator, .{ .local_tee = rem });
                    try out.append(allocator, .{ .br_if = 0 });
                }
                try out.append(allocator, .end);
            }
            try out.append(allocator, .end);
        }

        if (allow_bulk_memory) {
            try out.append(allocator, .end);
        }

        // Restore exact post-loop locals (`len32`, `next_len32`, `idx`, `next_idx`, `addr_tmp`)
        try out.append(allocator, .{ .local_get = s.len32_loc });
        try out.append(allocator, .{ .local_get = cnt32 });
        try out.append(allocator, .{ .simple = Op.i32_add });
        try out.append(allocator, .{ .local_set = s.len32_loc });
        if (s.next_len32_dst) |nlen| {
            try out.append(allocator, .{ .local_get = s.len32_loc });
            try out.append(allocator, .{ .local_set = nlen });
        }
        if (s.addr_tmp_dst) |atmp| {
            try out.append(allocator, .{ .local_get = s.base_loc });
            try out.append(allocator, .{ .local_get = s.len32_loc });
            try out.append(allocator, .{ .i32_const = .{ .value = 1 } });
            try out.append(allocator, .{ .simple = Op.i32_sub });
            try out.append(allocator, .{ .i32_const = .{ .value = s.stride_shift } });
            try out.append(allocator, .{ .simple = Op.i32_shl });
            try out.append(allocator, .{ .simple = Op.i32_add });
            try out.append(allocator, .{ .local_set = atmp });
        }
        try out.append(allocator, s.limit_leaf);
        try out.append(allocator, .{ .local_set = s.idx_loc });
        if (s.next_idx_dst) |nidx| {
            try out.append(allocator, s.limit_leaf);
            try out.append(allocator, .{ .local_set = nidx });
        }
        try out.append(allocator, .{ .br = 2 }); // back to enclosing loop header
    }
    try out.append(allocator, .end);
}

const ShapeF = struct {
    insert_pc: usize,
    l_idx: u32,
    r_idx: u32,
    l_rem: u32,
    r_rem: u32,
    out_f: u32,
    rem_f: u32,
    out_b: u32,
    l_end: u32,
    r_end: u32,
    rem_b: u32,
    dst_base: u32,
    src_base_src: union(enum) {
        inv_local: u32,
        hdr_ptr: struct { local: u32, offset: u32 },
    },
    cmp_f_op: u8,
    cmp_f_swapped: bool,
    cmp_b_op: u8,
    cmp_b_swapped: bool,
};

fn isI64RelOp(op: u8) bool {
    return op == Op.i64_lt_s or op == Op.i64_lt_u or op == Op.i64_gt_s or op == Op.i64_gt_u or
        op == Op.i64_le_s or op == Op.i64_le_u or op == Op.i64_ge_s or op == Op.i64_ge_u;
}

fn matchSelectI64Sub1(insts: []const Inst, p: usize, limit: usize) ?struct { t_loc: u32, f_loc: u32, cond: u32, dst: u32, next_p: usize } {
    if (p + 9 > limit) return null;
    if (insts[p] == .local_get and insts[p + 1] == .i64_const and insts[p + 1].i64_const == 1 and
        insts[p + 2] == .simple and insts[p + 2].simple == Op.i64_sub and
        insts[p + 3] == .local_get and insts[p + 4] == .i64_const and insts[p + 4].i64_const == 1 and
        insts[p + 5] == .simple and insts[p + 5].simple == Op.i64_sub and
        insts[p + 6] == .local_get and insts[p + 7] == .select and insts[p + 8] == .local_set)
    {
        return .{
            .t_loc = insts[p].local_get,
            .f_loc = insts[p + 3].local_get,
            .cond = insts[p + 6].local_get,
            .dst = insts[p + 8].local_set,
            .next_p = p + 9,
        };
    }
    return null;
}

fn matchSelectPickLoadOrSelect(
    insts: []const Inst,
    p: usize,
    limit: usize,
    idx_a: u32,
    idx_b: u32,
    val_a: u32,
    val_b: u32,
    pick_loc: u32,
    src_base: u32,
) ?struct { dst: u32, next_p: usize } {
    // Form 1 (already folded by W27a): `local.get val_a; local.get val_b; local.get pick; select; local.set dst`
    if (p + 5 <= limit and
        insts[p] == .local_get and insts[p].local_get == val_a and
        insts[p + 1] == .local_get and insts[p + 1].local_get == val_b and
        insts[p + 2] == .local_get and insts[p + 2].local_get == pick_loc and
        insts[p + 3] == .select and insts[p + 4] == .local_set)
    {
        return .{ .dst = insts[p + 4].local_set, .next_p = p + 5 };
    }
    // Form 2c (select stored to temp idx local, then base-first load, exact WasmOpt + WasmCodeGen order):
    //   `local.get idx_a; local.get idx_b; local.get pick; select; local.set idx_tmp;
    //    local.get src_base; local.get idx_tmp; i32.wrap_i64; [local.tee t;] i32.const 3; i32.shl; i32.add; i64.load 0; local.set dst`
    if (p + 13 <= limit and
        insts[p] == .local_get and insts[p].local_get == idx_a and
        insts[p + 1] == .local_get and insts[p + 1].local_get == idx_b and
        insts[p + 2] == .local_get and insts[p + 2].local_get == pick_loc and
        insts[p + 3] == .select and
        insts[p + 4] == .local_set and
        insts[p + 5] == .local_get and insts[p + 5].local_get == src_base and
        insts[p + 6] == .local_get and insts[p + 6].local_get == insts[p + 4].local_set and
        insts[p + 7] == .simple and insts[p + 7].simple == Op.i32_wrap_i64)
    {
        var q = p + 8;
        if (q < limit and insts[q] == .local_tee) q += 1;
        if (q + 5 <= limit and
            isPlainZeroConst(insts[q]) and insts[q].i32_const.value == 3 and
            insts[q + 1] == .simple and insts[q + 1].simple == Op.i32_shl and
            insts[q + 2] == .simple and insts[q + 2].simple == Op.i32_add and
            insts[q + 3] == .mem_load and insts[q + 3].mem_load.opcode == Op.i64_load and insts[q + 3].mem_load.offset == 0 and
            insts[q + 4] == .local_set)
        {
            return .{ .dst = insts[q + 4].local_set, .next_p = q + 5 };
        }
    }
    // Form 2a (base first, exact WasmCodeGen order):
    //   `local.get src_base; local.get idx_a; local.get idx_b; local.get pick; select; i32.wrap_i64; [local.tee t;] i32.const 3; i32.shl; i32.add; i64.load 0; local.set dst`
    if (p + 11 <= limit and
        insts[p] == .local_get and insts[p].local_get == src_base and
        insts[p + 1] == .local_get and insts[p + 1].local_get == idx_a and
        insts[p + 2] == .local_get and insts[p + 2].local_get == idx_b and
        insts[p + 3] == .local_get and insts[p + 3].local_get == pick_loc and
        insts[p + 4] == .select and
        insts[p + 5] == .simple and insts[p + 5].simple == Op.i32_wrap_i64)
    {
        var q = p + 6;
        if (q < limit and insts[q] == .local_tee) q += 1;
        if (q + 5 <= limit and
            isPlainZeroConst(insts[q]) and insts[q].i32_const.value == 3 and
            insts[q + 1] == .simple and insts[q + 1].simple == Op.i32_shl and
            insts[q + 2] == .simple and insts[q + 2].simple == Op.i32_add and
            insts[q + 3] == .mem_load and insts[q + 3].mem_load.opcode == Op.i64_load and insts[q + 3].mem_load.offset == 0 and
            insts[q + 4] == .local_set)
        {
            return .{ .dst = insts[q + 4].local_set, .next_p = q + 5 };
        }
    }
    // Form 2b (idx first): `select(idx_a, idx_b, pick) -> wrap -> [set t; [get src_base;] get t | tee t] -> (<< 3) + src_base -> i64.load -> set dst`
    if (p + 11 <= limit and
        insts[p] == .local_get and insts[p].local_get == idx_a and
        insts[p + 1] == .local_get and insts[p + 1].local_get == idx_b and
        insts[p + 2] == .local_get and insts[p + 2].local_get == pick_loc and
        insts[p + 3] == .select and
        insts[p + 4] == .simple and insts[p + 4].simple == Op.i32_wrap_i64)
    {
        var q = p + 5;
        var base_consumed = false;
        if (q + 3 < limit and insts[q] == .local_set and insts[q + 1] == .local_get and insts[q + 1].local_get == src_base and
            insts[q + 2] == .local_get and insts[q].local_set == insts[q + 2].local_get)
        {
            base_consumed = true;
            q += 3;
        } else if (q + 2 < limit and insts[q] == .local_set and insts[q + 1] == .local_get and insts[q].local_set == insts[q + 1].local_get) {
            q += 2;
        } else if (q < limit and insts[q] == .local_tee) {
            q += 1;
        }
        if (base_consumed) {
            if (q + 5 <= limit and
                isPlainZeroConst(insts[q]) and insts[q].i32_const.value == 3 and
                insts[q + 1] == .simple and insts[q + 1].simple == Op.i32_shl and
                insts[q + 2] == .simple and insts[q + 2].simple == Op.i32_add and
                insts[q + 3] == .mem_load and insts[q + 3].mem_load.opcode == Op.i64_load and insts[q + 3].mem_load.offset == 0 and
                insts[q + 4] == .local_set)
            {
                return .{ .dst = insts[q + 4].local_set, .next_p = q + 5 };
            }
        } else if (q + 6 <= limit and
            isPlainZeroConst(insts[q]) and insts[q].i32_const.value == 3 and
            insts[q + 1] == .simple and insts[q + 1].simple == Op.i32_shl and
            insts[q + 2] == .local_get and insts[q + 2].local_get == src_base and
            insts[q + 3] == .simple and insts[q + 3].simple == Op.i32_add and
            insts[q + 4] == .mem_load and insts[q + 4].mem_load.opcode == Op.i64_load and insts[q + 4].mem_load.offset == 0 and
            insts[q + 5] == .local_set)
        {
            return .{ .dst = insts[q + 5].local_set, .next_p = q + 6 };
        }
    }
    return null;
}

fn matchBoolToTakeL(insts: []const Inst, p: usize, limit: usize, pick_loc: u32) ?struct { take_l: u32, next_p: usize } {
    // Form 1 (pre-Binaryen `select(1, 0, pick)`): `i64.const 1; i64.const 0; local.get pick; select; local.set take_l`
    if (p + 5 <= limit and
        insts[p] == .i64_const and insts[p].i64_const == 1 and
        insts[p + 1] == .i64_const and insts[p + 1].i64_const == 0 and
        insts[p + 2] == .local_get and insts[p + 2].local_get == pick_loc and
        insts[p + 3] == .select and insts[p + 4] == .local_set)
    {
        return .{ .take_l = insts[p + 4].local_set, .next_p = p + 5 };
    }
    // Form 2: `local.get pick; [i32.eqz; i32.eqz;] i64.extend_i32_u; local.set take_l`
    if (p + 3 <= limit and insts[p] == .local_get and insts[p].local_get == pick_loc) {
        if (p + 5 <= limit and
            insts[p + 1] == .simple and insts[p + 1].simple == Op.i32_eqz and
            insts[p + 2] == .simple and insts[p + 2].simple == Op.i32_eqz and
            insts[p + 3] == .simple and insts[p + 3].simple == Op.i64_extend_i32_u and
            insts[p + 4] == .local_set)
        {
            return .{ .take_l = insts[p + 4].local_set, .next_p = p + 5 };
        }
        if (insts[p + 1] == .simple and insts[p + 1].simple == Op.i64_extend_i32_u and
            insts[p + 2] == .local_set)
        {
            return .{ .take_l = insts[p + 2].local_set, .next_p = p + 3 };
        }
    }
    return null;
}

/// Match Z3 W27 bidirectional branchless 8-byte merge loop (glidesort's hot `$31`/`$35` merge loops).
fn matchShapeFBidirMerge(
    insts: []const Inst,
    loop_pc: usize,
    loop_end: usize,
    match_end: []const u32,
    match_else: []const u32,
    mod_mask: []bool,
) ?ShapeF {
    if (loop_pc + 100 >= loop_end) return null;
    // Header: `loop void; local.get rem_f; i64.const 0; (i64.ne | i64.gt_u); if void`
    if (insts[loop_pc + 1] != .local_get) return null;
    if (insts[loop_pc + 2] != .i64_const or insts[loop_pc + 2].i64_const != 0) return null;
    if (insts[loop_pc + 3] != .simple or (insts[loop_pc + 3].simple != Op.i64_ne and insts[loop_pc + 3].simple != Op.i64_gt_u)) return null;
    const if_pc = loop_pc + 4;
    if (insts[if_pc] != .if_then or insts[if_pc].if_then != .void) return null;

    const hdr_end = match_end[if_pc];
    if (hdr_end == std.math.maxInt(u32) or hdr_end >= loop_end) return null;
    const hdr_else = match_else[if_pc];
    const then_end: usize = if (hdr_else != std.math.maxInt(u32)) hdr_else else hdr_end;

    if (!computeModMask(insts, if_pc + 1, then_end, mod_mask)) return null;
    const rem_f = insts[loop_pc + 1].local_get;

    var p = if_pc + 1;
    // 1-2. `le = i64.eqz(l_rem); re = i64.eqz(r_rem)`
    if (p + 16 >= then_end) return null;
    if (insts[p] != .local_get or insts[p + 1] != .simple or insts[p + 1].simple != Op.i64_eqz or insts[p + 2] != .local_set) return null;
    const l_rem = insts[p].local_get;
    const le = insts[p + 2].local_set;
    p += 3;
    if (insts[p] != .local_get or insts[p + 1] != .simple or insts[p + 1].simple != Op.i64_eqz or insts[p + 2] != .local_set) return null;
    const r_rem = insts[p].local_get;
    const re = insts[p + 2].local_set;
    p += 3;

    // 3-4. `f_idx1 = select(r_idx, l_idx, le); f_idx2 = select(l_idx, r_idx, re)`
    if (insts[p] != .local_get or insts[p + 1] != .local_get or insts[p + 2] != .local_get or
        insts[p + 2].local_get != le or insts[p + 3] != .select or insts[p + 4] != .local_set) return null;
    const r_idx = insts[p].local_get;
    const l_idx = insts[p + 1].local_get;
    const f_idx1 = insts[p + 4].local_set;
    p += 5;

    if (insts[p] != .local_get or insts[p].local_get != l_idx or
        insts[p + 1] != .local_get or insts[p + 1].local_get != r_idx or
        insts[p + 2] != .local_get or insts[p + 2].local_get != re or
        insts[p + 3] != .select or insts[p + 4] != .local_set) return null;
    const f_idx2 = insts[p + 4].local_set;
    p += 5;

    // 5. Optional header reload (`$35` form): `src_base = i32.load+off(src_hdr); [drop(i32.load+off+4(src_hdr)); drop(i32.load+off+8(src_hdr))]`
    var src_hdr_opt: ?struct { local: u32, offset: u32 } = null;
    var src_hdr_loaded_base: ?u32 = null;
    if (p + 3 < then_end and insts[p] == .local_get and
        insts[p + 1] == .mem_load and insts[p + 1].mem_load.opcode == Op.i32_load and
        insts[p + 2] == .local_set)
    {
        const hdr = insts[p].local_get;
        if (!isInvariantLocal(hdr, mod_mask)) return null;
        src_hdr_opt = .{ .local = hdr, .offset = insts[p + 1].mem_load.offset };
        src_hdr_loaded_base = insts[p + 2].local_set;
        p += 3;
        while (p + 3 < then_end and insts[p] == .local_get and insts[p].local_get == hdr and
            insts[p + 1] == .mem_load and insts[p + 1].mem_load.opcode == Op.i32_load and insts[p + 2] == .drop)
        {
            p += 3;
        }
    }

    // 6-7. `v1 = load64(f_idx1, src_base); v2 = load64(f_idx2, src_base)`
    const a1 = matchShl3Addr(insts, p, then_end) orelse return null;
    if (a1.idx_loc != f_idx1) return null;
    const src_base = a1.base_loc;
    if (src_hdr_loaded_base) |sb| {
        if (src_base != sb) return null;
    } else if (!isInvariantLocal(src_base, mod_mask)) {
        return null;
    }
    p = a1.next_p;
    if (p + 2 >= then_end or insts[p] != .mem_load or insts[p].mem_load.opcode != Op.i64_load or insts[p].mem_load.offset != 0 or insts[p + 1] != .local_set) return null;
    const v1 = insts[p + 1].local_set;
    p += 2;

    const a2 = matchShl3Addr(insts, p, then_end) orelse return null;
    if (a2.idx_loc != f_idx2 or a2.base_loc != src_base) return null;
    p = a2.next_p;
    if (p + 2 >= then_end or insts[p] != .mem_load or insts[p].mem_load.opcode != Op.i64_load or insts[p].mem_load.offset != 0) return null;
    var v2: u32 = 0;
    var v2_teed = false;
    if (insts[p + 1] == .local_set) {
        v2 = insts[p + 1].local_set;
    } else if (insts[p + 1] == .local_tee) {
        v2 = insts[p + 1].local_tee;
        v2_teed = true;
    } else {
        return null;
    }
    p += 2;

    // 8. `cmp = cmp_f(v1, v2)` or `cmp_f(v2, v1)` (with optional `local.tee v2` stack-forwarding)
    var cmp_f_swapped = false;
    var cmp_f_op: u8 = 0;
    var cmp_f_loc: u32 = 0;
    if (v2_teed) {
        if (p + 3 >= then_end or insts[p] != .local_get or insts[p].local_get != v1 or
            insts[p + 1] != .simple or !isI64RelOp(insts[p + 1].simple) or insts[p + 2] != .local_set) return null;
        cmp_f_swapped = true;
        cmp_f_op = insts[p + 1].simple;
        cmp_f_loc = insts[p + 2].local_set;
        p += 3;
    } else {
        if (p + 4 >= then_end or insts[p] != .local_get or insts[p + 1] != .local_get or
            insts[p + 2] != .simple or !isI64RelOp(insts[p + 2].simple) or insts[p + 3] != .local_set) return null;
        if (insts[p].local_get == v1 and insts[p + 1].local_get == v2) {
            cmp_f_swapped = false;
        } else if (insts[p].local_get == v2 and insts[p + 1].local_get == v1) {
            cmp_f_swapped = true;
        } else {
            return null;
        }
        cmp_f_op = insts[p + 2].simple;
        cmp_f_loc = insts[p + 3].local_set;
        p += 4;
    }

    // 9. `pick = select(1, select(0, cmp_f, le), re)`
    if (p + 8 >= then_end) return null;
    if (!isPlainZeroConst(insts[p]) or insts[p].i32_const.value != 1 or
        !isPlainZeroConst(insts[p + 1]) or insts[p + 1].i32_const.value != 0 or
        insts[p + 2] != .local_get or insts[p + 2].local_get != cmp_f_loc or
        insts[p + 3] != .local_get or insts[p + 3].local_get != le or
        insts[p + 4] != .select or
        insts[p + 5] != .local_get or insts[p + 5].local_get != re or
        insts[p + 6] != .select or insts[p + 7] != .local_set) return null;
    const pick_f = insts[p + 7].local_set;
    p += 8;

    // 10. `val = load(select(l_idx, r_idx, pick_f))` or `select(v1, v2, pick_f)`
    const fval_m = matchSelectPickLoadOrSelect(insts, p, then_end, l_idx, r_idx, v1, v2, pick_f, src_base) orelse return null;
    const fval = fval_m.dst;
    p = fval_m.next_p;

    // 11. `i64.store(shl3_addr(out_f, dst_base), fval)`
    const dst_f_addr = matchShl3Addr(insts, p, then_end) orelse return null;
    const out_f = dst_f_addr.idx_loc;
    const dst_base = dst_f_addr.base_loc;
    p = dst_f_addr.next_p;
    if (p + 2 >= then_end or insts[p] != .local_get or insts[p].local_get != fval or
        insts[p + 1] != .mem_store or insts[p + 1].mem_store.opcode != Op.i64_store or insts[p + 1].mem_store.offset != 0) return null;
    p += 2;

    // 12. Optional RocList header copies (`$19 = $16; $20 = $17; $21 = $18`), tracking alias of `dst_base`.
    var dst_base_b = dst_base;
    var hdr_copies: usize = 0;
    while (hdr_copies < 4 and p + 2 < then_end and insts[p] == .local_get and insts[p + 1] == .local_set) : (hdr_copies += 1) {
        const sc = insts[p].local_get;
        const dc = insts[p + 1].local_set;
        if (sc == dst_base) dst_base_b = dc;
        p += 2;
    }

    // 13-20. Front index & counter updates
    const ftl = matchBoolToTakeL(insts, p, then_end, pick_f) orelse return null;
    const take_l = ftl.take_l;
    p = ftl.next_p;

    if (p + 28 >= then_end) return null;
    if (insts[p] != .i64_const or insts[p].i64_const != 1 or insts[p + 1] != .local_get or insts[p + 1].local_get != take_l or
        insts[p + 2] != .simple or insts[p + 2].simple != Op.i64_sub or insts[p + 3] != .local_set) return null;
    const take_r = insts[p + 3].local_set;
    p += 4;

    // l_idx_n = take_l + l_idx (either order)
    if (insts[p] != .local_get or insts[p + 1] != .local_get or insts[p + 2] != .simple or insts[p + 2].simple != Op.i64_add or insts[p + 3] != .local_set) return null;
    if (!((insts[p].local_get == take_l and insts[p + 1].local_get == l_idx) or (insts[p].local_get == l_idx and insts[p + 1].local_get == take_l))) return null;
    const l_idx_n = insts[p + 3].local_set;
    p += 4;

    // r_idx_n = take_r + r_idx (either order)
    if (insts[p] != .local_get or insts[p + 1] != .local_get or insts[p + 2] != .simple or insts[p + 2].simple != Op.i64_add or insts[p + 3] != .local_set) return null;
    if (!((insts[p].local_get == take_r and insts[p + 1].local_get == r_idx) or (insts[p].local_get == r_idx and insts[p + 1].local_get == take_r))) return null;
    const r_idx_n = insts[p + 3].local_set;
    p += 4;

    // l_rem_m = l_rem - take_l
    if (insts[p] != .local_get or insts[p].local_get != l_rem or insts[p + 1] != .local_get or insts[p + 1].local_get != take_l or
        insts[p + 2] != .simple or insts[p + 2].simple != Op.i64_sub or insts[p + 3] != .local_set) return null;
    const l_rem_m = insts[p + 3].local_set;
    p += 4;

    // r_rem_m = r_rem - take_r
    if (insts[p] != .local_get or insts[p].local_get != r_rem or insts[p + 1] != .local_get or insts[p + 1].local_get != take_r or
        insts[p + 2] != .simple or insts[p + 2].simple != Op.i64_sub or insts[p + 3] != .local_set) return null;
    const r_rem_m = insts[p + 3].local_set;
    p += 4;

    // out_f_n = out_f + 1 (either order)
    if (insts[p + 2] != .simple or insts[p + 2].simple != Op.i64_add or insts[p + 3] != .local_set) return null;
    const out_inc_ok = (insts[p] == .local_get and insts[p].local_get == out_f and insts[p + 1] == .i64_const and insts[p + 1].i64_const == 1) or
        (insts[p] == .i64_const and insts[p].i64_const == 1 and insts[p + 1] == .local_get and insts[p + 1].local_get == out_f);
    if (!out_inc_ok) return null;
    const out_f_n = insts[p + 3].local_set;
    p += 4;

    // rem_f_n = rem_f - 1
    if (insts[p] != .local_get or insts[p].local_get != rem_f or insts[p + 1] != .i64_const or insts[p + 1].i64_const != 1 or
        insts[p + 2] != .simple or insts[p + 2].simple != Op.i64_sub or insts[p + 3] != .local_set) return null;
    const rem_f_n = insts[p + 3].local_set;
    p += 4;

    // Back half: `if (rem_b != 0 | rem_b >u 0) { ... br 2 } else { ... br 2 }`
    if (p + 4 >= then_end) return null;
    if (insts[p] != .local_get or insts[p + 1] != .i64_const or insts[p + 1].i64_const != 0 or
        insts[p + 2] != .simple or (insts[p + 2].simple != Op.i64_ne and insts[p + 2].simple != Op.i64_gt_u) or
        insts[p + 3] != .if_then or insts[p + 3].if_then != .void) return null;
    const rem_b = insts[p].local_get;
    const b_if_pc = p + 3;
    const b_if_end = match_end[b_if_pc];
    const b_if_else = match_else[b_if_pc];
    if (b_if_end == std.math.maxInt(u32) or b_if_else == std.math.maxInt(u32) or b_if_end >= then_end) return null;

    var q = b_if_pc + 1;
    // b1. `out_b_n = out_b - 1`
    if (q + 14 >= b_if_else) return null;
    if (insts[q] != .local_get or insts[q + 1] != .i64_const or insts[q + 1].i64_const != 1 or
        insts[q + 2] != .simple or insts[q + 2].simple != Op.i64_sub or insts[q + 3] != .local_set) return null;
    const out_b = insts[q].local_get;
    const out_b_n = insts[q + 3].local_set;
    q += 4;

    // b2-b3. `le_b = i64.eqz(l_rem_m); re_b = i64.eqz(r_rem_m)`
    if (insts[q] != .local_get or insts[q].local_get != l_rem_m or insts[q + 1] != .simple or insts[q + 1].simple != Op.i64_eqz or insts[q + 2] != .local_set) return null;
    const le_b = insts[q + 2].local_set;
    q += 3;
    if (insts[q] != .local_get or insts[q].local_get != r_rem_m or insts[q + 1] != .simple or insts[q + 1].simple != Op.i64_eqz or insts[q + 2] != .local_set) return null;
    const re_b = insts[q + 2].local_set;
    q += 3;

    // b4-b5. `b_idx1 = select(r_end - 1, l_end - 1, le_b); b_idx2 = select(l_end - 1, r_end - 1, re_b)`
    const bs1 = matchSelectI64Sub1(insts, q, b_if_else) orelse return null;
    if (bs1.cond != le_b) return null;
    const r_end = bs1.t_loc;
    const l_end = bs1.f_loc;
    const b_idx1 = bs1.dst;
    q = bs1.next_p;

    const bs2 = matchSelectI64Sub1(insts, q, b_if_else) orelse return null;
    if (bs2.t_loc != l_end or bs2.f_loc != r_end or bs2.cond != re_b) return null;
    const b_idx2 = bs2.dst;
    q = bs2.next_p;

    // b6-b7. `bv1 = load64(b_idx1, src_base); bv2 = load64(b_idx2, src_base)`
    const ba1 = matchShl3Addr(insts, q, b_if_else) orelse return null;
    if (ba1.idx_loc != b_idx1 or ba1.base_loc != src_base) return null;
    q = ba1.next_p;
    if (q + 2 >= b_if_else or insts[q] != .mem_load or insts[q].mem_load.opcode != Op.i64_load or insts[q].mem_load.offset != 0 or insts[q + 1] != .local_set) return null;
    const bv1 = insts[q + 1].local_set;
    q += 2;

    const ba2 = matchShl3Addr(insts, q, b_if_else) orelse return null;
    if (ba2.idx_loc != b_idx2 or ba2.base_loc != src_base) return null;
    q = ba2.next_p;
    if (q + 2 >= b_if_else or insts[q] != .mem_load or insts[q].mem_load.opcode != Op.i64_load or insts[q].mem_load.offset != 0) return null;
    var bv2: u32 = 0;
    var bv2_teed = false;
    if (insts[q + 1] == .local_set) {
        bv2 = insts[q + 1].local_set;
    } else if (insts[q + 1] == .local_tee) {
        bv2 = insts[q + 1].local_tee;
        bv2_teed = true;
    } else {
        return null;
    }
    q += 2;

    // b8. `cmp_b = cmp_b_op(bv1, bv2)` or `cmp_b_op(bv2, bv1)` (with optional `local.tee bv2` stack-forwarding)
    var cmp_b_swapped = false;
    var cmp_b_op: u8 = 0;
    var cmp_b_loc: u32 = 0;
    if (bv2_teed) {
        if (q + 3 >= b_if_else or insts[q] != .local_get or insts[q].local_get != bv1 or
            insts[q + 1] != .simple or !isI64RelOp(insts[q + 1].simple) or insts[q + 2] != .local_set) return null;
        cmp_b_swapped = true;
        cmp_b_op = insts[q + 1].simple;
        cmp_b_loc = insts[q + 2].local_set;
        q += 3;
    } else {
        if (q + 4 >= b_if_else or insts[q] != .local_get or insts[q + 1] != .local_get or
            insts[q + 2] != .simple or !isI64RelOp(insts[q + 2].simple) or insts[q + 3] != .local_set) return null;
        if (insts[q].local_get == bv1 and insts[q + 1].local_get == bv2) {
            cmp_b_swapped = false;
        } else if (insts[q].local_get == bv2 and insts[q + 1].local_get == bv1) {
            cmp_b_swapped = true;
        } else {
            return null;
        }
        cmp_b_op = insts[q + 2].simple;
        cmp_b_loc = insts[q + 3].local_set;
        q += 4;
    }

    // b9. `pick_b = select(1, select(0, cmp_b, le_b), re_b)`
    if (q + 8 >= b_if_else) return null;
    if (!isPlainZeroConst(insts[q]) or insts[q].i32_const.value != 1 or
        !isPlainZeroConst(insts[q + 1]) or insts[q + 1].i32_const.value != 0 or
        insts[q + 2] != .local_get or insts[q + 2].local_get != cmp_b_loc or
        insts[q + 3] != .local_get or insts[q + 3].local_get != le_b or
        insts[q + 4] != .select or
        insts[q + 5] != .local_get or insts[q + 5].local_get != re_b or
        insts[q + 6] != .select or insts[q + 7] != .local_set) return null;
    const pick_b = insts[q + 7].local_set;
    q += 8;

    // b10. `bval = load(select(b_idx1, b_idx2, pick_b))` or `select(bv1, bv2, pick_b)`
    const bval_m = matchSelectPickLoadOrSelect(insts, q, b_if_else, b_idx1, b_idx2, bv1, bv2, pick_b, src_base) orelse return null;
    const bval = bval_m.dst;
    q = bval_m.next_p;

    // b11. `i64.store(shl3_addr(out_b_n, dst_base_b), bval)`
    const dst_b_addr = matchShl3Addr(insts, q, b_if_else) orelse return null;
    if (dst_b_addr.idx_loc != out_b_n or dst_b_addr.base_loc != dst_base_b) return null;
    q = dst_b_addr.next_p;
    if (q + 2 >= b_if_else or insts[q] != .local_get or insts[q].local_get != bval or
        insts[q + 1] != .mem_store or insts[q + 1].mem_store.opcode != Op.i64_store or insts[q + 1].mem_store.offset != 0) return null;
    q += 2;

    // b12-b18. Back index & counter updates
    const btl = matchBoolToTakeL(insts, q, b_if_else, pick_b) orelse return null;
    const btake_l = btl.take_l;
    q = btl.next_p;

    if (q + 24 >= b_if_else) return null;
    if (insts[q] != .i64_const or insts[q].i64_const != 1 or insts[q + 1] != .local_get or insts[q + 1].local_get != btake_l or
        insts[q + 2] != .simple or insts[q + 2].simple != Op.i64_sub or insts[q + 3] != .local_set) return null;
    const btake_r = insts[q + 3].local_set;
    q += 4;

    // l_end_n = l_end - btake_l
    if (insts[q] != .local_get or insts[q].local_get != l_end or insts[q + 1] != .local_get or insts[q + 1].local_get != btake_l or
        insts[q + 2] != .simple or insts[q + 2].simple != Op.i64_sub or insts[q + 3] != .local_set) return null;
    const l_end_n = insts[q + 3].local_set;
    q += 4;

    // r_end_n = r_end - btake_r
    if (insts[q] != .local_get or insts[q].local_get != r_end or insts[q + 1] != .local_get or insts[q + 1].local_get != btake_r or
        insts[q + 2] != .simple or insts[q + 2].simple != Op.i64_sub or insts[q + 3] != .local_set) return null;
    const r_end_n = insts[q + 3].local_set;
    q += 4;

    // l_rem_n = l_rem_m - btake_l
    if (insts[q] != .local_get or insts[q].local_get != l_rem_m or insts[q + 1] != .local_get or insts[q + 1].local_get != btake_l or
        insts[q + 2] != .simple or insts[q + 2].simple != Op.i64_sub or insts[q + 3] != .local_set) return null;
    const l_rem_n = insts[q + 3].local_set;
    q += 4;

    // r_rem_n = r_rem_m - btake_r
    if (insts[q] != .local_get or insts[q].local_get != r_rem_m or insts[q + 1] != .local_get or insts[q + 1].local_get != btake_r or
        insts[q + 2] != .simple or insts[q + 2].simple != Op.i64_sub or insts[q + 3] != .local_set) return null;
    const r_rem_n = insts[q + 3].local_set;
    q += 4;

    // rem_b_n = rem_b - 1
    if (insts[q] != .local_get or insts[q].local_get != rem_b or insts[q + 1] != .i64_const or insts[q + 1].i64_const != 1 or
        insts[q + 2] != .simple or insts[q + 2].simple != Op.i64_sub or insts[q + 3] != .local_set) return null;
    const rem_b_n = insts[q + 3].local_set;
    q += 4;

    // Verify back-arm tail copies assign all 10 loop-carried locals to their exact new values (plus optional invariant header copies) and end with `br 2`.
    var matched_mask: u16 = 0;
    const expected_pairs = [_][2]u32{
        .{ l_idx, l_idx_n },
        .{ r_idx, r_idx_n },
        .{ l_rem, l_rem_n },
        .{ r_rem, r_rem_n },
        .{ out_f, out_f_n },
        .{ rem_f, rem_f_n },
        .{ out_b, out_b_n },
        .{ l_end, l_end_n },
        .{ r_end, r_end_n },
        .{ rem_b, rem_b_n },
    };
    while (q + 2 <= b_if_else and insts[q] == .local_get and insts[q + 1] == .local_set) {
        const sc = insts[q].local_get;
        const dc = insts[q + 1].local_set;
        var is_expected = false;
        for (expected_pairs, 0..) |pair, bit| {
            if (dc == pair[0]) {
                if (sc != pair[1]) return null;
                matched_mask |= @as(u16, 1) << @intCast(bit);
                is_expected = true;
                break;
            }
        }
        if (!is_expected) {
            // Allow invariant RocList header round-trip copies (`dst_base = dst_base_b`, etc.).
            if (dc == dst_base and sc != dst_base_b) return null;
        }
        q += 2;
    }
    if (matched_mask != 0x03FF) return null;
    if (q + 1 != b_if_else or insts[q] != .br or insts[q].br != 2) return null;

    // Verify all 10 loop-carried locals are distinct.
    const carried = [_]u32{ l_idx, r_idx, l_rem, r_rem, out_f, rem_f, out_b, l_end, r_end, rem_b };
    for (carried, 0..) |ca, i| {
        for (carried[i + 1 ..]) |cb| {
            if (ca == cb) return null;
        }
    }

    return .{
        .insert_pc = if_pc + 1,
        .l_idx = l_idx,
        .r_idx = r_idx,
        .l_rem = l_rem,
        .r_rem = r_rem,
        .out_f = out_f,
        .rem_f = rem_f,
        .out_b = out_b,
        .l_end = l_end,
        .r_end = r_end,
        .rem_b = rem_b,
        .dst_base = dst_base,
        .src_base_src = if (src_hdr_opt) |hdr| .{ .hdr_ptr = .{ .local = hdr.local, .offset = hdr.offset } } else .{ .inv_local = src_base },
        .cmp_f_op = cmp_f_op,
        .cmp_f_swapped = cmp_f_swapped,
        .cmp_b_op = cmp_b_op,
        .cmp_b_swapped = cmp_b_swapped,
    };
}

/// Emit Z3 W27 guarded non-empty bidirectional 32-bit pointer-induction merge loop.
/// Merges up to `min(rem_f, rem_b) - 1` pairs while `l_rem >= 2 && r_rem >= 2` with
/// zero empty-checks, zero 3rd loads, zero `i32.wrap`/`shl`/`add`, and zero header reloads,
/// then updates the 10 loop-carried locals and branches back to the original loop for the tail.
fn emitShapeFFastPath(
    allocator: Allocator,
    func: *WasmIR.Func,
    s: ShapeF,
    out: *std.ArrayList(Inst),
) Allocator.Error!void {
    const src_base = try func.newLocal(.i32);
    const lp_f = try func.newLocal(.i32);
    const rp_f = try func.newLocal(.i32);
    const dp_f = try func.newLocal(.i32);
    const lp_b = try func.newLocal(.i32);
    const rp_b = try func.newLocal(.i32);
    const dp_b = try func.newLocal(.i32);
    const lp_f0 = try func.newLocal(.i32);
    const rp_f0 = try func.newLocal(.i32);
    const lp_b0 = try func.newLocal(.i32);
    const rp_b0 = try func.newLocal(.i32);
    const pairs_init = try func.newLocal(.i32);
    const pairs = try func.newLocal(.i32);
    const l_rem32 = try func.newLocal(.i32);
    const r_rem32 = try func.newLocal(.i32);
    const pick = try func.newLocal(.i32);
    const lv = try func.newLocal(.i64);
    const rv = try func.newLocal(.i64);
    const done64 = try func.newLocal(.i64);
    const src_max_end = try func.newLocal(.i64);
    const dst_max_end = try func.newLocal(.i64);
    const src_start_b = try func.newLocal(.i64);
    const src_end_b = try func.newLocal(.i64);
    const dst_start_b = try func.newLocal(.i64);
    const dst_end_b = try func.newLocal(.i64);

    // Quick entry check: `rem_f >= 2 && rem_b >= 2 && l_rem >= 2 && r_rem >= 2`
    try out.append(allocator, .{ .local_get = s.rem_f });
    try out.append(allocator, .{ .i64_const = 2 });
    try out.append(allocator, .{ .simple = Op.i64_ge_u });
    try out.append(allocator, .{ .local_get = s.rem_b });
    try out.append(allocator, .{ .i64_const = 2 });
    try out.append(allocator, .{ .simple = Op.i64_ge_u });
    try out.append(allocator, .{ .simple = Op.i32_and });
    try out.append(allocator, .{ .local_get = s.l_rem });
    try out.append(allocator, .{ .i64_const = 2 });
    try out.append(allocator, .{ .simple = Op.i64_ge_u });
    try out.append(allocator, .{ .simple = Op.i32_and });
    try out.append(allocator, .{ .local_get = s.r_rem });
    try out.append(allocator, .{ .i64_const = 2 });
    try out.append(allocator, .{ .simple = Op.i64_ge_u });
    try out.append(allocator, .{ .simple = Op.i32_and });
    try out.append(allocator, .{ .if_then = .void });
    {
        // Load `src_base` once before bounds/non-overlap guard.
        switch (s.src_base_src) {
            .inv_local => |sb| {
                try out.append(allocator, .{ .local_get = sb });
                try out.append(allocator, .{ .local_set = src_base });
            },
            .hdr_ptr => |hdr| {
                try out.append(allocator, .{ .local_get = hdr.local });
                try out.append(allocator, .{ .mem_load = .{ .opcode = Op.i32_load, .align_log2 = 0, .offset = hdr.offset } });
                try out.append(allocator, .{ .local_set = src_base });
            },
        }

        // Compute `src_max_end = max(l_end, r_end)` and `dst_max_end = max(out_f + rem_f, out_b)`
        // and verify all indices stay wrap-free (`<= 0x1FFFFFFF`) and non-underflowing.
        const max_idx: i64 = 0x1FFF_FFFF;

        // Bound checks:
        //   l_idx <= max_idx && r_idx <= max_idx && l_rem <= max_idx && r_rem <= max_idx
        //   && l_idx + l_rem <= max_idx && r_idx + r_rem <= max_idx
        //   && l_end >= l_rem && l_end <= max_idx && r_end >= r_rem && r_end <= max_idx
        //   && out_f <= max_idx && rem_f <= max_idx && out_f + rem_f <= max_idx
        //   && out_b >= rem_b && out_b <= max_idx
        try out.append(allocator, .{ .local_get = s.l_idx });
        try out.append(allocator, .{ .local_get = s.l_rem });
        try out.append(allocator, .{ .simple = Op.i64_or });
        try out.append(allocator, .{ .local_get = s.r_idx });
        try out.append(allocator, .{ .simple = Op.i64_or });
        try out.append(allocator, .{ .local_get = s.r_rem });
        try out.append(allocator, .{ .simple = Op.i64_or });
        try out.append(allocator, .{ .local_get = s.l_end });
        try out.append(allocator, .{ .simple = Op.i64_or });
        try out.append(allocator, .{ .local_get = s.r_end });
        try out.append(allocator, .{ .simple = Op.i64_or });
        try out.append(allocator, .{ .local_get = s.out_f });
        try out.append(allocator, .{ .simple = Op.i64_or });
        try out.append(allocator, .{ .local_get = s.rem_f });
        try out.append(allocator, .{ .simple = Op.i64_or });
        try out.append(allocator, .{ .local_get = s.out_b });
        try out.append(allocator, .{ .simple = Op.i64_or });
        try out.append(allocator, .{ .local_get = s.rem_b });
        try out.append(allocator, .{ .simple = Op.i64_or });
        try out.append(allocator, .{ .i64_const = max_idx });
        try out.append(allocator, .{ .simple = Op.i64_le_u });

        try out.append(allocator, .{ .local_get = s.l_idx });
        try out.append(allocator, .{ .local_get = s.l_rem });
        try out.append(allocator, .{ .simple = Op.i64_add });
        try out.append(allocator, .{ .i64_const = max_idx });
        try out.append(allocator, .{ .simple = Op.i64_le_u });
        try out.append(allocator, .{ .simple = Op.i32_and });

        try out.append(allocator, .{ .local_get = s.r_idx });
        try out.append(allocator, .{ .local_get = s.r_rem });
        try out.append(allocator, .{ .simple = Op.i64_add });
        try out.append(allocator, .{ .i64_const = max_idx });
        try out.append(allocator, .{ .simple = Op.i64_le_u });
        try out.append(allocator, .{ .simple = Op.i32_and });

        try out.append(allocator, .{ .local_get = s.l_end });
        try out.append(allocator, .{ .local_get = s.l_rem });
        try out.append(allocator, .{ .simple = Op.i64_ge_u });
        try out.append(allocator, .{ .simple = Op.i32_and });

        try out.append(allocator, .{ .local_get = s.r_end });
        try out.append(allocator, .{ .local_get = s.r_rem });
        try out.append(allocator, .{ .simple = Op.i64_ge_u });
        try out.append(allocator, .{ .simple = Op.i32_and });

        try out.append(allocator, .{ .local_get = s.out_f });
        try out.append(allocator, .{ .local_get = s.rem_f });
        try out.append(allocator, .{ .simple = Op.i64_add });
        try out.append(allocator, .{ .local_tee = dst_max_end });
        try out.append(allocator, .{ .i64_const = max_idx });
        try out.append(allocator, .{ .simple = Op.i64_le_u });
        try out.append(allocator, .{ .simple = Op.i32_and });

        try out.append(allocator, .{ .local_get = s.out_b });
        try out.append(allocator, .{ .local_get = s.rem_b });
        try out.append(allocator, .{ .simple = Op.i64_ge_u });
        try out.append(allocator, .{ .simple = Op.i32_and });

        // `src_max_end = max(max(l_idx + l_rem, r_idx + r_rem), max(l_end, r_end))`
        try out.append(allocator, .{ .local_get = s.l_idx });
        try out.append(allocator, .{ .local_get = s.l_rem });
        try out.append(allocator, .{ .simple = Op.i64_add });
        try out.append(allocator, .{ .local_get = s.r_idx });
        try out.append(allocator, .{ .local_get = s.r_rem });
        try out.append(allocator, .{ .simple = Op.i64_add });
        try out.append(allocator, .{ .local_get = s.l_idx });
        try out.append(allocator, .{ .local_get = s.l_rem });
        try out.append(allocator, .{ .simple = Op.i64_add });
        try out.append(allocator, .{ .local_get = s.r_idx });
        try out.append(allocator, .{ .local_get = s.r_rem });
        try out.append(allocator, .{ .simple = Op.i64_add });
        try out.append(allocator, .{ .simple = Op.i64_ge_u });
        try out.append(allocator, .select);
        try out.append(allocator, .{ .local_set = src_max_end });

        try out.append(allocator, .{ .local_get = s.l_end });
        try out.append(allocator, .{ .local_get = src_max_end });
        try out.append(allocator, .{ .local_get = s.l_end });
        try out.append(allocator, .{ .local_get = src_max_end });
        try out.append(allocator, .{ .simple = Op.i64_ge_u });
        try out.append(allocator, .select);
        try out.append(allocator, .{ .local_set = src_max_end });

        try out.append(allocator, .{ .local_get = s.r_end });
        try out.append(allocator, .{ .local_get = src_max_end });
        try out.append(allocator, .{ .local_get = s.r_end });
        try out.append(allocator, .{ .local_get = src_max_end });
        try out.append(allocator, .{ .simple = Op.i64_ge_u });
        try out.append(allocator, .select);
        try out.append(allocator, .{ .local_set = src_max_end });

        // `dst_max_end = max(out_f + rem_f, out_b)`
        try out.append(allocator, .{ .local_get = s.out_b });
        try out.append(allocator, .{ .local_get = dst_max_end });
        try out.append(allocator, .{ .local_get = s.out_b });
        try out.append(allocator, .{ .local_get = dst_max_end });
        try out.append(allocator, .{ .simple = Op.i64_ge_u });
        try out.append(allocator, .select);
        try out.append(allocator, .{ .local_set = dst_max_end });

        // Byte bounds + non-overlap:
        //   src_start_b = zext64(src_base); src_end_b = src_start_b + (src_max_end << 3) <= 0xFFFFFFFF
        //   dst_start_b = zext64(dst_base); dst_end_b = dst_start_b + (dst_max_end << 3) <= 0xFFFFFFFF
        //   (dst_end_b <= src_start_b || src_end_b <= dst_start_b)
        try out.append(allocator, .{ .local_get = src_base });
        try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
        try out.append(allocator, .{ .local_tee = src_start_b });
        try out.append(allocator, .{ .local_get = src_max_end });
        try out.append(allocator, .{ .i64_const = 3 });
        try out.append(allocator, .{ .simple = Op.i64_shl });
        try out.append(allocator, .{ .simple = Op.i64_add });
        try out.append(allocator, .{ .local_tee = src_end_b });
        try out.append(allocator, .{ .i64_const = 0xFFFF_FFFF });
        try out.append(allocator, .{ .simple = Op.i64_le_u });
        try out.append(allocator, .{ .simple = Op.i32_and });

        try out.append(allocator, .{ .local_get = s.dst_base });
        try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
        try out.append(allocator, .{ .local_tee = dst_start_b });
        try out.append(allocator, .{ .local_get = dst_max_end });
        try out.append(allocator, .{ .i64_const = 3 });
        try out.append(allocator, .{ .simple = Op.i64_shl });
        try out.append(allocator, .{ .simple = Op.i64_add });
        try out.append(allocator, .{ .local_tee = dst_end_b });
        try out.append(allocator, .{ .i64_const = 0xFFFF_FFFF });
        try out.append(allocator, .{ .simple = Op.i64_le_u });
        try out.append(allocator, .{ .simple = Op.i32_and });

        try out.append(allocator, .{ .local_get = dst_end_b });
        try out.append(allocator, .{ .local_get = src_start_b });
        try out.append(allocator, .{ .simple = Op.i64_le_u });
        try out.append(allocator, .{ .local_get = src_end_b });
        try out.append(allocator, .{ .local_get = dst_start_b });
        try out.append(allocator, .{ .simple = Op.i64_le_u });
        try out.append(allocator, .{ .simple = Op.i32_or });
        try out.append(allocator, .{ .simple = Op.i32_and });

        // If `src_base` came from `src_hdr`, ensure dst writes never alias `[src_hdr + off, src_hdr + off + 12)`.
        switch (s.src_base_src) {
            .inv_local => {},
            .hdr_ptr => |hdr| {
                try out.append(allocator, .{ .local_get = dst_end_b });
                try out.append(allocator, .{ .local_get = hdr.local });
                try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
                if (hdr.offset != 0) {
                    try out.append(allocator, .{ .i64_const = @intCast(hdr.offset) });
                    try out.append(allocator, .{ .simple = Op.i64_add });
                }
                try out.append(allocator, .{ .simple = Op.i64_le_u });
                try out.append(allocator, .{ .local_get = hdr.local });
                try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
                try out.append(allocator, .{ .i64_const = @as(i64, @intCast(hdr.offset)) + 12 });
                try out.append(allocator, .{ .simple = Op.i64_add });
                try out.append(allocator, .{ .local_get = dst_start_b });
                try out.append(allocator, .{ .simple = Op.i64_le_u });
                try out.append(allocator, .{ .simple = Op.i32_or });
                try out.append(allocator, .{ .simple = Op.i32_and });
            },
        }

        // Guard `src_base >= 8` so `lp_b` / `rp_b` never underflow 0.
        try out.append(allocator, .{ .local_get = src_base });
        try out.append(allocator, .{ .i32_const = .{ .value = 8 } });
        try out.append(allocator, .{ .simple = Op.i32_ge_u });
        try out.append(allocator, .{ .simple = Op.i32_and });

        try out.append(allocator, .{ .if_then = .void }); // depth 2 inside outer `if` (enclosing loop = depth 3)
        {
            // pairs_init = wrap(min(rem_f, rem_b)) - 1 (always >= 1 since rem_f >= 2 && rem_b >= 2)
            try out.append(allocator, .{ .local_get = s.rem_f });
            try out.append(allocator, .{ .local_get = s.rem_b });
            try out.append(allocator, .{ .local_get = s.rem_f });
            try out.append(allocator, .{ .local_get = s.rem_b });
            try out.append(allocator, .{ .simple = Op.i64_le_u });
            try out.append(allocator, .select);
            try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
            try out.append(allocator, .{ .i32_const = .{ .value = 1 } });
            try out.append(allocator, .{ .simple = Op.i32_sub });
            try out.append(allocator, .{ .local_tee = pairs_init });
            try out.append(allocator, .{ .local_set = pairs });

            try out.append(allocator, .{ .local_get = s.l_rem });
            try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
            try out.append(allocator, .{ .local_set = l_rem32 });

            try out.append(allocator, .{ .local_get = s.r_rem });
            try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
            try out.append(allocator, .{ .local_set = r_rem32 });

            // Initialize 32-bit pointers:
            //   lp_f = lp_f0 = src_base + (wrap(l_idx) << 3)
            //   rp_f = rp_f0 = src_base + (wrap(r_idx) << 3)
            //   dp_f = dst_base + (wrap(out_f) << 3)
            //   lp_b = lp_b0 = src_base + ((wrap(l_end) - 1) << 3)
            //   rp_b = rp_b0 = src_base + ((wrap(r_end) - 1) << 3)
            //   dp_b = dst_base + ((wrap(out_b) - 1) << 3)
            try out.append(allocator, .{ .local_get = src_base });
            try out.append(allocator, .{ .local_get = s.l_idx });
            try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
            try out.append(allocator, .{ .i32_const = .{ .value = 3 } });
            try out.append(allocator, .{ .simple = Op.i32_shl });
            try out.append(allocator, .{ .simple = Op.i32_add });
            try out.append(allocator, .{ .local_tee = lp_f });
            try out.append(allocator, .{ .local_set = lp_f0 });

            try out.append(allocator, .{ .local_get = src_base });
            try out.append(allocator, .{ .local_get = s.r_idx });
            try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
            try out.append(allocator, .{ .i32_const = .{ .value = 3 } });
            try out.append(allocator, .{ .simple = Op.i32_shl });
            try out.append(allocator, .{ .simple = Op.i32_add });
            try out.append(allocator, .{ .local_tee = rp_f });
            try out.append(allocator, .{ .local_set = rp_f0 });

            try out.append(allocator, .{ .local_get = s.dst_base });
            try out.append(allocator, .{ .local_get = s.out_f });
            try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
            try out.append(allocator, .{ .i32_const = .{ .value = 3 } });
            try out.append(allocator, .{ .simple = Op.i32_shl });
            try out.append(allocator, .{ .simple = Op.i32_add });
            try out.append(allocator, .{ .local_set = dp_f });

            try out.append(allocator, .{ .local_get = src_base });
            try out.append(allocator, .{ .local_get = s.l_end });
            try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
            try out.append(allocator, .{ .i32_const = .{ .value = 1 } });
            try out.append(allocator, .{ .simple = Op.i32_sub });
            try out.append(allocator, .{ .i32_const = .{ .value = 3 } });
            try out.append(allocator, .{ .simple = Op.i32_shl });
            try out.append(allocator, .{ .simple = Op.i32_add });
            try out.append(allocator, .{ .local_tee = lp_b });
            try out.append(allocator, .{ .local_set = lp_b0 });

            try out.append(allocator, .{ .local_get = src_base });
            try out.append(allocator, .{ .local_get = s.r_end });
            try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
            try out.append(allocator, .{ .i32_const = .{ .value = 1 } });
            try out.append(allocator, .{ .simple = Op.i32_sub });
            try out.append(allocator, .{ .i32_const = .{ .value = 3 } });
            try out.append(allocator, .{ .simple = Op.i32_shl });
            try out.append(allocator, .{ .simple = Op.i32_add });
            try out.append(allocator, .{ .local_tee = rp_b });
            try out.append(allocator, .{ .local_set = rp_b0 });

            try out.append(allocator, .{ .local_get = s.dst_base });
            try out.append(allocator, .{ .local_get = s.out_b });
            try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
            try out.append(allocator, .{ .i32_const = .{ .value = 1 } });
            try out.append(allocator, .{ .simple = Op.i32_sub });
            try out.append(allocator, .{ .i32_const = .{ .value = 3 } });
            try out.append(allocator, .{ .simple = Op.i32_shl });
            try out.append(allocator, .{ .simple = Op.i32_add });
            try out.append(allocator, .{ .local_set = dp_b });

            // Tight branchless bidirectional inner loop (2 elements per iteration):
            try out.append(allocator, .{ .loop = .void });
            {
                // Front half:
                //   lv = load64(lp_f); rv = load64(rp_f);
                //   pick = cmp_f(lv, rv);
                //   store64(dp_f, select(lv, rv, pick));
                //   dp_f += 8; lp_f += pick << 3; rp_f += (pick ^ 1) << 3;
                //   l_rem32 -= pick; r_rem32 -= (pick ^ 1);
                try out.append(allocator, .{ .local_get = dp_f });
                try out.append(allocator, .{ .local_get = lp_f });
                try out.append(allocator, .{ .mem_load = .{ .opcode = Op.i64_load, .align_log2 = 3, .offset = 0 } });
                try out.append(allocator, .{ .local_tee = lv });
                try out.append(allocator, .{ .local_get = rp_f });
                try out.append(allocator, .{ .mem_load = .{ .opcode = Op.i64_load, .align_log2 = 3, .offset = 0 } });
                try out.append(allocator, .{ .local_tee = rv });
                if (s.cmp_f_swapped) {
                    try out.append(allocator, .{ .local_get = rv });
                    try out.append(allocator, .{ .local_get = lv });
                } else {
                    try out.append(allocator, .{ .local_get = lv });
                    try out.append(allocator, .{ .local_get = rv });
                }
                try out.append(allocator, .{ .simple = s.cmp_f_op });
                try out.append(allocator, .{ .local_tee = pick });
                try out.append(allocator, .select);
                try out.append(allocator, .{ .mem_store = .{ .opcode = Op.i64_store, .align_log2 = 3, .offset = 0 } });

                try out.append(allocator, .{ .local_get = dp_f });
                try out.append(allocator, .{ .i32_const = .{ .value = 8 } });
                try out.append(allocator, .{ .simple = Op.i32_add });
                try out.append(allocator, .{ .local_set = dp_f });

                try out.append(allocator, .{ .local_get = lp_f });
                try out.append(allocator, .{ .local_get = pick });
                try out.append(allocator, .{ .i32_const = .{ .value = 3 } });
                try out.append(allocator, .{ .simple = Op.i32_shl });
                try out.append(allocator, .{ .simple = Op.i32_add });
                try out.append(allocator, .{ .local_set = lp_f });

                try out.append(allocator, .{ .local_get = l_rem32 });
                try out.append(allocator, .{ .local_get = pick });
                try out.append(allocator, .{ .simple = Op.i32_sub });
                try out.append(allocator, .{ .local_set = l_rem32 });

                try out.append(allocator, .{ .local_get = pick });
                try out.append(allocator, .{ .i32_const = .{ .value = 1 } });
                try out.append(allocator, .{ .simple = Op.i32_xor });
                try out.append(allocator, .{ .local_tee = pick });
                try out.append(allocator, .{ .i32_const = .{ .value = 3 } });
                try out.append(allocator, .{ .simple = Op.i32_shl });
                try out.append(allocator, .{ .local_get = rp_f });
                try out.append(allocator, .{ .simple = Op.i32_add });
                try out.append(allocator, .{ .local_set = rp_f });

                try out.append(allocator, .{ .local_get = r_rem32 });
                try out.append(allocator, .{ .local_get = pick });
                try out.append(allocator, .{ .simple = Op.i32_sub });
                try out.append(allocator, .{ .local_set = r_rem32 });

                // Back half:
                //   lv = load64(lp_b); rv = load64(rp_b);
                //   pick = cmp_b(lv, rv) [or (rv, lv)];
                //   store64(dp_b, select(lv, rv, pick));
                //   dp_b -= 8; lp_b -= pick << 3; rp_b -= (pick ^ 1) << 3;
                //   l_rem32 -= pick; r_rem32 -= (pick ^ 1);
                try out.append(allocator, .{ .local_get = dp_b });
                try out.append(allocator, .{ .local_get = lp_b });
                try out.append(allocator, .{ .mem_load = .{ .opcode = Op.i64_load, .align_log2 = 3, .offset = 0 } });
                try out.append(allocator, .{ .local_tee = lv });
                try out.append(allocator, .{ .local_get = rp_b });
                try out.append(allocator, .{ .mem_load = .{ .opcode = Op.i64_load, .align_log2 = 3, .offset = 0 } });
                try out.append(allocator, .{ .local_tee = rv });
                if (s.cmp_b_swapped) {
                    try out.append(allocator, .{ .local_get = rv });
                    try out.append(allocator, .{ .local_get = lv });
                } else {
                    try out.append(allocator, .{ .local_get = lv });
                    try out.append(allocator, .{ .local_get = rv });
                }
                try out.append(allocator, .{ .simple = s.cmp_b_op });
                try out.append(allocator, .{ .local_tee = pick });
                try out.append(allocator, .select);
                try out.append(allocator, .{ .mem_store = .{ .opcode = Op.i64_store, .align_log2 = 3, .offset = 0 } });

                try out.append(allocator, .{ .local_get = dp_b });
                try out.append(allocator, .{ .i32_const = .{ .value = 8 } });
                try out.append(allocator, .{ .simple = Op.i32_sub });
                try out.append(allocator, .{ .local_set = dp_b });

                try out.append(allocator, .{ .local_get = lp_b });
                try out.append(allocator, .{ .local_get = pick });
                try out.append(allocator, .{ .i32_const = .{ .value = 3 } });
                try out.append(allocator, .{ .simple = Op.i32_shl });
                try out.append(allocator, .{ .simple = Op.i32_sub });
                try out.append(allocator, .{ .local_set = lp_b });

                try out.append(allocator, .{ .local_get = l_rem32 });
                try out.append(allocator, .{ .local_get = pick });
                try out.append(allocator, .{ .simple = Op.i32_sub });
                try out.append(allocator, .{ .local_set = l_rem32 });

                try out.append(allocator, .{ .local_get = rp_b });
                try out.append(allocator, .{ .local_get = pick });
                try out.append(allocator, .{ .i32_const = .{ .value = 1 } });
                try out.append(allocator, .{ .simple = Op.i32_xor });
                try out.append(allocator, .{ .local_tee = pick });
                try out.append(allocator, .{ .i32_const = .{ .value = 3 } });
                try out.append(allocator, .{ .simple = Op.i32_shl });
                try out.append(allocator, .{ .simple = Op.i32_sub });
                try out.append(allocator, .{ .local_set = rp_b });

                try out.append(allocator, .{ .local_get = r_rem32 });
                try out.append(allocator, .{ .local_get = pick });
                try out.append(allocator, .{ .simple = Op.i32_sub });
                try out.append(allocator, .{ .local_set = r_rem32 });

                // Continue while `pairs != 0 && l_rem32 >=u 2 && r_rem32 >=u 2`
                try out.append(allocator, .{ .local_get = pairs });
                try out.append(allocator, .{ .i32_const = .{ .value = 1 } });
                try out.append(allocator, .{ .simple = Op.i32_sub });
                try out.append(allocator, .{ .local_tee = pairs });
                try out.append(allocator, .{ .i32_const = .{ .value = 0 } });
                try out.append(allocator, .{ .simple = Op.i32_ne });
                try out.append(allocator, .{ .local_get = l_rem32 });
                try out.append(allocator, .{ .i32_const = .{ .value = 2 } });
                try out.append(allocator, .{ .simple = Op.i32_ge_u });
                try out.append(allocator, .{ .simple = Op.i32_and });
                try out.append(allocator, .{ .local_get = r_rem32 });
                try out.append(allocator, .{ .i32_const = .{ .value = 2 } });
                try out.append(allocator, .{ .simple = Op.i32_ge_u });
                try out.append(allocator, .{ .simple = Op.i32_and });
                try out.append(allocator, .{ .br_if = 0 });
            }
            try out.append(allocator, .end);

            // Sync all 10 loop-carried 64-bit locals and branch back to enclosing loop header (`rem_f >= 1`).
            try out.append(allocator, .{ .local_get = pairs_init });
            try out.append(allocator, .{ .local_get = pairs });
            try out.append(allocator, .{ .simple = Op.i32_sub });
            try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
            try out.append(allocator, .{ .local_set = done64 });

            try out.append(allocator, .{ .local_get = s.l_idx });
            try out.append(allocator, .{ .local_get = lp_f });
            try out.append(allocator, .{ .local_get = lp_f0 });
            try out.append(allocator, .{ .simple = Op.i32_sub });
            try out.append(allocator, .{ .i32_const = .{ .value = 3 } });
            try out.append(allocator, .{ .simple = Op.i32_shr_u });
            try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
            try out.append(allocator, .{ .simple = Op.i64_add });
            try out.append(allocator, .{ .local_set = s.l_idx });

            try out.append(allocator, .{ .local_get = s.r_idx });
            try out.append(allocator, .{ .local_get = rp_f });
            try out.append(allocator, .{ .local_get = rp_f0 });
            try out.append(allocator, .{ .simple = Op.i32_sub });
            try out.append(allocator, .{ .i32_const = .{ .value = 3 } });
            try out.append(allocator, .{ .simple = Op.i32_shr_u });
            try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
            try out.append(allocator, .{ .simple = Op.i64_add });
            try out.append(allocator, .{ .local_set = s.r_idx });

            try out.append(allocator, .{ .local_get = s.l_end });
            try out.append(allocator, .{ .local_get = lp_b0 });
            try out.append(allocator, .{ .local_get = lp_b });
            try out.append(allocator, .{ .simple = Op.i32_sub });
            try out.append(allocator, .{ .i32_const = .{ .value = 3 } });
            try out.append(allocator, .{ .simple = Op.i32_shr_u });
            try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
            try out.append(allocator, .{ .simple = Op.i64_sub });
            try out.append(allocator, .{ .local_set = s.l_end });

            try out.append(allocator, .{ .local_get = s.r_end });
            try out.append(allocator, .{ .local_get = rp_b0 });
            try out.append(allocator, .{ .local_get = rp_b });
            try out.append(allocator, .{ .simple = Op.i32_sub });
            try out.append(allocator, .{ .i32_const = .{ .value = 3 } });
            try out.append(allocator, .{ .simple = Op.i32_shr_u });
            try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
            try out.append(allocator, .{ .simple = Op.i64_sub });
            try out.append(allocator, .{ .local_set = s.r_end });

            try out.append(allocator, .{ .local_get = l_rem32 });
            try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
            try out.append(allocator, .{ .local_set = s.l_rem });

            try out.append(allocator, .{ .local_get = r_rem32 });
            try out.append(allocator, .{ .simple = Op.i64_extend_i32_u });
            try out.append(allocator, .{ .local_set = s.r_rem });

            try out.append(allocator, .{ .local_get = s.out_f });
            try out.append(allocator, .{ .local_get = done64 });
            try out.append(allocator, .{ .simple = Op.i64_add });
            try out.append(allocator, .{ .local_set = s.out_f });

            try out.append(allocator, .{ .local_get = s.rem_f });
            try out.append(allocator, .{ .local_get = done64 });
            try out.append(allocator, .{ .simple = Op.i64_sub });
            try out.append(allocator, .{ .local_set = s.rem_f });

            try out.append(allocator, .{ .local_get = s.out_b });
            try out.append(allocator, .{ .local_get = done64 });
            try out.append(allocator, .{ .simple = Op.i64_sub });
            try out.append(allocator, .{ .local_set = s.out_b });

            try out.append(allocator, .{ .local_get = s.rem_b });
            try out.append(allocator, .{ .local_get = done64 });
            try out.append(allocator, .{ .simple = Op.i64_sub });
            try out.append(allocator, .{ .local_set = s.rem_b });

            try out.append(allocator, .{ .br = 3 }); // back to enclosing loop header
        }
        try out.append(allocator, .end);
    }
    try out.append(allocator, .end);
}
